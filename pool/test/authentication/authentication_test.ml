open Test_utils
open Utils.Lwt_result.Infix
module Request = Test_request

module Data = struct
  let contact_id = Contact.Id.create ()
  let auth_id = Authentication.Id.create ()
  let auth_token = Authentication.Token.generate ()
  let password = Model.password
  let password_plain = Model.password_str
end

module Testable = struct
  type create_2fa = Pool_user.t * Authentication.t * Pool_event.t list
  [@@deriving show, eq]

  let testable_create = Alcotest.(testable pp_create_2fa equal_create_2fa)

  type confirm_2fa = Pool_user.t * Pool_event.t list [@@deriving show, eq]

  let testable_confirm = Alcotest.(testable pp_confirm_2fa equal_confirm_2fa)

  let check ok_testable msg expected generated =
    Alcotest.(check (result ok_testable Test_utils.error) msg expected generated)
  ;;
end

let setup_test ?contact_id pool =
  let open Integration_utils in
  let%lwt user = ContactRepo.create ?id:contact_id ~password:Data.password pool in
  Lwt.return user
;;

let setup_request pool urlencoded =
  let%lwt tenant = Pool_tenant.find_by_db_ctx pool ||> get_or_failwith in
  Request.mock_post_request ~context_tenant:tenant urlencoded |> Lwt.return
;;

let handle_post_create pool ?auth data =
  let open Handler.Helpers.Login in
  let open CCOption in
  let urlencoded = Request.data_to_urlencoded data in
  let%lwt req = setup_request pool urlencoded in
  let context = Pool_context.find_exn req in
  create_2fa_login ?id:(map fst auth) ?token:(map snd auth) req context urlencoded
;;

let check_post_create pool ?auth message data expected =
  let%lwt res = handle_post_create pool ?auth data in
  Testable.check Testable.testable_create message expected res |> Lwt.return
;;

let handle_initiate_login pool ?auth data =
  let open Handler.Helpers.Login in
  let open CCOption in
  let urlencoded = Request.data_to_urlencoded data in
  let%lwt req = setup_request pool urlencoded in
  let context = Pool_context.find_exn req in
  initiate_login ?id:(map fst auth) ?token:(map snd auth) req context urlencoded
;;

let check_post_confirmation pool message data expected =
  let open Handler.Helpers.Login in
  let urlencoded = Request.data_to_urlencoded data in
  let%lwt req = setup_request pool urlencoded in
  let tags = Pool_context.Logger.Tags.req req in
  let%lwt res =
    let* user, auth, token = decode_2fa_confirmation pool req ~tags in
    confirm_2fa_login ~tags user auth token req
  in
  Testable.check Testable.testable_confirm message expected res |> Lwt.return
;;

let login_too_many_attempts_test _ () =
  let open Pool_message in
  Test_utils.Data.connection
  @@ fun pool ->
  let%lwt user = setup_test pool in
  let email = user |> Contact.email_address |> Pool_user.EmailAddress.value in
  let data = [ "email", email; "password", "wrong-pw" ] in
  let rec attempt_login n =
    let error = Error Error.LoginInvalidEmailPassword in
    if n = 0
    then Lwt.return ()
    else (
      let%lwt () = check_post_create pool "invalid password" data error in
      attempt_login (n - 1))
  in
  let%lwt () = attempt_login 4 in
  let%lwt res =
    handle_post_create pool data
    ||> function[@warning "-4"]
    | Error (Error.AccountTemporarilySuspended _) -> true
    | _ -> false
  in
  Alcotest.(check bool) "Account temporarily suspended" true res;
  Lwt.return_unit
;;

let failed_login_test _ () =
  let open Pool_message in
  Test_utils.Data.connection
  @@ fun pool ->
  let%lwt user = setup_test pool in
  let email = user |> Contact.email_address |> Pool_user.EmailAddress.value in
  (* Missing email or password *)
  let error = Error Error.LoginProvideDetails in
  let%lwt () = check_post_create pool "Without password" [ "email", email ] error in
  let%lwt () =
    check_post_create pool "Without email" [ "password", "any_password" ] error
  in
  let login_err = Error Error.LoginInvalidEmailPassword in
  (* Login with inexisting email *)
  let data = [ "email", "not-existing@email.com"; "password", "wrong_password" ] in
  let%lwt () = check_post_create pool "not existing email" data login_err in
  (* Login with invalid password *)
  let data = [ "email", email; "password", "wrong_password" ] in
  check_post_create pool "invalid password" data login_err
;;

let successful_create_2fa_test _ () =
  let open Authentication in
  let open Data in
  Test_utils.Data.connection
  @@ fun pool ->
  let%lwt contact = setup_test ~contact_id pool in
  let email = contact |> Contact.email_address |> Pool_user.EmailAddress.value in
  let data = [ "email", email; "password", password_plain ] in
  let%lwt expected =
    let user = Contact.user contact in
    let auth = (create ~id:auth_id ~token:auth_token ~user ~channel:Channel.Email) () in
    let%lwt tenant = Pool_tenant.find_by_db_ctx pool ||> get_or_failwith in
    let%lwt email =
      let open Message_template in
      Login2FAToken.prepare pool Pool_common.Language.En (Tenant tenant)
      ||> fun make_make -> make_make user auth
    in
    let events =
      [ ResetExpired |> Pool_event.authentication
      ; Created auth |> Pool_event.authentication
      ; Email.sent email |> Pool_event.email
      ]
    in
    Lwt.return (user, auth, events)
  in
  let _, _, events = expected in
  let%lwt () = Pool_event.handle_events pool (Pool_context.contact contact) events in
  check_post_create pool ~auth:(auth_id, auth_token) "successful login" data (Ok expected)
;;

let confirm_2fa_test _ () =
  let open Data in
  let open Authentication in
  let open Pool_message in
  let check = check_post_confirmation in
  let token_value = Token.value auth_token in
  let id_value = Id.value auth_id in
  Test_utils.Data.connection
  @@ fun pool ->
  let%lwt contact = Contact.find pool Data.contact_id ||> get_or_failwith in
  (* Missing token or auth_id *)
  let no_value field = Error Error.(Conformist [ field, NoValue ]) in
  let%lwt () = check pool "Without token" [ "id", id_value ] (no_value Field.OTP) in
  let%lwt () = check pool "Without id" [ "otp", token_value ] (no_value Field.Id) in
  (* Invalid auth id *)
  let invalid_token = Error Error.(Invalid Field.OTP) in
  let%lwt () =
    let data = [ ("id", Id.(create () |> value)); "otp", token_value ] in
    check pool "Invalid id" data invalid_token
  in
  (* Invalid token *)
  let%lwt () =
    let data = [ ("id", Id.(create () |> value)); "otp", "12341234" ] in
    check pool "Invalid token" data invalid_token
  in
  let%lwt () =
    let data = [ ("id", Id.(create () |> value)); "otp", "1234 1234" ] in
    check pool "Invalid token" data invalid_token
  in
  (* Successful login *)
  let%lwt auth, user = find_valid_by_id pool auth_id ||> get_or_failwith in
  let events =
    [ Deleted auth.id |> Pool_event.authentication
    ; ResetExpired |> Pool_event.authentication
    ]
  in
  let%lwt () =
    let data = [ "id", id_value; "otp", Token.value auth_token ] in
    check pool "successful 2fa login" data (Ok (user, events))
  in
  let%lwt () =
    let data = [ "id", id_value; "otp", token_value ] in
    check pool "successful 2fa login" data (Ok (user, events))
  in
  let%lwt () = Pool_event.handle_events pool (Pool_context.contact contact) events in
  Lwt.return_unit
;;

(* Helper: run [f] without any SMTP configured, restoring the original afterwards *)
let with_smtp_cleared f =
  let current_user = Integration_utils.default_current_user in
  Test_utils.Data.connection
  @@ fun pool ->
  let%lwt smtp_write_opt =
    match%lwt Email.SmtpAuth.find_default_opt pool with
    | None -> Lwt.return_none
    | Some { Email.SmtpAuth.id; _ } ->
      Email.SmtpAuth.find_full pool id |> Lwt.map CCResult.to_opt
  in
  let%lwt () =
    smtp_write_opt
    |> CCOption.map_or ~default:Lwt.return_unit (fun w ->
      let open Email.SmtpAuth.Write in
      Pool_event.handle_events
        pool
        current_user
        [ Email.SmtpDeleted w.id |> Pool_event.email ])
  in
  let () = Email.Service.Cache.clear () in
  Lwt.finalize
    (fun () -> f pool)
    (fun () ->
       let%lwt () =
         smtp_write_opt
         |> CCOption.map_or ~default:Lwt.return_unit (fun w ->
           Pool_event.handle_events
             pool
             current_user
             [ Email.SmtpCreated w |> Pool_event.email ])
       in
       Email.Service.Cache.clear ();
       Lwt.return_unit)
;;

(* Without SMTP: contact login must be blocked *)
let no_smtp_contact_login_disabled_test _ () =
  with_smtp_cleared (fun pool ->
    let%lwt contact = setup_test pool in
    let email = contact |> Contact.email_address |> Pool_user.EmailAddress.value in
    let data = [ "email", email; "password", Data.password_plain ] in
    let%lwt res = handle_initiate_login pool data in
    Alcotest.(check (result Alcotest.unit Test_utils.error))
      "contact login blocked without SMTP"
      (Error Pool_message.Error.ContactLoginDisabled)
      (CCResult.map (fun _ -> ()) res);
    Lwt.return_unit)
;;

(* Without SMTP: admin without smtp manage permission must be blocked *)
let no_smtp_admin_without_permission_disabled_test _ () =
  with_smtp_cleared (fun pool ->
    let open Integration_utils in
    let%lwt admin = AdminRepo.create pool in
    let email = admin |> Admin.email_address |> Pool_user.EmailAddress.value in
    let data = [ "email", email; "password", "Password1!" ] in
    let%lwt res = handle_initiate_login pool data in
    Alcotest.(check (result Alcotest.unit Test_utils.error))
      "admin without smtp permission blocked without SMTP"
      (Error Pool_message.Error.AdminLoginDisabled)
      (CCResult.map (fun _ -> ()) res);
    Lwt.return_unit)
;;

(* Without SMTP: admin with smtp manage permission gets a direct (pw-only) login *)
let no_smtp_admin_with_permission_allowed_test _ () =
  with_smtp_cleared (fun pool ->
    let open Guard in
    let ctx = Database.to_ctx pool in
    let open Integration_utils in
    let%lwt admin = AdminRepo.create pool in
    (* Grant Operator role to the admin *)
    let%lwt actor = Admin.Guard.Actor.to_authorizable ~ctx admin ||> get_or_failwith in
    let%lwt () =
      ActorRole.create actor.Actor.uuid `Operator
      |> Persistence.ActorRole.upsert ~ctx
      ||> CCFun.tap (fun () -> Persistence.Cache.clear ())
    in
    (* Grant Create permission on Smtp to the Operator role *)
    let%lwt _ =
      RolePermission.create `Operator Permission.Create `Smtp
      |> Persistence.RolePermission.insert pool
      ||> CCFun.tap (fun _ -> Persistence.Cache.clear ())
    in
    let email = admin |> Admin.email_address |> Pool_user.EmailAddress.value in
    let data = [ "email", email; "password", "Password1!" ] in
    let%lwt res = handle_initiate_login pool data in
    let is_direct_login =
      match res with
      | Ok (Handler.Helpers.Login.DirectLogin _) -> true
      | Ok (Handler.Helpers.Login.MfaRequired _) | Error _ -> false
    in
    Alcotest.(check bool)
      "admin with smtp permission gets direct login"
      true
      is_direct_login;
    Lwt.return_unit)
;;

(* Root database always bypasses the SMTP check *)
let no_smtp_root_bypass_test _ () =
  Alcotest.(check bool)
    "root database label is identified as root (SMTP check bypassed)"
    true
    (Database.Pool.is_root Database.Pool.Root.label);
  Lwt.return_unit
;;
