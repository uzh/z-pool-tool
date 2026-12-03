open CCFun.Infix
open Utils.Lwt_result.Infix
module HttpUtils = Http_utils
module Message = HttpUtils.Message
module Response = Http_response

let src = Logs.Src.create "handler.public.login"
let to_ctx = Database.to_ctx
let create_layout req = General.create_tenant_layout req

let increase_sign_in_count ~tags db_ctx user =
  let open Pool_context in
  let open Cqrs_command in
  let events =
    match user with
    | Admin admin -> Admin_command.UpdateSignInCount.handle ~tags admin
    | Contact contact -> Contact_command.UpdateSignInCount.handle ~tags contact
    | Guest -> Ok []
  in
  events |> Lwt_result.lift |>> Pool_event.handle_events db_ctx user
;;

let login_get req =
  let result context =
    Response.bad_request_render_error context
    @@
    let open Sihl.Web in
    Page.Public.login ?intended:(HttpUtils.find_intended_opt req) context
    |> create_layout req ~active_navigation:"/login" context
    >|+ Response.of_html
  in
  Response.handle ~src req result
;;

let login_post req =
  let tags = Pool_context.Logger.Tags.req req in
  let%lwt urlencoded = Sihl.Web.Request.to_urlencoded req in
  let result (Pool_context.{ user; query_parameters; _ } as context) =
    Response.redirect_unauthorized_on_error ~urlencoded
    @@
    let* login_step = Helpers_login.initiate_login ~tags req context urlencoded in
    Pool_context.connection context
    @@ fun db_ctx ->
    match login_step with
    | Helpers_login.MfaRequired (_, auth, events) ->
      let handle_events = Pool_event.handle_events db_ctx user in
      let success () =
        HttpUtils.redirect_to_with_actions
          (HttpUtils.retain_url_params req "/login/verify" |> Uri.to_string)
          [ Sihl.Web.Session.set
              [ "auth_id", auth.Authentication.id |> Authentication.Id.value ]
          ]
      in
      events |> handle_events >|> success |> Lwt_result.ok
    | Helpers_login.DirectLogin login_user ->
      let success_and_redirect context_user =
        let redirect =
          let open CCOption in
          HttpUtils.find_intended_opt req
          |> value ~default:(Pool_context.dashboard_path context_user)
          |> HttpUtils.url_with_field_params query_parameters
        in
        let* () = increase_sign_in_count ~tags db_ctx context_user in
        HttpUtils.redirect_to_with_actions
          redirect
          [ Sihl.Web.Session.set
              [ "user_id", login_user.Pool_user.id |> Pool_user.Id.value ]
          ]
        |> Lwt_result.ok
      in
      login_user.Pool_user.id
      |> Admin.(Id.of_user %> find db_ctx)
      >|+ Pool_context.admin
      >>= success_and_redirect
  in
  Response.handle ~src req result
;;

let login_verify_get req =
  Helpers_login.login_verify_get
    ~login_path:"/login"
    ~render_confirmation:(fun context auth user ->
      Response.bad_request_render_error context
      @@ (Page.Public.login_token_confirmation
            ~authentication_id:auth.Authentication.id
            ?intended:(HttpUtils.find_intended_opt req)
            ~email:(Pool_user.email user)
            context
          >|> create_layout req ~active_navigation:"/login" context
          >|+ Sihl.Web.Response.of_html))
    req
;;

let login_verify_post req =
  let open Response in
  let open HttpUtils in
  let tags = Pool_context.Logger.Tags.req req in
  let login Pool_context.({ query_parameters; _ } as context) user =
    let success_and_redirect
          db_ctx
          ?(set_completion_cookie = false)
          ?redirect
          ?(actions = [])
          context_user
      =
      let redirect =
        let open CCOption in
        redirect
        <+> find_intended_opt req
        |> value ~default:(Pool_context.dashboard_path context_user)
        |> url_with_field_params query_parameters
      in
      let* () = increase_sign_in_count ~tags db_ctx context_user in
      redirect_to_with_actions
        redirect
        ([ Sihl.Web.Session.set [ "user_id", user.Pool_user.id |> Pool_user.Id.value ] ]
         @ actions)
      ||> (fun res ->
      if set_completion_cookie
      then
        Sihl.Web.Session.set_value ~key:Contact.profile_completion_cookie "true" req res
      else res)
      |> Lwt_result.ok
    in
    let handle_admin_login db_ctx user =
      user.Pool_user.id
      |> Admin.(Id.of_user %> find db_ctx)
      >|+ Pool_context.admin
      >>= success_and_redirect db_ctx
    in
    let handle_contact_login db_ctx user =
      let* contact = user.Pool_user.id |> Contact.(Id.of_user %> find db_ctx) in
      let%lwt required_answers_given =
        Custom_field.all_required_answered db_ctx (Contact.id contact)
      in
      let contact = contact |> Pool_context.contact in
      match required_answers_given with
      | true -> success_and_redirect db_ctx contact
      | false ->
        success_and_redirect
          db_ctx
          ~set_completion_cookie:true
          ~redirect:"/user/completion"
          ~actions:[ Message.set ~error:[ Pool_message.Error.RequiredFieldsMissing ] ]
          contact
    in
    match user |> Pool_user.is_confirmed with
    | false ->
      redirect_to (url_with_field_params query_parameters "/email-confirmation")
      |> Lwt_result.ok
    | true ->
      Pool_context.connection context
      @@ fun db_ctx ->
      user
      |> Admin.user_is_admin db_ctx
      >|> (function
       | true -> handle_admin_login db_ctx user
       | false -> handle_contact_login db_ctx user)
  in
  let session_expired () =
    redirect_to_with_actions
      "/login"
      [ Message.set
          ~warning:
            [ Pool_message.Warning.Warning
                "Your session has expired, please sign in again"
            ]
      ]
    |> Lwt_result.ok
  in
  Helpers_login.login_verify_post
    ~verify_path:"/login/verify"
    ~handle_verified:(fun context user ->
      bad_request_on_error login_verify_get @@ login context user)
    ~handle_invalid_session:session_expired
    req
;;

let resend_token = Helpers_login.resend_token_post ~verify_path:"/login/verify"

let request_reset_password_get req =
  let result context =
    Response.bad_request_render_error context
    @@
    let open Sihl.Web in
    Page.Public.request_reset_password context
    |> create_layout req ~active_navigation:"/request-reset-password" context
    >|+ Response.of_html
  in
  Response.handle ~src req result
;;

let request_reset_password_post req =
  let open HttpUtils in
  let open Cqrs_command.Common_command.ResetPassword in
  let open Message_template in
  let result ({ Pool_context.query_parameters; _ } as context) =
    let redirect_path =
      url_with_field_params query_parameters "/request-reset-password"
    in
    Response.bad_request_on_error request_reset_password_get
    @@
    let tags = Pool_context.Logger.Tags.req req in
    let tenant = Pool_context.Tenant.get_tenant_exn req in
    let tenant_languages = Pool_context.Tenant.get_tenant_languages_exn req in
    Pool_context.connection context
    @@ fun db_ctx ->
    let* user =
      Sihl.Web.Request.to_urlencoded req
      ||> decode
      |>> Pool_user.find_active_by_email_opt db_ctx
    in
    let make_message db_ctx message_language user =
      let email_address = Pool_user.email user in
      let reset_message () =
        PasswordReset.create db_ctx message_language (Tenant tenant) user
        >|+ fun msg -> msg, []
      in
      let verification_message () =
        let open Pool_user in
        let%lwt token = Email.renew_token db_ctx email_address in
        let%lwt msg =
          Message_template.SignUpVerification.create
            db_ctx
            message_language
            tenant
            email_address
            token
            (firstname user)
            (lastname user)
            (id user)
        in
        (* The verification link only works with a pending verification row
           for this address, so replace it with one for the renewed token. *)
        let verification_row =
          Email.Created (email_address, token, id user) |> Pool_event.email_verification
        in
        Lwt.return_ok (msg, [ verification_row ])
      in
      let make_message = function
        | None -> verification_message ()
        | Some (_ : Pool_user.EmailVerified.t) -> reset_message ()
      in
      let open Pool_context in
      let%lwt user = context_user_of_user db_ctx user in
      match user with
      | Guest -> Lwt_result.fail Pool_message.(Error.NotFound Field.User)
      | Admin { Admin.email_verified; _ } | Contact { Contact.email_verified; _ } ->
        make_message email_verified
    in
    let handle db_ctx =
      match user with
      | None -> Lwt_result.return ()
      | Some user ->
        let%lwt message_language =
          match Pool_context.Utils.query_language tenant_languages query_parameters with
          | Some lang -> Lwt.return lang
          | None ->
            (match%lwt Admin.user_is_admin db_ctx user with
             | true -> Lwt.return context.Pool_context.language
             | false ->
               Contact.find_by_user db_ctx user
               >|- Pool_common.Utils.failwith
               ||> CCResult.get_or_failwith
               ||> fun Contact.{ language; _ } ->
               CCOption.value ~default:context.Pool_context.language language)
        in
        make_message db_ctx message_language user
        >== (fun (msg, verification_events) ->
        handle ~tags msg |> CCResult.map (CCList.append verification_events))
        |>> Pool_event.handle_events ~tags db_ctx context.Pool_context.user
    in
    let redirect () =
      redirect_to_with_actions
        redirect_path
        [ Message.set ~success:[ Pool_message.Success.PasswordResetSuccessMessage ] ]
      >|> Lwt_result.return
    in
    Pool_context.connection context handle
    ||> CCResult.get_lazy (fun err ->
      let (_ : Pool_message.Error.t) = Pool_common.Utils.with_log_error err in
      ())
    >|> redirect
  in
  Response.handle ~src req result
;;

let reset_password_get req =
  let result ({ Pool_context.language; _ } as context) =
    Response.bad_request_render_error context
    @@
    let token = Sihl.Web.Request.query Pool_message.Field.(Token |> show) req in
    Pool_context.connection context
    @@ fun db_ctx ->
    let%lwt password_policy =
      I18n.find_by_key db_ctx I18n.Key.PasswordPolicyText language
    in
    match token with
    | None ->
      HttpUtils.redirect_to_with_actions
        "/request-reset-password/"
        [ Message.set ~error:[ Pool_message.(Error.NotFound Field.Token) ] ]
      |> Lwt_result.ok
    | Some token ->
      Page.Public.reset_password token context password_policy
      |> create_layout req ~active_navigation:"/reset-password" context
      >|+ Sihl.Web.Response.of_html
  in
  Response.handle ~src req result
;;

let reset_password_post req =
  let%lwt urlencoded = Sihl.Web.Request.to_urlencoded req in
  let result ({ Pool_context.user; _ } as context)
    : (Rock.Response.t, Response.http_error) Lwt_result.t
    =
    let open Pool_message in
    let open HttpUtils in
    let open Cqrs_command.User_command.ResetPassword in
    let handle_error result =
      Lwt_result.ok
      @@
      match%lwt result with
      | Ok o -> Lwt.return o
      | Error (err, Some token) ->
        redirect_to_with_actions
          (url_with_field_params
             [ Field.Token, Pool_token.value token ]
             "/reset-password")
          [ Message.set ~error:[ err ] ]
      | Error (err, None) ->
        redirect_to_with_actions "/reset-password" [ Message.set ~error:[ err ] ]
    in
    handle_error
    @@ Pool_context.connection context
    @@ fun db_ctx ->
    let* ({ Cqrs_command.User_command.ResetPassword.token; _ } as decoded_params) =
      let open Cqrs_command.User_command.ResetPassword in
      let token =
        let open CCOption in
        CCList.assoc_opt ~eq:String.equal Field.(show Token) urlencoded
        >>= CCList.head_opt
        >|= Pool_token.of_string
      in
      let%lwt is_token_valid =
        match token with
        | Some token -> token |> Pool_token.is_valid db_ctx
        | None -> Lwt.return_false
      in
      urlencoded
      |> decode
      |> CCResult.map_err (fun err -> err, if is_token_valid then token else None)
      |> Lwt_result.lift
    in
    let handle_request db_ctx decoded_params =
      Lwt_result.map_error (fun err -> err, Some token)
      @@
      let tags = Pool_context.Logger.Tags.req req in
      let* all_events =
        let* user_uuid =
          Pool_token.read db_ctx token ~k:"user_id"
          ||> CCOption.to_result Pool_message.(Error.Invalid Field.Token)
          >|+ Pool_user.Id.of_string
        in
        let* reset_password_events = handle ~tags decoded_params |> Lwt_result.lift in
        let* import_events =
          User_import.find_pending_by_user_id_opt db_ctx user_uuid
          >|> function
          | None -> Lwt.return_ok []
          | Some import ->
            Pool_user.find_exn db_ctx user_uuid
            >|> Pool_context.context_user_of_user db_ctx
            ||> fun user ->
            Cqrs_command.User_import_command.DisableImport.handle ~tags (user, import)
        in
        Lwt.return_ok (reset_password_events @ import_events)
      in
      let%lwt () = Pool_event.handle_events db_ctx user all_events in
      redirect_to_with_actions "/login" [ Message.set ~success:[ Success.PasswordReset ] ]
      >|> Lwt.return_ok
    in
    handle_request db_ctx decoded_params
  in
  Response.handle ~src req result
;;

let logout req =
  HttpUtils.(
    redirect_to_with_actions
      (HttpUtils.retain_url_params req "/login" |> Uri.to_string)
      [ Sihl.Web.Session.set [ "user_id", "" ] ])
;;
