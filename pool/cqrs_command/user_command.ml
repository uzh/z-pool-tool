open CCFun.Infix

let src = Logs.Src.create "user.cqrs"

type create_user =
  { email : Pool_user.EmailAddress.t
  ; password : Pool_user.Password.Plain.t [@opaque]
  ; firstname : Pool_user.Firstname.t
  ; lastname : Pool_user.Lastname.t
  }

let create_user_command email password firstname lastname =
  { email; password; firstname; lastname }
;;

let create_user_schema =
  Pool_conformist.(
    make
      Field.
        [ Pool_user.EmailAddress.schema ()
        ; Pool_user.Password.Plain.schema ()
        ; Pool_user.Firstname.schema ()
        ; Pool_user.Lastname.schema ()
        ]
      create_user_command)
;;

type user =
  | Contact of Contact.t
  | Admin of Admin.t

module UpdateEmail : sig
  include Common.CommandSig

  type t = Email.unverified Email.t

  val handle
    :  ?tags:Logs.Tag.set
    -> ?allowed_email_suffixes:Settings.EmailSuffix.t list
    -> user
    -> t
    -> (Pool_event.t list, Pool_message.Error.t) result

  val effects : Role.Target.t -> Pool_user.t -> Guard.ValidationSet.t
end = struct
  type t = Email.unverified Email.t

  let handle ?(tags = Logs.Tag.empty) ?allowed_email_suffixes contact email =
    let open CCResult in
    Logs.info ~src (fun m -> m "Handle command UpdateEmail" ~tags);
    let* () =
      Pool_user.EmailAddress.validate allowed_email_suffixes (Email.address email)
    in
    match contact with
    | Contact contact ->
      Ok
        [ Contact.EmailUpdated (contact, Email.address email) |> Pool_event.contact
        ; Email.EmailVerified email |> Pool_event.email_verification
        ]
    | Admin _ -> Ok [ Email.EmailVerified email |> Pool_event.email_verification ]
  ;;

  let effects role user =
    let open Guard in
    let target_id = user.Pool_user.id |> Guard.Uuid.target_of Pool_user.Id.value in
    ValidationSet.one_of_tuple (Permission.Update, role, Some target_id)
  ;;
end

module VerifyEmail : sig
  include Common.CommandSig with type t = Email.unverified Email.t

  val handle
    :  ?tags:Logs.Tag.set
    -> ?signup_code:Signup_code.Code.t
    -> ?signup_webhook:Signup_code.Webhook.t
    -> user
    -> t
    -> (Pool_event.t list, Pool_message.Error.t) result

  val effects : Role.Target.t -> Pool_user.t -> Guard.ValidationSet.t
end = struct
  type t = Email.unverified Email.t

  let handle ?(tags = Logs.Tag.empty) ?signup_code ?signup_webhook contact command =
    Logs.info ~src (fun m -> m "Handle command VerifyEmail" ~tags);
    let signup_code_events =
      Signup_code.verified_events ?signup_code ?signup_webhook ()
    in
    match contact with
    | Contact contact ->
      Ok
        ([ Contact.EmailVerified contact |> Pool_event.contact
         ; Email.EmailVerified command |> Pool_event.email_verification
         ]
         @ CCList.map Pool_event.signupcode signup_code_events)
    | Admin admin ->
      Ok
        [ Admin.EmailVerified admin |> Pool_event.admin
        ; Email.EmailVerified command |> Pool_event.email_verification
        ]
  ;;

  let effects role user =
    let open Guard in
    let target_id = user.Pool_user.id |> Guard.Uuid.target_of Pool_user.Id.value in
    ValidationSet.one_of_tuple (Permission.Update, role, Some target_id)
  ;;
end

module ConfirmEmail : sig
  type t = Email.unverified Email.t

  type outcome =
    | Verified
    | Updated
  [@@deriving eq, show]

  val handle
    :  ?tags:Logs.Tag.set
    -> ?signup_code:Signup_code.Code.t
    -> ?signup_webhook:Signup_code.Webhook.t
    -> user
    -> t
    -> (Pool_event.t list * outcome, Pool_message.Error.t) result
end = struct
  type t = Email.unverified Email.t

  type outcome =
    | Verified
    | Updated
  [@@deriving eq, show]

  let handle ?tags ?signup_code ?signup_webhook user email =
    let current_address, email_verified =
      match user with
      | Contact contact -> Contact.email_address contact, contact.Contact.email_verified
      | Admin admin -> Admin.email_address admin, admin.Admin.email_verified
    in
    (* user_users stores the address lowercased, the pending verification row
       keeps the casing of the submitted form. *)
    let normalize address =
      Pool_user.EmailAddress.value address |> CCString.lowercase_ascii
    in
    let is_email_change =
      not (CCString.equal (normalize current_address) (normalize (Email.address email)))
    in
    match is_email_change, email_verified with
    | false, None ->
      VerifyEmail.handle ?tags ?signup_code ?signup_webhook user email
      |> CCResult.map (fun events -> events, Verified)
    | false, Some _ | true, _ ->
      UpdateEmail.handle ?tags user email |> CCResult.map (fun events -> events, Updated)
  ;;
end

module UpdatePassword : sig
  type t =
    { current_password : Pool_user.Password.Plain.t
    ; new_password : Pool_user.Password.Plain.t
    ; password_confirmation : Pool_user.Password.Confirmation.t
    }

  val handle
    :  ?tags:Logs.Tag.set
    -> ?notification:Email.dispatch
    -> Pool_user.Id.t
    -> t
    -> (Pool_event.t list, Pool_message.Error.t) result

  val decode : (string * string list) list -> (t, Pool_message.Error.t) result
end = struct
  type t =
    { current_password : Pool_user.Password.Plain.t [@opaque]
    ; new_password : Pool_user.Password.Plain.t [@opaque]
    ; password_confirmation : Pool_user.Password.Confirmation.t [@opaque]
    }

  let command current_password new_password password_confirmation =
    { current_password; new_password; password_confirmation }
  ;;

  let schema =
    let open Pool_message.Field in
    Pool_conformist.(
      make
        Field.
          [ Pool_user.Password.Plain.(
              schema ~field:CurrentPassword ~validation:CCResult.return ())
          ; Pool_user.Password.Plain.(schema ~field:NewPassword ())
          ; Pool_user.Password.Confirmation.schema ()
          ]
        command)
  ;;

  let handle ?(tags = Logs.Tag.empty) ?notification user_id command =
    Logs.info ~src (fun m -> m "Handle command UpdatePassword" ~tags);
    (* NOTE use 'Pool_user.validate_current_password' in handler before this command. *)
    let open CCResult in
    let* () =
      Pool_user.Password.validate_confirmation
        command.new_password
        command.password_confirmation
    in
    Ok
      ((Pool_user.PasswordUpdated
          ( user_id
          , command.current_password
          , command.new_password
          , command.password_confirmation )
        |> Pool_event.user)
       :: CCOption.map_or
            ~default:[]
            (Email.sent %> Pool_event.email %> CCList.return)
            notification)
  ;;

  let decode data =
    Pool_conformist.decode_and_validate schema data
    |> CCResult.map_err Pool_message.to_conformist_error
  ;;
end

module ResetPassword : sig
  type t =
    { token : Pool_token.t
    ; new_password : Pool_user.Password.Plain.t
    ; password_confirmation : Pool_user.Password.Confirmation.t
    }

  val handle : ?tags:Logs.Tag.set -> t -> (Pool_event.t list, Pool_message.Error.t) result
  val decode : (string * string list) list -> (t, Pool_message.Error.t) result
end = struct
  type t =
    { token : Pool_token.t
    ; new_password : Pool_user.Password.Plain.t [@opaque]
    ; password_confirmation : Pool_user.Password.Confirmation.t [@opaque]
    }

  let command token new_password password_confirmation =
    { token; new_password; password_confirmation }
  ;;

  let schema =
    let open Pool_message.Field in
    Pool_conformist.(
      make
        Field.
          [ Pool_token.schema ()
          ; Pool_user.Password.Plain.(schema ~field:Password ())
          ; Pool_user.Password.Confirmation.schema ()
          ]
        command)
  ;;

  let handle ?(tags = Logs.Tag.empty) command =
    let open CCResult.Infix in
    Logs.info ~src (fun m -> m "Handle command ResetPassword" ~tags);
    let* () =
      Pool_user.Password.validate_confirmation
        command.new_password
        command.password_confirmation
    in
    let events =
      [ Pool_user.PasswordReset
          (command.token, command.new_password, command.password_confirmation)
        |> Pool_event.user
      ]
    in
    CCResult.return events
  ;;

  let decode data =
    Pool_conformist.decode_and_validate schema data
    |> CCResult.map_err Pool_message.to_conformist_error
  ;;
end

module Unblock : sig
  type t = Pool_user.t

  val handle : ?tags:Logs.Tag.set -> t -> (Pool_event.t list, Pool_message.Error.t) result
end = struct
  type t = Pool_user.t

  let handle ?(tags = Logs.Tag.empty) user =
    Logs.info ~src (fun m -> m "Handle command Unblocked" ~tags);
    Ok [ Pool_user.Unblocked user |> Pool_event.user ]
  ;;
end
