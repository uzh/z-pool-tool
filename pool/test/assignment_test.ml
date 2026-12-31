open Test_utils
open Pool_message
module ContactCommand = Cqrs_command.Contact_command
module AssignmentCommand = Cqrs_command.Assignment_command
module SessionCommand = Cqrs_command.Session_command
module JobHistory = Message_template.History

type assignment_data =
  { session : Session.t
  ; experiment : Experiment.t
  ; contact : Contact.t
  }

let assignment_data () =
  let experiment = Model.create_experiment () in
  let session = Model.create_session ~experiment () in
  let contact = Model.create_contact () in
  { session; experiment; contact }
;;

let confirmation_email experiment (session : Session.t) assignment =
  let contact = assignment.Assignment.contact in
  let email = Contact.(contact |> email_address |> Pool_user.EmailAddress.value) in
  let open Message_template in
  let sender = "test@econ.uzh.ch" in
  let ({ email_subject; email_text; label; _ } : Message_template.t) =
    Model.create_message_template ()
  in
  let email =
    Sihl_email.
      { sender
      ; recipient = email
      ; subject = email_subject |> EmailSubject.value
      ; text = ""
      ; html = Some (email_text |> EmailText.value)
      ; cc = []
      ; bcc = []
      }
  in
  Email.Service.Job.create ?smtp_auth_id:experiment.Experiment.smtp_auth_id email
  |> Email.create_dispatch
       ~message_template:label
       ~job_ctx:
         Pool_queue.(
           job_ctx_create
             JobHistory.
               [ contact_item contact; session_item session; experiment_item experiment ])
;;

let update_assignment_count_event ~step contact =
  let open Contact in
  contact |> update_num_assignments ~step |> updated |> Pool_event.contact
;;

let check_assignment_creation_events ~msg ~contact ~session_ids =
  let expected_contact =
    contact |> Contact.update_num_assignments ~step:(CCList.length session_ids)
  in
  let sorted_ids = CCList.sort Session.Id.compare in
  function
  | Error err ->
    Alcotest.failf
      "%s: expected Ok events, got error %s"
      msg
      (Pool_message.Error.show err)
  | Ok events ->
    let has_email_event =
      events
      |> CCList.exists ((function
        | Pool_event.Email (Email.Sent _) -> true
        | _ -> false)
        [@warning "-4"])
    in
    let created_session_ids =
      events
      |> CCList.filter_map ((function
        | Pool_event.Assignment (Assignment.Created (_, session_id)) -> Some session_id
        | _ -> None)
        [@warning "-4"])
    in
    let has_expected_contact_update =
      events
      |> CCList.exists ((function
        | Pool_event.Contact (Contact.Updated contact) ->
          Contact.equal contact expected_contact
        | _ -> false)
        [@warning "-4"])
    in
    Alcotest.(check bool) (msg ^ ": includes sent email") true has_email_event;
    Alcotest.(check int)
      (msg ^ ": created assignment count")
      (CCList.length session_ids)
      (CCList.length created_session_ids);
    Alcotest.(check bool)
      (msg ^ ": created session ids")
      true
      (CCList.equal
         Session.Id.equal
         (sorted_ids session_ids)
         (sorted_ids created_session_ids));
    Alcotest.(check bool)
      (msg ^ ": includes contact assignment counter update")
      true
      has_expected_contact_update
;;

let create () =
  let { session; experiment; contact } = assignment_data () in
  let confirmation_email = confirmation_email experiment session in
  let events =
    let command =
      AssignmentCommand.Create.{ contact; session; follow_up_sessions = []; experiment }
    in
    AssignmentCommand.Create.handle command confirmation_email false
  in
  check_assignment_creation_events
    ~msg:"create assignment"
    ~contact
    ~session_ids:[ session.Session.id ]
    events
;;

let create_with_experiment_smtp () =
  let { session; experiment; contact } = assignment_data () in
  let smtp_auth_id = Email.SmtpAuth.Id.create () in
  let experiment = { experiment with Experiment.smtp_auth_id = Some smtp_auth_id } in
  let confirmation_email = confirmation_email experiment session in
  let events =
    let command =
      AssignmentCommand.Create.{ contact; session; follow_up_sessions = []; experiment }
    in
    AssignmentCommand.Create.handle command confirmation_email false
  in
  check_assignment_creation_events
    ~msg:"create assignment with smtp"
    ~contact
    ~session_ids:[ session.Session.id ]
    events
;;

let create_inactive_user () =
  let { session; experiment; contact } = assignment_data () in
  let contact =
    let open Contact in
    let user = Pool_user.{ contact.user with status = Status.Inactive } in
    { contact with user }
  in
  let confirmation_email = confirmation_email experiment session in
  let events =
    let command =
      AssignmentCommand.Create.{ contact; session; follow_up_sessions = []; experiment }
    in
    AssignmentCommand.Create.handle command confirmation_email false
  in
  let expected = Error Error.ContactIsInactive in
  check_result expected events
;;

let canceled () =
  let session = Model.create_session () in
  let assignment = Model.create_assignment () in
  let notification_email = Model.create_email_job () in
  let events =
    AssignmentCommand.Cancel.handle notification_email ([ assignment ], session)
  in
  let expected =
    Ok
      [ Assignment.Canceled assignment |> Pool_event.assignment
      ; update_assignment_count_event ~step:(-1) assignment.Assignment.contact
      ; Email.sent notification_email |> Pool_event.email
      ]
  in
  check_result expected events
;;

let canceled_with_closed_session () =
  let session = Model.create_session () in
  let closed_at = Ptime_clock.now () in
  let notification_email = Model.create_email_job () in
  let session =
    Session.
      { session with
        start =
          Ptime.sub_span (Ptime_clock.now ()) Test_utils.Time.hour
          |> CCOption.get_exn_or "Invalid start"
          |> Start.create
      ; closed_at = Some closed_at
      }
  in
  let assignment = Model.create_assignment () in
  let events =
    AssignmentCommand.Cancel.handle notification_email ([ assignment ], session)
  in
  let expected =
    Error (Error.SessionAlreadyClosed (Pool_model.Time.formatted_date_time closed_at))
  in
  check_result expected events
;;

let set_attendance () =
  let open Assignment in
  let experiment = Model.create_experiment () in
  let assignment = Model.create_assignment ~no_show:false ~participated:false () in
  let session = Model.(create_session ~start:(an_hour_ago ()) ()) in
  let increment_num_participaton = IncrementParticipationCount.create false in
  let events =
    SessionCommand.Close.handle
      experiment
      session
      []
      [ assignment, increment_num_participaton, None ]
  in
  let expected =
    let updated_contact =
      let open Contact in
      assignment.contact |> update_num_show_ups ~step:1 |> updated |> Pool_event.contact
    in
    Ok
      [ Session.Closed session |> Pool_event.session
      ; Assignment.Updated (assignment, assignment) |> Pool_event.assignment
      ; updated_contact
      ]
  in
  check_result expected events
;;

let set_invalid_attendance () =
  let open Assignment in
  let experiment = Model.create_experiment () in
  let assignment = Model.create_assignment ~no_show:true ~participated:true () in
  let session = Model.(create_session ~start:(an_hour_ago ()) ()) in
  let events =
    SessionCommand.Close.handle
      experiment
      session
      []
      [ assignment, IncrementParticipationCount.create false, None ]
  in
  let expected = Error Error.AssignmentsHaveErrors in
  check_result expected events
;;

let assignment_validation () =
  let check_result expected generated =
    Alcotest.(check (result unit (list Test_utils.error)) "succeeds" expected generated)
  in
  let experiment = Model.create_experiment () in
  let missing_data_id () =
    let experiment =
      Experiment.
        { experiment with external_data_required = ExternalDataRequired.create true }
    in
    let assignment = Model.create_assignment ~no_show:false ~participated:true () in
    let res = Assignment.validate experiment assignment in
    let expected = Error [ Error.FieldRequired Field.ExternalDataId ] in
    check_result expected res
  in
  let mutually_exclusive () =
    let assignment = Model.create_assignment ~no_show:true ~participated:true () in
    let res = Assignment.validate experiment assignment in
    let expected = Error [ Error.MutuallyExclusive Field.(NoShow, Participated) ] in
    check_result expected res
  in
  missing_data_id ();
  mutually_exclusive ()
;;

let set_attendance_missing_data_id () =
  let open Assignment in
  let experiment = Model.create_experiment () in
  let experiment =
    Experiment.
      { experiment with external_data_required = ExternalDataRequired.create true }
  in
  let assignment = Model.create_assignment ~no_show:true ~participated:true () in
  let session = Model.(create_session ~start:(an_hour_ago ()) ()) in
  let events =
    SessionCommand.Close.handle
      experiment
      session
      []
      [ assignment, IncrementParticipationCount.create false, None ]
  in
  let expected = Error Error.AssignmentsHaveErrors in
  check_result expected events
;;

let set_attendance_with_data_id () =
  let open Assignment in
  let experiment = Model.create_experiment () in
  let experiment =
    Experiment.
      { experiment with external_data_required = ExternalDataRequired.create true }
  in
  let assignment =
    Model.create_assignment
      ~no_show:false
      ~participated:false
      ~external_data_id:"data-id"
      ()
  in
  let session = Model.(create_session ~start:(an_hour_ago ()) ()) in
  let increment_num_participaton = IncrementParticipationCount.create false in
  let events =
    SessionCommand.Close.handle
      experiment
      session
      []
      [ assignment, increment_num_participaton, None ]
  in
  let expected =
    let updated_contact =
      let open Contact in
      assignment.contact |> update_num_show_ups ~step:1 |> updated |> Pool_event.contact
    in
    Ok
      [ Session.Closed session |> Pool_event.session
      ; Assignment.Updated (assignment, assignment) |> Pool_event.assignment
      ; updated_contact
      ]
  in
  check_result expected events
;;

let assign_to_fully_booked_session () =
  let { session; experiment; contact } = assignment_data () in
  let confirmation_email = confirmation_email experiment session in
  let session = session |> Model.fully_book_session in
  let events =
    let command =
      AssignmentCommand.Create.{ contact; session; follow_up_sessions = []; experiment }
    in
    AssignmentCommand.Create.handle command confirmation_email false
  in
  let expected = Error Error.SessionFullyBooked in
  check_result expected events
;;

let assign_to_experiment_with_direct_registration_disabled () =
  let { session; experiment; contact } = assignment_data () in
  let confirmation_email = confirmation_email experiment session in
  let session = session |> Model.fully_book_session in
  let experiment =
    Experiment.
      { experiment with
        direct_registration_disabled =
          true |> Experiment.DirectRegistrationDisabled.create
      }
  in
  let events =
    let command =
      AssignmentCommand.Create.{ contact; session; follow_up_sessions = []; experiment }
    in
    AssignmentCommand.Create.handle command confirmation_email false
  in
  let expected = Error Error.DirectRegistrationIsDisabled in
  check_result expected events
;;

let assign_to_experiment_with_direct_registration_disabled_as_admin () =
  let { session; experiment; contact } = assignment_data () in
  let confirmation_email = confirmation_email experiment session in
  let experiment =
    Experiment.
      { experiment with
        direct_registration_disabled =
          true |> Experiment.DirectRegistrationDisabled.create
      }
  in
  let events =
    let open AssignmentCommand.Create in
    let command = { contact; session; follow_up_sessions = []; experiment } in
    handle ~direct_enrollment_by_admin:true command confirmation_email false
  in
  check_assignment_creation_events
    ~msg:"admin direct enrollment"
    ~contact
    ~session_ids:[ session.Session.id ]
    events
;;

let assign_to_session_contact_is_already_assigned () =
  let { session; experiment; contact } = assignment_data () in
  let confirmation_email = confirmation_email experiment session in
  let already_assigned = true in
  let events =
    let command =
      AssignmentCommand.Create.{ contact; session; follow_up_sessions = []; experiment }
    in
    AssignmentCommand.Create.handle command confirmation_email already_assigned
  in
  let expected = Error Error.AlreadySignedUpForExperiment in
  check_result expected events
;;

let assign_to_session_of_other_experiment_fails () =
  let experiment = Model.create_experiment () in
  let other_experiment = Model.create_experiment () in
  let session = Model.create_session ~experiment:other_experiment () in
  let contact = Model.create_contact () in
  let confirmation_email = confirmation_email experiment session in
  let events =
    let command =
      AssignmentCommand.Create.{ contact; session; follow_up_sessions = []; experiment }
    in
    AssignmentCommand.Create.handle command confirmation_email false
  in
  let expected = Error (Error.NotFound Field.Session) in
  check_result expected events
;;

let assign_to_second_main_session_of_same_experiment () =
  let experiment = Model.create_experiment () in
  let first_session = Model.create_session ~experiment () in
  let second_session = Model.create_session ~experiment () in
  let contact = Model.create_contact () in
  let first_confirmation_email = confirmation_email experiment first_session in
  let second_confirmation_email = confirmation_email experiment second_session in
  let first_events =
    let command =
      AssignmentCommand.Create.
        { contact; session = first_session; follow_up_sessions = []; experiment }
    in
    AssignmentCommand.Create.handle command first_confirmation_email false
  in
  let () =
    check_assignment_creation_events
      ~msg:"first main session registration"
      ~contact
      ~session_ids:[ first_session.Session.id ]
      first_events
  in
  let second_events =
    let command =
      AssignmentCommand.Create.
        { contact; session = second_session; follow_up_sessions = []; experiment }
    in
    AssignmentCommand.Create.handle command second_confirmation_email true
  in
  let expected_second = Error Error.AlreadySignedUpForExperiment in
  check_result expected_second second_events
;;

let assign_to_canceled_session () =
  let { session; experiment; contact } = assignment_data () in
  let confirmation_email = confirmation_email experiment session in
  let already_assigned = false in
  let canceled_at = Ptime_clock.now () in
  let session = Session.{ session with canceled_at = Some canceled_at } in
  let events =
    let command =
      AssignmentCommand.Create.{ contact; session; follow_up_sessions = []; experiment }
    in
    AssignmentCommand.Create.handle command confirmation_email already_assigned
  in
  let expected =
    Error (Error.SessionAlreadyCanceled (Pool_model.Time.formatted_date_time canceled_at))
  in
  Test_utils.check_result expected events
;;

let assign_contact_from_waiting_list () =
  let experiment = Model.create_experiment () in
  let session = Model.create_session ~experiment () in
  let waiting_list =
    Model.create_waiting_list_from_experiment_and_contact
      experiment
      (Model.create_contact ())
  in
  let already_enrolled = false in
  let contact = waiting_list.Waiting_list.contact in
  let confirmation_email = confirmation_email experiment session in
  let events =
    let command =
      AssignmentCommand.CreateFromWaitingList.
        { session; follow_up_sessions = []; waiting_list; already_enrolled }
    in
    AssignmentCommand.CreateFromWaitingList.handle command confirmation_email
  in
  check_assignment_creation_events
    ~msg:"assign from waiting list"
    ~contact
    ~session_ids:[ session.Session.id ]
    events
;;

let assign_contact_from_waiting_list_of_other_experiment_fails () =
  let waiting_list_experiment = Model.create_experiment () in
  let session_experiment = Model.create_experiment () in
  let session = Model.create_session ~experiment:session_experiment () in
  let waiting_list =
    Model.create_waiting_list_from_experiment_and_contact
      waiting_list_experiment
      (Model.create_contact ())
  in
  let already_enrolled = false in
  let confirmation_email =
    confirmation_email waiting_list.Waiting_list.experiment session
  in
  let events =
    let command =
      AssignmentCommand.CreateFromWaitingList.
        { session; follow_up_sessions = []; waiting_list; already_enrolled }
    in
    AssignmentCommand.CreateFromWaitingList.handle command confirmation_email
  in
  let expected = Error (Error.NotFound Field.Session) in
  check_result expected events
;;

let assign_contact_from_waiting_list_with_follow_ups () =
  let experiment = Model.create_experiment () in
  let session = Model.create_session ~experiment () in
  let follow_up = Model.create_session ~experiment ~follow_up_to:session.Session.id () in
  let waiting_list =
    Model.create_waiting_list_from_experiment_and_contact
      experiment
      (Model.create_contact ())
  in
  let already_enrolled = false in
  let contact = waiting_list.Waiting_list.contact in
  let confirmation_email = confirmation_email experiment session in
  let events =
    let command =
      AssignmentCommand.CreateFromWaitingList.
        { session; follow_up_sessions = [ follow_up ]; waiting_list; already_enrolled }
    in
    AssignmentCommand.CreateFromWaitingList.handle command confirmation_email
  in
  check_assignment_creation_events
    ~msg:"assign from waiting list with follow ups"
    ~contact
    ~session_ids:[ session.Session.id; follow_up.Session.id ]
    events
;;

let assign_contact_from_waiting_list_to_disabled_experiment () =
  let experiment = Model.create_experiment () in
  let experiment =
    Experiment.
      { experiment with registration_disabled = true |> RegistrationDisabled.create }
  in
  let session = Model.create_session ~experiment () in
  let waiting_list =
    Model.create_waiting_list_from_experiment_and_contact
      experiment
      (Model.create_contact ())
  in
  let already_enrolled = false in
  let contact = waiting_list.Waiting_list.contact in
  let confirmation_email = confirmation_email experiment session in
  let events =
    let command =
      AssignmentCommand.CreateFromWaitingList.
        { session; follow_up_sessions = []; waiting_list; already_enrolled }
    in
    AssignmentCommand.CreateFromWaitingList.handle command confirmation_email
  in
  check_assignment_creation_events
    ~msg:"assign from waiting list to disabled experiment"
    ~contact
    ~session_ids:[ session.Session.id ]
    events
;;

let assign_to_session_with_follow_ups () =
  let { session; experiment; contact } = assignment_data () in
  let confirmation_email = confirmation_email experiment session in
  let follow_up =
    let base = Model.(create_session ~experiment ~start:(in_an_hour ())) () in
    Session.
      { base with id = Session.Id.create (); follow_up_to = Some session.Session.id }
  in
  let events =
    let command =
      AssignmentCommand.Create.
        { contact; session; follow_up_sessions = [ follow_up ]; experiment }
    in
    AssignmentCommand.Create.handle command confirmation_email false
  in
  check_assignment_creation_events
    ~msg:"assign to session with follow ups"
    ~contact
    ~session_ids:[ session.Session.id; follow_up.Session.id ]
    events
;;

let mark_uncanceled_as_deleted () =
  let open Assignment in
  let assignment = Model.create_assignment () in
  let assignment = { assignment with canceled_at = None } in
  let events =
    AssignmentCommand.MarkAsDeleted.handle
      (assignment.contact, [ assignment ], IncrementParticipationCount.create false)
  in
  let expected =
    let open Contact in
    let contact = assignment.contact in
    let num_assignments = NumberOfAssignments.update (-1) contact.num_assignments in
    Ok
      [ Contact.Updated { contact with num_assignments } |> Pool_event.contact
      ; MarkedAsDeleted assignment |> Pool_event.assignment
      ]
  in
  check_result expected events
;;

let marked_canceled_as_deleted () =
  let open Assignment in
  let assignment = Model.create_assignment () in
  let assignment = { assignment with canceled_at = Some (CanceledAt.create_now ()) } in
  let events =
    AssignmentCommand.MarkAsDeleted.handle
      (assignment.contact, [ assignment ], IncrementParticipationCount.create false)
  in
  let expected =
    Ok
      [ Contact.Updated assignment.contact |> Pool_event.contact
      ; MarkedAsDeleted assignment |> Pool_event.assignment
      ]
  in
  check_result expected events
;;

let marked_closed_with_followups_as_deleted () =
  let open Assignment in
  let open Contact in
  let assignment = Model.create_assignment () in
  let assignment =
    { assignment with
      no_show = false |> NoShow.create |> CCOption.return
    ; participated = true |> Participated.create |> CCOption.return
    }
  in
  let follow_up = Model.create_assignment () in
  let contact =
    let num_assignments = NumberOfAssignments.of_int 3 in
    let num_show_ups = NumberOfShowUps.of_int 2 in
    let num_participations = NumberOfParticipations.of_int 1 in
    { assignment.contact with num_assignments; num_show_ups; num_participations }
  in
  let events =
    AssignmentCommand.MarkAsDeleted.handle
      (contact, [ assignment; follow_up ], IncrementParticipationCount.create true)
  in
  let expected =
    let { num_assignments; num_show_ups; num_participations; _ } = contact in
    let contact =
      { contact with
        num_assignments = NumberOfAssignments.update (-2) num_assignments
      ; num_show_ups = NumberOfShowUps.update (-1) num_show_ups
      ; num_participations = NumberOfParticipations.update (-1) num_participations
      }
    in
    Ok
      [ Contact.Updated contact |> Pool_event.contact
      ; MarkedAsDeleted assignment |> Pool_event.assignment
      ; MarkedAsDeleted follow_up |> Pool_event.assignment
      ]
  in
  check_result expected events
;;

let cancel_deleted_assignment () =
  let session = Model.(create_session ~start:(an_hour_ago ()) ()) in
  let assignment = Model.create_assignment () in
  let notification_email = Model.create_email_job () in
  let assignment =
    Assignment.{ assignment with marked_as_deleted = MarkedAsDeleted.create true }
  in
  let events =
    AssignmentCommand.Cancel.handle notification_email ([ assignment ], session)
  in
  let expected = Error (Error.IsMarkedAsDeleted Field.Assignment) in
  check_result expected events
;;

let send_reminder_invalid () =
  let open Cqrs_command.Assignment_command.SendReminder in
  let open Test_utils in
  let experiment = Model.create_experiment () in
  let session = Model.create_session () in
  let assignment = Model.create_assignment () in
  let create_email _ =
    Ok (Model.create_email_job ?smtp_auth_id:experiment.Experiment.smtp_auth_id ())
  in
  let create_tet_message _ cell_phone = Ok (Model.create_text_message_job cell_phone) in
  let channel = Pool_common.MessageChannel.Email in
  let assignment1 =
    Assignment.{ assignment with marked_as_deleted = MarkedAsDeleted.(create true) }
  in
  let assignment2 =
    Assignment.{ assignment with canceled_at = Some (CanceledAt.create_now ()) }
  in
  let handle assignment =
    handle (create_email, create_tet_message) session assignment channel
  in
  let res1 = handle assignment1 in
  let () = check_result (Error (Error.IsMarkedAsDeleted Field.Assignment)) res1 in
  let res2 = handle assignment2 in
  let () = check_result (Error Error.AssignmentIsCanceled) res2 in
  ()
;;

module CloseSession = struct
  open AssignmentCommand

  let testable_update_htmx = Alcotest.testable pp_update_htmx equal_update_htmx
  let testable_assignment = Alcotest.testable Assignment.pp Assignment.equal

  let decode_invalid () =
    let urlencoded = [] in
    let res = UpdateHtmx.decode urlencoded in
    let expected = Error Error.InvalidHtmxRequest in
    Alcotest.(check (result testable_update_htmx error) "succeeds") res expected
  ;;

  let decode_data_id () =
    let open UpdateHtmx in
    let urlencoded = [ Field.(show ExternalDataId), [ "" ] ] in
    let res = decode urlencoded in
    let expected = Ok (ExternalDataId None) in
    Alcotest.(check (result testable_update_htmx error) "succeeds") res expected;
    let data_id = "data-id" in
    let urlencoded = [ Field.(show ExternalDataId), [ data_id ] ] in
    let res = decode urlencoded in
    let expected =
      Ok (ExternalDataId (Some (Assignment.ExternalDataId.of_string data_id)))
    in
    Alcotest.(check (result testable_update_htmx error) "succeeds") res expected
  ;;

  let decode_boolean_fields () =
    let open UpdateHtmx in
    let urlencoded = [ Field.(show NoShow), [ "true" ] ] in
    let res = decode urlencoded in
    let expected = Ok (NoShow (Assignment.NoShow.create true)) in
    Alcotest.(check (result testable_update_htmx error) "succeeds") res expected;
    let urlencoded = [ Field.(show Participated), [ "" ] ] in
    let res = decode urlencoded in
    let expected = Ok (Participated (Assignment.Participated.create false)) in
    Alcotest.(check (result testable_update_htmx error) "succeeds") res expected
  ;;

  let decode_close_screen_checkbox () =
    let open UpdateHtmx in
    let decode values =
      [ Field.(show Participated), values ]
      |> Http_utils.format_htmx_request_boolean_values Field.[ show Participated ]
      |> decode
    in
    let check expected values =
      Alcotest.(check (result testable_update_htmx error) "succeeds")
        (decode values)
        expected
    in
    (* checked: hidden "false" + checkbox "on" *)
    check (Ok (Participated (Assignment.Participated.create true))) [ "false"; "on" ];
    (* unchecked: only the hidden "false" is sent *)
    check (Ok (Participated (Assignment.Participated.create false))) [ "false" ]
  ;;

  let handle_update () =
    let open UpdateHtmx in
    let open CCResult.Infix in
    (* Participated assignment with toggle NoShow = true *)
    let assignment = Model.create_assignment ~participated:true () in
    let urlencoded = [ Field.(show NoShow), [ "true" ] ] in
    let res = urlencoded |> decode >|= handle assignment in
    let expected =
      Ok
        Assignment.
          { assignment with
            no_show = Some (NoShow.create true)
          ; participated = Some (Participated.create false)
          }
    in
    (* NoShow assignment with toggle Participated = true *)
    Alcotest.(check (result testable_assignment error) "succeeds") res expected;
    let assignment = Model.create_assignment ~no_show:true () in
    let urlencoded = [ Field.(show Participated), [ "true" ] ] in
    let res = urlencoded |> decode >|= handle assignment in
    let expected =
      Ok
        Assignment.
          { assignment with
            no_show = Some (NoShow.create false)
          ; participated = Some (Participated.create true)
          }
    in
    Alcotest.(check (result testable_assignment error) "succeeds") res expected;
    (* NoShow assignment with toggle NoShow = false *)
    let assignment = Model.create_assignment ~no_show:true () in
    let urlencoded = [ Field.(show NoShow), [ "false" ] ] in
    let res = urlencoded |> decode >|= handle assignment in
    let expected =
      Ok Assignment.{ assignment with no_show = Some (NoShow.create false) }
    in
    Alcotest.(check (result testable_assignment error) "succeeds") res expected
  ;;
end

module SwapSessionData = struct
  open Message_template
  open Pool_common

  let language = Language.En
  let email_subject = "Change" |> EmailSubject.of_string
  let email_text = "<p>Text</p>" |> EmailText.of_string
  let plain_text = "Text" |> PlainText.of_string

  let urlencoded notify_user session_id =
    Field.
      [ show Session, [ Session.Id.value session_id ]
      ; show NotifyContact, [ NotifyContact.stringify notify_user ]
      ; show Language, [ Pool_common.Language.show Language.En ]
      ; show EmailSubject, [ EmailSubject.value email_subject ]
      ; show EmailText, [ EmailText.value email_text ]
      ; show PlainText, [ PlainText.value plain_text ]
      ]
  ;;
end

let swap_session_without_notification () =
  let current_session = Model.(create_session ~start:(in_an_hour ()) ()) in
  let new_session = Model.(create_session ~start:(in_an_hour ()) ()) in
  let assignment = Model.create_assignment () in
  let assignment_id = Assignment.Id.create () in
  let result =
    let open AssignmentCommand.SwapSession in
    handle ~assignment_id ~current_session ~new_session assignment None
  in
  let expected =
    Assignment.
      [ MarkedAsDeleted assignment
      ; Created ({ assignment with id = assignment_id }, new_session.Session.id)
      ]
    |> Pool_event.(map assignment)
    |> CCResult.return
  in
  check_result expected result
;;

let swap_session_with_notification () =
  let current_session = Model.(create_session ~start:(in_an_hour ()) ()) in
  let new_session = Model.(create_session ~start:(in_an_hour ()) ()) in
  let assignment = Model.create_assignment () in
  let assignment_id = Assignment.Id.create () in
  let msg = Model.create_email_job () in
  let result =
    let open AssignmentCommand.SwapSession in
    handle ~assignment_id ~current_session ~new_session assignment (Some msg)
  in
  let expected =
    Assignment.
      [ MarkedAsDeleted assignment |> Pool_event.assignment
      ; Created ({ assignment with id = assignment_id }, new_session.Session.id)
        |> Pool_event.assignment
      ; Email.sent msg |> Pool_event.email
      ]
    |> CCResult.return
  in
  check_result expected result
;;

let swap_session_to_past_session () =
  let current_session = Model.(create_session ~start:(an_hour_ago ()) ()) in
  let new_session = Model.(create_session ~start:(an_hour_ago ()) ()) in
  let assignment = Model.create_assignment () in
  let assignment_id = Assignment.Id.create () in
  let result =
    let open AssignmentCommand.SwapSession in
    handle ~assignment_id ~current_session ~new_session assignment None
  in
  let expected =
    Assignment.
      [ MarkedAsDeleted assignment
      ; Created ({ assignment with id = assignment_id }, new_session.Session.id)
      ]
    |> Pool_event.(map assignment)
    |> CCResult.return
  in
  check_result expected result
;;

(* Integration tests *)

let cancel_assignment_with_follow_ups _ () =
  let open Utils.Lwt_result.Infix in
  let%lwt experiment = Integration_utils.ExperimentRepo.create () in
  Test_utils.Data.connection
  @@ fun db_ctx ->
  let%lwt current_user =
    Integration_utils.AdminRepo.create db_ctx ||> Pool_context.admin
  in
  let%lwt contact =
    Integration_utils.ContactRepo.create ~with_terms_accepted:true db_ctx
  in
  let%lwt location = Repo.first_location db_ctx in
  (* Save sessions in Database *)
  let create_session ?parent_id start =
    let session =
      Model.(create_session ?follow_up_to:parent_id ~start ~location ~experiment ())
    in
    Session.Created session
    |> Pool_event.session
    |> Pool_event.handle_event db_ctx current_user
  in
  let%lwt parent_session =
    let%lwt () = create_session (Model.in_an_hour ()) in
    Session.find_all_for_experiment db_ctx experiment.Experiment.id ||> CCList.hd
  in
  let%lwt () =
    create_session ~parent_id:parent_session.Session.id (Model.in_two_hours ())
  in
  let%lwt sessions =
    let%lwt session = Session.find db_ctx parent_session.Session.id ||> get_or_failwith in
    let%lwt follow_ups = Session.find_follow_ups db_ctx session.Session.id in
    Lwt.return (session :: follow_ups)
  in
  (* Create assignments *)
  let%lwt () =
    sessions
    |> CCList.map Session.to_public
    |> CCList.map (fun session ->
      Assignment.(Created (create contact, session.Session.Public.id))
      |> Pool_event.assignment)
    |> Pool_event.handle_events db_ctx current_user
  in
  (* Cancel assignments *)
  let%lwt () =
    let open Assignment in
    let%lwt assignment_id =
      Public.find_all_by_experiment db_ctx experiment.Experiment.id contact
      ||> CCList.hd
      ||> fun ({ Public.id; _ } : Public.t) -> id |> Id.value |> Id.of_string
    in
    let%lwt assignments = find_with_follow_ups db_ctx assignment_id in
    let notification_email = Model.create_email_job () in
    AssignmentCommand.Cancel.handle notification_email (assignments, parent_session)
    |> get_or_failwith
    |> Pool_event.handle_events db_ctx current_user
  in
  (* Expect all assigments to be canceled *)
  let%lwt res =
    Assignment.Public.find_all_by_experiment db_ctx experiment.Experiment.id contact
    ||> CCList.filter (fun { Assignment.Public.canceled_at; _ } ->
      CCOption.is_none canceled_at)
    ||> CCList.is_empty
  in
  let () = Alcotest.(check bool "succeeds" true res) in
  Lwt.return_unit
;;

let has_upcoming_sessions _ () =
  let open Integration_utils in
  let%lwt experiment = ExperimentRepo.create () in
  Test_utils.Data.connection
  @@ fun pool ->
  let%lwt contact = ContactRepo.create ~with_terms_accepted:true pool in
  let session_id = Session.Id.of_string "c7128f4f-5689-4434-97af-bd19a151d648" in
  let create_session ?id start = SessionRepo.create ?id ~start experiment () in
  let%lwt upcoming_session =
    create_session ~id:session_id (Test_utils.Model.in_an_hour ())
  in
  let%lwt past_session = create_session (Test_utils.Model.two_hours_ago ()) in
  let run_test msg ~expected =
    let%lwt has_upcoming = Session.has_upcoming_sessions pool (Contact.id contact) in
    Alcotest.(check bool msg expected has_upcoming);
    Lwt.return_unit
  in
  let open Assignment in
  (* Contact is signed up for future session *)
  let%lwt assignment = AssignmentRepo.create upcoming_session contact in
  let%lwt () = run_test "Contact has upcoming session" ~expected:true in
  (* Mark assignment as deleted *)
  let%lwt () = MarkedAsDeleted assignment |> handle_event pool in
  let%lwt () = run_test "Assignent is marked as deleted" ~expected:false in
  (* Reassign contact *)
  let%lwt (assignment : t) = AssignmentRepo.create upcoming_session contact in
  let%lwt () = run_test "Contact was reassigned" ~expected:true in
  (* Cancel assignment *)
  let%lwt () = Canceled assignment |> handle_event pool in
  let%lwt () = run_test "Assignment was canceled" ~expected:false in
  (* Session was closed *)
  let%lwt () = Session.(Closed upcoming_session |> handle_event pool) in
  let%lwt () = run_test "Session was closed" ~expected:false in
  (* Past session *)
  let%lwt () = MarkedAsDeleted assignment |> handle_event pool in
  let%lwt (_ : t) = AssignmentRepo.create past_session contact in
  let%lwt () = run_test "Assigned to passt session" ~expected:false in
  Lwt.return_unit
;;

let time_window_expiration _ () =
  let open Utils.Lwt_result.Infix in
  let survey_url = "https://reynir.dk/survey" in
  let survey_url =
    match Experiment.SurveyUrl.create survey_url with
    | Error e -> Alcotest.failf "Survey url failed validation: %a" Error.pp e
    | Ok survey_url -> survey_url
  in
  let online_experiment = Experiment.OnlineExperiment.create ~survey_url in
  let%lwt experiment = Integration_utils.ExperimentRepo.create ~online_experiment () in
  let start =
    Ptime.sub_span (Ptime_clock.now ()) Test_utils.Time.two_hours
    |> CCOption.get_exn_or "Invalid start"
    |> Session.Start.create
  in
  let duration = Session.Duration.create Test_utils.Time.hour |> CCResult.get_exn in
  let%lwt time_window =
    Integration_utils.TimeWindowRepo.create start duration experiment ()
  in
  let time_window_id = time_window.Time_window.id in
  Test_utils.Data.connection
  @@ fun db_ctx ->
  let%lwt current_user =
    Integration_utils.AdminRepo.create db_ctx ||> Pool_context.admin
  in
  let%lwt contact =
    Integration_utils.ContactRepo.create ~with_terms_accepted:true db_ctx
  in
  let%lwt () =
    Assignment.(Created (create contact, time_window_id))
    |> Pool_event.assignment
    |> Pool_event.handle_event db_ctx current_user
  in
  let%lwt assignments = Assignment.find_all_by_session db_ctx time_window_id in
  let%lwt () =
    match assignments with
    | [ assignment ] ->
      Alcotest.(check (option Assignment.Participated.(testable pp equal)))
        "assignment.participated"
        None
        assignment.Assignment.participated;
      Alcotest.(check (option Assignment.NoShow.(testable pp equal)))
        "assignment.no_show"
        None
        assignment.Assignment.no_show;
      Lwt.return_unit
    | elts -> Alcotest.failf "Expected exactly one assignment; got %u" (List.length elts)
  in
  let%lwt () = Assignment.expire_time_windows db_ctx in
  let%lwt assignments = Assignment.find_all_by_session db_ctx time_window_id in
  match assignments with
  | [ assignment ] ->
    Alcotest.(check (option Assignment.Participated.(testable pp equal)))
      "assignment.participated"
      (Some (Assignment.Participated.create false))
      assignment.Assignment.participated;
    Alcotest.(check (option Assignment.NoShow.(testable pp equal)))
      "assignment.no_show"
      (Some (Assignment.NoShow.create true))
      assignment.Assignment.no_show;
    Lwt.return_unit
  | elts -> Alcotest.failf "Expected exactly one assignment; got %u" (List.length elts)
;;
