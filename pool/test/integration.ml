Printexc.record_backtrace true;;

let suite =
  Alcotest_lwt.
    [ ( "database"
      , Database_test.
          [ test_case "access root" `Slow check_root_database
          ; test_case "find tenants" `Slow check_find_tenant_database
          ; test_case "access tenant" `Slow check_tenant_database
          ; test_case "session time zone is UTC" `Slow check_session_time_zone_utc
          ; test_case "query error keeps pool" `Slow check_query_error_keeps_pool
          ; test_case "clear drains pools" `Slow check_clear_drains_pools
          ] )
    ; ( "database backup"
      , Database_backup_test.
          [ test_case "dump restores identical data" `Slow dump_restores_identical_data
          ; test_case
              "create dumps all registered databases"
              `Slow
              create_dumps_all_registered_databases
          ; test_case
              "create marks failed run incomplete"
              `Slow
              create_marks_failed_run_incomplete
          ; test_case
              "create is incomplete until finished"
              `Slow
              create_is_incomplete_until_finished
          ; test_case "create keeps an existing run" `Slow create_keeps_existing_run
          ] )
    ; ("api_key", Api_key_test.[ test_case "get current api_key" `Slow get_current ])
    ; ( "settings"
      , Tenant_settings_test.
          [ test_case "read contact email" `Slow check_contact_email
          ; test_case "has email suffixes" `Slow check_email_suffix
          ; test_case
              "read inactive user disable after"
              `Slow
              check_inactive_user_disable_after
          ; test_case "read inactive user warning after" `Slow check_inactive_user_warning
          ; test_case "disable inactive user service" `Slow disable_inactive_user_service
          ; test_case "read languages" `Slow check_languages
          ; test_case "has terms and conditions" `Slow check_terms_and_conditions
          ; test_case "login after terms update" `Slow login_after_terms_update
          ; test_case "can create smtp auth" `Slow create_smtp_auth
          ; test_case "can delete smtp auth" `Slow delete_smtp_auth
          ; test_case "cannot delete last smtp" `Slow cannot_delete_last_smtp
          ; test_case
              "can delete smtp when multiple exist"
              `Slow
              can_delete_smtp_when_multiple
          ; test_case "update gtx settings" `Slow update_gtx_settings
          ] )
    ; ( "i18n"
      , I18n_test.AboutPage.
          [ test_case "about page hidden by default" `Slow hidden_by_default
          ; test_case "about page requires title and text" `Slow requires_title_and_text
          ] )
    ; "dev/test", [ test_case "intercept email" `Slow Common_test.validate_email ]
    ; ( "authentication"
      , Authentication_test.
          [ test_case "too many login attempts" `Slow login_too_many_attempts_test
          ; test_case "failed login test" `Slow failed_login_test
          ; test_case "successful create 2fa test" `Slow successful_create_2fa_test
          ; test_case "confirm 2fa test" `Slow confirm_2fa_test
          ; test_case
              "no smtp: contact login disabled"
              `Slow
              no_smtp_contact_login_disabled_test
          ; test_case
              "no smtp: admin without permission disabled"
              `Slow
              no_smtp_admin_without_permission_disabled_test
          ; test_case
              "no smtp: admin with permission gets direct login"
              `Slow
              no_smtp_admin_with_permission_allowed_test
          ; test_case "no smtp: root bypasses check" `Slow no_smtp_root_bypass_test
          ] )
    ; ( "authorization"
      , Authorization_test.
          [ test_case "permit valid operation" `Slow recruiter_can_update_contact_language
          ; test_case "deny invalid operation" `Slow guest_cannot_update_language
          ; test_case "use parametric roles" `Slow operator_works
          ; test_case
              "find actor after failed lookup"
              `Slow
              find_actor_after_failed_lookup
          ; test_case
              "test adding of role assignments"
              `Slow
              Admin_role_assignment.assignable_roles
          ; test_case
              "grant valid and invalid roles"
              `Slow
              Admin_role_assignment.grant_roles
          ] )
    ; ( "authorization index lists"
      , Authorization_lists_test.
          [ test_case "experiments" `Slow experiments
          ; test_case "locations" `Slow locations
          ; test_case "contacts" `Slow contacts
          ; test_case "admins" `Slow admins
          ; test_case "dashboard calendar" `Slow dashboard_calendar
          ; test_case "location calendar" `Slow location_calendar
          ] )
    ; ( "authorization navigation"
      , Authorization_navigation_test.
          [ test_case "user profile navigation" `Slow user_profile_navigation
          ; test_case "admin navigation" `Slow admin_navigation
          ; test_case "operator navigation" `Slow operator_navigation
          ] )
    ; ("announcement", Announcement_test.[ test_case "find current" `Slow find_current ])
    ; ( "partial_update"
      , Partial_update.
          [ test_case "update with old version" `Slow update_with_old_version
          ; test_case "update custom field answer" `Slow update_custom_field
          ; test_case
              "update custom field with invalid answer"
              `Slow
              update_custom_field_with_invalid_answer
          ; test_case
              "update admin input only field as user"
              `Slow
              update_admin_input_only_field_as_user
          ; test_case
              "update non override field as admin"
              `Slow
              update_non_override_field_as_admin
          ; test_case
              "set value of none required field to null"
              `Slow
              set_value_of_none_required_field_to_null
          ; test_case
              "set value of required field to null"
              `Slow
              set_value_of_required_field_to_null
          ; test_case
              "unanswered boolean is an open question"
              `Slow
              unanswered_boolean_is_an_open_question
          ] )
    ; ( "filter"
      , Filter_test.
          [ test_case "update filter" `Slow update_filter
          ; test_case
              "create and update filter template"
              `Slow
              create_and_update_filter_template
          ; test_case "filter contacts" `Slow filter_contacts
          ; test_case "filter by email and custom field" `Slow filter_by_email
          ; test_case "filter exclude inactive" `Slow filter_exclude_inactive
          ; test_case
              "validate filter with unknown field"
              `Slow
              validate_filter_with_unknown_field
          ; test_case
              "validate filter with invalid value"
              `Slow
              validate_filter_with_invalid_value
          ; test_case "filter contains all" `Slow filter_by_list_contains_all
          ; test_case "filter contains none" `Slow filter_by_list_contains_none
          ; test_case "filter contains some" `Slow filter_by_list_contains_some
          ; test_case "filter by select field" `Slow filter_by_select_field
          ; test_case
              "retrieve ordered contacts"
              `Slow
              retrieve_fitleterd_and_ordered_contacts
          ; test_case
              "create filter template with template"
              `Slow
              create_filter_template_with_template
          ; test_case
              "test filter with admin overridden values"
              `Slow
              filter_with_admin_value
          ; test_case
              "no admin values shown to contacts"
              `Slow
              no_admin_values_shown_to_contacts
          ; test_case "filter ignore admin value" `Slow filter_ignore_admin_value
          ; test_case
              "filter by experiment participation"
              `Slow
              filter_by_experiment_participation
          ; test_case "filter by empty language" `Slow filter_by_empty_hardcoded_value
          ; test_case
              "filter by non-empty language"
              `Slow
              filter_by_non_empty_hardcoded_value
          ; test_case "filter by empty custom field" `Slow filter_by_empty_custom_field
          ; test_case
              "filter by nonempty custom field"
              `Slow
              filter_by_non_empty_custom_field
          ; test_case
              "filter by empty custom field with deleted answer"
              `Slow
              filter_by_empty_custom_field_with_deleted_value
          ; test_case "filter by date type custom field" `Slow filter_by_date_custom_field
          ] )
    ; ( "matcher"
      , Matcher_test.
          [ test_case "create invitations" `Slow create_invitations
          ; test_case
              "create invitations for different user types"
              `Slow
              create_invitations_for_different_user_types
          ; test_case
              "exclude paused and disabled/inactive contacts"
              `Slow
              create_invitations_exclude_paused_and_disabled_inactive
          ; test_case
              "exclude inactive-only contacts"
              `Slow
              create_invitations_exclude_inactive_only
          ; test_case "send invitations" `Slow send_invitations
          ; test_case "reset experiment invitations" `Slow reset_invitations
          ; test_case "matcher notifiaction" `Slow matcher_notification
          ; test_case "dedupe matcher contacts" `Slow deduplicate_contacts_by_id
          ; test_case
              "online experiment matcher"
              `Slow
              create_invitations_for_online_experiment
          ] )
    ; ( "assignment job"
      , Assignment_job_test.
          [ test_case "initialize tests" `Slow init
          ; test_case "update without filter" `Slow update_without_filter
          ; test_case "exclude contact" `Slow exclude_contact
          ] )
    ; ( "contact job"
      , Contact_job_test.
          [ test_case
              "find contacts to remind about inactivity"
              `Slow
              find_contacts_to_remind
          ] )
    ; ( "contact"
      , Contact_test.
          [ test_case
              "should not send registration notification"
              `Slow
              should_not_send_registration_notification
          ; test_case
              "save cell phone persists without verified_at"
              `Slow
              save_cell_phone_persists_without_verified_at
          ; test_case
              "verify cell phone sets verified_at"
              `Slow
              verify_cell_phone_sets_verified_at
          ; test_case
              "save cell phone clears verified_at"
              `Slow
              save_cell_phone_clears_verified_at
          ] )
    ; ( "message_template"
      , Message_template_test.
          [ test_case
              "get template without experiment language and templates"
              `Slow
              get_template_without_experiment_language_and_templates
          ; test_case
              "get template without experiment languages"
              `Slow
              get_template_without_experiment_language
          ; test_case
              "get template with experiment language"
              `Slow
              get_template_with_experiment_language
          ; test_case
              "get template with experiment language and template"
              `Slow
              get_template_with_experiment_language_and_template
          ; test_case
              "get templates in multiple languages"
              `Slow
              get_templates_in_multile_languages
          ; test_case
              "experiment invitation with sender"
              `Slow
              experiment_invitation_with_sender
          ; test_case
              "assignment creation with sender"
              `Slow
              assignment_creation_with_sender
          ; test_case
              "opt out link in unsolicited emails"
              `Slow
              opt_out_link_in_unsolicited_emails
          ] )
    ; Message_mapping.(
        ( "message_mappings"
        , [ test_case "initialize message mapping data" `Slow initialize
          ; test_case
              "account suspension message mapping"
              `Slow
              account_suspension_notification
          ; test_case
              "assignment confirmation message mapping"
              `Slow
              assignment_confirmation
          ; test_case
              "assignment session change message mapping"
              `Slow
              assignment_session_change
          ; test_case
              "contact email change attempt message mapping"
              `Slow
              contact_email_change_attempt
          ; test_case
              "contact registration attempt message mapping"
              `Slow
              contact_registration_attempt
          ; test_case
              "email verification attempt message mapping"
              `Slow
              email_verification
          ; test_case "experiment invitation message mapping" `Slow experiment_invitation
          ; test_case "password change message mapping" `Slow password_change
          ; test_case "password reset message mapping" `Slow password_reset
          ; test_case "phone verification message mapping" `Slow phone_verification
          ; test_case "session reminder message mapping" `Slow session_reminder
          ] ))
    ; ( "assignment"
      , Assignment_test.
          [ test_case
              "cancel assignment with follow ups"
              `Slow
              cancel_assignment_with_follow_ups
          ; test_case "has upcoming sessions" `Slow has_upcoming_sessions
          ] )
    ; ( "session"
      , Session_test.
          [ test_case
              "close session and check contact figures"
              `Slow
              close_session_check_contact_figures
          ; test_case
              "follow-up enrolls uncanceled main participants"
              `Slow
              enroll_from_main_creates_assignments_for_uncanceled_participants
          ; test_case
              "follow-up enrollment denied but session remains"
              `Slow
              enroll_from_main_without_permission_preserves_follow_up_session
          ; test_case
              "hide closed ignores canceled follow-ups"
              `Slow
              hide_closed_ignores_canceled_follow_ups
          ; test_case
              "send session reminders with default lead times"
              `Slow
              send_session_reminders_with_default_leat_time
          ] )
    ; ( "waiting lists"
      , Waiting_list_test.
          [ test_case
              "find pending waiting lists entries by contcat"
              `Slow
              PendingWaitingLists.find_pending_waitinglists_by_contact
          ; test_case
              "exclude experiment after signing up for a session"
              `Slow
              PendingWaitingLists.exclude_after_assignign_to_session
          ; test_case
              "include experiment after session cancellation"
              `Slow
              PendingWaitingLists.include_after_session_cancellation
          ] )
    ; ( "experiment"
      , Experiment_test.
          [ test_case "autofill public title" `Slow autofill_public_title
          ; test_case
              "list available experiments"
              `Slow
              AvailableExperiments.list_available_experiments
          ; test_case
              "exclude experiment after registration for session"
              `Slow
              AvailableExperiments.exclude_experiment_after_registration_for_session
          ; test_case
              "cancel session contact is assigned to"
              `Slow
              AvailableExperiments.cancel_session
          ; test_case
              "mark assignments as deleted"
              `Slow
              AvailableExperiments.mark_assignment_as_deleted
          ] )
    ; ( "statistics"
      , [ test_case "invitation statistics" `Slow Statistics_test.invitation_statistics ]
      )
    ; ( "filtering"
      , let open Filter_invitation_tests in
        let open Filter_assignment_tests in
        [ test_case "uninvited contact is listed" `Slow finds_uninvited_contacts
        ; test_case "invited contact is not listed" `Slow filters_out_invited_contacts
        ; test_case "unassigned contact is listed" `Slow finds_unassigned_contacts
        ; test_case "assigned contact is not listed" `Slow filters_out_assigned_contacts
        ] )
    ; ( "contact counter"
      , Contact_counter_test.
          [ test_case "invite contact: ssend invitation" `Slow InviteContact.invite
          ; test_case
              "attend all: register for session"
              `Slow
              AttendAll.register_for_session
          ; test_case
              "attend all: close first session"
              `Slow
              AttendAll.close_first_session
          ; test_case
              "attend all: close follow up session"
              `Slow
              AttendAll.close_follow_up_session
          ; test_case
              "delete attended: delete follow up"
              `Slow
              DeleteAttended.delete_follow_up
          ; test_case "delete attended: delete main" `Slow DeleteAttended.delete_main
          ; test_case
              "cancel session: without follow up"
              `Slow
              CancelSession.without_followups
          ; test_case "cancel session: follow up" `Slow CancelSession.follow_up
          ; test_case
              "cancel session: main with follow up"
              `Slow
              CancelSession.main_with_follow_up
          ; test_case
              "Do not attend: register for session"
              `Slow
              DoNotAttend.register_for_session
          ; test_case "Do not attend: close main session" `Slow DoNotAttend.close_main
          ; test_case "no show: register for session" `Slow NoShow.register_for_session
          ; test_case "no show: close main" `Slow NoShow.close_main
          ; test_case
              "delete unattended: register"
              `Slow
              DeleteUnattended.register_for_session
          ; test_case
              "delete unattended: delete main session assignment"
              `Slow
              DeleteUnattended.delete_main
          ; test_case
              "update closed: cannot delete of unclosed session"
              `Slow
              UpdateAssignments.update_unclosed
          ; test_case
              "update closed: close main session"
              `Slow
              UpdateAssignments.close_main_session
          ; test_case
              "update closed: update assignment manually"
              `Slow
              UpdateAssignments.update_assignment_manually
          ; test_case
              "update online assignment manually"
              `Slow
              UpdateAssignments.update_online_assignment
          ; test_case
              "update closed: close follow up session"
              `Slow
              UpdateAssignments.close_followup_session
          ; test_case
              "update closed: update follow up assignment manually"
              `Slow
              UpdateAssignments.update_follow_up_assignment_manually
          ] )
    ; ( "tagging"
      , Tag_test.
          [ test_case "create tag" `Slow create_persistent
          ; test_case "create duplicate tag" `Slow create_persistent_fail
          ; test_case "update tag" `Slow update_persistent
          ; test_case "assign tag to contact" `Slow assign_tag_to_contact
          ; test_case "remove tag from contact" `Slow remove_tag_from_contact
          ; test_case
              "try to assign experiment tag to contact"
              `Slow
              try_assign_experiment_tag_to_contact
          ; test_case "filter tags" `Slow Filter_test.filter_by_tags
          ] )
    ; ( "user import"
      , User_import_test.
          [ test_case "confirm as contact" `Slow confirm_as_contact_integration
          ; test_case "disable as contact" `Slow disable_as_contact_integration
          ; test_case "find contacts to notify" `Slow Repo.find_contacts_to_notify
          ; test_case "find contacts to remind" `Slow Repo.find_contacts_to_remind
          ; test_case
              "notification: active_after_import=true uses UserImport"
              `Slow
              NotificationTemplate.active
          ; test_case
              "notification: active_after_import=false uses UserImportInactive"
              `Slow
              NotificationTemplate.inactive
          ; test_case
              "notification: active_after_import=false falls back to UserImport"
              `Slow
              NotificationTemplate.inactive_fallback
          ; test_case
              "unsubscribe closes a pending import"
              `Slow
              Unsubscribe.with_pending_import
          ; test_case
              "unsubscribe without a pending import only pauses"
              `Slow
              Unsubscribe.without_pending_import
          ] )
    ; ( "user"
      , User_test.
          [ test_case "failed login attempts" `Slow failed_login_attempts
          ; test_case
              "resend verification deactivates old token"
              `Slow
              resend_verification_deactivates_old_token
          ; test_case
              "email created event replaces unverified record"
              `Slow
              email_created_event_replaces_unverified_record
          ; test_case
              "password reset verification verifies admin"
              `Slow
              password_reset_verification_verifies_admin
          ] )
    ; ( "time window"
      , Time_window_test.[ test_case "confirm as contact" `Slow find_overlapping ] )
    ; ( "duplicate contacts"
      , Duplicate_contacts_test.
          [ test_case "check similarity" `Slow check_similarity
          ; test_case "override a with b" `Slow override_a_with_b
          ; test_case "override b with a" `Slow override_b_with_a
          ; test_case "override with participations" `Slow override_with_participations
          ; test_case "mark check due defers check" `Slow mark_check_due_defers_check
          ; test_case "due contacts are prioritized" `Slow due_contacts_are_prioritized
          ; test_case "periodic check after one week" `Slow periodic_check_after_one_week
          ; test_case "service processes due contact" `Slow service_processes_due_contact
          ; test_case
              "delete unverified removes possible duplicates"
              `Slow
              delete_unverified_removes_possible_duplicates
          ] )
    ; ( "signup code"
      , Signup_code_test.
          [ test_case "persist code with webhooks" `Slow persist
          ; test_case "counting keeps webhooks" `Slow counting_keeps_webhooks
          ; test_case
              "unregistered code has no webhook"
              `Slow
              unregistered_code_has_no_webhook
          ; test_case "triggered webhook is queued" `Slow triggered_webhook_is_queued
          ; test_case "create form persists code" `Slow create_form_persists_code
          ; test_case
              "signup request resolves webhook"
              `Slow
              signup_request_resolves_webhook
          ; test_case
              "verification mail keeps code and payload"
              `Slow
              verification_mail_keeps_code_and_payload
          ; test_case
              "webhook job gets url with query"
              `Slow
              webhook_job_gets_url_with_query
          ; test_case
              "webhook job fails on error status"
              `Slow
              webhook_job_fails_on_error_status
          ; test_case
              "webhook job fails when unreachable"
              `Slow
              webhook_job_fails_when_unreachable
          ] )
    ; "cleanup", [ test_case "clean up test database" `Slow Test_seed.cleanup ]
    ]
;;

let services =
  [ Pool_database.register ()
  ; Pool_user.register ()
  ; Pool_token.register ()
  ; Email.Service.register ()
  ; Pool_queue.register ()
  ; Storage.register ()
  ]
;;

let () =
  Lwt_main.run
    (let open Test_utils in
     let%lwt () = setup_test () in
     let%lwt _ = Sihl.Container.start_services services in
     let%lwt () = Data.connection @@ fun db_ctx -> Test_seed.create db_ctx () in
     Alcotest_lwt.run "integration" @@ suite)
;;
