Printexc.record_backtrace true;;

let () =
  let open Alcotest in
  run
    "cqrs commands"
    [ ("announcement", Announcement_test.[ test_case "create" `Quick create ])
    ; ( "database backup"
      , Database_backup_test.
          [ test_case "parse sizes" `Quick parse_sizes
          ; test_case "run names" `Quick run_names
          ; test_case "remove all only removes dumps" `Quick remove_all_only_removes_dumps
          ] )
    ; ( "changelog"
      , Changelog_test.
          [ test_case "create unchanged" `Quick create_unchanged
          ; test_case "create" `Quick create
          ; test_case "create with nested changes" `Quick create_nested
          ; test_case "create filter changelog" `Quick update_filter
          ; test_case "create changelog with list" `Quick update_list_value
          ] )
    ; ( "api_key"
      , [ test_case "create API key" `Quick Api_key_test.create
        ; test_case "update API key" `Quick Api_key_test.update
        ] )
    ; ( "contact"
      , [ test_case
            "sign up not allowed suffix"
            `Quick
            Contact_test.sign_up_not_allowed_suffix
        ; test_case "sign up" `Quick Contact_test.sign_up
        ; test_case
            "sign up with signup code webhook"
            `Quick
            Contact_test.sign_up_with_signup_code_webhook
        ; test_case "delete with unverified email" `Quick Contact_test.delete_unverified
        ; test_case "try delete with verified email" `Quick Contact_test.delete_verified
        ; test_case "update language of user" `Quick Contact_test.update_language
        ; test_case "update password" `Quick Contact_test.update_password
        ; test_case "password policy: min length" `Quick Contact_test.password_min_length
        ; test_case
            "password policy: capital letter"
            `Quick
            Contact_test.password_capital_letter
        ; test_case "password policy: number" `Quick Contact_test.password_number
        ; test_case
            "password policy: special character"
            `Quick
            Contact_test.password_special_char
        ; test_case
            "phone number: valid swiss number"
            `Quick
            Contact_test.valid_swiss_number
        ; test_case
            "phone number: valid german number"
            `Quick
            Contact_test.valid_german_number
        ; test_case "password policy: valid password" `Quick Contact_test.valid_password
        ; test_case
            "update to short password according to policy"
            `Quick
            Contact_test.update_password_wrong_policy
        ; test_case
            "update password with wrong confirmation"
            `Quick
            Contact_test.update_password_wrong_confirmation
        ; test_case
            "request validation for new email address"
            `Quick
            Contact_test.request_email_validation
        ; test_case
            "request validation for wrong email suffix"
            `Quick
            Contact_test.request_email_validation_wrong_suffix
        ; test_case "update email" `Quick Contact_test.update_email
        ; test_case "verify email" `Quick Contact_test.verify_email
        ; test_case
            "verify email with signup code webhook"
            `Quick
            Contact_test.verify_email_with_signup_code_webhook
        ; test_case
            "confirm email verifies confirmed contact"
            `Quick
            Contact_test.confirm_email_verifies_confirmed_contact
        ; test_case
            "confirm email verifies mixed-case signup"
            `Quick
            Contact_test.confirm_email_verifies_mixed_case_signup
        ; test_case
            "confirm email verifies confirmed admin"
            `Quick
            Contact_test.confirm_email_verifies_confirmed_admin
        ; test_case
            "confirm email updates changed address"
            `Quick
            Contact_test.confirm_email_updates_changed_address
        ; test_case "toggle verified" `Quick Contact_test.toggle_verified
        ; test_case
            "accept terms and condition"
            `Quick
            Contact_test.accept_terms_and_conditions
        ; test_case
            "save cell phone directly (no verification)"
            `Quick
            Contact_test.save_cell_phone_directly
        ; test_case
            "verify cell phone via token"
            `Quick
            Contact_test.verify_cell_phone_via_token
        ; test_case
            "add cell phone for verification"
            `Quick
            Contact_test.add_cell_phone_for_verification
        ; test_case
            "reset cell phone verification"
            `Quick
            Contact_test.reset_cell_phone_verification
        ; test_case
            "cell_phone_verified_at is set on verify"
            `Quick
            Contact_test.cell_phone_verified_at_set_on_verify
        ; test_case
            "cell_phone_saved clears verified_at"
            `Quick
            Contact_test.cell_phone_saved_clears_verified_at
        ] )
    ; ( "duplicate_contacts"
      , Duplicate_contacts_test.
          [ test_case "merge contacts" `Quick merge_contact_fields_command ] )
    ; ( "tenant"
      , [ test_case "create tenant smtp auth" `Quick Tenant_test.create_smtp_auth
        ; test_case
            "create tenant smtp auth and force default"
            `Quick
            Tenant_test.create_smtp_force_defaut
        ; test_case "update tenant smtp auth" `Quick Tenant_test.update_smtp_auth
        ; test_case "delete tenant smtp auth" `Quick Tenant_test.delete_smtp_auth
        ; test_case "create tenant" `Quick Tenant_test.create_tenant
        ; test_case "update tenant details" `Quick Tenant_test.update_tenant_details
        ; test_case
            "update tenant maintenance"
            `Quick
            Tenant_test.update_tenant_maintenance
        ; test_case "update tenant database" `Quick Tenant_test.update_tenant_database
        ; test_case "create operator" `Quick Tenant_test.create_operator
        ; test_case
            "create operator without password"
            `Quick
            Tenant_test.create_operator_without_password
        ; test_case
            "create operator with verification email"
            `Quick
            Tenant_test.create_operator_with_verification_email
        ] )
    ; ( "root"
      , [ test_case "create root" `Quick Root_test.create_root
        ; test_case
            "create root with invalid password"
            `Quick
            Root_test.create_root_with_invalid_password
        ] )
    ; ( "i18n"
      , [ test_case
            "update terms and conditions"
            `Quick
            I18n_test.update_terms_and_conditions
        ; test_case
            "update terms and conditions accepts empty content"
            `Quick
            I18n_test.update_terms_and_conditions_accepts_empty_content
        ; test_case
            "extract by key filters by language"
            `Quick
            I18n_test.extract_by_key_exn_filters_by_language
        ; test_case
            "about page renders title and text"
            `Quick
            I18n_test.about_page_renders_title_and_text
        ] )
    ; ( "assignment"
      , Assignment_test.
          [ test_case "create assignment" `Quick create
          ; test_case
              "create assignment with experiment smtp auth"
              `Quick
              create_with_experiment_smtp
          ; test_case "create with inactive user" `Quick create_inactive_user
          ; test_case "mark assignment as canceled" `Quick canceled
          ; test_case
              "mark assignment as canceled with closed session"
              `Quick
              canceled_with_closed_session
          ; test_case "set attendance on assignment" `Quick set_attendance
          ; test_case "set invalid attendance on assignment" `Quick set_invalid_attendance
          ; test_case "assignment validation" `Quick assignment_validation
          ; test_case
              "set attendance missing data id"
              `Quick
              set_attendance_missing_data_id
          ; test_case "set attendance with data id" `Quick set_attendance_with_data_id
          ; test_case
              "assign to fully booked session"
              `Quick
              assign_to_fully_booked_session
          ; test_case "assign to canceled session" `Quick assign_to_canceled_session
          ; test_case
              "assign to session contact is already assigned"
              `Quick
              assign_to_session_contact_is_already_assigned
          ; test_case
              "assign to session of other experiment fails"
              `Quick
              assign_to_session_of_other_experiment_fails
          ; test_case
              "assign to second main session of same experiment"
              `Quick
              assign_to_second_main_session_of_same_experiment
          ; test_case
              "assign to experiment with direct registration disabled"
              `Quick
              Assignment_test.assign_to_experiment_with_direct_registration_disabled
          ; test_case
              "assign to experiment with direct registration disabled as admin"
              `Quick
              Assignment_test
              .assign_to_experiment_with_direct_registration_disabled_as_admin
          ; test_case
              "assign user from waiting list"
              `Quick
              assign_contact_from_waiting_list
          ; test_case
              "assign user from waiting list of other experiment fails"
              `Quick
              assign_contact_from_waiting_list_of_other_experiment_fails
          ; test_case
              "assign contact from waiting list with follow-ups"
              `Quick
              assign_contact_from_waiting_list_with_follow_ups
          ; test_case
              "assign contact from waiting list to disabled experiment"
              `Quick
              Assignment_test.assign_contact_from_waiting_list_to_disabled_experiment
          ; test_case
              "assign to session with follow ups"
              `Quick
              assign_to_session_with_follow_ups
          ; test_case "mark uncanceled as deleted" `Quick mark_uncanceled_as_deleted
          ; test_case "mark canceled as deleted" `Quick marked_canceled_as_deleted
          ; test_case
              "marked closed assignment with followup as deleted"
              `Quick
              marked_closed_with_followups_as_deleted
          ; test_case "cancel deleted assignment" `Quick cancel_deleted_assignment
          ; test_case "send reminder invalid" `Quick send_reminder_invalid
          ; test_case
              "swap session without notification"
              `Quick
              swap_session_without_notification
          ; test_case
              "swap session with notification"
              `Quick
              swap_session_with_notification
          ; test_case "swap session to past session" `Quick swap_session_to_past_session
          ; test_case "close session: decode invalid" `Quick CloseSession.decode_invalid
          ; test_case "close session: decode data id" `Quick CloseSession.decode_data_id
          ; test_case
              "close session: decode booleans"
              `Quick
              CloseSession.decode_boolean_fields
          ; test_case
              "close session: decode close screen checkbox"
              `Quick
              CloseSession.decode_close_screen_checkbox
          ; test_case "close session: handle update" `Quick CloseSession.handle_update
          ] )
    ; ( "invitation"
      , [ test_case "create invitation" `Quick Invitation_test.create
        ; test_case
            "create invitation with experiment smtp"
            `Quick
            Invitation_test.create_with_experiment_smtp
        ; test_case
            "create invitation ignores duplicate contacts"
            `Quick
            Invitation_test.create_ignores_duplicate_contacts
        ; test_case "resend invitation" `Quick Invitation_test.resend
        ; test_case
            "resend invitation to inactive contact"
            `Quick
            Invitation_test.resend_inactive_contact
        ; test_case
            "resend invitation to paused contact"
            `Quick
            Invitation_test.resend_paused_contact
        ; test_case
            "resend invitation to disabled contact"
            `Quick
            Invitation_test.resend_disabled_contact
        ] )
    ; ( "experiment"
      , [ test_case "create experiment" `Quick Experiment_test.create
        ; test_case
            "create experiment without title"
            `Quick
            Experiment_test.create_without_title
        ; test_case "create survey url" `Quick Experiment_test.create_survey_url
        ; test_case "update experiment" `Quick Experiment_test.update
        ; test_case
            "add ou and contact person"
            `Quick
            Experiment_test.update_add_ou_and_contact_person
        ; test_case
            "update with existing sessions"
            `Quick
            Experiment_test.update_with_existing_sessions
        ; test_case "remove ou" `Quick Experiment_test.update_remove_ou
        ; test_case
            "delete experiment with sessions"
            `Quick
            Experiment_test.delete_with_sessions
        ; test_case
            "delete experiment with invitations"
            `Quick
            Experiment_test.delete_with_invitations
        ; test_case
            "delete experiment with filter"
            `Quick
            Experiment_test.delete_with_filter
        ] )
    ; ( "waiting list"
      , [ test_case "sign up" `Quick Waiting_list_test.create
        ; test_case "sign off" `Quick Waiting_list_test.delete
        ; test_case
            "create with direct registration enabled"
            `Quick
            Waiting_list_test.create_with_direct_registration_enabled
        ; test_case "update comment" `Quick Waiting_list_test.update
        ] )
    ; ( "user"
      , [ test_case "validate email addresses" `Quick User_test.validate_email_adress ] )
    ; "location", [ test_case "create location" `Quick Location_test.create ]
    ; ( "mailing"
      , [ test_case "create mailing" `Quick Mailing_test.create
        ; test_case
            "create mailing with distribution"
            `Quick
            Mailing_test.create_with_distribution
        ; test_case
            "create mailing with end before start"
            `Quick
            Mailing_test.create_end_before_start
        ; test_case
            "create mailing with start now"
            `Quick
            Mailing_test.create_with_start_now
        ] )
    ; ( "session"
      , Session_test.
          [ test_case "create session empty data fails" `Quick create_empty_data
          ; test_case "create session invalid data fails" `Quick create_invalid_data
          ; test_case
              "create session min participants greater than max participants fails"
              `Quick
              create_min_gt_max
          ; test_case
              "create session optionals omitted succeeds"
              `Quick
              create_no_optional
          ; test_case "create session all info succeeds" `Quick create_full
          ; test_case
              "create session min participants equal max participants succeeds"
              `Quick
              create_min_eq_max
          ; test_case "create followup sessions" `Quick create_followup
          ; test_case "update session empty data fails" `Quick update_empty_data
          ; test_case "update session invalid data fails" `Quick update_invalid_data
          ; test_case
              "update session min participants greater than max participants fails"
              `Quick
              update_min_gt_max
          ; test_case
              "update session optionals omitted succeeds"
              `Quick
              update_no_optional
          ; test_case "update session all info succeeds" `Quick update_full
          ; test_case
              "update session min participants greater than max participants succeeds"
              `Quick
              update_min_eq_max
          ; test_case "delete session succeeds" `Quick delete
          ; test_case "delete closed session fails" `Quick delete_closed_session
          ; test_case
              "delete session with assignments fails"
              `Quick
              delete_session_with_assignments
          ; test_case
              "delete session with follow ups fails"
              `Quick
              delete_session_with_follow_ups
          ; test_case "cancel session without reason fails" `Quick cancel_no_reason
          ; test_case
              "cancel session without message channels fails"
              `Quick
              cancel_no_message_channels
          ; test_case "cancel session in past fails" `Quick cancel_in_past
          ; test_case
              "cancel session already canceled fails"
              `Quick
              cancel_already_canceled
          ; test_case "cancel session succeeds" `Quick cancel_valid
          ; test_case
              "cancel valid with missing phone number"
              `Quick
              cancel_valid_with_missing_cell_phone
          ; test_case
              "cancel with email and text notification"
              `Quick
              cancel_with_email_and_text_notification
          ; test_case "close session" `Quick close_valid
          ; test_case
              "close session with valid assignments"
              `Quick
              close_valid_with_assignments
          ; test_case
              "close session with deleted assignment"
              `Quick
              close_with_deleted_assignment
          ; test_case
              "close session with invalid participation"
              `Quick
              validate_invalid_participation
          ; test_case
              "close unparticipated assignment with followup"
              `Quick
              close_unparticipated_with_followup
          ; test_case
              "create follow up earlier than parent fails"
              `Quick
              create_follow_up_earlier
          ; test_case
              "create follow up later than parent succeeds"
              `Quick
              create_follow_up_later
          ; test_case
              "update follow up earlier than parent fails"
              `Quick
              update_follow_up_earlier
          ; test_case
              "update follow up later than parent succeeds"
              `Quick
              update_follow_up_later
          ; test_case
              "update with follow ups earlier fails"
              `Quick
              update_follow_ups_earlier
          ; test_case
              "update with follow ups later succeeds"
              `Quick
              update_follow_ups_later
          ; test_case "reschedule session to past" `Quick reschedule_to_past
          ; test_case
              "reschedule with experiment smtp auth"
              `Quick
              reschedule_with_experiment_smtp
          ; test_case "resend reminders invalid" `Quick resend_reminders_invalid
          ; test_case "resend reminders valid" `Quick resend_reminders_valid
          ; test_case "duplicate single session" `Quick Duplication.single_session
          ; test_case "duplicate session with followup" `Quick Duplication.with_followup
          ; test_case "duplicate with missing value " `Quick Duplication.missing_value
          ; test_case
              "duplicate with followup starting before main "
              `Quick
              Duplication.followup_before_main
          ; test_case "direct message: email" `Quick DirectMessaging.send_emails
          ; test_case
              "direct message: text message with fallback"
              `Quick
              DirectMessaging.send_text_message_with_fallback
          ; test_case
              "direct message: text message without fallback"
              `Quick
              DirectMessaging.send_text_message_without_fallback
          ] )
    ; ( "custom_field"
      , [ test_case "create custom field" `Quick Custom_field_test.create
        ; test_case
            "create custom field with missing name"
            `Quick
            Custom_field_test.create_with_missing_name
        ; test_case "update custom field" `Quick Custom_field_test.update
        ; test_case
            "update field type of published field"
            `Quick
            Custom_field_test.update_type_of_published_field
        ; test_case "crate custom field option" `Quick Custom_field_test.create_option
        ; test_case
            "delete published field"
            `Quick
            Custom_field_test.delete_published_field
        ; test_case
            "delete published field option"
            `Quick
            Custom_field_test.delete_published_option
        ; test_case
            "publish field without options"
            `Quick
            Custom_field_test.publish_field_without_options
        ; test_case
            "publish field with options"
            `Quick
            Custom_field_test.publish_field_with_options
        ; test_case
            "validate string custom field"
            `Quick
            Custom_field_test.ValidationTests.validate_text_field
        ; test_case
            "validate number custom field"
            `Quick
            Custom_field_test.ValidationTests.validate_number_field
        ; test_case
            "validate multi select custom field"
            `Quick
            Custom_field_test.ValidationTests.validate_multi_select_field
        ; test_case
            "validate boolean custom field"
            `Quick
            Custom_field_test.ValidationTests.validate_boolean_field
        ; test_case
            "update visibility settings"
            `Quick
            Custom_field_test.Settings.update_visibility
        ] )
    ; ( "matcher"
      , [ test_case "create invitations" `Quick Matcher_test.create_invitations_model ] )
    ; ( "message template"
      , [ test_case "create message template" `Quick Message_template_test.create
        ; test_case
            "create message template with invalid language"
            `Quick
            Message_template_test.create_with_unavailable_language
        ; test_case "delete with entity uuid" `Quick Message_template_test.delete_valid
        ; test_case
            "delete without entity uuid"
            `Quick
            Message_template_test.delete_without_entity
        ] )
    ; ( "queue: message mappings"
      , Message_mapping.Resend.
          [ test_case "resend pending job" `Quick resend_pending
          ; test_case "resend unchanged" `Quick resend_unchanged
          ; test_case "resend updated recipient" `Quick resend_updated_recipient
          ; test_case "resend updated smtp" `Quick resend_updated_smtp
          ] )
    ; ( "signup code"
      , Signup_code_test.
          [ test_case "create with webhooks" `Quick create_with_webhooks
          ; test_case "create without webhooks" `Quick create_without_webhooks
          ; test_case
              "create with invalid webhook url"
              `Quick
              create_with_invalid_webhook_url
          ; test_case "create existing code" `Quick create_existing_code
          ; test_case "update webhooks" `Quick update_webhooks
          ; test_case "remove webhooks" `Quick remove_webhooks
          ; test_case "webhook without url" `Quick webhook_without_url
          ; test_case "webhook with url" `Quick webhook_with_url
          ; test_case "webhook request uri" `Quick webhook_request_uri
          ; test_case "webhook job serialization" `Quick webhook_job_serialization
          ; test_case "resend webhook job" `Quick resend_webhook_job
          ; test_case
              "guest query keeps code and payload"
              `Quick
              guest_query_keeps_code_and_payload
          ; test_case
              "edit page shows signup url and webhooks"
              `Quick
              edit_page_shows_signup_url_and_webhooks
          ] )
    ; ( "organisational unit"
      , [ test_case
            "create orgnisatinal unit succeeds"
            `Quick
            Organisational_unit_test.create_succeeds
        ; test_case
            "create orgnisatinal unit fails"
            `Quick
            Organisational_unit_test.create_fails
        ] )
    ; ( "user import"
      , [ test_case "confirm from context" `Quick User_import_test.confirm_from_context
        ; test_case "confirm as admin" `Quick User_import_test.confirm_as_admin
        ; test_case "confirm as contact" `Quick User_import_test.confirm_as_contact
        ; test_case "activate as contact" `Quick User_import_test.activate_as_contact
        ; test_case
            "active import post uses confirm command"
            `Quick
            User_import_test
            .import_confirmation_events_for_active_import_uses_confirm_command
        ; test_case
            "inactive import post uses activate command"
            `Quick
            User_import_test
            .import_confirmation_events_for_inactive_import_uses_activate_command
        ; test_case
            "public import actor is guest"
            `Quick
            User_import_test.public_import_post_dispatch_actor_is_guest
        ; test_case
            "active import confirmation page has password and confirmation"
            `Quick
            User_import_test
            .active_import_confirmation_page_renders_password_and_confirmation_fields
        ; test_case
            "inactive import confirmation page"
            `Quick
            User_import_test.inactive_import_confirmation_page_renders_activation_form
        ; test_case
            "unsubscribe page"
            `Quick
            User_import_test.unsubscribe_page_renders_pause_form
        ; test_case
            "unsubscribe page with custom text"
            `Quick
            User_import_test.unsubscribe_page_renders_custom_text
        ; test_case
            "unsubscribe page escapes email"
            `Quick
            User_import_test.unsubscribe_page_escapes_email
        ; test_case "disable as contact" `Quick User_import_test.disable_as_contact
        ; test_case "disable as admin" `Quick User_import_test.disable_as_admin
        ; test_case
            "disable as guest returns error"
            `Quick
            User_import_test.disable_as_guest
        ] )
    ; Smtp_test.(
        ( "smtp auth"
        , [ test_case "creat valid" `Quick create_smtp_valid
          ; test_case "create missing username" `Quick create_missing_username
          ] ))
    ; ( "tags"
      , [ test_case "create tag succeeds" `Quick Tag_test.create_event
        ; test_case "update tag succeeds" `Quick Tag_test.update_event
        ; test_case
            "assign auto tag to experiment"
            `Quick
            Tag_test.assign_auto_tag_to_experiment
        ; test_case
            "remove auto tag from experiment"
            `Quick
            Tag_test.remove_auto_tag_from_experiment
        ] )
    ; ( "role permission"
      , [ test_case
            "update role permissions"
            `Quick
            Role_permission_test.update_permissions
        ] )
    ; ( "pool_version"
      , Pool_version_test.
          [ test_case "create tag" `Quick create_version_tag
          ; test_case "create" `Quick create
          ; test_case "update" `Quick update
          ; test_case "publish" `Quick publish
          ] )
    ; ( "queue"
      , Queue_test.
          [ test_case "create delivery report" `Quick create_text_message_dlr
          ; test_case "retry releases polled job" `Quick retry_releases_polled_job
          ; test_case "run at is set on creation" `Quick run_at_is_set_on_creation
          ] )
    ; ( "system settings"
      , [ test_case "update page scripts" `Quick Tenant_settings_test.update_page_scripts
        ] )
    ; ("time window", Time_window_test.[ test_case "create" `Slow create_timewindow ])
    ; ( "time"
      , Time_test.
          [ test_case "zurich tz offsets across DST transitions" `Quick zurich_offsets
          ; test_case "zurich display formatting" `Quick zurich_formatting
          ; test_case "parse calendar range bounds" `Quick parse_date_from_calendar
          ; test_case
              "rfc3339 output carries explicit UTC offset"
              `Quick
              rfc3339_stamps_utc
          ] )
    ]
;;
