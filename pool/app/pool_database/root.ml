open Migrations

let sort =
  CCList.stable_sort (fun a b ->
    CCString.compare (Database.Migration.namespace a) (Database.Migration.namespace b))
;;

let steps =
  let sorted =
    Migration_authorization.migration ()
    @ [ Migration_202301010000.migration ()
      ; Migration_202305261314.migration ()
      ; Migration_202306021033.migration ()
      ; Migration_202306261642.migration_root ()
      ; Migration_202307121722.migration_root ()
      ; Migration_202307131619.migration_root ()
      ; Migration_202309180820.migration_root ()
      ; Migration_202309211305.migration_root ()
      ; Migration_202309261013.migration_root ()
      ; Migration_202312200952.migration ()
      ; Migration_202401081554.migration ()
      ; Migration_202401221730.migration ()
      ; Migration_202402091434.migration ()
      ; Migration_202403201132.migration ()
      ; Migration_202404051544.migration ()
      ; Migration_202406051700.migration ()
      ; Migration_202406071359.migration ()
      ; Migration_202407171415.migration ()
      ; Migration_202408131047.migration ()
      ; Migration_202409021617.migration ()
      ; Migration_202410031211.migration ()
      ; Migration_202410181519.migration ()
      ; Migration_202502271318.migration_root ()
      ; Migration_202503061915.migration_root ()
      ; Migration_202503130858.migration_root ()
      ; Migration_202504111642.migration ()
      ; Migration_202504141225.migration ()
      ; Migration_202505121331.migration ()
      ; Migration_202506261422.migration ()
      ; Migration_202603061300.migration ()
      ; Migration_202607031400.migration ()
      ; Migration_202607051000.migration ()
      ; Migration_202607141227.migration ()
      ]
    |> sort
  in
  [ Migration_tenant.migration_root ()
  ; Migration_tenant_logo_mappings.migration ()
  ; Migration_i18n.migration ()
  ; Migration_message_templates.migration ()
  ; Migration_schedule.migration ()
  ]
  @ sorted
  |> Database.Migration.extend_migrations
;;

(* Every deploy migrates before it starts the application: pending or failed
   root migrations at startup mean that failed, so don't run on it. *)
let start () =
  let open Database in
  match%lwt Migration.status ~migrations:(steps ()) (label_ctx Pool.Root.label) () with
  | Status.Active -> Lwt.return_unit
  | Status.(
      ( ConnectionIssue
      | Disabled
      | Maintenance
      | MigrationsConnectionIssue
      | MigrationsFailed
      | MigrationsPending )) as status ->
    failwith
      (Format.asprintf
         "The root database's migrations are not up to date (%s): run 'migrate.root', or \
          repair the failed migration first"
         (Status.show status))
;;

let stop () = Lwt.return_unit
