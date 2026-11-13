(* Pool's migrations run through the veins migration runner: every step gets a
   stable id (Veins.Migration.Id.derive from its namespace and position) and is
   tracked individually in veins' state table.

   The state of pool's previous engine (core_migration_state: a counter of
   applied steps per namespace) is imported before every run, so databases
   migrated before keep their state. That table is also kept up to date, so an
   older pool release can still be deployed on top. *)

open CCFun.Infix
include Migration_entity

let src = Logs.Src.create "database.migration"

module Logs = (val Logs.src_log src : Logs.LOG)
module Map = CCMap.Make (String)
module Runner = Veins.Migration.Make (Service.Db)

let registered_migrations : steps Map.t ref = ref Map.empty

type config = { migration_state_table : string option }

let config migration_state_table = { migration_state_table }

let schema =
  let open Conformist in
  make
    Field.
      [ Conformist.optional
          (string ~default:"core_migration_state" "MIGRATION_STATE_TABLE")
      ]
    config
;;

(* The table of pool's previous engine. *)
let table () =
  CCOption.value
    ~default:"core_migration_state"
    (Sihl.Configuration.read schema).migration_state_table
;;

let setup db_ctx () =
  Logs.debug (fun m -> m "Setting up table if not exists");
  Migration_repo.create_table_if_not_exists db_ctx (table ())
;;

let register_migration migration =
  let label, _ = migration in
  let found = Map.find_opt label !registered_migrations in
  match found with
  | Some _ -> Logs.debug (fun m -> m "Found duplicate migration '%s', ignoring it" label)
  | None -> registered_migrations := Map.add label (snd migration) !registered_migrations
;;

let written_at = Veins.Migration.ptime_of_string "1970-01-01T00:00:00Z"

let to_veins ((namespace, steps) : t) =
  let open Veins.Migration in
  CCList.foldi
    (fun migration index { Migration_entity.Step.label; statement; check_fk } ->
       add_step
         (Step.create
            ~id:(Id.create (Id.derive ~namespace ~index))
            ~label
            ~check_fk
            statement)
         migration)
    (create (Namespace.create namespace) ~written_at)
    steps
;;

let legacy_states db_ctx =
  let%lwt () = setup db_ctx () in
  Migration_repo.get_all db_ctx (table ())
;;

let find_state states namespace =
  CCList.find_opt
    (Migration_repo.Migration.namespace %> CCString.equal namespace)
    states
;;

(* Records the steps counted in core_migration_state as applied in veins'
   state table. A dirty namespace (a migration failed half way under the
   previous engine) has to be fixed by hand first. *)
let import_legacy_state db_ctx migrations =
  let tags = Logger.Tags.of_db_ctx db_ctx in
  let label = Veins.Ctx.label db_ctx in
  let%lwt states = legacy_states db_ctx in
  match CCList.filter Migration_repo.Migration.dirty states with
  | _ :: _ as dirty ->
    CCList.iter
      (fun state ->
         Logs.err (fun m ->
           m
             ~tags
             "Dirty migration found for %s, this has to be fixed manually"
             (Migration_repo.Migration.namespace state)))
      dirty;
    Logs.info (fun m ->
      m
        ~tags
        "Set the column 'dirty' from 1/true to 0/false after you have fixed the \
         database state.");
    raise Dirty_migration
  | [] ->
    let%lwt () =
      Lwt_list.iter_s
        (fun ((namespace, _) as migration) ->
           match find_state states namespace with
           | Some state when Migration_repo.Migration.version state > 0 ->
             Runner.mark_applied
               label
               (to_veins migration)
               ~steps:(Migration_repo.Migration.version state)
           | Some _ | None -> Lwt.return_unit)
        migrations
    in
    Lwt.return states
;;

let applied_steps label migration =
  let%lwt statuses = Runner.status ~migrations:[ migration ] label () in
  match statuses with
  | (_, applied, _) :: _ -> Lwt.return applied
  | [] -> Lwt.return 0
;;

(* Keeps core_migration_state in step, so an older pool release sees the
   migrations as applied. *)
let record_legacy_state db_ctx states ns ~applied ~failed =
  let open Migration_repo.Migration in
  let current = find_state states ns in
  let unchanged =
    CCOption.map_or
      ~default:false
      (fun state -> version state = applied && dirty state = failed)
      current
  in
  if unchanged
  then Lwt.return_unit
  else
    create ~namespace:ns ~dirty:failed
    |> with_version applied
    |> Migration_repo.upsert db_ctx (table ())
;;

let execute database_label migrations =
  let db_ctx = Service.label_ctx database_label in
  let label = Veins.Ctx.label db_ctx in
  let tags = Logger.Tags.of_db_ctx db_ctx in
  let n = CCList.length migrations in
  if n > 0
  then Logs.info (fun m -> m ~tags "Looking at %i migrations" n)
  else Logs.info (fun m -> m ~tags "No migrations to execute");
  let fail message =
    Logs.err (fun m -> m ~tags "%s" message);
    Lwt_result.fail (Pool_message.Error.MigrationFailed message)
  in
  try%lwt
    let%lwt states = import_legacy_state db_ctx migrations in
    let rec run = function
      | [] -> Lwt_result.return ()
      | ((namespace, steps) as migration) :: migrations ->
        let veins_migration = to_veins migration in
        let%lwt result = Runner.up label veins_migration in
        let%lwt applied =
          match result with
          | Ok () -> Lwt.return (CCList.length steps)
          | Error _ -> applied_steps label veins_migration
        in
        let%lwt () =
          record_legacy_state
            db_ctx
            states
            namespace
            ~applied
            ~failed:(CCResult.is_error result)
        in
        (match result with
         | Ok () -> run migrations
         | Error error ->
           fail
             (Format.asprintf
                "Error while running migration '%a': %s"
                pp
                migration
                (Veins.Error.show error)))
    in
    run migrations
  with
  | Dirty_migration -> fail "Dirty migration state, fix it manually first"
  | exn ->
    fail (Format.asprintf "Error while running migrations: %s" (Printexc.to_string exn))
;;

let run_all database_label () =
  let steps = !registered_migrations |> Map.to_seq |> CCList.of_seq in
  execute database_label steps
;;

let migrations_status ?migrations db_ctx () =
  let migrations_to_check =
    match migrations with
    | Some migrations -> migrations
    | None -> !registered_migrations |> Map.to_seq |> CCList.of_seq
  in
  let label = Veins.Ctx.label db_ctx in
  let%lwt () =
    try%lwt
      let%lwt (_ : Migration_repo.Migration.t list) =
        import_legacy_state db_ctx migrations_to_check
      in
      Lwt.return_unit
    with
    | Dirty_migration -> Lwt.return_unit
  in
  let veins_migrations = CCList.map to_veins migrations_to_check in
  let%lwt statuses = Runner.status ~migrations:veins_migrations label () in
  let%lwt drifts = Runner.check ~migrations:veins_migrations label () in
  let registered =
    CCList.map
      (fun (namespace, applied, total) ->
         Veins.Migration.Namespace.value namespace, Some (total - applied))
      statuses
  in
  let orphaned =
    CCList.filter_map
      (function
        | Veins.Migration.Orphaned { namespace; step_ids } ->
          Some
            (Veins.Migration.Namespace.value namespace, Some (-CCList.length step_ids))
        | Veins.Migration.Pending _ -> None)
      drifts
  in
  Lwt.return (registered @ orphaned)
;;

let pending_migrations ?migrations db_ctx () =
  let%lwt unapplied = migrations_status ?migrations db_ctx () in
  CCList.filter_map
    (function
      | namespace, Some n when n > 0 -> Some (namespace, n)
      | _, Some _ | _, None -> None)
    unapplied
  |> Lwt.return
;;

let check_migrations_status ?migrations db_ctx () =
  let tags = Logger.Tags.of_db_ctx db_ctx in
  let%lwt unapplied = migrations_status db_ctx ?migrations () in
  CCList.iter
    (fun (namespace, count) ->
       match count with
       | None ->
         Logs.warn (fun m ->
           m
             ~tags
             "Could not find registered migrations for namespace '%s'. This implies you \
              removed all migrations of that namespace. Migrations should be \
              append-only. If you intended to remove those migrations, make sure to \
              remove the migration state in your database/other persistence layer."
             namespace)
       | Some count ->
         if count > 0
         then
           Logs.info (fun m ->
             m
               ~tags
               "Unapplied migrations for namespace '%s' detected. Found %s unapplied \
                migrations, run command 'migrate'."
               namespace
               (Int.to_string count))
         else if count < 0
         then
           Logs.warn (fun m ->
             m
               ~tags
               "Fewer registered migrations found than migration state indicates for \
                namespace '%s'. Current migration state version is ahead of registered \
                migrations by %s. This implies you removed migrations, which should be \
                append-only."
               namespace
               (Int.to_string @@ Int.abs count))
         else ())
    unapplied;
  Lwt.return ()
;;

let start db_ctx () =
  Sihl.Configuration.require schema;
  let%lwt () = setup db_ctx () in
  let skip_default_pool_creation =
    CCOption.value
      ~default:false
      (Sihl.Configuration.read_bool "DATABASE_SKIP_DEFAULT_POOL_CREATION")
  in
  if Sihl.Configuration.is_test () || skip_default_pool_creation
  then Lwt.return ()
  else check_migrations_status db_ctx ()
;;

let extend_migrations additional_steps () =
  let registered_migrations = !registered_migrations in
  let migrations = (registered_migrations |> Map.to_list) @ additional_steps in
  match CCList.(length migrations == length (uniq ~eq:Utils.equal_key migrations)) with
  | true -> migrations
  | false ->
    Logs.info (fun m ->
      m
        "There are duplicated migrations: %s\nRemove or rename them."
        (CCList.fold_left
           (fun a b -> Format.asprintf "%s\n%s" a (fst b))
           ""
           (CCList.stable_sort (fun a b -> CCString.compare (fst a) (fst b)) migrations)));
    []
;;
