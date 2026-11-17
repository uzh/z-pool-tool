(* Pool's migrations are veins migrations with MariaDB SQL and derived step
   ids (Veins.Migration.Id.derive of namespace and position). The veins
   runner applies them, checks them against the connection's dialect first,
   and tracks every step in its state table.

   Veins.Migration.Counter_state (deprecated, hence the compiler alerts here)
   imports the state of pool's previous engine (core_migration_state) before
   every run and keeps it up to date. *)

module Runner = Veins.Migration.Make (Service.Db)
module Counters = Veins.Migration.Counter_state.Make (Service.Db)

let src = Logs.Src.create "database.migration"

module Logs = (val Logs.src_log src : Logs.LOG)

type t = Veins.Migration.t

module Step = struct
  type t = Veins.Migration.Step.t

  let create ~label ?check_fk statement =
    Veins.Migration.(
      Step.create ~label ?check_fk (Sql.only Veins.Dialect.Mariadb statement))
  ;;
end

(* Namespaces starting with the time a migration was written (YYYYMMDDhhmm,
   e.g. 202610121032 or 202607091403_guardian) carry it as written_at; the
   older ones named after their subject ("tenant", "participant", ...) get the
   epoch. Only informational: [execute] applies the migrations in the order it
   is given. *)
let written_at namespace =
  let is_digit = function
    | '0' .. '9' -> true
    | _ -> false
  in
  let int ~pos ~len = int_of_string (CCString.sub namespace pos len) in
  let timestamped =
    CCString.length namespace >= 12
    && CCString.for_all is_digit (CCString.sub namespace 0 12)
    && (CCString.length namespace = 12 || not (is_digit namespace.[12]))
  in
  if timestamped
  then (
    let date = int ~pos:0 ~len:4, int ~pos:4 ~len:2, int ~pos:6 ~len:2 in
    let time = (int ~pos:8 ~len:2, int ~pos:10 ~len:2, 0), 0 in
    Ptime.of_date_time (date, time) |> CCOption.value ~default:Ptime.epoch)
  else Ptime.epoch
;;

let empty namespace =
  Veins.Migration.create
    (Veins.Migration.Namespace.create namespace)
    ~written_at:(written_at namespace)
;;

let add_step = Veins.Migration.add_step

let namespace (migration : t) =
  Veins.Migration.Namespace.value migration.Veins.Migration.namespace
;;

(* Migrations of services (users, tokens, storage) that root and tenants
   share; [extend_migrations] puts them first. *)
let registered_migrations : t list ref = ref []

let register_migration migration =
  if
    CCList.exists
      (fun registered -> CCString.equal (namespace registered) (namespace migration))
      !registered_migrations
  then
    Logs.debug (fun m ->
      m "Found duplicate migration '%s', ignoring it" (namespace migration))
  else registered_migrations := !registered_migrations @ [ migration ]
;;

let sort_by_namespace =
  CCList.stable_sort (fun a b -> CCString.compare (namespace a) (namespace b))
;;

let extend_migrations additional () =
  let migrations = sort_by_namespace !registered_migrations @ additional in
  let namespaces = CCList.map namespace migrations in
  if CCList.(length namespaces = length (uniq ~eq:CCString.equal namespaces))
  then migrations
  else (
    Logs.err (fun m ->
      m
        "There are duplicated migrations: %s\nRemove or rename them."
        (CCString.concat "\n" (CCList.sort CCString.compare namespaces)));
    [])
;;

(* The table of pool's previous engine. *)
let counter_table () =
  Sihl.Configuration.read_string "MIGRATION_STATE_TABLE"
  |> CCOption.value ~default:"core_migration_state"
;;

let import_counters label migrations =
  Counters.import ~table:(counter_table ()) label migrations
;;

let applied_steps label migration =
  let%lwt statuses = Runner.status ~migrations:[ migration ] label () in
  match statuses with
  | (_, applied, _) :: _ -> Lwt.return applied
  | [] -> Lwt.return 0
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
  let open Utils.Lwt_result.Infix in
  let ( let* ) = Lwt_result.bind in
  try%lwt
    let* () =
      Runner.verify ~migrations label ()
      >|- fun error -> Pool_message.Error.MigrationFailed (Veins.Error.show error)
    in
    match%lwt import_counters label migrations with
    | Error (`Dirty (_ : string list)) ->
      fail "Dirty migration state, fix it manually first"
    | Ok counters ->
      let rec run = function
        | [] -> Lwt_result.return ()
        | migration :: migrations ->
          let%lwt result = Runner.up label migration in
          let%lwt applied =
            match result with
            | Ok () -> Lwt.return (CCList.length migration.Veins.Migration.steps)
            | Error _ -> applied_steps label migration
          in
          let%lwt () =
            Counters.record
              ~table:(counter_table ())
              label
              counters
              migration.Veins.Migration.namespace
              ~applied
              ~failed:(CCResult.is_error result)
          in
          (match result with
           | Ok () -> run migrations
           | Error error ->
             fail
               (Format.asprintf
                  "Error while running migration '%s': %s"
                  (namespace migration)
                  (Veins.Error.show error)))
      in
      run migrations
  with
  | exn ->
    fail (Format.asprintf "Error while running migrations: %s" (Printexc.to_string exn))
;;

let run_all database_label () = execute database_label !registered_migrations

(* What the application may do with a database: run on it (Active), wait for
   [migrate] (MigrationsPending), or wait for someone to repair it
   (MigrationsFailed: a dirty counter, or steps without SQL for its
   dialect). Logs why it isn't Active. *)
let status ?migrations db_ctx () : Entity.Status.t Lwt.t =
  let migrations = CCOption.value migrations ~default:(extend_migrations [] ()) in
  let label = Veins.Ctx.label db_ctx in
  let tags = Logger.Tags.of_db_ctx db_ctx in
  match%lwt import_counters label migrations with
  | Error (`Dirty namespaces) ->
    Logs.err (fun m ->
      m
        ~tags
        "Migrations marked dirty, fix them manually: %s"
        (CCString.concat ", " namespaces));
    Lwt.return Entity.Status.MigrationsFailed
  | Ok (_ : Veins.Migration.Counter_state.state) ->
    let%lwt drifts = Runner.check ~migrations label () in
    let is_unsupported = function
      | Veins.Migration.Unsupported _ -> true
      | Veins.Migration.Pending _ | Veins.Migration.Orphaned _ -> false
    in
    let is_pending = function
      | Veins.Migration.Pending _ -> true
      | Veins.Migration.Unsupported _ | Veins.Migration.Orphaned _ -> false
    in
    Lwt.return
      (if CCList.exists is_unsupported drifts
       then Entity.Status.MigrationsFailed
       else if CCList.exists is_pending drifts
       then Entity.Status.MigrationsPending
       else Entity.Status.Active)
;;
