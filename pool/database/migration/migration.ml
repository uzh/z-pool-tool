(* Pool's migrations are veins migrations with MariaDB SQL and derived step
   ids (Veins.Migration.Id.derive of namespace and position), run by veins'
   migration application: it checks every pending step against the
   connection's dialect first and tracks every step in its state table. The
   state of pool's previous engine (core_migration_state) is imported once
   per database. *)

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

(* The root database and the tenants are veins' typed sets. Pool's previous
   engine applied the migrations in the order of their lists, so each set gets
   them with written_at moved forward where needed to keep that order: the
   migrations named after their subject have no time of their own. Moving
   written_at doesn't change the step ids. Out-of-order migrations are logged
   and run, as the previous engine ran whatever was pending. *)
module Sets =
  Veins.Migration.Sets.Make
    (struct
      type t =
        [ `Root
        | `Tenant
        ]

      let all = [ `Root; `Tenant ]

      let name = function
        | `Root -> "root"
        | `Tenant -> "tenant"
      ;;

      let out_of_order (_ : t) = `Warn
    end)
    (Service.Db)

let set_for label = if Entity.Label.equal label Entity.root then `Root else `Tenant

module App = Sets.App (struct
    let set_for label = set_for (Entity.of_veins_label label)
  end)

let in_list_order migrations =
  let one_second = Ptime.Span.of_int_s 1 in
  CCList.fold_left
    (fun (previous, acc) (migration : t) ->
       let written_at =
         match previous with
         | Some previous
           when not (Ptime.is_later migration.Veins.Migration.written_at ~than:previous)
           -> Ptime.add_span previous one_second |> CCOption.get_exn_or "written_at"
         | Some _ | None -> migration.Veins.Migration.written_at
       in
       Some written_at, { migration with Veins.Migration.written_at } :: acc)
    (None, [])
    migrations
  |> snd
  |> CCList.rev
;;

let register set migrations =
  let registered = Sets.migrations set |> CCList.map namespace in
  in_list_order migrations
  |> CCList.filter (fun migration ->
    not (CCList.mem ~eq:CCString.equal (namespace migration) registered))
  |> CCList.iter (Sets.register ~sets:[ set ])
;;

(* The table of pool's previous engine, imported once per database. Pool no
   longer writes it: a release before veins' migrations would run every
   migration added since again, so roll forward. *)
let counter_table () =
  Sihl.Configuration.read_string "MIGRATION_STATE_TABLE"
  |> CCOption.value ~default:"core_migration_state"
;;

let import label =
  App.Import.run
    ~source:(Veins.Migration.Import.counter_state ~table:(counter_table ()) ())
    label
;;

let execute database_label migrations =
  let db_ctx = Service.label_ctx database_label in
  let label = Veins.Ctx.label db_ctx in
  let tags = Logger.Tags.of_db_ctx db_ctx in
  let fail message =
    Logs.err (fun m -> m ~tags "%s" message);
    Lwt_result.fail (Pool_message.Error.MigrationFailed message)
  in
  let ( let* ) = Lwt_result.bind in
  try%lwt
    register (set_for database_label) migrations;
    let* (_ : Veins.Migration.Import.Report.t) =
      import label
      |> Lwt_result.map_error (fun error ->
        Pool_message.Error.MigrationFailed (Veins.Error.show error))
    in
    match%lwt App.migrate label with
    | Ok () -> Lwt_result.return ()
    | Error error ->
      fail (Format.asprintf "Error while running migrations: %s" (Veins.Error.show error))
  with
  | exn ->
    fail (Format.asprintf "Error while running migrations: %s" (Printexc.to_string exn))
;;

(* What the application may do with a database: run on it (Active), wait for
   [migrate] (MigrationsPending), or wait for someone to repair it
   (MigrationsFailed). Imports the previous engine's state first, as
   [migrate] does. *)
let status ?migrations db_ctx () : Entity.Status.t Lwt.t =
  let label = Veins.Ctx.label db_ctx in
  let database_label = Entity.of_veins_label label in
  let tags = Logger.Tags.of_db_ctx db_ctx in
  register
    (set_for database_label)
    (CCOption.value migrations ~default:(extend_migrations [] ()));
  let log_error error =
    Logs.err (fun m -> m ~tags "Migration status: %s" (Veins.Error.show error))
  in
  match%lwt import label with
  | Error error ->
    log_error error;
    Lwt.return Entity.Status.MigrationsConnectionIssue
  | Ok (_ : Veins.Migration.Import.Report.t) ->
    (match%lwt App.ready label with
     | Error error ->
       log_error error;
       Lwt.return Entity.Status.MigrationsConnectionIssue
     | Ok Veins.Migration.Status.Ready -> Lwt.return Entity.Status.Active
     | Ok (Veins.Migration.Status.Pending _) -> Lwt.return Entity.Status.MigrationsPending
     | Ok (Veins.Migration.Status.Blocked (refusal, _)) ->
       Logs.err (fun m ->
         m ~tags "Migrations refused: %s" (Veins.Migration.Refusal.summary refusal));
       Lwt.return Entity.Status.MigrationsFailed)
;;
