let src = Logs.Src.create "database"

module Logs = (val Logs.src_log src : Logs.LOG)

(* Pool runs on veins (connection pools, contexts, transactions). Veins holds
   the connections; pool keeps its own registry of tenant databases (label,
   URL, status) in [Pool], as veins never hands out a database's raw URL. *)

module Config = struct
  let database = Entity.(create root (database_url ()))
  let database_pool_size = 10
  let expected_databases = 5
end

let status_to_veins : Entity.Status.t -> Veins.Status.t = function
  | Entity.Status.Active -> Veins.Status.Active
  | Entity.Status.ConnectionIssue -> Veins.Status.ConnectionIssue
  | Entity.Status.Disabled -> Veins.Status.Disabled
  | Entity.Status.Maintenance -> Veins.Status.Maintenance
  | Entity.Status.MigrationsConnectionIssue -> Veins.Status.MigrationsConnectionIssue
  | Entity.Status.MigrationsFailed -> Veins.Status.MigrationsFailed
  | Entity.Status.MigrationsPending -> Veins.Status.MigrationsPending
;;

let to_veins_database (database : Entity.t) =
  let label = Entity.label database in
  let url = Entity.url database in
  let status = Entity.status database in
  Veins.Database.create
    ~status:(status_to_veins status)
    (Entity.to_veins_label label)
    (Entity.Url.value url |> Veins.Url.create)
;;

module Db = Veins.Pools.Make (struct
    let database = to_veins_database Config.database
    let database_pool_size = Config.database_pool_size
    let expected_databases = Config.expected_databases

    module Dialect = Veins_mariadb.Dialect
  end)

module Pool = struct
  module Tbl = CCHashtbl.Make (struct
      type t = Entity.Label.t

      let equal = Entity.Label.equal
      let hash = Entity.Label.hash
    end)

  let databases : Entity.t Tbl.t = Tbl.create Config.expected_databases
  let tags label = Logger.Tags.create label

  let find label =
    Tbl.find_opt databases label
    |> CCOption.to_result Pool_message.(Error.NotFound Field.Label)
  ;;

  let find_all ?(allowed_status = Entity.Status.all) ?(exclude = [ Entity.root ]) () =
    Tbl.values_list databases
    |> CCList.filter (fun (database : Entity.t) ->
      CCList.mem ~eq:Entity.Status.equal (Entity.status database) allowed_status
      && not (CCList.mem ~eq:Entity.Label.equal (Entity.label database) exclude))
  ;;

  let find_by_status ?exclude status = find_all ~allowed_status:status ?exclude ()

  let find_by_url ?(allowed_status = Entity.Status.[ Active ]) url =
    find_all ~allowed_status ~exclude:[] ()
    |> CCList.find_opt (fun (database : Entity.t) ->
      Entity.Url.equal (Entity.url database) url)
    |> CCOption.to_result Pool_message.(Error.NotFound Field.Url)
  ;;

  let add ?required (database : Entity.t) =
    match Tbl.find_opt databases (Entity.label database) with
    | Some _ ->
      let msg =
        [%string
          "Failed to add pool: Pool already exists %{Entity.Label.value (Entity.label \
           database)}"]
      in
      Logs.err (fun m -> m ~tags:(tags (Entity.label database)) "%s" msg);
      failwith msg
    | None ->
      Tbl.replace databases (Entity.label database) database;
      Db.Pool.add ?required (to_veins_database database)
  ;;

  let drop label =
    Tbl.remove databases label;
    Db.Pool.drop (Entity.to_veins_label label)
  ;;

  let reset ?required (database : Entity.t) =
    Tbl.replace databases (Entity.label database) database;
    Db.Pool.reset ?required (to_veins_database database)
  ;;

  let clear () =
    Tbl.clear databases;
    Db.Pool.clear ()
  ;;

  let connect label =
    Db.Pool.connect (Entity.to_veins_label label)
    |> CCResult.map_err (fun error ->
      Pool_message.Error.CaqtiError (Veins.Error.show error))
  ;;

  let disconnect ?error label = Db.Pool.disconnect ?error (Entity.to_veins_label label)
  let fetch ?retries label = Db.Pool.fetch ?retries (Entity.to_veins_label label)
end

(* Pool's statements don't declare their needs yet, and its contexts run as
   the database owner; new code should use [Db] with [Veins.Request.t]. *)
let unchecked request = Veins.Request.create ~needs:Veins.Need.none request
let owner = Entity.owner

let label_ctx ?tags label =
  Db.label_ctx
    ~tags:(Logger.Tags.extend label tags)
    ~role:owner
    (Entity.to_veins_label label)
;;

let connection_ctx ?tags label fcn =
  Db.connection_ctx
    ~tags:(Logger.Tags.extend label tags)
    ~role:owner
    (Entity.to_veins_label label)
    fcn
;;

let transaction_ctx ?tags label fcn =
  Db.transaction_ctx
    ~tags:(Logger.Tags.extend label tags)
    ~role:owner
    (Entity.to_veins_label label)
    fcn
;;

let query db_ctx fcn = Db.query ~needs:Veins.Need.none db_ctx fcn
let collect db_ctx request = Db.collect db_ctx (unchecked request)
let exec db_ctx request = Db.exec db_ctx (unchecked request)
let find db_ctx request = Db.find db_ctx (unchecked request)
let find_opt db_ctx request = Db.find_opt db_ctx (unchecked request)
let populate db_ctx = Db.populate ~needs:Veins.Need.none db_ctx

let transaction db_ctx ?setup ?cleanup fcn =
  Db.transaction ?setup ?cleanup ~needs:Veins.Need.none db_ctx fcn
;;

let exec_each fns connection =
  CCList.fold_left
    (fun acc fn -> Lwt_result.bind acc (fun () -> fn connection))
    (Lwt_result.return ())
    fns
;;

let transaction_iter db_ctx ?setup ?cleanup fns =
  transaction db_ctx ?setup ?cleanup (exec_each fns)
;;

let with_transaction = Db.connection_transaction

(* Guardian runs on the same veins instance: same pools, and the caller's
   connection or transaction whenever one is passed. *)
module Guard = Pools_guardian.Make (Db)

let exec_query request input (module Connection : Caqti_lwt.CONNECTION) =
  Connection.exec request input
;;

let exclude_ids column_name decode_id dyn exclude =
  let sql = "UNHEX(REPLACE(?, '-', ''))" in
  match exclude with
  | [] -> dyn, None
  | exclude ->
    let dyn, sql_strings =
      CCList.fold_left
        (fun (dyn, sql_strings) id ->
           ( dyn |> Entity.Dynparam.add Caqti_type.string (id |> decode_id)
           , sql :: sql_strings ))
        (dyn, [])
        exclude
    in
    sql_strings
    |> CCString.concat ", "
    |> Format.asprintf "%s NOT IN (%s)" column_name
    |> CCOption.return
    |> CCPair.make dyn
;;

let set_fk_check_request =
  let open Caqti_request.Infix in
  "SET FOREIGN_KEY_CHECKS = ?" |> Caqti_type.(bool ->. unit)
;;

let with_disabled_fk_check db_ctx f =
  let open Lwt_result.Syntax in
  query db_ctx (fun connection ->
    let module Connection = (val connection : Caqti_lwt.CONNECTION) in
    let* () = Connection.exec set_fk_check_request false in
    (f connection)
      (* Use PPX for backtrace *)
      [%lwt.finally
        Connection.exec set_fk_check_request true
        |> Lwt_result.map_error Caqti_error.show
        |> Lwt.map CCResult.get_or_failwith])
;;

let message_templates_cleanup_requeset =
  let open Caqti_request.Infix in
  {sql|
      DELETE FROM pool_message_templates
      WHERE entity_uuid IS NOT NULL
    |sql}
  |> Caqti_type.(unit ->. unit)
;;

(** [truncate_table_names_request] request to return all table names

    Skipped database tables:
    - core_migration_state, veins_migration_state: migration state of the application
    - pool_message_templates
    - guardian_role_permissions
    - pool_i18n
    - pool_system_settings *)

let truncate_table_names_request =
  let open Caqti_request.Infix in
  {sql|
      SELECT TABLE_NAME
      FROM INFORMATION_SCHEMA.`TABLES`
      WHERE TABLE_SCHEMA IN (DATABASE()) AND TABLE_NAME NOT IN ('core_migration_state', 'veins_migration_state', 'pool_message_templates', 'pool_i18n', 'pool_system_settings')
    |sql}
  |> Caqti_type.(unit ->* string) ~oneshot:true
;;

let clean_requests db_ctx =
  let open Caqti_request.Infix in
  let tags = Logger.Tags.of_db_ctx db_ctx in
  let truncate_table table =
    Logs.debug (fun m -> m ~tags "Truncate table '%s'" table);
    CCFormat.asprintf "TRUNCATE TABLE %s" table |> Caqti_type.(unit ->. unit)
  in
  let%lwt truncate_reqs =
    ()
    |> collect db_ctx truncate_table_names_request
    |> Lwt.map (CCList.map truncate_table)
  in
  let manual_cleanups = [ message_templates_cleanup_requeset ] in
  Lwt.return (truncate_reqs @ manual_cleanups)
;;

let clean_root_requests () =
  let open Caqti_request.Infix in
  let tags = Logger.Tags.create Entity.root in
  let truncate_table table =
    Logs.debug (fun m -> m ~tags "Truncate root table '%s'" table);
    CCFormat.asprintf "TRUNCATE TABLE %s" table |> Caqti_type.(unit ->. unit)
  in
  let tables =
    [ "pool_announcements"; "pool_announcement_users_hide"; "pool_announcement_tenants" ]
  in
  CCList.map truncate_table tables
;;

let clean_all db_ctx =
  let%lwt clean_reqs = clean_requests db_ctx in
  let clean_root_reqs = clean_root_requests () in
  let exec_clean_req (requests, db_ctx) =
    with_disabled_fk_check db_ctx (fun connection ->
      let module Connection = (val connection : Caqti_lwt.CONNECTION) in
      Lwt_list.map_s (fun request -> Connection.exec request ()) requests
      |> Lwt.map CCResult.flatten_l
      |> Lwt_result.map Utils.flat_unit)
  in
  let%lwt () = exec_clean_req (clean_reqs, db_ctx) in
  let root = label_ctx Entity.root in
  exec_clean_req (clean_root_reqs, root)
;;

let resolve_ctx (type maybe_txn) ?(db_ctx : maybe_txn Entity.ctx option) label =
  match db_ctx with
  | None -> Entity.Any (label_ctx label)
  | Some db_ctx ->
    assert (String.equal (Entity.label_of_ctx db_ctx) label);
    Entity.Any db_ctx
;;
