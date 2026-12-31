open Database

let get_exn = Test_utils.get_or_failwith

module Testable = struct
  let label = Database.Label.(Alcotest.testable pp equal)
  let database = Database.(Alcotest.testable pp equal)
end

module Data = struct
  let database_label = "econ-test" |> Label.create |> get_exn
  let db_ctx = label_ctx database_label

  let database =
    let url =
      Sihl.Configuration.read_string "DATABASE_URL_TENANT_ONE"
      |> CCOption.get_exn_or "DATABASE_URL_TENANT_ONE undefined"
      |> Url.create
      |> get_exn
    in
    database_label, url
  ;;
end

let check_root_database _ () =
  let%lwt (_ : (unit, Pool_message.Error.t) result) =
    Pool.connect Pool.Root.label |> Lwt_result.map_error Pool_common.Utils.with_log_error
  in
  Lwt.return_unit
;;

let check_find_tenant_database _ () =
  let expected = [ fst Data.database ] in
  let tenants = Database.Pool.Tenant.all () in
  Alcotest.(check (list Testable.label) "databases found" expected tenants) |> Lwt.return
;;

let check_tenant_database _ () =
  let ctx = Data.db_ctx |> Database.to_ctx in
  let _ = Sihl.Database.fetch_pool ~ctx () in
  Lwt.return_unit
;;

(* Guards the storage invariant: sessions are pinned to UTC on connect, so
   NOW() and CURRENT_TIMESTAMP defaults agree with UTC-encoded Ptime values. *)
let check_session_time_zone_utc _ () =
  let open Caqti_request.Infix in
  let session_offset_request =
    "SELECT TIMESTAMPDIFF(SECOND, UTC_TIMESTAMP(), NOW())" |> Caqti_type.(unit ->! int)
  in
  let clock_drift_request =
    "SELECT ABS(TIMESTAMPDIFF(SECOND, NOW(), ?))" |> Caqti_type.(ptime ->! int)
  in
  let check label =
    let name suffix =
      Format.asprintf "%s: %s" (Label.value (label_of_ctx label)) suffix
    in
    let%lwt session_offset = Database.find label session_offset_request () in
    let%lwt clock_drift = Database.find label clock_drift_request (Ptime_clock.now ()) in
    Alcotest.(check int (name "session time_zone is UTC") 0 session_offset);
    Alcotest.(
      check bool (name "DB clock agrees with Ptime_clock") true (clock_drift <= 2))
    |> Lwt.return
  in
  let%lwt () = check (label_ctx Pool.Root.label) in
  check Data.db_ctx
;;

let select_one_request =
  let open Caqti_request.Infix in
  "SELECT 1" |> Caqti_type.(unit ->! int)
;;

(* A query error is no connection problem: the pool must be kept instead of
   being disconnected and reconnected (churning all of its connections) *)
let check_query_error_keeps_pool _ () =
  let open Caqti_request.Infix in
  let failing_request =
    "SELECT 1 FROM table_that_does_not_exist" |> Caqti_type.(unit ->! int)
  in
  let label = Data.database_label in
  let%lwt pool = Pool.fetch label in
  let%lwt failed =
    Lwt.catch
      (fun () ->
         Database.connection_ctx label
         @@ fun db_ctx ->
         Database.find db_ctx failing_request () |> Lwt.map (fun (_ : int) -> false))
      (function
        | Caqti_error.Exn _ | Database.Error.Failed _ -> Lwt.return_true
        | exn -> Lwt.reraise exn)
  in
  let%lwt pool_after_error = Pool.fetch label in
  let%lwt (_ : int) =
    Database.connection_ctx label
    @@ fun db_ctx -> Database.find db_ctx select_one_request ()
  in
  Alcotest.(check bool "query failed" true failed);
  Alcotest.(check bool "pool kept" true (pool == pool_after_error)) |> Lwt.return
;;

(* Clearing the pool cache (event [TenantDatabaseCacheCleared]) must close the
   connections of the dropped pools instead of leaving them open *)
let check_clear_drains_pools _ () =
  let label = Data.database_label in
  let%lwt (_ : int) =
    Database.connection_ctx label
    @@ fun db_ctx -> Database.find db_ctx select_one_request ()
  in
  let%lwt pool = Pool.fetch label in
  let%lwt () = Pool.initialize ~clear:true () in
  let rec wait_until_drained attempts =
    if Caqti_lwt_unix.Pool.size pool = 0 || attempts = 0
    then Lwt.return_unit
    else Lwt.bind (Lwt_unix.sleep 0.05) (fun () -> wait_until_drained (attempts - 1))
  in
  let%lwt () = wait_until_drained 100 in
  let%lwt new_pool = Pool.fetch label in
  let%lwt (_ : int) =
    Database.connection_ctx label
    @@ fun db_ctx -> Database.find db_ctx select_one_request ()
  in
  Alcotest.(check int "old pool drained" 0 (Caqti_lwt_unix.Pool.size pool));
  Alcotest.(check bool "new pool in use" true (pool != new_pool)) |> Lwt.return
;;

(* caqti-driver-mariadb (3.1) turns autocommit off to start a transaction and
   back on when committing, but not when rolling back: the connection went back
   to the pool in a transaction that was never committed *)
let check_rollback_restores_autocommit _ () =
  let open Caqti_request.Infix in
  let autocommit_request = "SELECT @@autocommit" |> Caqti_type.(unit ->! bool) in
  let ignore_exit f =
    Lwt.catch f (function
      | Exit -> Lwt.return_unit
      | exn -> Lwt.reraise exn)
  in
  Database.connection_ctx Data.database_label
  @@ fun db_ctx ->
  let%lwt () =
    ignore_exit (fun () ->
      Database.query db_ctx (fun connection ->
        Database.with_transaction connection (fun () -> Lwt.fail Exit)))
  in
  let%lwt after_with_transaction = Database.find db_ctx autocommit_request () in
  let%lwt () =
    ignore_exit (fun () -> Database.transaction db_ctx (fun _ -> Lwt.fail Exit))
  in
  let%lwt after_transaction = Database.find db_ctx autocommit_request () in
  Alcotest.(check bool "autocommit after with_transaction" true after_with_transaction);
  Alcotest.(check bool "autocommit after transaction" true after_transaction)
  |> Lwt.return
;;

(* Restarts the tenants with [status] stored for the test tenant. Storing the
   status registers the tenant again, also when [f] fails. *)
let with_restarted_tenant status f =
  let label = Data.database_label in
  Lwt.finalize
    (fun () ->
       let%lwt () = Pool.Tenant.update_status label status in
       let%lwt () = Pool.Tenant.drop label in
       let%lwt loaded = Pool.Tenant.setup () in
       f label loaded)
    (fun () -> Pool.Tenant.update_status label Status.Active)
;;

(* A tenant that was unreachable or had a failed migration at the last start
   must be loaded again: otherwise neither a restart nor [migrate.tenant] ever
   brings it back *)
let check_restart_recovers_tenant _ () =
  let status = Alcotest.testable Status.pp Status.equal in
  let check stored =
    let name = Format.asprintf "%s: %s" (Status.show stored) in
    with_restarted_tenant stored (fun label loaded ->
      Alcotest.(check (list Testable.label) (name "tenant is loaded") [ label ] loaded);
      Alcotest.(
        check (list Testable.label) (name "no jobs run on it") [] (Pool.Tenant.all ()));
      let%lwt () = Pool_database.Tenant.start () in
      Alcotest.(
        check
          (option status)
          (name "startup check activates it")
          (Some Status.Active)
          (Pool.Tenant.find_status_by_label label));
      Alcotest.(
        check (list Testable.label) (name "jobs run again") [ label ] (Pool.Tenant.all ()))
      |> Lwt.return)
  in
  Lwt_list.iter_s check Status.[ MigrationsConnectionIssue; MigrationsFailed ]
;;

(* Set by an admin: a restart must not bring these tenants back *)
let check_restart_keeps_tenant_offline _ () =
  let check stored =
    with_restarted_tenant stored (fun _ loaded ->
      Alcotest.(check (list Testable.label) (Status.show stored) [] loaded) |> Lwt.return)
  in
  Lwt_list.iter_s check Status.[ Disabled; Maintenance ]
;;
