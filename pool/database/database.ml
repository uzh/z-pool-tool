open CCFun
include Entity
include Service
module Logger = Logger
module Caqti_encoders = Veins.Caqti_encoders
module Migration = Migration
module Error = Database_error

module Repo = struct
  include Repo_entity
  include Repo
end

let log_start label =
  Logs.info (fun m -> m ~tags:(Logger.Tags.create label) "Start database")
;;

(* Connects once to a URL, without registering a database. *)
let test_connection url : (unit, Veins.Error.t) Lwt_result.t =
  Veins.Connection.test (Url.value url |> Veins.Url.create)
;;

module Pool = struct
  include Service.Pool

  let all ?allowed_status ?exclude =
    find_all ?allowed_status ?exclude %> CCList.map Entity.label
  ;;

  let drop label = drop label |> Lwt.return
  let connect = connect %> Lwt.return

  let create_tested label url =
    match%lwt test_connection url with
    | Ok () -> create label url |> Lwt.return_ok
    | Error (_ : Veins.Error.t) ->
      Lwt_result.fail Pool_message.(Error.Invalid Field.DatabaseUrl)
  ;;

  let create_validated_and_tested database_label database_url =
    let open Utils.Lwt_result.Infix in
    let* label = Label.create database_label |> Lwt_result.lift in
    let* url = Url.create database_url |> Lwt_result.lift in
    create_tested label url
  ;;

  let is_root = is_root

  module Root = struct
    let label = root
    let add = database_url %> create label %> add
    let setup = add %> Lwt.return

    let start () =
      log_start label;
      setup ()
    ;;

    let stop () = Lwt.return_unit
  end

  module Tenant = struct
    let drop = drop
    let find = find

    let add database =
      let () = add database in
      label database
    ;;

    let running_status = Status.[ Active; ConnectionIssue; MigrationsPending ]

    let startup_status =
      Status.[ MigrationsConnectionIssue; MigrationsFailed ] @ running_status
    ;;

    let setup () =
      let start_tenant = tap (label %> log_start) %> add in
      let db_ctx = label_ctx root in
      match%lwt Repo.find_all_by_status ~status:startup_status db_ctx with
      | [] ->
        Logs.warn (fun m -> m "%s" Pool_message.Error.(NoTenantsRegistered |> show));
        Lwt.return []
      | tenants -> CCList.map start_tenant tenants |> Lwt.return
    ;;

    let all ?(status = running_status) () =
      find_by_status ~exclude:[ root ] status |> CCList.map Entity.label
    ;;

    let find_status_by_label = find %> CCOption.(of_result %> map Entity.status)

    let find_label_by_url ?allowed_status =
      find_by_url ?allowed_status %> CCResult.map Entity.label
    ;;

    let set_migration_pending = Repo.set_migration_pending

    let start () =
      let%lwt (_ : Label.t list) = setup () in
      Lwt.return_unit
    ;;

    let stop () = Lwt.return_unit

    let reset database_label =
      let open Utils.Lwt_result.Infix in
      let db_ctx = label_ctx root in
      Repo.find db_ctx database_label
      >|> function
      | Ok database -> Pool.reset ~required:false database |> Lwt.return
      | Error _ -> drop database_label
    ;;

    let update_status label status =
      let db_ctx = label_ctx root in
      let%lwt () = Repo.update_status db_ctx label status in
      reset label
    ;;

    let test_connection database_label =
      let open Utils.Lwt_result.Infix in
      let db_ctx = label_ctx root in
      let* database = Repo.find db_ctx database_label in
      match%lwt Db.Pool.test (to_veins_database database) with
      | Ok () -> Lwt.return_ok ()
      | Error (_ : Veins.Error.t) ->
        let%lwt () = update_status (database |> label) Status.ConnectionIssue in
        Lwt_result.fail Pool_message.(Error.SessionTenantNotFound)
    ;;
  end

  let initialize ?(clear = false) () =
    let%lwt () = if clear then Pool.clear () |> Lwt.return else Lwt.return_unit in
    let () = Root.add () in
    let%lwt (_ : Label.t list) = Tenant.setup () in
    Lwt.return_unit
  ;;
end
