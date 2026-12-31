open CCFun
include Entity

module Repo = struct
  include Repo
  include Repo_entity
end

module Guard = Entity_guard

let log_src = Logs.Src.create "pool_queue.service"

module Logs = (val Logs.src_log log_src : Logs.LOG)

let registered_jobs : AnyJob.t list ref = ref []

let register_jobs jobs =
  registered_jobs := CCList.concat [ !registered_jobs; jobs ];
  Lwt.return_unit
;;

include Repo.MakeColumns (struct
    let name = None
  end)

module HistoryQuery = struct
  let default_query = history_default_query
  let filterable_by = history_filterable_by
  let searchable_by = searchable_by
  let sortable_by = sortable_by
end

let find = Repo.find
let find_by = Repo.find_by
let count_workable = Repo.count_workable
let count_all_workable = Repo.count_all_workable
let count_recently_failed = Repo.count_recently_failed
let find_instances_by_entity = Repo_mapping.find_instances_by_entity
let find_related = Repo_mapping.find_related
let find_last_login_token_sent_at = Repo.find_last_login_token_sent_at

let update_and_return ?history database_label job =
  let%lwt () = Repo.update ?history database_label job in
  Lwt.return job
;;

let handle label = Instance.handle %> update_and_return label
let fail label retry_delay job = Instance.fail retry_delay job %> update_and_return label
let success label = Instance.success %> update_and_return label

let archive instance =
  let open Status in
  match instance.Instance.status with
  | Failed | Succeeded | Cancelled -> Repo.archive instance
  | Pending -> Lwt.return_unit
;;

let dev_dispatch
      ~callback
      ?tags
      { Job.handle; decode; _ }
      ({ Instance.database_label; input; _ } as instance)
  =
  let open Utils.Lwt_result.Infix in
  Logs.info (fun m -> m ?tags "Skipping queue");
  Logs.debug (fun m ->
    m ?tags "Environment is not 'production' and/or var `QUEUE_FORCE_ASYNC` not set");
  Database.connection_ctx database_label
  @@ fun db_ctx ->
  let db_ctx = Database.Any db_ctx in
  match%lwt decode input |> Lwt_result.lift >>= handle db_ctx with
  | Ok () -> callback instance
  | Error msg -> Instance.default_error_handler db_ctx msg instance
;;

let dispatch
      ?(id = Id.create ())
      ?(callback = fun (_ : 'a) -> Lwt.return_unit)
      ?message_template
      ?job_ctx
      ?run_at
      db_ctx
      input
      job
  =
  let tags = Database.Logger.Tags.of_db_ctx db_ctx in
  let config = Sihl.Configuration.read schema in
  let clone_of =
    CCOption.map_or
      ~default:None
      (function
        | Clone id -> Some id
        | Create _ -> None)
      job_ctx
  in
  let instance =
    Job.to_instance
      ~id
      ?message_template
      ?run_at
      ?clone_of
      (Database.label_of_ctx db_ctx)
      input
      job
  in
  if Sihl.Configuration.is_production () || config.force_async
  then (
    Logs.debug (fun m -> m ~tags "Dispatching job %a" JobName.pp (Job.name job));
    let%lwt () = Repo.enqueue db_ctx instance in
    let%lwt () =
      CCOption.map_or
        ~default:Lwt.return_unit
        (function
          | Clone (_ : Id.t) -> Repo_mapping.duplicate_for_new_job db_ctx instance
          | Create history_items ->
            Lwt_list.iter_s
              (Entity_mapping.create instance %> Repo_mapping.insert db_ctx)
              history_items)
        job_ctx
    in
    callback instance)
  else dev_dispatch ~callback ~tags job instance
;;

let dispatch_all ?(callback = fun (_ : 'a) -> Lwt.return_unit) ?run_at db_ctx inputs job =
  let tags = Database.Logger.Tags.of_db_ctx db_ctx in
  let config = Sihl.Configuration.read schema in
  let instances, create, clone =
    CCList.fold_left
      (fun (init_instances, init_create, init_clone)
        (id, input, message_template, job_ctx) ->
         let clone_of =
           match job_ctx with
           | Create _ -> None
           | Clone id -> Some id
         in
         let instance =
           Job.to_instance
             ~id
             ?message_template
             ?run_at
             ?clone_of
             (Database.label_of_ctx db_ctx)
             input
             job
         in
         match job_ctx with
         | Create uuids ->
           ( CCList.cons' init_instances instance
           , init_create @ CCList.map (Entity_mapping.create instance) uuids
           , init_clone )
         | Clone _ ->
           ( CCList.cons' init_instances instance
           , init_create
           , CCList.cons' init_clone instance ))
      ([], [], [])
      inputs
  in
  if Sihl.Configuration.is_production () || config.force_async
  then (
    let%lwt () = Repo.enqueue_all db_ctx instances in
    let%lwt () = Repo_mapping.insert_all db_ctx create in
    let%lwt () = Lwt_list.iter_s (Repo_mapping.duplicate_for_new_job db_ctx) clone in
    Lwt_list.iter_s callback instances)
  else Lwt_list.iter_s (dev_dispatch ~callback ~tags job) instances
;;

let run_job
      ?tags
      { AnyJob.handle; failed; _ }
      ({ Instance.id; database_label; input; _ } as instance)
  =
  let tags =
    let open Database.Logger.Tags in
    CCOption.map_or ~default:(create database_label) (add database_label) tags
  in
  let log_reraise message exn =
    let () =
      match[@warning "-4"] exn with
      | Lwt.Canceled -> ()
      | exn -> Logs.err (fun m -> m ~tags "%s:\n'%s'" message (Printexc.to_string exn))
    in
    Lwt.reraise exn
  in
  Database.connection_ctx database_label
  @@ fun db_ctx ->
  let db_ctx = Database.Any db_ctx in
  let%lwt result =
    Lwt.catch
      (fun () -> handle ~id db_ctx input)
      (log_reraise
         "Exception caught while running job, this is a bug in your job handler. Don't \
          throw exceptions there, use CCResult.t instead.")
  in
  match result with
  | Error msg ->
    Lwt.catch
      (fun () ->
         let%lwt () = failed db_ctx msg instance in
         Lwt.return_error msg)
      (log_reraise
         "Exception caught while cleaning up job, this is a bug in your job failure \
          handler, make sure to not throw exceptions there.")
  | Ok () ->
    Logs.debug (fun m -> m "Successfully ran instance: %s" (Id.show id));
    Lwt.return_ok ()
;;

(* Read once: the polling schedules run every second per database and job, and
   [Sihl.Configuration.read] re-reads the whole environment on each call. *)
let worker_config = lazy (Sihl.Configuration.read schema)

let work_job job instance =
  let database_label = Instance.database_label instance in
  let tags = Database.Logger.Tags.create database_label in
  Database.connection_ctx database_label
  @@ fun db_ctx ->
  if Instance.should_run ~is_polled:true instance
  then (
    let fail = fail db_ctx (AnyJob.retry_delay job) instance in
    let cancel = Instance.cancelled %> update_and_return db_ctx in
    let%lwt instance =
      Lwt.catch
        (fun () ->
           let%lwt instance = handle db_ctx instance in
           let { job_timeout; _ } = Lazy.force worker_config in
           match%lwt[@warning "-4"]
             Lwt_unix.with_timeout (float_of_int job_timeout) (fun () ->
               run_job ~tags job instance)
           with
           | Error (Pool_message.Error.SmtpRecipientNotFound _ as msg) ->
             (* Recipient does not exist — cancelling immediately without retrying *)
             let%lwt () = (AnyJob.failed job) (Database.Any db_ctx) msg instance in
             cancel instance
           | Error msg -> fail msg
           | Ok () -> success db_ctx instance)
        (Printexc.to_string %> Pool_message.Error.nothandled %> fail)
    in
    let%lwt () = archive instance in
    Notifier.job_reporter instance)
  else (
    Logs.debug (fun m ->
      m ~tags "Instance shouldn't run: %s" (instance |> Instance.id |> Id.show));
    Lwt.return_unit)
;;

let work_queue (job : AnyJob.t) (db_ctx : _ Database.ctx) =
  let tags = Database.Logger.Tags.of_db_ctx db_ctx in
  let msg_prefix = [%string "Queue %{JobName.show job.AnyJob.name}"] in
  let config = Lazy.force worker_config in
  match%lwt Repo.count_workable job.AnyJob.name db_ctx with
  | Error msg ->
    let msg = Pool_message.Error.show msg in
    Logs.debug (fun m -> m ~tags "%s failed: %s" msg_prefix msg);
    Lwt.return_unit
  | Ok 0 ->
    Logs.debug (fun m -> m ~tags "%s: Nothing pending" msg_prefix);
    Lwt.return_unit
  | Ok count ->
    Logs.debug (fun m -> m ~tags "%s count: %d" msg_prefix count);
    let%lwt instances = Repo.poll_n_workable db_ctx config.batch_size job.AnyJob.name in
    (* Isolate failures per instance: a raising [work_job] (e.g. connection
       drop while persisting the result) must not abort the remaining batch. *)
    let work_job instance =
      Lwt.catch
        (fun () -> work_job job instance)
        (fun exn ->
           Logs.err (fun m ->
             m
               ~tags
               "%s: Working instance '%s' failed: %s"
               msg_prefix
               (instance |> Instance.id |> Id.show)
               (Printexc.to_string exn));
           Lwt.return_unit)
    in
    (* Not awaited, so a slow batch doesn't hold back polling. [work_job] aborts
       each job after QUEUE_JOB_TIMEOUT and does cleanup (fail, archive, notify),
       and [stale_after] keeps the stale reset from releasing jobs of a running batch. *)
    let () = Lwt.async (fun () -> Lwt_list.iter_s work_job instances) in
    Lwt.return_unit
;;

let create_schedule (database_label, (job : AnyJob.t)) : Schedule.t =
  let open Schedule in
  let interval = Every (Ptime.Span.of_int_s 1 |> ScheduledTimeSpan.of_span) in
  let periodic_fcn () =
    Database.connection_ctx database_label
    @@ fun db_ctx ->
    let tags = Database.Logger.Tags.of_db_ctx db_ctx in
    Logs.debug (fun m ->
      m
        ~tags
        "Running queue (JobName: %s) for databases: %s"
        ([%show: JobName.t] job.AnyJob.name)
        ([%show: Database.Label.t] database_label));
    work_queue job db_ctx
  in
  create
    [%string
      "queue [%{Database.Label.value database_label}]: %{JobName.show job.AnyJob.name}"]
    interval
    (Some database_label)
    periodic_fcn
;;

let start () =
  let tags = Database.Logger.Tags.create Database.Pool.Root.label in
  let archive_and_reset db_ctx =
    let%lwt () = Repo.cancel_undeliverable_email_jobs db_ctx in
    let%lwt () = Repo.archive_all_processed db_ctx in
    Repo.reset_pending_jobs db_ctx
  in
  let handle fcn database_label =
    try%lwt Database.connection_ctx database_label fcn with
    | exn ->
      Logs.warn (fun m ->
        m
          "Could not archive and reset jobs for database %s: %s"
          (Database.Label.show database_label)
          (Printexc.to_string exn));
      Lwt.return_unit
  in
  match !registered_jobs with
  | [] ->
    Logs.warn (fun m -> m ~tags "No jobs registered");
    Lwt.return_unit
  | jobs ->
    (* Also the tenants that aren't ready yet: a schedule skips its runs until its
       database is, so their jobs run once they are recovered. *)
    let database_labels = Database.Pool.Tenant.(all ~status:startup_status ()) in
    let executes_on_root =
      CCList.exists (fun { AnyJob.execute_on_root; _ } -> execute_on_root) jobs
    in
    let with_root labels =
      if executes_on_root then Database.Pool.Root.label :: labels else labels
    in
    let all_database_labels = with_root database_labels in
    Logs.info (fun m ->
      m
        ~tags
        "Start queue for databases: %s"
        ([%show: Database.Label.t list] all_database_labels));
    let%lwt () =
      Database.Pool.Tenant.all ()
      |> with_root
      |> Lwt_list.iter_s (handle archive_and_reset)
    in
    let jobs_per_database =
      let open CCList in
      fold_left
        (fun jobs_per_db job ->
           let database_labels =
             match job.AnyJob.execute_on_root with
             | false -> database_labels
             | true -> Database.Pool.Root.label :: database_labels
           in
           fold_left (fun acc label -> acc @ [ label, job ]) [] database_labels
           |> append jobs_per_db)
        []
        jobs
    in
    let%lwt () =
      jobs_per_database
      |> Lwt_list.iter_s (fun ((database_label, _) as job) ->
        let tags = Database.Logger.Tags.create database_label in
        create_schedule job |> Schedule.add_and_start ~tags)
    in
    (* Release jobs that were polled but never completed, e.g. because the
       database connection dropped while they were being processed. *)
    let stale_after = Lazy.force worker_config |> stale_after in
    Logs.info (fun m -> m ~tags "Reset stale jobs polled more than %ds ago" stale_after);
    all_database_labels
    |> Lwt_list.iter_s (fun database_label ->
      let tags = Database.Logger.Tags.create database_label in
      let interval =
        Schedule.(Every (Ptime.Span.of_int_s (5 * 60) |> ScheduledTimeSpan.of_span))
      in
      Schedule.create
        [%string "queue [%{Database.Label.value database_label}]: reset stale jobs"]
        interval
        (Some database_label)
        (fun () ->
           Database.connection_ctx database_label
           @@ fun db_ctx -> Repo.reset_stale_pending_jobs db_ctx stale_after)
      |> Schedule.add_and_start ~tags)
;;

let stop () =
  registered_jobs := [];
  Lwt.return_unit
;;

type kind =
  | Service
  | Worker

let lifecycle_service =
  Sihl.Container.create_lifecycle
    "Multitenant Queue"
    ~implementation_name:"service"
    ~dependencies:(fun () ->
      [ Pool_canary.lifecycle; Pool_database.lifecycle; Schedule.lifecycle ])
    ~stop
;;

let lifecycle_worker =
  Sihl.Container.create_lifecycle
    "Multitenant Queue"
    ~implementation_name:"worker"
    ~dependencies:(fun () ->
      [ Pool_canary.lifecycle; Pool_database.lifecycle; Schedule.lifecycle ])
    ~start
    ~stop
;;

let register ?(kind = Service) ?(jobs = []) () =
  registered_jobs := !registered_jobs @ jobs;
  let configuration = Sihl.Configuration.make () in
  Sihl.Container.Service.create
    ~configuration
    (match kind with
     | Service -> lifecycle_service
     | Worker -> lifecycle_worker)
;;
