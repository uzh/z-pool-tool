open CCFun

let max_allowed_packet_flag = "--max-allowed-packet="

let create =
  let name = "db.backup" in
  let description =
    "Dump the root database and all tenant databases registered in it (or a single one) \
     into DATABASE_BACKUP_DIR (default: <ROOT_PATH>/backups). Run it before updating."
  in
  let help =
    Format.asprintf
      {|[%s<size>] [<database_label>]

Provide the following optional variables:
        %s<size>      : maximum length of an INSERT statement, e.g. 16M (default: %i bytes)
        <database_label>      : string, only dump this database (root or a tenant)

Example: %s
         %s econ-uzh
         %s %s16M econ-uzh
  |}
      max_allowed_packet_flag
      max_allowed_packet_flag
      Database_backup.Dump.default_max_allowed_packet
      name
      name
      max_allowed_packet_flag
      name
  in
  let select databases label =
    let database_label = Database.label %> Database.Label.value in
    match CCList.find_opt (database_label %> CCString.equal label) databases with
    | Some database -> [ database ]
    | None ->
      failwith
        (Format.asprintf
           "The database %s is not registered (%s)."
           label
           (databases |> CCList.map database_label |> CCString.concat ", "))
  in
  let run max_allowed_packet label =
    let%lwt () = Database.Pool.Root.setup () in
    let%lwt registered = Database.Pool.registered () in
    let databases = CCOption.map_or ~default:registered (select registered) label in
    let%lwt { Database_backup.directory; failed } =
      Database_backup.create ?max_allowed_packet ~version:Version.to_string databases
    in
    match failed with
    | [] ->
      print_endline (Format.asprintf "Database backup written to %s" directory);
      Lwt.return_some ()
    | failed ->
      failed
      |> CCList.iter (fun (label, err) ->
        prerr_endline (Format.asprintf "Backup of '%s' failed: %s" label err));
      exit 1
  in
  let parse_size =
    CCString.chop_prefix ~pre:max_allowed_packet_flag
    %> CCOption.flat_map Database_backup.parse_size
  in
  Sihl.Command.make ~name ~description ~help (fun arguments ->
    let flags, labels = CCList.partition (CCString.prefix ~pre:"-") arguments in
    match CCList.map parse_size flags, labels with
    | [], ([] | [ _ ]) -> run None (CCList.head_opt labels)
    | [ (Some _ as size) ], ([] | [ _ ]) -> run size (CCList.head_opt labels)
    | _ -> Command_utils.failwith_missmatch help)
;;

let cleanup =
  Command_utils.make_no_args
    "db.backup.cleanup"
    "Remove all database dumps created by db.backup."
    (fun () ->
       let directory = Database_backup.directory () in
       let removed = Database_backup.remove_all ~directory () in
       print_endline
         (Format.asprintf "Removed %i database backup(s) from %s" removed directory);
       Lwt.return_some ())
;;
