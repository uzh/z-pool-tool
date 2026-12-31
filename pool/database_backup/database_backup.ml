open CCFun
module Run = Run
module Dump = Dump

let src = Dump.src

let directory () =
  let read =
    Sihl.Configuration.read_string %> CCOption.filter (CCString.is_empty %> not)
  in
  match read "DATABASE_BACKUP_DIR", Sihl.Configuration.root_path () with
  | Some directory, _ -> directory
  | None, Some root -> Filename.concat root "backups"
  | None, None -> "backups"
;;

let rec mkdir_p path =
  if not (Sys.file_exists path)
  then (
    mkdir_p (Filename.dirname path);
    Sys.mkdir path 0o700)
;;

let label = Database.label %> Database.Label.value

let parse_size size =
  let open CCOption.Infix in
  let size = size |> CCString.trim |> CCString.lowercase_ascii in
  let* number, suffix = Scanf.sscanf_opt size "%[0-9]%[kmg]%!" CCPair.make in
  let* number = CCInt.of_string number in
  let* factor =
    [ "", 1; "k", 1024; "m", 1024 * 1024; "g", 1024 * 1024 * 1024 ]
    |> CCList.assoc_opt ~eq:CCString.equal suffix
  in
  if number > 0 && number <= max_int / factor then Some (number * factor) else None
;;

let dump
      ?(max_allowed_packet = Dump.default_max_allowed_packet)
      ?(time = Ptime_clock.now ())
      ~directory
      database
  =
  let label = label database in
  let filename = Format.asprintf "%s_%s.sql" (Run.sanitize label) (Run.timestamp time) in
  let file = Filename.concat directory (Format.asprintf "%s.gz" filename) in
  let partial = Format.asprintf "%s.partial" file in
  Logs.info ~src (fun m -> m "Dumping database '%s' to %s" label file);
  let fail error =
    if Sys.file_exists partial then Sys.remove partial;
    Lwt.return_error error
  in
  Lwt.catch
    (fun () ->
       match%lwt
         Gzip.with_file ~time ~filename partial (fun write ->
           Database.with_connection
             database
             (Dump.database ~max_allowed_packet ~label write))
       with
       | Ok () ->
         Sys.rename partial file;
         Lwt.return_ok file
       | Error error -> Caqti_error.show error |> fail)
    (function
      | Failure error -> fail error
      | exn -> Printexc.to_string exn |> fail)
;;

type outcome =
  { directory : string
  ; failed : (string * string) list
  }

let create
      ?max_allowed_packet
      ?(time = Ptime_clock.now ())
      ?(directory = directory ())
      ~version
      databases
  =
  let complete = Filename.concat directory (Run.name ~version time) in
  (* Renamed once all dumps succeeded: a failed or killed run must not count as
     the backup of this version *)
  let incomplete = Format.asprintf "%s%s" complete Run.incomplete_suffix in
  if CCList.exists Sys.file_exists [ complete; incomplete ]
  then
    failwith
      (Format.asprintf "%s was started within the same second, please try again" complete);
  mkdir_p incomplete;
  let%lwt failed =
    Lwt_list.filter_map_s
      (fun database ->
         let label = label database in
         match%lwt dump ?max_allowed_packet ~time ~directory:incomplete database with
         | Ok (_ : string) -> Lwt.return_none
         | Error err ->
           Logs.err ~src (fun m -> m "Dump of database '%s' failed: %s" label err);
           Lwt.return_some (label, err))
      databases
  in
  match failed with
  | [] ->
    Sys.rename incomplete complete;
    Lwt.return { directory = complete; failed }
  | _ -> Lwt.return { directory = incomplete; failed }
;;

let is_dump_file name =
  [ ".sql.gz"; ".sql.gz.partial" ] |> CCList.exists (fun suf -> CCString.suffix ~suf name)
;;

let remove_run directory =
  Sys.readdir directory
  |> CCArray.iter (fun name ->
    if is_dump_file name then Sys.remove (Filename.concat directory name));
  match Sys.readdir directory with
  | [||] ->
    Sys.rmdir directory;
    true
  | _ ->
    Logs.warn ~src (fun m ->
      m "Kept %s: it contains files that were not created by a backup" directory);
    false
;;

let remove_all ?(directory = directory ()) () =
  Run.all directory
  |> CCList.map (Filename.concat directory)
  |> CCList.filter remove_run
  |> CCList.length
;;
