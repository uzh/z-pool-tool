(* Labels and versions end up in file names, everything else is replaced *)
let sanitize =
  CCString.map (function
    | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '-' | '_') as c -> c
    | _ -> '_')
;;

let incomplete_suffix = "_incomplete"

let timestamp time =
  let (y, m, d), ((hh, mm, ss), _) = Ptime.to_date_time ~tz_offset_s:0 time in
  Format.asprintf "%04d%02d%02dT%02d%02d%02d" y m d hh mm ss
;;

let name ~version time = Format.asprintf "%s_%s" (timestamp time) (sanitize version)

(* The timestamp is compared as Scanf would accept e.g. single digit fields *)
let is_run name =
  Scanf.sscanf_opt name "%4u%2u%2uT%2u%2u%2u_" (fun y m d hh mm ss ->
    Ptime.of_date_time ((y, m, d), ((hh, mm, ss), 0)))
  |> CCOption.flatten
  |> CCOption.exists (fun time ->
    CCString.prefix ~pre:(Format.asprintf "%s_" (timestamp time)) name)
;;

let all directory =
  if Sys.file_exists directory && Sys.is_directory directory
  then
    Sys.readdir directory
    |> CCArray.to_list
    |> CCList.filter (fun name ->
      is_run name && Sys.is_directory (Filename.concat directory name))
    |> CCList.sort CCString.compare
  else []
;;
