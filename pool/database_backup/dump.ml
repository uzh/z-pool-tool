open CCFun
open Caqti_request.Infix
open Lwt_result.Syntax

let src = Logs.Src.create "database.backup"

type column =
  { name : string
  ; data_type : string
  ; primary_key : bool
  }

(* An INSERT is finished before it would exceed max_allowed_packet, a
   larger row gets a statement of its own. The default is the default
   --net-buffer-length of mariadb-dump (and thus TablePlus). *)
let default_max_allowed_packet = (1024 * 1024) - 1025

(* The driver buffers complete results, so instead of streaming rows like
   mariadb-dump --quick, tables are read in pages of about this size *)
let page_bytes = 16 * 1024 * 1024
let first_page_size = 100
let max_page_size = 10_000

let page_size ~row_bytes =
  page_bytes / CCInt.max 1 row_bytes |> CCInt.max 1 |> CCInt.min max_page_size
;;

let identifier name = Format.asprintf "`%s`" (CCString.replace ~sub:"`" ~by:"``" name)
let identifiers = CCList.map (fun { name; _ } -> identifier name) %> CCString.concat ", "

let has_type suffixes { data_type; _ } =
  CCList.exists (fun suf -> CCString.suffix ~suf data_type) suffixes
;;

(* (var)binary, all blobs and all spatial types *)
let is_binary =
  has_type
    [ "binary"; "blob"; "geometry"; "point"; "linestring"; "polygon"; "collection" ]
;;

(* All integers, (var)binary and (var)char: their literals compare in the order of
   the primary key (e.g. enums are ordered by index, but compared by name) *)
let is_pageable = has_type [ "int"; "binary"; "char" ]

(* The server renders every value as an SQL literal: binary data as hex,
   everything else with QUOTE (which yields NULL for NULL). Newlines are
   escaped, so each INSERT stays on a single line. *)
let literal ({ name; data_type; _ } as column) =
  let name = identifier name in
  if CCString.equal data_type "bit"
  then [%string "IFNULL(CAST(%{name} + 0 AS CHAR), 'NULL')"]
  else if is_binary column
  then [%string {sql|IF(%{name} IS NULL, 'NULL', CONCAT('X''', HEX(%{name}), ''''))|sql}]
  else [%string {sql|REPLACE(REPLACE(QUOTE(%{name}), '\n', '\\n'), '\r', '\\r')|sql}]
;;

(* The snapshot of the dump requires REPEATABLE READ, whatever the server's
   default is *)
let session_requests =
  [ "SET NAMES utf8mb4"
  ; "SET time_zone = '+00:00'"
  ; "SET SESSION TRANSACTION ISOLATION LEVEL REPEATABLE READ"
  ]
  |> CCList.map Caqti_type.(unit ->. unit)
;;

let database_request = {sql| SELECT DATABASE() |sql} |> Caqti_type.(unit ->! string)

(* The average row length is an estimate of the storage engine *)
let tables_request =
  {sql|
      SELECT TABLE_NAME, CAST(IFNULL(AVG_ROW_LENGTH, 0) AS SIGNED)
      FROM information_schema.TABLES
      WHERE TABLE_SCHEMA = DATABASE() AND TABLE_TYPE = 'BASE TABLE'
      ORDER BY TABLE_NAME
    |sql}
  |> Caqti_type.(unit ->* t2 string int)
;;

(* Generated columns are recomputed on restore and can't be inserted *)
let columns_request =
  {sql|
      SELECT COLUMN_NAME, DATA_TYPE, COLUMN_KEY
      FROM information_schema.COLUMNS
      WHERE TABLE_SCHEMA = DATABASE() AND TABLE_NAME = ? AND IS_GENERATED = 'NEVER'
      ORDER BY ORDINAL_POSITION
    |sql}
  |> Caqti_type.(string ->* t3 string string string)
;;

let create_table_request table =
  [%string "SHOW CREATE TABLE %{identifier table}"]
  |> Caqti_type.(unit ->! t2 string string) ~oneshot:true
;;

(* CONCAT is NULL if any value is. That only happens if a value is longer than
   the server's max_allowed_packet, where string functions return NULL.
   CONCAT_WS would leave out such a value and corrupt the row. *)
let row_sql columns =
  let values = columns |> CCList.map literal |> CCString.concat ", ',', " in
  [%string "CONCAT('(', %{values}, ')')"]
;;

(* Sent verbatim: Caqti's query parser doesn't know the backslash escapes of
   the literals *)
let rows_request sql =
  Caqti_type.(unit -->* t2 (option string) string) ~oneshot:true (fun _ ->
    Caqti_query.L sql)
;;

(* Rows following a row, given the literals of its key. Unlike OFFSET, the server
   finds them by the index instead of reading all previous rows again. *)
let rec following = function
  | [] -> "FALSE"
  | ({ name; _ }, value) :: rest ->
    let key = identifier name in
    [%string "(%{key} > %{value} OR (%{key} = %{value} AND %{following rest}))"]
;;

(* A page of rows, each with the literals of its key separated by newlines
   (literals contain none). Without a key, all rows are on a single page. *)
let page_sql ~table ~columns ~keys ~size cursor =
  let rows = row_sql columns in
  let table = identifier table in
  match keys with
  | [] -> [%string "SELECT %{rows}, '' FROM %{table}"]
  | keys ->
    let literals = CCList.map literal keys |> CCString.concat ", " in
    let where =
      cursor
      |> CCOption.map_or
           ~default:"TRUE"
           (CCString.split_on_char '\n' %> CCList.combine keys %> following)
    in
    [%string
      {sql|SELECT %{rows}, CONCAT_WS('\n', %{literals}) FROM %{table}
        WHERE %{where} ORDER BY %{identifiers keys} LIMIT %{size#Int}|sql}]
;;

let header ~label ~database =
  [%string
    {sql|-- Database dump of '%{label}' (database %{database})
SET NAMES utf8mb4;
SET time_zone = '+00:00';
SET FOREIGN_KEY_CHECKS = 0;
SET UNIQUE_CHECKS = 0;
SET SQL_MODE = 'NO_AUTO_VALUE_ON_ZERO';
|sql}]
;;

let footer = "\nSET FOREIGN_KEY_CHECKS = 1;\nSET UNIQUE_CHECKS = 1;\n"

let iter_ok fcn =
  Lwt_list.fold_left_s
    (fun result item ->
       match result with
       | Ok () -> fcn item
       | Error _ -> Lwt.return result)
    (Ok ())
;;

(* Combines rows to INSERT statements of at most [max_allowed_packet] bytes *)
let insert_writer ~max_allowed_packet ~table ~columns write =
  let insert =
    [%string "INSERT INTO %{identifier table} (%{identifiers columns}) VALUES "]
  in
  let length = ref 0 in
  let oversized = ref 0 in
  let end_statement () =
    if !length > 0 then write ";\n";
    length := 0
  in
  let add row =
    let row_length = CCString.length row in
    if CCString.length insert + row_length > max_allowed_packet then incr oversized;
    if !length + 1 + row_length > max_allowed_packet then end_statement ();
    let separator = if !length = 0 then insert else "," in
    write separator;
    write row;
    length := !length + CCString.length separator + row_length
  in
  let finish () =
    end_statement ();
    if !oversized > 0
    then
      Logs.warn ~src (fun m ->
        m
          "%i row(s) of %s exceed max_allowed_packet (%i bytes): restoring them requires \
           a larger max_allowed_packet"
          !oversized
          table
          max_allowed_packet)
  in
  add, finish
;;

let table
      ~max_allowed_packet
      (module Connection : Caqti_lwt.CONNECTION)
      write
      (table, average_row_bytes)
  =
  let* (_ : string), create = Connection.find (create_table_request table) () in
  let* columns = Connection.collect_list columns_request table in
  let columns =
    CCList.map
      (fun (name, data_type, key) ->
         { name; data_type; primary_key = CCString.equal key "PRI" })
      columns
  in
  write [%string "\nDROP TABLE IF EXISTS %{identifier table};\n%{create};\n"];
  let add, finish = insert_writer ~max_allowed_packet ~table ~columns write in
  let keys = CCList.filter (fun { primary_key; _ } -> primary_key) columns in
  let keys = if CCList.for_all is_pageable keys then keys else [] in
  let add_row bytes = function
    | Some row, (_ : string) ->
      add row;
      bytes + CCString.length row
    | None, _ ->
      failwith
        [%string
          "A row of %{table} is longer than the server's max_allowed_packet and can't be \
           dumped"]
  in
  (* Pages keep the memory usage bounded. They are sized by the rows just read, but
     never larger than the average row of the table allows: wide rows (e.g. files)
     may follow narrow ones. Dumped as hex, binary data doubles. *)
  let average_row_bytes = 2 * average_row_bytes in
  let rec pages ~size cursor =
    let request = page_sql ~table ~columns ~keys ~size cursor |> rows_request in
    let* rows = Connection.collect_list request () in
    let bytes = CCList.fold_left add_row 0 rows in
    match keys, CCList.last_opt rows with
    | _ :: _, Some (_, cursor) when CCList.length rows = size ->
      let row_bytes = CCInt.max average_row_bytes (bytes / size) in
      pages ~size:(page_size ~row_bytes) (Some cursor)
    | _ -> finish () |> Lwt.return_ok
  in
  let size = CCInt.min first_page_size (page_size ~row_bytes:average_row_bytes) in
  if CCList.is_empty columns then Lwt.return_ok () else pages ~size None
;;

(* All reads happen in one REPEATABLE READ transaction, so the dump is a
   consistent snapshot even while the application keeps writing. Closing the
   connection ends it. *)
let database
      ~max_allowed_packet
      ~label
      write
      ((module Connection : Caqti_lwt.CONNECTION) as connection)
  =
  let* () = iter_ok (flip Connection.exec ()) session_requests in
  let* () = Connection.start () in
  let* database = Connection.find database_request () in
  write (header ~label ~database);
  let* tables = Connection.collect_list tables_request () in
  let+ () = iter_ok (table ~max_allowed_packet connection write) tables in
  write footer
;;
