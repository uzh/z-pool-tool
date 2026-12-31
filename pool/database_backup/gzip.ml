let chunk_size = 0x10000

(* Passes a function to [fcn] that compresses strings into the file [path]
   (readable by the owner only), so no uncompressed data gets written to disk *)
let with_file ~time ~filename path fcn =
  let output = open_out_gen [ Open_wronly; Open_creat; Open_trunc ] 0o600 path in
  let encoder =
    Gz.Def.encoder
      `Manual
      (`Channel output)
      ~filename
      ~mtime:(Ptime.to_float_s time |> Int32.of_float)
      Gz.Unix
      ~q:(De.Queue.create 0x4000)
      ~w:(De.Lz77.make_window ~bits:15)
      ~level:6
    |> ref
  in
  let chunk = Lwt_bytes.create chunk_size in
  let used = ref 0 in
  let rec encode () =
    match Gz.Def.encode !encoder with
    | `Await next | `End next -> encoder := next
    | `Flush next ->
      encoder := next;
      encode ()
  in
  (* An empty chunk ends the stream *)
  let compress_chunk () =
    encoder := Gz.Def.src !encoder chunk 0 !used;
    used := 0;
    encode ()
  in
  let rec write offset string =
    let length = min (CCString.length string - offset) (chunk_size - !used) in
    if length > 0
    then (
      Lwt_bytes.blit_from_string string offset chunk !used length;
      used := !used + length;
      if !used = chunk_size then compress_chunk ();
      write (offset + length) string)
  in
  Lwt.finalize
    (fun () ->
       let%lwt result = fcn (write 0) in
       if !used > 0 then compress_chunk ();
       compress_chunk ();
       Lwt.return result)
    (fun () -> close_out output |> Lwt.return)
;;
