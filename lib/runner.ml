open Core
open Core_unix

(* Run [lang -c code] with combined stdout+stderr captured.
   Returns (output, exit_code).
   Non-zero exit codes are not errors; output is still captured. *)
let run ~lang ~code ~workdir =
  let pipe_read, pipe_write = Core_unix.pipe ~close_on_exec:false () in
  let proc =
    Core_unix.create_process_with_fds
      ?working_dir:workdir
      ~prog:lang
      ~args:[ "-c"; code ]
      ~stdin:(Fd_spec.Use_this Core_unix.stdin)
      ~stdout:(Fd_spec.Use_this pipe_write)
      ~stderr:(Fd_spec.Use_this pipe_write)
      ()
  in
  Core_unix.close pipe_write;
  let ic = Core_unix.in_channel_of_descr pipe_read in
  let output = In_channel.input_all ic in
  In_channel.close ic;
  let exit_status = Core_unix.waitpid proc.pid in
  let exit_code =
    match exit_status with
    | Ok () -> 0
    | Error (`Exit_non_zero n) -> n
    | Error (`Signal _) -> 1
  in
  output, exit_code
;;

(* Generate a UUID v4 using /dev/urandom. *)
let gen_uuid () =
  let ic = In_channel.create "/dev/urandom" in
  let buf = Bytes.create 16 in
  In_channel.really_input_exn ic ~buf ~pos:0 ~len:16;
  In_channel.close ic;
  Bytes.set
    buf
    6
    (Char.of_int_exn ((Char.to_int (Bytes.get buf 6) land 0x0f) lor 0x40));
  Bytes.set
    buf
    8
    (Char.of_int_exn ((Char.to_int (Bytes.get buf 8) land 0x3f) lor 0x80));
  let hex i = Printf.sprintf "%02x" (Char.to_int (Bytes.get buf i)) in
  Printf.sprintf
    "%s%s%s%s-%s%s-%s%s-%s%s-%s%s%s%s%s%s"
    (hex 0)
    (hex 1)
    (hex 2)
    (hex 3)
    (hex 4)
    (hex 5)
    (hex 6)
    (hex 7)
    (hex 8)
    (hex 9)
    (hex 10)
    (hex 11)
    (hex 12)
    (hex 13)
    (hex 14)
    (hex 15)
;;

(* Current UTC timestamp in RFC3339 format. *)
let now_rfc3339 () =
  let t = Core_unix.gettimeofday () in
  let tm = Core_unix.gmtime t in
  Printf.sprintf
    "%04d-%02d-%02dT%02d:%02d:%02dZ"
    (tm.tm_year + 1900)
    (tm.tm_mon + 1)
    tm.tm_mday
    tm.tm_hour
    tm.tm_min
    tm.tm_sec
;;

(* Today's date in YYYY-MM-DD format (UTC). *)
let today_date () =
  let t = Core_unix.gettimeofday () in
  let tm = Core_unix.gmtime t in
  Printf.sprintf "%04d-%02d-%02d" (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday
;;

let valid_image_exts = [ ".png"; ".jpg"; ".jpeg"; ".gif"; ".svg" ]

(* Copy an image file to dest_dir with a <uuid_prefix>-<date>.<ext> filename.
   Returns the new filename (not the full path). *)
let copy_image ~src_path ~dest_dir =
  let stat =
    try Core_unix.stat src_path with
    | Unix_error (ENOENT, _, _) -> failwith ("image file not found: " ^ src_path)
    | Unix_error (e, _, _) ->
      failwith ("cannot stat image: " ^ Core_unix.Error.message e)
  in
  if phys_equal stat.st_kind S_DIR
  then failwith ("image path is a directory: " ^ src_path);
  let _, ext_opt = Filename.split_extension src_path in
  let ext =
    match ext_opt with
    | None -> ""
    | Some e -> "." ^ String.lowercase e
  in
  if not (List.mem valid_image_exts ext ~equal:String.equal)
  then failwith ("unrecognized image format: " ^ ext);
  let uuid_prefix = String.prefix (gen_uuid ()) 8 in
  let date = today_date () in
  let new_filename = Printf.sprintf "%s-%s%s" uuid_prefix date ext in
  let dst_path = Filename.concat dest_dir new_filename in
  let content = In_channel.read_all src_path in
  Out_channel.write_all dst_path ~data:content;
  new_filename
;;
