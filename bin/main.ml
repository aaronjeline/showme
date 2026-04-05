open Core
open Command.Let_syntax

let version = "dev"

let die fmt = Printf.ksprintf (fun s -> eprintf "%s\n" s; exit 1) fmt

let init_cmd =
  Command.basic
    ~summary:"Create a new demo document"
    (let%map_open
       file = anon ("file" %: string)
     and title = anon ("title" %: string) in
     fun () ->
       (try Commands.init ~file ~title ~version with
        | Failure msg -> die "error: %s" msg
        | e -> die "error: %s" (Exn.to_string e)))
;;

let note_cmd =
  Command.basic
    ~summary:"Append commentary to a document"
    (let%map_open
       file = anon ("file" %: string)
     and text = anon (maybe ("text" %: string)) in
     fun () ->
       let text =
         match text with
         | Some t -> t
         | None -> In_channel.input_all In_channel.stdin
       in
       (try Commands.note ~file ~text with
        | Failure msg -> die "error: %s" msg
        | e -> die "error: %s" (Exn.to_string e)))
;;

let exec_cmd =
  Command.basic
    ~summary:"Run code and capture output, appending both to the document"
    (let%map_open
       file = anon ("file" %: string)
     and lang = anon ("lang" %: string)
     and code = anon (maybe ("code" %: string))
     and workdir =
       flag "--workdir" (optional string) ~doc:"DIR Working directory for code execution"
     in
     fun () ->
       let code =
         match code with
         | Some c -> c
         | None -> In_channel.input_all In_channel.stdin
       in
       (try
          let output, exit_code = Commands.exec ~file ~lang ~code ~workdir in
          print_string output;
          if exit_code <> 0 then exit exit_code
        with
        | Failure msg -> die "error: %s" msg
        | e -> die "error: %s" (Exn.to_string e)))
;;

let image_cmd =
  Command.basic
    ~summary:"Copy an image into the document"
    (let%map_open
       file = anon ("file" %: string)
     and input = anon (maybe ("path-or-ref" %: string))
     and workdir =
       flag "--workdir" (optional string) ~doc:"DIR Working directory (unused for copy)"
     in
     fun () ->
       let input =
         match input with
         | Some s -> s
         | None -> In_channel.input_all In_channel.stdin
       in
       (try Commands.image ~file ~input ~workdir with
        | Failure msg -> die "error: %s" msg
        | e -> die "error: %s" (Exn.to_string e)))
;;

let pop_cmd =
  Command.basic
    ~summary:"Remove the most recent entry from a document"
    (let%map_open file = anon ("file" %: string) in
     fun () ->
       (try Commands.pop ~file with
        | Failure msg -> die "error: %s" msg
        | e -> die "error: %s" (Exn.to_string e)))
;;

let verify_cmd =
  Command.basic
    ~summary:"Re-run all code blocks and diff against recorded output"
    (let%map_open
       file = anon ("file" %: string)
     and output_file =
       flag "--output" (optional string) ~doc:"FILE Write updated document here"
     and workdir =
       flag "--workdir" (optional string) ~doc:"DIR Working directory for code execution"
     in
     fun () ->
       (try
          let diffs = Commands.verify ~file ~output_file ~workdir in
          if not (List.is_empty diffs)
          then begin
            List.iter diffs ~f:(fun d -> print_endline (Commands.diff_to_string d));
            exit 1
          end
        with
        | Failure msg -> die "error: %s" msg
        | e -> die "error: %s" (Exn.to_string e)))
;;

let extract_cmd =
  Command.basic
    ~summary:"Emit CLI commands to recreate the document"
    (let%map_open
       file = anon ("file" %: string)
     and target_file =
       flag "--filename" (optional string) ~doc:"NAME Substitute filename in output"
     in
     fun () ->
       (try
          let cmds = Commands.extract ~file ~target_file in
          List.iter cmds ~f:print_endline
        with
        | Failure msg -> die "error: %s" msg
        | e -> die "error: %s" (Exn.to_string e)))
;;

let () =
  Command_unix.run
    ~version
    (Command.group
       ~summary:
         "showme - Create executable demo documents that show and prove an agent's work."
       [ "init", init_cmd
       ; "note", note_cmd
       ; "exec", exec_cmd
       ; "image", image_cmd
       ; "pop", pop_cmd
       ; "verify", verify_cmd
       ; "extract", extract_cmd
       ])
;;
