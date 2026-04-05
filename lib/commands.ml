open Core

let read_blocks file =
  try
    let ic = In_channel.create file in
    let blocks = Parser.parse ic in
    In_channel.close ic;
    blocks
  with e -> failwith (Printf.sprintf "opening %s: %s" file (Exn.to_string e))
;;

let write_blocks file blocks =
  let oc = Out_channel.create file in
  Writer.write oc blocks;
  Out_channel.close oc
;;

(* ---- init ---- *)

let init ~file ~title ~version =
  if Sys_unix.file_exists_exn file
  then failwith ("file already exists: " ^ file);
  let timestamp = Runner.now_rfc3339 () in
  let doc_id = Runner.gen_uuid () in
  let blocks =
    [ Block.Title { title; timestamp; version; doc_id } ]
  in
  write_blocks file blocks
;;

(* ---- note ---- *)

let note ~file ~text =
  let blocks = read_blocks file in
  let blocks = blocks @ [ Block.Commentary { text } ] in
  write_blocks file blocks
;;

(* ---- exec ---- *)

let exec ~file ~lang ~code ~workdir =
  if not (Sys_unix.file_exists_exn file)
  then failwith ("file not found: " ^ file);
  let output, exit_code = Runner.run ~lang ~code ~workdir in
  let blocks = read_blocks file in
  let blocks =
    blocks
    @ [ Block.Code { lang; code; is_image = false }
      ; Block.Output { content = output }
      ]
  in
  write_blocks file blocks;
  output, exit_code
;;

(* ---- image ---- *)

let parse_image_input input =
  let trimmed = String.strip input in
  let trimmed =
    if String.is_prefix trimmed ~prefix:{|\![|} then String.drop_prefix trimmed 1
    else trimmed
  in
  if String.is_prefix trimmed ~prefix:"![" && String.is_suffix trimmed ~suffix:")"
  then begin
    let rest = String.drop_prefix trimmed 2 in
    match String.substr_index rest ~pattern:"](" with
    | None -> trimmed, ""
    | Some cb ->
      let alt = String.prefix rest cb in
      let path = String.drop_prefix rest (cb + 2) in
      let path = String.drop_suffix path 1 in
      path, alt
  end else trimmed, ""
;;

let image ~file ~input ~workdir:_ =
  if not (Sys_unix.file_exists_exn file)
  then failwith ("file not found: " ^ file);
  let img_path, alt_text = parse_image_input input in
  let dest_dir = Filename.dirname file in
  let filename = Runner.copy_image ~src_path:img_path ~dest_dir in
  let blocks = read_blocks file in
  let alt_text =
    if String.is_empty alt_text
    then
      (* Derive alt from filename without extension *)
      Filename.split_extension filename |> fst
    else alt_text
  in
  let blocks =
    blocks
    @ [ Block.Code { lang = "bash"; code = input; is_image = true }
      ; Block.Image_output { alt_text; filename }
      ]
  in
  write_blocks file blocks
;;

(* ---- pop ---- *)

let pop ~file =
  let blocks = read_blocks file in
  if List.is_empty blocks then failwith "document is empty";
  (match blocks with
   | [ Block.Title _ ] -> failwith "nothing to pop: document only contains a title"
   | _ -> ());
  let last = List.last_exn blocks in
  let new_blocks =
    match last with
    | Block.Output _ | Block.Image_output _ ->
      let n = List.length blocks in
      if n >= 2 then List.take blocks (n - 2) else List.take blocks (n - 1)
    | _ -> List.take blocks (List.length blocks - 1)
  in
  write_blocks file new_blocks
;;

(* ---- verify ---- *)

type diff =
  { block_index : int
  ; expected : string
  ; actual : string
  }

let diff_to_string d =
  let header = Printf.sprintf "block %d:" d.block_index in
  let diff =
    Diff_render.render
      ~label_expected:"expected"
      ~label_actual:"actual"
      ~expected:d.expected
      ~actual:d.actual
  in
  match diff with
  | Some rendered -> header ^ "\n" ^ rendered
  | None -> header ^ " (no diff)"
;;

let verify ~file ~output_file ~workdir =
  let blocks = read_blocks file in
  let blocks = Array.of_list blocks in
  let n = Array.length blocks in
  let diffs = ref [] in
  for i = 0 to n - 1 do
    match blocks.(i) with
    | Block.Code { lang; code; is_image = false } ->
      let output, _ = Runner.run ~lang ~code ~workdir in
      if i + 1 < n
      then begin
        match blocks.(i + 1) with
        | Block.Output { content } when not (String.equal content output) ->
          diffs := { block_index = i; expected = content; actual = output } :: !diffs;
          blocks.(i + 1) <- Block.Output { content = output }
        | _ -> ()
      end
    | _ -> ()
  done;
  (match output_file with
   | Some f -> write_blocks f (Array.to_list blocks)
   | None -> ());
  List.rev !diffs
;;

(* ---- extract ---- *)

let shell_quote s =
  if String.is_empty s
  then "''"
  else begin
    let needs_quoting =
      String.exists s ~f:(fun c ->
        match c with
        | ' ' | '\t' | '\n' | '"' | '\'' | '\\' | '|' | '&' | ';' | '(' | ')' | '<'
        | '>' | '$' | '`' | '!' | '{' | '}' | '[' | ']' | '*' | '?' | '#' | '~' ->
          true
        | _ -> false)
    in
    if not needs_quoting
    then s
    else begin
      (* Replace each ' with '\'' then wrap in single quotes *)
      let escaped = String.substr_replace_all s ~pattern:"'" ~with_:"'\\''" in
      "'" ^ escaped ^ "'"
    end
  end
;;

let extract ~file ~target_file =
  let blocks = read_blocks file in
  let target = Option.value target_file ~default:file in
  let qt = shell_quote target in
  List.filter_map blocks ~f:(fun block ->
    match block with
    | Block.Title { title; _ } ->
      Some (Printf.sprintf "showme init %s %s" qt (shell_quote title))
    | Block.Commentary { text } ->
      Some (Printf.sprintf "showme note %s %s" qt (shell_quote text))
    | Block.Code { lang; code; is_image = false } ->
      Some (Printf.sprintf "showme exec %s %s %s" qt lang (shell_quote code))
    | Block.Code { code; is_image = true; _ } ->
      Some (Printf.sprintf "showme image %s %s" qt (shell_quote code))
    | Block.Output _ | Block.Image_output _ -> None)
;;
