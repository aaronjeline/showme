open Core

let count_leading_backticks s =
  let n = String.length s in
  let i = ref 0 in
  while !i < n && Char.equal s.[!i] '`' do
    incr i
  done;
  !i
;;

(* Returns a backtick fence longer than any leading backtick run in content. *)
let fence_for content =
  let max_run =
    String.split_lines content
    |> List.map ~f:count_leading_backticks
    |> List.fold ~init:0 ~f:Int.max
  in
  let n = if max_run >= 3 then max_run + 1 else 3 in
  String.make n '`'
;;

let write_block buf block =
  match block with
  | Block.Title { title; timestamp; version; doc_id } ->
    let dateline =
      if String.is_empty version
      then timestamp
      else timestamp ^ " by Showboat " ^ version
    in
    Buffer.add_string buf (Printf.sprintf "# %s\n\n*%s*\n" title dateline);
    if not (String.is_empty doc_id)
    then
      Buffer.add_string buf (Printf.sprintf "<!-- showboat-id: %s -->\n" doc_id)
  | Block.Commentary { text } ->
    (* Escape any line that starts with ``` so the parser doesn't misread it
       as a code fence.  The parser strips the leading \ on the way back in. *)
    let escaped =
      String.split_lines text
      |> List.map ~f:(fun l ->
        if String.is_prefix l ~prefix:"```" then "\\" ^ l else l)
      |> String.concat ~sep:"\n"
    in
    Buffer.add_string buf (Printf.sprintf "%s\n" escaped)
  | Block.Code { lang; code; is_image } ->
    let lang_str = if is_image then lang ^ " {image}" else lang in
    Buffer.add_string buf (Printf.sprintf "```%s\n%s\n```\n" lang_str code)
  | Block.Output { content } ->
    let fence = fence_for content in
    Buffer.add_string buf (Printf.sprintf "%soutput\n%s%s\n" fence content fence)
  | Block.Image_output { alt_text; filename } ->
    Buffer.add_string buf (Printf.sprintf "![%s](%s)\n" alt_text filename)
;;

let write oc blocks =
  let buf = Buffer.create 1024 in
  List.iteri blocks ~f:(fun i block ->
    if i > 0 then Buffer.add_char buf '\n';
    write_block buf block);
  Out_channel.output_string oc (Buffer.contents buf)
;;

let to_string blocks =
  let buf = Buffer.create 1024 in
  List.iteri blocks ~f:(fun i block ->
    if i > 0 then Buffer.add_char buf '\n';
    write_block buf block);
  Buffer.contents buf
;;
