open Core

let count_leading_backticks s =
  let n = String.length s in
  let i = ref 0 in
  while !i < n && Char.equal s.[!i] '`' do
    incr i
  done;
  !i
;;

(* Returns Some (alt, filename) if line is a markdown image ref ![alt](filename). *)
let parse_image_ref line =
  match String.substr_index line ~pattern:"![" with
  | None -> None
  | Some start ->
    let rest = String.drop_prefix line (start + 2) in
    (match String.substr_index rest ~pattern:"](" with
     | None -> None
     | Some cb ->
       let alt = String.prefix rest cb in
       let rest2 = String.drop_prefix rest (cb + 2) in
       (match String.substr_index rest2 ~pattern:")" with
        | None -> None
        | Some cp ->
          let filename = String.prefix rest2 cp in
          Some (alt, filename)))
;;

(* Accumulate commentary lines until a fenced block or image output line. *)
let accumulate_commentary arr n i =
  let lines = Queue.create () in
  let stop = ref false in
  while !i < n && not !stop do
    let l = arr.(!i) in
    if String.is_prefix l ~prefix:"```"
    then stop := true
    else if String.is_prefix l ~prefix:"!["
            && Option.is_some (parse_image_ref l)
    then stop := true
    else begin
      (* Unescape lines that were escaped by the writer to protect ``` *)
      let l =
        if String.is_prefix l ~prefix:"\\"
           && String.is_prefix (String.drop_prefix l 1) ~prefix:"```"
        then String.drop_prefix l 1
        else l
      in
      Queue.enqueue lines l;
      incr i
    end
  done;
  Queue.to_list lines
;;

let trim_trailing_blank lines =
  List.rev lines |> List.drop_while ~f:String.is_empty |> List.rev
;;

let parse_lines lines =
  let arr = Array.of_list lines in
  let n = Array.length arr in
  let i = ref 0 in
  let blocks = Queue.create () in
  let skip_separator () =
    if !i < n && String.is_empty arr.(!i) then incr i
  in
  while !i < n do
    let line = arr.(!i) in
    (* Title block: only at the very start *)
    if Queue.is_empty blocks && String.is_prefix line ~prefix:"# "
    then begin
      let title = String.drop_prefix line 2 in
      incr i;
      if !i < n && String.is_empty arr.(!i) then incr i;
      let ts = ref "" and ver = ref "" in
      if !i < n
      then begin
        let tl = arr.(!i) in
        if String.is_prefix tl ~prefix:"*" && String.is_suffix tl ~suffix:"*"
        then begin
          let dateline = String.sub tl ~pos:1 ~len:(String.length tl - 2) in
          (match String.substr_index dateline ~pattern:" by Showboat " with
           | Some idx ->
             ts := String.prefix dateline idx;
             ver :=
               String.drop_prefix dateline (idx + String.length " by Showboat ")
           | None -> ts := dateline);
          incr i
        end
      end;
      let doc_id = ref "" in
      if !i < n
      then begin
        let cl = arr.(!i) in
        let prefix = "<!-- showboat-id: " and suffix = " -->" in
        if String.is_prefix cl ~prefix && String.is_suffix cl ~suffix
        then begin
          doc_id :=
            String.sub
              cl
              ~pos:(String.length prefix)
              ~len:(String.length cl - String.length prefix - String.length suffix);
          incr i
        end
      end;
      Queue.enqueue
        blocks
        (Block.Title { title; timestamp = !ts; version = !ver; doc_id = !doc_id });
      skip_separator ()
    end
    (* Fenced code block *)
    else if String.is_prefix line ~prefix:"```"
    then begin
      let fence_ticks = count_leading_backticks line in
      let closing_fence = String.make fence_ticks '`' in
      let info = String.drop_prefix line fence_ticks in
      incr i;
      if String.equal info "output"
      then begin
        let buf = Buffer.create 64 in
        while !i < n && not (String.equal arr.(!i) closing_fence) do
          Buffer.add_string buf arr.(!i);
          Buffer.add_char buf '\n';
          incr i
        done;
        if !i < n then incr i;
        Queue.enqueue blocks (Block.Output { content = Buffer.contents buf });
        skip_separator ()
      end else begin
        let lang, is_image =
          if String.is_suffix info ~suffix:" {image}"
          then String.drop_suffix info (String.length " {image}"), true
          else info, false
        in
        let code_lines = Queue.create () in
        while !i < n && not (String.equal arr.(!i) closing_fence) do
          Queue.enqueue code_lines arr.(!i);
          incr i
        done;
        if !i < n then incr i;
        let code = Queue.to_list code_lines |> String.concat ~sep:"\n" in
        Queue.enqueue blocks (Block.Code { lang; code; is_image });
        skip_separator ()
      end
    end
    (* Possible image output line *)
    else if String.is_prefix line ~prefix:"!["
    then begin
      match parse_image_ref line with
      | Some (alt_text, filename) ->
        incr i;
        Queue.enqueue blocks (Block.Image_output { alt_text; filename });
        skip_separator ()
      | None ->
        let text_lines = accumulate_commentary arr n i |> trim_trailing_blank in
        if not (List.is_empty text_lines)
        then
          Queue.enqueue
            blocks
            (Block.Commentary { text = String.concat text_lines ~sep:"\n" })
    end
    (* Commentary block *)
    else begin
      let text_lines = accumulate_commentary arr n i |> trim_trailing_blank in
      if not (List.is_empty text_lines)
      then
        Queue.enqueue
          blocks
          (Block.Commentary { text = String.concat text_lines ~sep:"\n" })
    end
  done;
  Queue.to_list blocks
;;

let parse ic = In_channel.input_lines ic |> parse_lines
