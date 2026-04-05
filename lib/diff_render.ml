open Core

(* ANSI escape codes *)
let red s = "\027[31m" ^ s ^ "\027[0m"
let green s = "\027[32m" ^ s ^ "\027[0m"
let cyan s = "\027[36m" ^ s ^ "\027[0m"
let bold s = "\027[1m" ^ s ^ "\027[0m"

type edit =
  | Keep of string
  | Delete of string
  | Insert of string

(* Compute an edit script via LCS. *)
let compute_edits expected actual =
  let m = Array.length expected and n = Array.length actual in
  let dp = Array.make_matrix ~dimx:(m + 1) ~dimy:(n + 1) 0 in
  for i = 1 to m do
    for j = 1 to n do
      if String.equal expected.(i - 1) actual.(j - 1)
      then dp.(i).(j) <- dp.(i - 1).(j - 1) + 1
      else dp.(i).(j) <- max dp.(i - 1).(j) dp.(i).(j - 1)
    done
  done;
  let edits = ref [] in
  let i = ref m and j = ref n in
  while !i > 0 || !j > 0 do
    if !i > 0 && !j > 0 && String.equal expected.(!i - 1) actual.(!j - 1)
    then begin
      edits := Keep expected.(!i - 1) :: !edits;
      decr i;
      decr j
    end else if !j > 0
                && (!i = 0 || dp.(!i).(!j - 1) >= dp.(!i - 1).(!j))
    then begin
      edits := Insert actual.(!j - 1) :: !edits;
      decr j
    end else begin
      edits := Delete expected.(!i - 1) :: !edits;
      decr i
    end
  done;
  !edits
;;

let context_lines = 3

(* Group edits into hunks: sequences of changes with up to [context_lines]
   lines of surrounding context. *)
type hunk = edit list

let edits_to_hunks edits =
  let arr = Array.of_list edits in
  let n = Array.length arr in
  (* Find indices of changed edits *)
  let is_change = function
    | Keep _ -> false
    | Delete _ | Insert _ -> true
  in
  (* Build hunk ranges: [start, end) with context padding *)
  let ranges = ref [] in
  let i = ref 0 in
  while !i < n do
    if is_change arr.(!i)
    then begin
      let start = max 0 (!i - context_lines) in
      (* Extend end to cover all changes in this group + context *)
      let last_change = ref !i in
      let j = ref (!i + 1) in
      while !j < n
            && (is_change arr.(!j)
                || (!j - !last_change <= context_lines && is_change arr.(!last_change)))
      do
        if is_change arr.(!j) then last_change := !j;
        incr j
      done;
      let stop = min n (!last_change + context_lines + 1) in
      ranges := (start, stop) :: !ranges;
      i := stop
    end else incr i
  done;
  List.rev_map !ranges ~f:(fun (start, stop) ->
    Array.sub arr ~pos:start ~len:(stop - start) |> Array.to_list)
;;

(* Render a single hunk header and its lines. *)
let render_hunk hunk =
  let lines =
    List.map hunk ~f:(function
      | Keep s -> "  " ^ s
      | Delete s -> red ("-  " ^ s)
      | Insert s -> green ("+  " ^ s))
  in
  String.concat lines ~sep:"\n"
;;

(* Full diff rendering: header + hunks separated by separator lines. *)
let render ~label_expected ~label_actual ~expected ~actual =
  let exp_lines =
    String.rstrip expected |> String.split_lines |> Array.of_list
  in
  let act_lines =
    String.rstrip actual |> String.split_lines |> Array.of_list
  in
  if Array.equal String.equal exp_lines act_lines
  then None
  else begin
    let edits = compute_edits exp_lines act_lines in
    let hunks = edits_to_hunks edits in
    let header =
      bold (red ("--- " ^ label_expected)) ^ "\n" ^ bold (green ("+++ " ^ label_actual))
    in
    let hunk_sep = cyan "@@ ... @@" in
    let hunk_strs = List.map hunks ~f:render_hunk in
    Some (String.concat ~sep:"\n" (header :: List.intersperse hunk_strs ~sep:hunk_sep))
  end
;;
