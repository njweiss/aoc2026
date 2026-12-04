open Seq

let parse_day4 =
  let open Parser in
  run_exn (sep_by (take_while (fun c -> c <> '\n')) (char '\n'))

let rec check_char str pos stride c =
  if pos >= String.length str then true
  else
    let color = str.[pos] in
    match (c, color) with
    | _, '?' -> check_char str (pos + stride) stride c
    | '?', color -> check_char str (pos + stride) stride color
    | c, color ->
        if color = c then check_char str (pos + stride) stride c else false

let shortest str =
  let rec loop pos instructs =
    let rec check_instructs cur_instructs idx =
      match cur_instructs with
      | [] -> true
      | instruct :: rest ->
          check_char str idx (pos + 1) instruct && check_instructs rest (idx - 1)
    in
    let instructs = str.[pos] :: instructs in
    if check_instructs instructs pos then pos + 1 else loop (pos + 1) instructs
  in
  loop 0 []

let part1 input =
  input |> parse_day4
  |> List.fold_left
       (fun acc str -> if str = "" then acc else acc + shortest str)
       0
  |> string_of_int

let part2 input =
  let open Parser in
  input |> parse_day4 |> String.concat "" |> shortest |> string_of_int
