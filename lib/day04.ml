let parse_day4 =
  let open Parser in
  run_exn (sep_by (take_while (fun c -> c <> '\n')) (char '\n'))

let rec check_char str pos stride c =
  if pos >= String.length str then true
  else
    match (c, str.[pos]) with
    | _, '?' -> check_char str (pos + stride) stride c
    | '?', color -> check_char str (pos + stride) stride color
    | c, color when color = c -> check_char str (pos + stride) stride c
    | _ -> false

let shortest str =
  let len = String.length str in
  let rec check_period period idx =
    if idx = period then true
    else check_char str idx period str.[idx] && check_period period (idx + 1)
  in
  let rec loop period =
    if period = len then len
    else if check_period period 0 then period
    else loop (period + 1)
  in
  loop 1

let part1 input =
  input |> String.trim |> parse_day4 |> List.map shortest
  |> List.fold_left ( + ) 0 |> string_of_int

let part2 input =
  input |> parse_day4 |> String.concat "" |> shortest |> string_of_int
