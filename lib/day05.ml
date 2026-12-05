type button =
  | Append of int
  | Multiply of int
  | Divide of int
  | Replace of int * int
  | Oct
  | Bksp

module IntSet = Set.Make (Int)

let replace_digit n prev sub =
  let rec aux n =
    if n = 0 then 0
    else
      let digit = if n mod 10 = prev then sub else n mod 10 in
      (aux (n / 10) * 10) + digit
  in
  if n = 0 && prev = 0 then sub else aux n

let rec change_of_base n base =
  if n < base then n else (change_of_base (n / base) base * 10) + (n mod base)

let apply_button button n =
  let res =
    match button with
    | Append x -> (n * 10) + x
    | Multiply x -> n * x
    | Divide x -> n / x
    | Replace (prev, sub) -> replace_digit n prev sub
    | Oct -> change_of_base n 8
    | Bksp -> n / 10
  in
  if res > 9999 then n else res

let make_buttons =
  let open Parser in
  let parse_button =
    let parse_replace =
      let* x = integer in
      let* _ = string "->" in
      let* y = integer in
      of_val (Replace (x, y))
    in
    parse_replace
    <|> map (fun x -> Append x) integer
    <|> char '*' *> map (fun x -> Multiply x) integer
    <|> char '/' *> map (fun x -> Divide x) integer
    <|> string "oct" *> of_val Oct
    <|> string "bksp" *> of_val Bksp
  in
  run_exn (sep_by (between (char '[') (char ']') parse_button) (char ' '))

let solve collect input =
  let buttons = make_buttons input in
  let unique_states = collect buttons 0 IntSet.empty in
  IntSet.fold ( + ) unique_states 0 |> string_of_int

let collect_exact_depth max_depth buttons =
  let rec traverse depth cur visited =
    if depth = max_depth then IntSet.add cur visited
    else
      List.fold_left
        (fun set btn -> traverse (depth + 1) (apply_button btn cur) set)
        visited buttons
  in
  traverse 0

let collect_all_reachable buttons =
  let rec traverse cur visited =
    if IntSet.mem cur visited then visited
    else
      let set = IntSet.add cur visited in
      List.fold_left
        (fun set btn -> traverse (apply_button btn cur) set)
        set buttons
  in
  traverse

let part1 = solve (collect_exact_depth 3)
let part2 = solve collect_all_reachable
