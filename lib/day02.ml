type color = Red | Orange | Yellow | Green | Blue | Violet

let color_of_char = function
  | 'r' -> Some Red
  | 'o' -> Some Orange
  | 'y' -> Some Yellow
  | 'g' -> Some Green
  | 'b' -> Some Blue
  | 'v' -> Some Violet
  | _ -> None

let int_of_color = function
  | Red -> 0
  | Orange -> 1
  | Yellow -> 2
  | Green -> 3
  | Blue -> 4
  | Violet -> 5

let parse_day2 input =
  let open Parser in
  input
  |> run_exn (many (filter_map color_of_char any_char))
  |> List.map int_of_color

let dist_sum instructs =
  let dist cur x =
    let cur = cur mod 6 in
    if x <= cur then 6 + x - cur else x - cur
  in
  List.fold_left (fun acc x -> dist acc x + acc) 0 instructs

let part1 input = input |> parse_day2 |> dist_sum |> string_of_int

let part2 input =
  let reorder x = (6 - x) mod 6 in
  input |> parse_day2
  |> List.sort (fun x y -> Int.compare (reorder x) (reorder y))
  |> dist_sum |> string_of_int
