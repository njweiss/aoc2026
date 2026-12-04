module Coord = struct
  type t = int * int

  let compare (x1, y1) (x2, y2) =
    match Int.compare x1 x2 with 0 -> Int.compare y1 y2 | c -> c
end

module CoordSet = Set.Make (Coord)

let parse_day3 =
  let open Parser in
  let cell = char '.' <|> char '#' in
  run_exn (sep_by (some cell) (char '\n'))

let build_set grid =
  grid |> List.to_seq
  |> Seq.mapi (fun j row ->
      row |> List.to_seq
      |> Seq.mapi (fun i cell -> if cell = '#' then Some (i, j) else None)
      |> Seq.filter_map Fun.id)
  |> Seq.concat |> CoordSet.of_seq

let count_squares coords =
  CoordSet.fold
    (fun ((i, j) as p1) acc ->
      let _, _, rest = CoordSet.split p1 coords in
      CoordSet.fold
        (fun (i', j') acc ->
          let d = i' - i in
          if
            j' = j
            && CoordSet.mem (i, j + d) coords
            && CoordSet.mem (i', j + d) coords
          then acc + 1
          else acc)
        rest acc)
    coords 0

let count_squares_rot coords =
  let forms_square (i, j) (i', j') =
    let dx = i' - i and dy = j' - j in
    (dx + dy) mod 2 = 0
    &&
    let c1 = ((i + i' - dy) / 2, (j + j' + dx) / 2) in
    let c2 = ((i + i' + dy) / 2, (j + j' - dx) / 2) in
    CoordSet.mem c1 coords && CoordSet.mem c2 coords
  in
  let count_from p1 acc =
    let _, _, rest = CoordSet.split p1 coords in
    CoordSet.fold
      (fun p2 acc -> if forms_square p1 p2 then acc + 1 else acc)
      rest acc
  in
  CoordSet.fold count_from coords 0 / 2

let part1 input =
  input |> parse_day3 |> build_set |> count_squares |> string_of_int

let part2 input =
  input |> parse_day3 |> build_set |> count_squares_rot |> string_of_int
