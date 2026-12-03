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
  let valid_diagonals =
    CoordSet.fold
      (fun ((i, j) as p1) acc ->
        let _, _, rest = CoordSet.split p1 coords in
        CoordSet.fold
          (fun (i', j') acc ->
            let dx = i' - i and dy = j' - j in
            if (dx + dy) mod 2 = 0 then
              let c1 = ((i + i' - dy) / 2, (j + j' + dx) / 2) in
              let c2 = ((i + i' + dy) / 2, (j + j' - dx) / 2) in
              if CoordSet.mem c1 coords && CoordSet.mem c2 coords then acc + 1
              else acc
            else acc)
          rest acc)
      coords 0
  in
  valid_diagonals / 2

let part1 input =
  input |> parse_day3 |> build_set |> count_squares |> string_of_int

let part2 input =
  input |> parse_day3 |> build_set |> count_squares_rot |> string_of_int
