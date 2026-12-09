open Aoc2026

let days =
  [
    (1, (Day01.part1, Day01.part2));
    (2, (Day02.part1, Day02.part2));
    (3, (Day03.part1, Day03.part2));
    (4, (Day04.part1, Day04.part2));
    (5, (Day05.part1, Day05.part2));
    (6, (Day06.part1, Day06.part2));
    (7, (Day07.part1, Day07.part2));
    (8, (Day08.part1, Day08.part2));
  ]

let timed f =
  let start = Sys.time () in
  let result = f () in
  (result, (Sys.time () -. start) *. 1000.)

let usage () =
  prerr_endline "usage: aoc2026 DAY [INPUT_FILE]";
  exit 2

let () =
  let day, path =
    match Array.to_list Sys.argv |> List.tl with
    | [ d ] -> (int_of_string d, None)
    | [ d; p ] -> (int_of_string d, Some p)
    | _ -> usage ()
  in
  let path =
    Option.value path ~default:(Printf.sprintf "inputs/day%02d.txt" day)
  in
  match List.assoc_opt day days with
  | None ->
      Printf.eprintf "day %d not registered in bin/main.ml\n" day;
      exit 1
  | Some (part1, part2) ->
      let input = Util.read_file path in
      let r1, t1 = timed (fun () -> part1 input) in
      let r2, t2 = timed (fun () -> part2 input) in
      Printf.printf "Part 1: %s (%.3f ms)\nPart 2: %s (%.3f ms)\n" r1 t1 r2 t2
