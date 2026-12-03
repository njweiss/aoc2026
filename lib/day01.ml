let day1_helper input comparator =
  let open Parser in
  let open Util in
  input
  |> run_exn (sep_by integer (char '\n'))
  |> IntFreq.of_list |> IntFreq.M.to_list
  |> List.sort (fun (_, c1) (_, c2) -> comparator c2 c1)
  |> function
  | (id1, _) :: (id2, _) :: (id3, _) :: _ -> string_of_int (id1 * id2 * id3)
  | _ -> failwith "Fewer than 3 unique IDs"

let part1 input = day1_helper input Int.compare
let part2 input = day1_helper input (Fun.flip Int.compare)
