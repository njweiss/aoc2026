module IntMap = Map.Make (Int)
module IntSet = Set.Make (Int)

let parse_day6 =
  let open Parser in
  let parse_line =
    let* light = integer in
    char '-'
    *> let* connections = sep_by integer (char ',') in
       of_val (light, connections)
  in
  run_exn (sep_by parse_line (char '\n'))

let build_adj_map =
  let add_connection a map b =
    let add_edge v = function
      | None -> Some (IntSet.singleton v)
      | Some adj -> Some (IntSet.add v adj)
    in
    map |> IntMap.update a (add_edge b) |> IntMap.update b (add_edge a)
  in
  List.fold_left
    (fun adj_map (light, connections) ->
      List.fold_left (add_connection light) adj_map connections)
    IntMap.empty

let prune_adj map = IntMap.map (IntSet.filter (fun x -> IntMap.mem x map)) map

let rec solve_part1 adj_map =
  match IntMap.choose_opt adj_map with
  | None -> failwith "Solve called on an empty graph"
  | Some (candidate, _) ->
      let trimmed_map =
        IntMap.filter (fun _ adj -> IntSet.cardinal adj >= 4) adj_map
      in
      if IntMap.is_empty trimmed_map then candidate
      else solve_part1 (prune_adj trimmed_map)

let bfs_distances adj_map start =
  let rec search dist acc frontier =
    if IntSet.is_empty frontier then acc
    else
      let acc =
        IntSet.fold (fun node map -> IntMap.add node dist map) frontier acc
      in
      let next_frontier =
        IntSet.fold
          (fun node neighbors ->
            match IntMap.find_opt node adj_map with
            | Some adj -> IntSet.union neighbors adj
            | None -> neighbors)
          frontier IntSet.empty
        |> IntSet.filter (fun node -> not (IntMap.mem node acc))
      in
      search (dist + 1) acc next_frontier
  in
  search 0 IntMap.empty (IntSet.singleton start)

let build_coords adj_map =
  let corners =
    IntMap.fold
      (fun k adj acc -> if IntSet.cardinal adj = 2 then k :: acc else acc)
      adj_map []
  in
  let c1, cand1, cand2 =
    match corners with
    | c1 :: cand1 :: cand2 :: _ -> (c1, cand1, cand2)
    | _ -> failwith "Expected at least 3 corners"
  in
  let dists1 = bfs_distances adj_map c1 in
  let d_cand1 = IntMap.find cand1 dists1 in
  let d_cand2 = IntMap.find cand2 dists1 in
  let c2, dist =
    if d_cand1 < d_cand2 then (cand1, d_cand1) else (cand2, d_cand2)
  in
  let dists2 = bfs_distances adj_map c2 in
  IntMap.mapi
    (fun light d1 ->
      let d2 = IntMap.find light dists2 in
      let x = (d1 - d2 + dist) / 2 in
      let y = (d1 + d2 - dist) / 2 in
      (x, y))
    dists1

let find_transform (x1, y1) (x2, y2) (x3, y3) (x'1, y'1) (x'2, y'2) (x'3, y'3) =
  let sub (ax, ay) (bx, by) = (ax - bx, ay - by) in
  let add (ax, ay) (bx, by) = (ax + bx, ay + by) in
  let d12, d12' = (sub (x2, y2) (x1, y1), sub (x'2, y'2) (x'1, y'1)) in
  let d13, d13' = (sub (x3, y3) (x1, y1), sub (x'3, y'3) (x'1, y'1)) in
  let d4 =
    [
      (fun (x, y) -> (x, y));
      (fun (x, y) -> (y, -x));
      (fun (x, y) -> (-x, -y));
      (fun (x, y) -> (-y, x));
      (fun (x, y) -> (-x, y));
      (fun (x, y) -> (y, x));
      (fun (x, y) -> (x, -y));
      (fun (x, y) -> (-y, -x));
    ]
  in
  let rot_refl =
    match List.find_opt (fun t -> t d12 = d12' && t d13 = d13') d4 with
    | Some t -> t
    | None -> failwith "transformation impossible"
  in
  let offset = sub (x'1, y'1) (rot_refl (x1, y1)) in
  fun p -> add (rot_refl p) offset

let solve_part2 p1' p2' p3' target adj_map =
  let coord_map = build_coords adj_map in
  let p1 = IntMap.find 1 coord_map in
  let p2 = IntMap.find 2 coord_map in
  let p3 = IntMap.find 3 coord_map in
  let transform = find_transform p1 p2 p3 p1' p2' p3' in
  transform (IntMap.find target coord_map)

let part1 input =
  input |> parse_day6 |> build_adj_map |> solve_part1 |> string_of_int

let part2 input =
  input |> parse_day6 |> build_adj_map
  |> solve_part2 (47, 30) (29, 59) (56, 35) 2026
  |> fun (x, y) -> Printf.sprintf "%d,%d" x y
