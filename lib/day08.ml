let parse_day8 =
  let open Parser in
  run_exn
    (let* seed =
       string "Seed: " *> take_while (fun c -> c <> '\n') *< new_line
     in
     let* start = string "Password start: " *> integer *< new_line in
     let* len = string "Password length: " *> integer in
     of_val (seed, start, len))

let isqrt x =
  if x < 2 then x
  else
    let r = int_of_float (sqrt (float_of_int x)) in
    if r > x / r then r - 1 else r

let password_char_at idx seed =
  let seed_len = String.length seed in
  let rec aux i =
    if i < seed_len then i
    else
      let t =
        let n = i - seed_len + 1 in
        1 + ((isqrt ((8 * n) - 7) - 1) / 2)
      in
      let cur_len = seed_len + (t * (t + 1) / 2) in
      let j = cur_len - 1 - i in
      aux (t - 1 + j)
  in
  seed.[aux idx]

let get_password seed start len =
  String.init len (fun offset -> password_char_at (start - 1 + offset) seed)

let part1 input =
  input |> parse_day8 |> fun (seed, start, len) -> get_password seed start len

let part2 input =
  input |> parse_day8 |> fun (seed, start, len) ->
  get_password seed (start + 100000000000000) len
