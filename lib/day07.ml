module StringMap = Map.Make (String)

type lin_expr = { const : int; terms : int StringMap.t }
type subst = lin_expr StringMap.t

let collect_terms terms =
  List.fold_left
    (fun acc (loc, coeff) ->
      StringMap.update loc
        (function
          | None -> if coeff = 0 then None else Some coeff
          | Some existing ->
              let sum = existing + coeff in
              if sum = 0 then None else Some sum)
        acc)
    StringMap.empty terms

let parse_day7 =
  let open Parser in
  let next_word =
    lexeme (take_while (function ' ' -> false | '\n' -> false | _ -> true))
  in
  let lexeme_string s = lexeme (string s) in
  let parse_coord =
    let* loc = next_word in
    let* x = lexeme_string "is at" *> integer in
    let* y = char ',' *> integer in
    of_val
      ( { const = x; terms = StringMap.singleton loc (-1) },
        { const = y; terms = StringMap.singleton loc (-1) } )
  in
  let parse_rel =
    let* loc = next_word in
    let* dx = lexeme_string "is" *> integer in
    let* dy = char ',' *> integer in
    let* rel = lexeme_string "from" *> next_word in
    of_val
      ( { const = dx; terms = collect_terms [ (loc, -1); (rel, 1) ] },
        { const = dy; terms = collect_terms [ (loc, -1); (rel, 1) ] } )
  in
  let parse_between =
    let* loc = next_word in
    let* a = lexeme_string "is between" *> next_word in
    let* b = lexeme_string "and" *> next_word in
    of_val
      ( { const = 0; terms = collect_terms [ (loc, 2); (a, -1); (b, -1) ] },
        { const = 0; terms = collect_terms [ (loc, 2); (a, -1); (b, -1) ] } )
  in
  let parse_line = parse_coord <|> parse_rel <|> parse_between in
  run_exn (sep_by parse_line new_line)

let unzip_constraints =
  List.fold_left
    (fun (x_cons, y_cons) (x_con, y_con) -> (x_con :: x_cons, y_con :: y_cons))
    ([], [])

let scale k expr =
  if k = 0 then { const = 0; terms = StringMap.empty }
  else
    let c, ts = (expr.const, expr.terms) in
    { const = c * k; terms = StringMap.map (fun t -> k * t) ts }

let apply subst expr =
  let const, term_list =
    StringMap.fold
      (fun var coeff (const_acc, terms_acc) ->
        match StringMap.find_opt var subst with
        | Some subst_expr ->
            let scaled_terms =
              StringMap.fold
                (fun v c acc -> (v, coeff * c) :: acc)
                subst_expr.terms terms_acc
            in
            (const_acc + (coeff * subst_expr.const), scaled_terms)
        | None -> (const_acc, (var, coeff) :: terms_acc))
      expr.terms (expr.const, [])
  in
  { const; terms = collect_terms term_list }

let extend subst var rhs =
  let single = StringMap.singleton var rhs in
  StringMap.map (apply single) subst |> StringMap.add var rhs

let rec gcd a b =
  let a, b = (abs a, abs b) in
  if b = 0 then a else gcd b (a mod b)

let reduce_gcd expr =
  if StringMap.is_empty expr.terms then Ok expr
  else
    let g = StringMap.fold (fun _ coeff acc -> gcd acc coeff) expr.terms 0 in
    if g <= 1 then Ok expr
    else if expr.const mod g <> 0 then
      Error "Inconsistent integer equation (const not divisible by term GCD)"
    else
      Ok
        {
          const = expr.const / g;
          terms = StringMap.map (fun c -> c / g) expr.terms;
        }

let find_unit_term terms =
  StringMap.to_seq terms |> Seq.find (fun (_, coeff) -> abs coeff = 1)

let unify subst expr =
  let expr = apply subst expr in
  Result.bind (reduce_gcd expr) (fun norm ->
      if StringMap.is_empty norm.terms then
        if norm.const = 0 then Ok subst else Error "Inconsistent system"
      else
        match find_unit_term norm.terms with
        | Some (var, coeff) ->
            let rest = { norm with terms = StringMap.remove var norm.terms } in
            let rhs = scale (-coeff) rest in
            Ok (extend subst var rhs)
        | None -> Error "No unit coefficient found")

let find target (x_constraints, y_constraints) =
  let get_coord constraints =
    let fin_subst =
      List.fold_left
        (fun subst expr ->
          match unify subst expr with Ok s -> s | Error e -> failwith e)
        StringMap.empty constraints
    in
    let solved =
      apply fin_subst { const = 0; terms = StringMap.singleton target 1 }
    in
    if not (StringMap.is_empty solved.terms) then
      failwith (target ^ " is not uniquely determined");
    solved.const
  in
  (get_coord x_constraints, get_coord y_constraints)

let part1 input =
  input |> parse_day7 |> unzip_constraints |> find "SHOVEL" |> fun (x, y) ->
  Printf.sprintf "%d,%d" x y

let part2 input =
  input |> parse_day7 |> unzip_constraints |> find "X" |> fun (x, y) ->
  Printf.sprintf "%d,%d" x y
