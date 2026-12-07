type input = { text : string; pos : int }
type 'a parser = input -> ('a * input, int * string) result

let line_col str pos =
  let rec helper cur line col =
    if cur >= pos then (line, col)
    else if str.[cur] = '\n' then helper (cur + 1) (line + 1) 1
    else helper (cur + 1) line (col + 1)
  in
  helper 0 1 1

let err_msg_at msg str pos =
  let line, col = line_col str pos in
  Printf.sprintf "Error: %s at %d:%d" msg line col

let of_val x = fun input -> Ok (x, input)

let guard cond =
 fun input ->
  if cond then Ok ((), input) else Error (input.pos, "unexpected input")

let eos input = input.pos >= String.length input.text

let satisfy pred : char parser =
 fun input ->
  if eos input then Error (input.pos, "end of string")
  else
    let c = input.text.[input.pos] in
    if pred c then
      let rest = { input with pos = input.pos + 1 } in
      Ok (c, rest)
    else Error (input.pos, "char fails predicate")

let char c = satisfy (fun x -> x = c)
let any_char = satisfy (fun _ -> true)
let new_line = char '\n'

let ( |*> ) (p : 'a parser) k =
 fun input -> match p input with Ok (x, rest) -> k x rest | Error e -> Error e

let ( let* ) = ( |*> )
let ( *> ) (p1 : 'a parser) (p2 : 'b parser) = p1 |*> fun _ -> p2

let ( *< ) (p1 : 'a parser) (p2 : 'b parser) =
  p1 |*> fun x ->
  p2 |*> fun _ -> of_val x

let ( <|> ) (p1 : 'a parser) (p2 : 'b parser) =
 fun input ->
  match p1 input with
  | Ok rest -> Ok rest
  | Error (pos1, err1) -> (
      match p2 input with
      | Ok rest -> Ok rest
      | Error (pos2, err2) ->
          if pos2 > pos1 then Error (pos2, err2) else Error (pos1, err1))

let many (p : 'a parser) =
 fun input ->
  let rec many_tr acc input =
    match p input with
    | Ok (x, rest) ->
        if rest.pos <= input.pos then
          let error_msg =
            err_msg_at "parser succeeded without advancing" input.text input.pos
          in
          failwith error_msg
        else many_tr (x :: acc) rest
    | Error _ -> (acc, input)
  in
  let list, rest = many_tr [] input in
  Ok (List.rev list, rest)

let some p =
  let* x = p in
  let* xs = many p in
  of_val (x :: xs)

let map f (p : 'a parser) =
 fun input ->
  match p input with Ok (x, rest) -> Ok (f x, rest) | Error e -> Error e

let filter_map f (p : 'a parser) =
 fun input ->
  match p input with
  | Ok (x, rest) -> (
      match f x with
      | Some y -> Ok (y, rest)
      | None -> Error (input.pos, "filter_map predicate failed"))
  | Error e -> Error e

let ( let+ ) p f = map f p

let digit =
  let* c = satisfy (fun c -> match c with '0' .. '9' -> true | _ -> false) in
  of_val (Char.code c - Char.code '0')

let lexeme (p : 'a parser) = p *< many (char ' ' <|> char '\t')

let p_integer =
  let+ ns = some digit in
  List.fold_left (fun acc n -> (acc * 10) + n) 0 ns

let integer =
  lexeme
    (p_integer <|> char '-' *> map Int.neg p_integer <|> char '+' *> p_integer)

let string s =
 fun input ->
  let pos0 = input.pos in
  let rec string_helper pos =
    if pos >= String.length s then
      let res = { text = input.text; pos = pos0 + pos } in
      Ok (s, res)
    else if pos0 + pos >= String.length input.text then
      Error (pos0 + pos, "string does not fit")
    else if s.[pos] <> input.text.[pos0 + pos] then
      Error (pos0 + pos, "string does not match")
    else string_helper (pos + 1)
  in
  string_helper 0

let between (p1 : 'a parser) (p2 : 'b parser) (p : 'c parser) = p1 *> p *< p2

let sep_by1 (p : 'a parser) sep =
  let* x = p in
  let+ xs = many (sep *> p) in
  x :: xs

let sep_by p sep = sep_by1 p sep <|> of_val []
let optional (p : 'a parser) = map Option.some p <|> of_val None

let count n (p : 'a parser) =
  let rec count_tr n acc input =
    if n <= 0 then Ok (List.rev acc, input)
    else
      match p input with
      | Ok (x, rest) -> count_tr (n - 1) (x :: acc) rest
      | Error e -> Error e
  in
  count_tr n []

let take_while pred input =
  let len_str = String.length input.text in
  let rec scan pos =
    if pos < len_str && pred input.text.[pos] then scan (pos + 1) else pos
  in
  let stop = scan input.pos in
  Ok
    ( String.sub input.text input.pos (stop - input.pos),
      { input with pos = stop } )

let take_while1 pred =
 fun input ->
  let res = take_while pred input in
  match Result.get_ok res with
  | "", _ -> Error (input.pos, "no predicate could be matched")
  | _ -> res

let run parser str =
  let input = { text = str; pos = 0 } in
  match parser input with
  | Ok (res, rest) ->
      let _, rest =
        Result.get_ok
          (many (char ' ' <|> char '\t' <|> char '\n' <|> char '\r') rest)
      in
      if eos rest then Ok res
      else
        let err_msg = err_msg_at "parsing did not consume input" str rest.pos in
        Error (rest.pos, err_msg)
  | Error (pos, msg) ->
      let err_msg = err_msg_at msg str pos in
      Error (pos, err_msg)

let run_exn parser str =
  match run parser str with Ok res -> res | Error (_, msg) -> failwith msg
