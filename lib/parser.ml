module StringRange : sig 
  type t
  val create : ?start:int -> ?end_:int -> string  -> t
  val is_empty : t -> bool
  val consume : t -> (t * char) option
  val consume_while : char -> t -> t * int
  val seek : t -> char option
  val start : t -> int
  val end_ : t -> int
  val buff : t -> string
  val pp : Format.formatter -> t -> unit
end = struct
  type t = {
    start: int;
    end_: int;
    buff: string;
  }
  let create ?start ?end_ buff  =
    let buff_len = String.length buff in
    let start = match start with Some s -> s | None -> 0 in
    let end_ = match end_ with Some e -> e | None -> buff_len in
    if start < 0 || end_ < start || end_ > buff_len then
      invalid_arg "StringRange.create: invalid range";
    { start; end_; buff }
    
  let is_empty range = range.start >= range.end_

  let consume range =
    if is_empty range then None
    else
      Some (
        {range with start = range.start + 1},
        String.get range.buff range.start
      )
  
  let consume_while char range =
    let rec aux r count =
      if is_empty r then (r, count)
      else if String.get r.buff r.start = char then
        aux { r with start = r.start + 1 } (count + 1)
      else (r, count) in
    aux range 0
  
  let seek range =
    if is_empty range then None
    else Some (String.get range.buff range.start)

  let start range = range.start
  let end_ range = range.end_
  let buff range = range.buff

  let pp fmt range =
    Format.fprintf fmt "StringRange(start: %d, end: %d)"
      range.start range.end_
end

let extract_loop_range (current_range: StringRange.t): (StringRange.t * StringRange.t) =
  let rec aux range depth =
    assert (depth >= 0);
    match StringRange.consume range with
    | None -> raise (Invalid_argument "extract_loop_range: unmatched loop")
    | Some (next_range, c) ->
      match c with
      | '[' -> aux next_range (depth + 1)
      | ']' ->
        if depth = 0 then
          (
            next_range,
            StringRange.create ~start:(StringRange.start current_range) ~end_:(pred @@ StringRange.start next_range) (StringRange.buff range)
          )
        else
          aux next_range (depth - 1)
      | _ -> aux next_range depth
  in
  aux current_range 0

let char_to_ast (c: char) (count: int): Ast.ast =
  match c with
  | '>' -> Ast.Right count
  | '<' -> Ast.Left count
  | '+' -> Ast.Add count
  | '-' -> Ast.Sub count
  | '.' -> Ast.Output
  | ',' -> Ast.Input
  | '['
  | ']' -> raise (Invalid_argument "char_to_ast: loops should be handled separately")
  | _ -> raise (Invalid_argument ("char_to_ast: unknown character '" ^ String.make 1 c ^ "'"))
    

let parse (code: string): Ast.ast =
  let rec aux range acc =
    match StringRange.consume range with
    | None -> List.rev acc
    | Some (next_range, c) ->
      match c with
      | '>' | '<' ->
        let (range, count) = StringRange.consume_while c next_range in
        let count = (count + 1) mod 30000 in
        if count = 0 then
          aux range acc
        else
          aux range (char_to_ast c count :: acc)
      | '+' | '-' ->
        let (range, count) = StringRange.consume_while c next_range in
        let count = (count + 1) mod 256 in
        if count = 0 then
          aux range acc
        else
          aux range (char_to_ast c count:: acc)
      | '.' | ',' ->
        aux next_range (char_to_ast c 1 :: acc)
      | '[' ->
        let (next_range, loop_range) = extract_loop_range next_range in
        let loop_ast = aux loop_range [] in
        aux next_range (Ast.Loop loop_ast :: acc)
      | ']' ->
        raise (Invalid_argument "parse: unmatched ']' found")
      | _ -> aux next_range acc
  in
  let initial_range = StringRange.create ~start:0 code in
  Ast.Program (aux initial_range [])

let parse_file (filename: string): Ast.ast =
  let ic = open_in filename in
  let code = really_input_string ic (in_channel_length ic) in
  close_in ic;
  parse code
