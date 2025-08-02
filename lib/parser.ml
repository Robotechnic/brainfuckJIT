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

  let is_bf = function
    | '>' | '<' | '+' | '-' | '.' | ',' | '[' | ']' -> true
    | _ -> false

  let seek range =
    if is_empty range then None
    else Some (String.get range.buff range.start)

  let consume_while char range =
    let rec aux r count =
      match seek r with
      | None -> (r, count)
      | Some c when c = char ->
        aux { r with start = r.start + 1 } (count + 1)
      | Some c when not (is_bf c) ->
        aux { r with start = r.start + 1 } count
      | _ -> (r, count) in
    aux range 0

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

let char_to_io (c: char): Ast.io =
  match c with
  | '.' -> Ast.IoOutput
  | ',' -> Ast.IoInput
  | _ -> raise (Invalid_argument ("char_to_io: unknown character '" ^ String.make 1 c ^ "'"))

let (+:) a b = match (a, b) with
  | (Ast.Unknown n1, n) -> Ast.Unknown (n1 + n)
  | _ -> a

let (-:) a b = match (a, b) with
  | (Ast.Unknown n1, n) -> Ast.Unknown (n1 - n)
  | _ -> a

let as_int = function
  | Ast.Unknown n -> n
  | _ -> 0

let parse (code: string): Ast.ast =
  let rec aux range ((prog, balance, max_amplitude, io) as acc) =
    match StringRange.consume range with
    | None -> List.rev prog, balance, max_amplitude, io
    | Some (next_range, c) ->
      match c with
      | '>' | '<' ->
        let (range, count) = StringRange.consume_while c next_range in
        let count = (count + 1) mod 30000 in
        let balance = if c = '>' then balance +: count else balance -: count in
        let max_amplitude = if abs @@ as_int balance >= abs max_amplitude then as_int balance else max_amplitude in
        if count = 0 then
          aux range acc
        else
          aux range (char_to_ast c count :: prog, balance, max_amplitude, io)
      | '+' | '-' ->
        let (range, count) = StringRange.consume_while c next_range in
        let count = (count + 1) mod 256 in
        if count = 0 then
          aux range acc
        else
          aux range (char_to_ast c count:: prog, balance, max_amplitude, io)
      | '.' | ',' ->
        aux next_range (char_to_ast c 1 :: prog, balance, max_amplitude, char_to_io c)
      | '[' ->
        let (next_range, loop_range) = extract_loop_range next_range in
        let (loop_ast, loop_balance, loop_max_amplitude, loop_io) = aux loop_range ([], Ast.Unknown 0, 0, NoIO) in
        let loop_balance = match loop_balance with
          | Ast.Unknown n when n = 0 -> Ast.Balanced
          | Ast.Unbalanced
          | Ast.Unknown _ -> Ast.Unbalanced
          | _ -> loop_balance in
        let new_balance = match balance, loop_balance with
          | Ast.Unknown n1, Ast.Unknown n2 -> Ast.Unknown (n1 + n2)
          | Ast.Balanced, _ -> loop_balance
          | _, Ast.Balanced -> balance
          | _ -> Ast.Unbalanced in
        let max_amplitude = if abs @@ loop_max_amplitude >= abs max_amplitude then loop_max_amplitude else max_amplitude in
        aux next_range (Ast.Loop (loop_balance, loop_max_amplitude, loop_io, loop_ast) :: prog, new_balance, max_amplitude, NoIO)
      | ']' ->
        raise (Invalid_argument "parse: unmatched ']' found")
      | _ -> aux next_range acc
  in
  let initial_range = StringRange.create ~start:0 code in
  let (prog, _, max_amplitude, _) = aux initial_range ([],Ast.Unknown 0,0, NoIO) in
  Ast.Program (max_amplitude, prog)

let parse_file (filename: string): Ast.ast =
  let ic = open_in filename in
  let code = really_input_string ic (in_channel_length ic) in
  close_in ic;
  parse code

let parse_stream (stream: in_channel): Ast.ast =
  let buffer = Buffer.create 1024 in
  let rec read () =
    try
      Buffer.add_channel buffer stream 10;
      read ()
    with End_of_file ->
      Buffer.contents buffer
  in
  let code = read () in
  parse code
