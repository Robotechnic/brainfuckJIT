open Ast



let rec optimize_copy acc offset sub_base_cell = function
  | [] -> (match acc with
    | [] -> None
    | _ -> Some (AddMultCell (List.rev acc))
  )
  | Right r :: rest ->
    optimize_copy acc (offset + r) sub_base_cell rest
  | Left l :: rest ->
    optimize_copy acc (offset - l) sub_base_cell rest
  | Add n :: rest ->
    if offset <> 0 then
      optimize_copy ((offset, n) :: acc) offset sub_base_cell rest
    else
      None
  | Sub n :: rest ->
    if offset <> 0 then
      optimize_copy ((offset, -n) :: acc) offset sub_base_cell  rest
    else if n = 1 && not sub_base_cell then
      optimize_copy acc offset true rest
    else
      None
  | _ -> None

let optimise_balanced_loops =
  optimize_copy [] 0 false

let optimise ast =
  let rec aux acc = function
    | [] -> List.rev acc
    | Loop (_, _, [Sub n]) :: rest when n = 1 -> 
      aux (ZeroCell::acc)  rest
    | Loop (Balanced, max_amplitude, stmts) :: rest -> (
      match optimise_balanced_loops stmts with
      | None -> 
        let new_stmt = aux [] stmts in
        aux (Loop (Balanced, max_amplitude, new_stmt) :: acc) rest
      | Some new_stmt -> aux (new_stmt :: acc) rest
    )
    | Loop (balance, max_amplitude, stmts) :: rest ->
      let new_stmts = aux [] stmts in
      aux (Loop (balance, max_amplitude, new_stmts) :: acc) rest
    | (Program _)::_ -> assert false
    | stmt::rest ->
      aux (stmt::acc) rest
  in
  match ast with
  | Program (n, stmts) ->
    Program (n, aux [] stmts)
  | _ -> raise (Invalid_argument "Expected a Program AST node")