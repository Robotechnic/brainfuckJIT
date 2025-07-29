open Ast


let rec is_a_copy acc = function
  | Right r :: Add n :: rest, None
  | Right r :: Add n :: rest, Some true ->
    is_a_copy ((r, n) :: acc) (rest, Some true)
  | Right r :: Sub n :: rest, None
  | Right r :: Sub n :: rest, Some true ->
    is_a_copy ((r, -n) :: acc) (rest, Some true)
  | Left _ :: Sub 1 :: [], Some true ->
    Some (AddMultCellToLeft (List.rev acc))
    

  | Left l :: Add n :: rest, None
  | Left l :: Add n :: rest, Some false ->
    is_a_copy ((l, n) :: acc) (rest, Some false)
  | Left l :: Sub n :: rest, None
  | Left l :: Sub n :: rest, Some false ->
    is_a_copy ((l, -n) :: acc) (rest, Some false)
  | Right _ :: Add 1 :: [], Some false ->
    Some (AddMultCellToRight (List.rev acc))
    
  
  | _ -> None


let optimise_balanceed_loops loop =
  is_a_copy [] (loop, None)

let optimise ast =
  let rec aux acc = function
    | [] -> List.rev acc
    | Loop (_, _, _, [Sub n]) :: rest when n = 1 -> 
      aux (ZeroCell::acc)  rest
    | Loop (Balanced, max_amplitude, last_io, stmts) :: rest -> (
      match optimise_balanceed_loops stmts with
      | None -> aux (Loop (Balanced, max_amplitude, last_io, stmts) :: acc) rest
      | Some new_stmt -> aux (new_stmt :: acc) rest
    )
    | Loop (balance, max_amplitude, last_io, stmts) :: rest ->
      let new_stmts = List.rev (aux [] stmts) in
      aux (Loop (balance, max_amplitude, last_io, new_stmts) :: acc) rest
    | (Program _)::_ -> assert false
    | stmt::rest ->
      aux (stmt::acc) rest
  in
  match ast with
  | Program (n, stmts) ->
    Program (n, aux [] stmts)
  | _ -> raise (Invalid_argument "Expected a Program AST node")