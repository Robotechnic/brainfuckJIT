open Ast


type balanced_optimisation = 
  | OptiNone
  | OptiAddMultCellToRight
  | OptiAddMultCellToLeft
  | OptiAddMultCellToRightReversed
  | OptiAddMultCellToLeftReversed

let rec is_a_copy acc offset = function
  | Right r :: Add n :: rest, OptiNone
  | Right r :: Add n :: rest, OptiAddMultCellToRight ->
    is_a_copy ((offset + r, n) :: acc) (offset + r) (rest, OptiAddMultCellToRight)
  | Right r :: Sub n :: rest, OptiNone
  | Right r :: Sub n :: rest, OptiAddMultCellToRight ->
    is_a_copy ((offset + r, -n) :: acc) (offset + r) (rest, OptiAddMultCellToRight)
  | Left _ :: Sub 1 :: [], OptiAddMultCellToRight ->
    Some (AddMultCellToRight (List.rev acc))
    

  | Left l :: Add n :: rest, OptiNone
  | Left l :: Add n :: rest, OptiAddMultCellToLeft ->
    is_a_copy ((offset + l, n) :: acc) (offset + l) (rest, OptiAddMultCellToLeft)
  | Left l :: Sub n :: rest, OptiNone
  | Left l :: Sub n :: rest, OptiAddMultCellToLeft ->
    is_a_copy ((offset + l, -n) :: acc) (offset + l) (rest, OptiAddMultCellToLeft)
  | Right _ :: Sub 1 :: [], OptiAddMultCellToLeft ->
    Some (AddMultCellToLeft (List.rev acc))
    
  | Sub 1 :: (Right _ :: _ as rest), OptiNone
  | Sub 1 :: (Right _ :: _ as rest), OptiAddMultCellToRightReversed ->
    is_a_copy acc offset (rest, OptiAddMultCellToRightReversed)
  | Right r :: Add n :: rest, OptiAddMultCellToRightReversed ->
    is_a_copy ((offset + r, n) :: acc) (offset + r) (rest, OptiAddMultCellToRightReversed)
  | Right r :: Sub n :: rest, OptiAddMultCellToRightReversed ->
    is_a_copy ((offset + r, -n) :: acc) (offset + r) (rest, OptiAddMultCellToRightReversed)
  | [Left _], OptiAddMultCellToRightReversed ->
    Some (AddMultCellToRight (List.rev acc))

  | Sub 1 :: (Left _ :: _ as rest), OptiNone
  | Sub 1 :: (Left _ :: _ as rest), OptiAddMultCellToLeftReversed ->
    is_a_copy acc offset (rest, OptiAddMultCellToLeftReversed)
  | Left l :: Add n :: rest, OptiAddMultCellToLeftReversed ->
    is_a_copy ((offset + l, n) :: acc) (offset + l) (rest, OptiAddMultCellToLeftReversed)
  | Left l :: Sub n :: rest, OptiAddMultCellToLeftReversed ->
    is_a_copy ((offset + l, -n) :: acc) (offset + l) (rest, OptiAddMultCellToLeftReversed)
  | [Right _], OptiAddMultCellToLeftReversed ->
    Some (AddMultCellToLeft (List.rev acc))

  | _ -> None


let optimise_balanceed_loops loop =
  is_a_copy [] 0 (loop, OptiNone)

let optimise ast =
  let rec aux acc = function
    | [] -> List.rev acc
    | Loop (_, _, _, [Sub n]) :: rest when n = 1 -> 
      aux (ZeroCell::acc)  rest
    | Loop (Balanced, max_amplitude, last_io, stmts) :: rest -> (
      match optimise_balanceed_loops stmts with
      | None -> 
        let new_stmt = aux [] stmts in
        aux (Loop (Balanced, max_amplitude, last_io, new_stmt) :: acc) rest
      | Some new_stmt -> aux (new_stmt :: acc) rest
    )
    | Loop (balance, max_amplitude, last_io, stmts) :: rest ->
      let new_stmts = aux [] stmts in
      aux (Loop (balance, max_amplitude, last_io, new_stmts) :: acc) rest
    | (Program _)::_ -> assert false
    | stmt::rest ->
      aux (stmt::acc) rest
  in
  match ast with
  | Program (n, stmts) ->
    Program (n, aux [] stmts)
  | _ -> raise (Invalid_argument "Expected a Program AST node")