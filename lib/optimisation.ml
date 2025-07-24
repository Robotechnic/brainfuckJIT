
let optimise ast =
  let rec aux = function
    | Ast.Loop (_, _, _, [Ast.Sub n]) when n = 1 -> Ast.ZeroCell
    | Ast.Loop (balance, max_amplitude, last_io, stmts) ->
      let new_stmts = List.map aux stmts in
      Ast.Loop (balance, max_amplitude, last_io, new_stmts)
    | Ast.Program _ -> assert false
    | other -> other
  in
  match ast with
  | Ast.Program (n, stmts) ->
    Ast.Program (n, List.map aux stmts)
  | _ -> raise (Invalid_argument "Expected a Program AST node")