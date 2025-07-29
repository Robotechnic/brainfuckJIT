let get1char () =
  let termio = Unix.tcgetattr Unix.stdin in
  let () =
    Unix.tcsetattr Unix.stdin Unix.TCSADRAIN
      { termio with Unix.c_icanon = false } in
  let res = input_char stdin in
  Unix.tcsetattr Unix.stdin Unix.TCSADRAIN termio;
  res

let interpret bf =
  let memory = Array.make 30000 0 in
  let rec exec pointer = function
    | Ast.Add n ->
      memory.(pointer) <- (memory.(pointer) + n) mod 256;
      pointer
    | Ast.Sub n ->
      memory.(pointer) <- (memory.(pointer) - n + 256) mod 256;
      pointer
    | Ast.Right n ->
      (pointer + n) mod Array.length memory
    | Ast.Left n ->
      (pointer - n + Array.length memory) mod Array.length memory
    | Ast.Output ->
      print_char (Char.chr memory.(pointer));
      pointer
    | Ast.ZeroCell ->
      memory.(pointer) <- 0;
      pointer
    | Ast.Input ->
      flush stdout;
      let c = get1char () in
      memory.(pointer) <- Char.code c;
      pointer
    | Ast.Loop (_,_,_,stmts) ->
      let rec loop ptr =
        if memory.(ptr) <> 0 then
          let new_ptr = List.fold_left exec ptr stmts in
          loop new_ptr
        else
          ptr
      in
      loop pointer
    | Ast.AddMultCellToLeft lst ->
      List.iter (fun (dst, multiplier) ->
        memory.((pointer + dst) mod Array.length memory) <-
          (memory.((pointer + dst) mod Array.length memory) +
           multiplier * memory.(pointer)) mod 256;
        memory.(pointer) <- 0) lst;
      pointer
    | Ast.AddMultCellToRight lst ->
      List.iter (fun (dst, multiplier) ->
        memory.((pointer + dst) mod Array.length memory) <-
          (memory.((pointer + dst) mod Array.length memory) +
           multiplier * memory.(pointer)) mod 256;
        memory.(pointer) <- 0) lst;
      pointer
    | Ast.Program (_, stmts) ->
      List.fold_left exec pointer stmts
  in
  exec 0 bf |> ignore