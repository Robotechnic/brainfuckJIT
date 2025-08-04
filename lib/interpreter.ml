let get1char ?(terminal_mode=true) () =
  if terminal_mode then
    let termio = Unix.tcgetattr Unix.stdin in
    let () =
      Unix.tcsetattr Unix.stdin Unix.TCSADRAIN
        { termio with Unix.c_icanon = false } in
    let res = input_char stdin in
    Unix.tcsetattr Unix.stdin Unix.TCSADRAIN termio;
    res
  else
    input_char stdin
(**
 Reads a single character from stdin. 
 If [terminal_mode] is set to [true], it reads a character in non-canonical mode, allowing immediate input without waiting for a newline.
*)

let signmod a b =
  let res = a mod b in
  if res < 0 then res + b else res

let interpret ?(terminal_mode=true) ?(output_function=print_char) ~memory bf=
  let rec exec pointer = function
    | Ast.Add n ->
      memory.(pointer) <- (memory.(pointer) + n) mod 256;
      pointer
    | Ast.Sub n ->
      memory.(pointer) <- (signmod (memory.(pointer) - n) 256) mod 256;
      pointer
    | Ast.Right n ->
      (pointer + n) mod Array.length memory
    | Ast.Left n ->
      signmod (pointer - n) (Array.length memory)
    | Ast.Output ->
      output_function (Char.chr memory.(pointer));
      pointer
    | Ast.ZeroCell ->
      memory.(pointer) <- 0;
      pointer
    | Ast.Input ->
      flush stdout;
      let c = get1char ~terminal_mode () in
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
      let curr_val = memory.(pointer) in
      List.iter (fun (dst, multiplier) ->
        let idx = signmod (pointer - dst) (Array.length memory) in
        memory.(idx) <- abs (memory.(idx) + multiplier * curr_val)
      ) lst;
      memory.(pointer) <- 0;
      pointer
    | Ast.AddMultCellToRight lst ->
      let curr_val = memory.(pointer) in
      List.iter (fun (dst, multiplier) ->
        let idx = (pointer + dst) mod Array.length memory in
        memory.(idx) <- abs (memory.(idx) + multiplier * curr_val);
      ) lst;
      memory.(pointer) <- 0;
      pointer
    | Ast.Program (_, stmts) ->
      List.fold_left exec pointer stmts
  in
  exec 0 bf |> ignore