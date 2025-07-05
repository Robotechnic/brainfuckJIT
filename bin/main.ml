let usage = "Usage: brainfuckCompiler [options] <file>"

type options = {
  mutable input_file: string option;
}

let parse_args () =
  let options = { input_file = None } in
  let speclist = [] in
  Arg.parse
    speclist
    (fun arg ->
      match options.input_file with
      | None -> 
        if not @@ Sys.file_exists arg then
          raise (Arg.Bad ("Input file does not exist: " ^ arg));
        if not @@ Sys.is_regular_file arg then
          raise (Arg.Bad ("Input file is not a file: " ^ arg));
        options.input_file <- Some arg
      | Some _ -> 
        raise (Arg.Bad "Only one input file is allowed."))
    usage;
  options

let () =
  let options = parse_args () in
  match options.input_file with
  | None -> prerr_endline "No input file specified."; exit 1
  | Some file -> 
    Parser.parse_file file
    |> Interpreter.interpret;