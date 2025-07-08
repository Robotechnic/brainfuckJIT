let usage = "Usage: brainfuckCompiler [options] <file>"

type options = {
  mutable input_file: string option;
  mutable ast_output: bool;
  mutable asm_output: bool;
  mutable use_jit: bool;
  mutable optimise: bool;
}

let parse_args () =
  let options = { input_file = None; ast_output = false; asm_output = false; use_jit = false; optimise = false } in
  let speclist = [
    ("-a", Arg.Bool (fun v -> options.ast_output <- v), "Print compiler output instead of interpreting it");
    ("-c", Arg.Bool (fun v -> options.asm_output <- v), "Print assembly output instead of interpreting it");
    ("-jit", Arg.Bool (fun v -> options.use_jit <- v), "Use JIT compilation instead of interpreting");
    ("-O", Arg.Bool (fun v -> options.optimise <- v), "Enable optimisations");
  ] in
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
    let open BrainfuckCompiler in
    let parsed = Parser.parse_file file in
    let parsed = if options.optimise then
      Optimisation.optimise parsed
    else
      parsed
    in
    if options.ast_output then
      Format.printf "AST:@.%a@." Ast.pp parsed
    else if options.use_jit || options.asm_output then (
      let compiled = Compiler.compile parsed in
      if options.asm_output then
        Format.printf "Compiled Instructions:@.%a@." Compiler.pp_program compiled;
      if options.use_jit then
        Compiler.output_c_file "asm_output.c" compiled)
    else
      Interpreter.interpret parsed