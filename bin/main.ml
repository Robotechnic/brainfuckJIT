let usage = "Usage: brainfuckCompiler [options] <file>"

type options = {
  mutable input_file: string option;
  mutable ast_output: bool;
  mutable intel_output: bool;
  mutable att_output: bool;
  mutable use_jit: bool;
  mutable output_c_file: string option;
  mutable hex_output: bool;
  mutable optimise: bool;
}

let parse_args () =
  let options = { 
    input_file = None; 
    ast_output = false; 
    intel_output = false; 
    att_output = false; 
    use_jit = false; 
    optimise = false; 
    output_c_file = None; 
    hex_output = false 
  } in
  let speclist = [
    ("-a", Arg.Bool (fun v -> options.ast_output <- v), "Print compiler output instead of interpreting it");
    ("-intel", Arg.Bool (fun v -> options.intel_output <- v), "Print assembly output instead of interpreting it");
    ("-att", Arg.Bool (fun v -> options.att_output <- v), "Print assembly output in AT&T syntax instead of Intel syntax");
    ("-jit", Arg.Bool (fun v -> options.use_jit <- v), "Use JIT compilation instead of interpreting");
    ("-hex", Arg.Bool (fun v -> options.hex_output <- v), "Output compiled code in hex format");
    ("-c", Arg.String (fun f -> options.output_c_file <- Some f), "Output compiled code to a C file");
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
    else if options.use_jit || options.att_output || options.intel_output || options.output_c_file <> None || options.hex_output then (
      let compiled = Compiler.compile parsed in
      if options.att_output then
        Format.printf "Compiled Instructions (AT & T syntax):@.%a@." Asm.ATTPrinter.pp_program compiled
      else if options.intel_output then
        Format.printf "Compiled Instructions (Intel syntax):@.%a@." Asm.IntelPrinter.pp_program compiled
      else if options.output_c_file <> None then
        Compiler.output_c_file (Option.get options.output_c_file) compiled
      else if options.hex_output then
        let compiled = Encoder.encode_asm compiled in
        Format.printf "Hex Output:@.%a@." Encoder.pp_buffer compiled
      else if options.use_jit then
        let compiled = Encoder.encode_asm compiled in
        let termio = Unix.tcgetattr Unix.stdin in
        Unix.tcsetattr Unix.stdin Unix.TCSADRAIN { termio with Unix.c_icanon = false };
        ExecutableArray.execute compiled () |> ignore;
        Unix.tcsetattr Unix.stdin Unix.TCSADRAIN termio)
    else
      Interpreter.interpret parsed