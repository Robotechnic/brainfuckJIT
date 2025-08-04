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
  mutable print_memory: bool;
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
    hex_output = false;
    print_memory = false;
  } in
  let speclist = [
    ("-a", Arg.Bool (fun v -> options.ast_output <- v), "Print compiler output instead of interpreting it");
    ("-intel", Arg.Bool (fun v -> options.intel_output <- v), "Print assembly output instead of interpreting it");
    ("-att", Arg.Bool (fun v -> options.att_output <- v), "Print assembly output in AT&T syntax instead of Intel syntax");
    ("-jit", Arg.Bool (fun v -> options.use_jit <- v), "Use JIT compilation instead of interpreting");
    ("-hex", Arg.Bool (fun v -> options.hex_output <- v), "Output compiled code in hex format");
    ("-c", Arg.String (fun f -> options.output_c_file <- Some f), "Output compiled code to a C file");
    ("-O", Arg.Bool (fun v -> options.optimise <- v), "Enable optimisations");
    ("-print-memory", Arg.Bool (fun v -> options.print_memory <- v), "Print memory after execution");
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
  let open BrainfuckCompiler in
  let ast = match options.input_file with
    | None ->
      Parser.parse_stream stdin
    | Some file ->
      Parser.parse_file file in
  let ast = if options.optimise then
      Optimisation.optimise ast
    else
      ast
  in
  if options.ast_output then
    Format.printf "AST:@.%a@." Ast.pp ast
  else if options.use_jit || options.att_output || options.intel_output || options.output_c_file <> None || options.hex_output then (
    let compiled = Compiler.compile ast in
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
      let memory = ExecutableArray.execute ~flush_output:true compiled () in
      Unix.tcsetattr Unix.stdin Unix.TCSADRAIN termio;
      if options.print_memory then
        Format.printf "Memory after execution:@.%a@." (Utils.pp_print_bigarray Utils.pp_hex_char)  memory
      else
        Format.printf "@.Execution completed successfully.@.")
  else
    let memory = Array.make 30000 0 in
    Interpreter.interpret ~memory ast;
    let memory = Array.map Char.chr memory in
    if options.print_memory then
      Format.printf "Memory after execution:@.%a@." (Format.pp_print_array ~pp_sep:Format.pp_print_space Utils.pp_hex_char) memory
    else
      Format.printf "@.Execution completed successfully.@."