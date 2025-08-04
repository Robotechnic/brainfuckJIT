let compare_arrays array1 array2 =
  if Array.length array1 <> Array.length array2 then
    raise (Invalid_argument "compare_arrays: arrays have different lengths")
  else
    let length = Array.length array1 in
    let rec aux acc i =
      if i >= length then acc
      else if array1.(i) <> array2.(i) then (
        Format.eprintf "compare_arrays: arrays differ at index %d: %d vs %d@." i (Char.code @@ array1.(i)) (Char.code @@ array2.(i));
        aux false (i + 1))
      else aux acc (i + 1)
    in
    aux true 0

let compare_bigarrays array1 array2 =
  if Bigarray.Array1.dim array1 <> Bigarray.Array1.dim array2 then
    raise (Invalid_argument "compare_bigarrays: arrays have different dimensions")
  else
    let length = Bigarray.Array1.dim array1 in
    let rec aux acc i =
      if i >= length then acc
      else if Bigarray.Array1.get array1 i <> Bigarray.Array1.get array2 i then (
        Format.eprintf "compare_bigarrays: arrays differ at index %d: %d vs %d@." i (Char.code @@ Bigarray.Array1.get array1 i) (Char.code @@ Bigarray.Array1.get array2 i);
        aux false (i + 1))
      else aux acc (i + 1)
    in
    aux true 0

let compare_array_bigarray array1 array2 =
  if Array.length array1 <> Bigarray.Array1.dim array2 then
    raise (Invalid_argument "compare_array_bigarray: array and bigarray have different dimensions")
  else
    let length = Array.length array1 in
    let rec aux acc i =
      if i >= length then acc
      else (
        if (Array.get array1 i) <> (Bigarray.Array1.get array2 i) then (
          Format.eprintf "compare_array_bigarray: array and bigarray differ at index %d: %d vs %d@." i (Char.code @@ Array.get array1 i) (Char.code @@ Bigarray.Array1.get array2 i);
          aux false (i + 1))
        else aux acc (i + 1))
    in
    aux true 0

let with_stdin_stdout_capture input_string f =
  let (stdin_read, stdin_write) = Unix.pipe () in
  let (stdout_read, stdout_write) = Unix.pipe () in
  let old_stdin = Unix.dup Unix.stdin in
  let old_stdout = Unix.dup Unix.stdout in
  
  try
    let _ = Unix.write stdin_write (Bytes.of_string input_string) 0 (String.length input_string) in
    Unix.close stdin_write;
    
    Unix.dup2 stdin_read Unix.stdin;
    Unix.dup2 stdout_write Unix.stdout;
    
    let result = f () in
    
    flush_all ();
    
    Unix.close stdout_write;
    
    Unix.dup2 old_stdin Unix.stdin;
    Unix.dup2 old_stdout Unix.stdout;
    
    let rec read_all_output acc =
      try
        let buffer = Bytes.create 4096 in
        let bytes_read = Unix.read stdout_read buffer 0 4096 in
        if bytes_read = 0 then acc
        else 
          let chunk = Bytes.sub_string buffer 0 bytes_read in
          read_all_output (acc ^ chunk)
      with
      | Unix.Unix_error (Unix.EAGAIN, _, _) -> acc
      | Unix.Unix_error (Unix.EWOULDBLOCK, _, _) -> acc
    in
    let output = read_all_output "" in
    
    Unix.close stdin_read;
    Unix.close stdout_read;
    Unix.close old_stdin;
    Unix.close old_stdout;
    
    (result, output)
      
  with e ->
    (try Unix.close stdin_write with _ -> ());
    (try Unix.close stdin_read with _ -> ());
    (try Unix.close stdout_write with _ -> ());
    (try Unix.close stdout_read with _ -> ());
    (try Unix.dup2 old_stdin Unix.stdin with _ -> ());
    (try Unix.dup2 old_stdout Unix.stdout with _ -> ());
    (try Unix.close old_stdin with _ -> ());
    (try Unix.close old_stdout with _ -> ());
    raise e


let interpreted__optimized_compare ?(input="") code = 
  let ast = BrainfuckCompiler.Parser.parse code in
  let optimized = BrainfuckCompiler.Optimisation.optimise ast in
  
  let interpreted_memory = Array.make 30000 0 in
  let interpreted_output = snd @@ with_stdin_stdout_capture input (fun () ->
    BrainfuckCompiler.Interpreter.interpret ~terminal_mode:false ~memory:interpreted_memory ast) in

  let optimized_memory = Array.make 30000 0 in
  let optimized_output = snd @@ with_stdin_stdout_capture input (fun () ->
    BrainfuckCompiler.Interpreter.interpret ~terminal_mode:false ~memory:optimized_memory optimized) in
    
  if interpreted_output <> optimized_output then
    Format.eprintf "Output differs: Interpreted: %a, Optimized: %a@." BrainfuckCompiler.Utils.pp_string_hex interpreted_output BrainfuckCompiler.Utils.pp_string_hex optimized_output;

  let interpreted_memory = Array.map Char.chr interpreted_memory in
  let optimized_memory = Array.map Char.chr optimized_memory in
  compare_arrays interpreted_memory optimized_memory && interpreted_output = optimized_output

let interpreted__compiled_compare ?(input="") code = 
  let ast = BrainfuckCompiler.Parser.parse code in
  
  let interpreted_memory = Array.make 30000 0 in
  let interpreted_output = snd @@ with_stdin_stdout_capture input (fun () ->
    BrainfuckCompiler.Interpreter.interpret ~terminal_mode:false ~memory:interpreted_memory ast) in
  
  let compiled = BrainfuckCompiler.Compiler.compile ast in
  let (compiled_memory, compiled_output) = with_stdin_stdout_capture input (fun () ->
    ExecutableArray.execute ~flush_output:true (BrainfuckCompiler.Encoder.encode_asm compiled) ()) in
    
  if interpreted_output <> compiled_output then
    Format.eprintf "Output differs: Interpreted: %a, Compiled: %a@." BrainfuckCompiler.Utils.pp_string_hex interpreted_output BrainfuckCompiler.Utils.pp_string_hex compiled_output;

  let interpreted_memory = Array.map Char.chr interpreted_memory in

  compare_array_bigarray interpreted_memory compiled_memory && interpreted_output = compiled_output


let compiled__optimized_compare ?(input="") code = 
  let ast = BrainfuckCompiler.Parser.parse code in
  let compiled = BrainfuckCompiler.Compiler.compile ast in
  let optimized = BrainfuckCompiler.Optimisation.optimise ast in
  let optimized = BrainfuckCompiler.Compiler.compile optimized in

  let (compiled_memory, compiled_output) = with_stdin_stdout_capture input (fun () ->
    ExecutableArray.execute ~flush_output:true  (BrainfuckCompiler.Encoder.encode_asm compiled) ()) in
  let (optimized_memory, optimized_output) = with_stdin_stdout_capture input (fun () ->
    ExecutableArray.execute ~flush_output:true  (BrainfuckCompiler.Encoder.encode_asm optimized) ()) in

  if compiled_output <> optimized_output then
    Format.eprintf "Output differs: Compiled: %a, Optimized: %a@." BrainfuckCompiler.Utils.pp_string_hex compiled_output BrainfuckCompiler.Utils.pp_string_hex optimized_output;

  compare_bigarrays compiled_memory optimized_memory && compiled_output = optimized_output


let program_printer program = 
  let ast = BrainfuckCompiler.Parser.parse program in
  Format.asprintf "Program: %s@.AST: %a" program BrainfuckCompiler.Ast.pp ast

let program_printer_with_input (program, input) = 
  let ast = BrainfuckCompiler.Parser.parse program in
  Format.asprintf "Program: %s@.Input: %s@.AST: %a" program input BrainfuckCompiler.Ast.pp ast
  