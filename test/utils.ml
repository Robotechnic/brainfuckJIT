let compare_arrays array1 array2 =
  if Array.length array1 <> Array.length array2 then
    false
  else
    let length = Array.length array1 in
    let rec aux i =
      if i >= length then true
      else if array1.(i) <> array2.(i) then false else aux (i + 1)
    in
    aux 0

let compare_bigarrays array1 array2 =
  if Bigarray.Array1.dim array1 <> Bigarray.Array1.dim array2 then
    false
  else
    let lenght = Bigarray.Array1.dim array1 in
    let rec aux i =
      if i >= lenght then true
      else if Bigarray.Array1.get array1 i <> Bigarray.Array1.get array2 i then false else aux (i + 1)
    in
    aux 0

let compare_array_bigarray array1 array2 =
  if Array.length array1 <> Bigarray.Array1.dim array2 then
    false
  else
    let lenght = Array.length array1 in
    let rec aux i =
      if i >= lenght then true
      else if array1.(i) <> Bigarray.Array1.get array2 i then false
      else aux (i + 1)
    in
    aux 0


let interpreted__optimized_compare code = 
  let ast = BrainfuckCompiler.Parser.parse code in
  let optimized = BrainfuckCompiler.Optimisation.optimise ast in
  
  let interpreted_memory = Array.make 30000 0 in
  BrainfuckCompiler.Interpreter.interpret ~memory:interpreted_memory ast;
  let optimized_memory = Array.make 30000 0 in
  BrainfuckCompiler.Interpreter.interpret ~memory:optimized_memory optimized;


  let interpreted_memory = Array.map Char.chr interpreted_memory in
  let optimized_memory = Array.map Char.chr optimized_memory in
  compare_arrays interpreted_memory optimized_memory

let interpreted__compiled_compare code = 
  let ast = BrainfuckCompiler.Parser.parse code in
  let compiled = BrainfuckCompiler.Compiler.compile ast in
  let interpreted_memory = Array.make 30000 0 in
  BrainfuckCompiler.Interpreter.interpret ~memory:interpreted_memory ast;
  let compiled_memory = ExecutableArray.execute (BrainfuckCompiler.Encoder.encode_asm compiled) () in
  
  let interpreted_memory = Array.map Char.chr interpreted_memory in
  compare_array_bigarray interpreted_memory compiled_memory


let compiled__optimized_compare code = 
  let ast = BrainfuckCompiler.Parser.parse code in
  let compiled = BrainfuckCompiler.Compiler.compile ast in
  let optimized = BrainfuckCompiler.Optimisation.optimise ast in
  let optimized = BrainfuckCompiler.Compiler.compile optimized in

  
  let compiled_memory = ExecutableArray.execute (BrainfuckCompiler.Encoder.encode_asm compiled) () in
  let optimized_memory = ExecutableArray.execute (BrainfuckCompiler.Encoder.encode_asm optimized) () in

  compare_bigarrays compiled_memory optimized_memory


let program_printer program = 
  let ast = BrainfuckCompiler.Parser.parse program in
  Format.asprintf "Program: %s@.AST: %a" program BrainfuckCompiler.Ast.pp ast;