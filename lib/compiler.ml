open Asm

(*
Registers used:
- RAX: Syscall id
- RDI: File descriptor (0 for stdin, 1 for stdout)
- RSI: Pointer to the memory address for input/output
- RDX: Number of bytes to read/write

- R12: Index to the current cell (memory address)
- R13: Temporary register for calculations
- R14: Base address of the memory (used for pointer arithmetic)

*)

let fresh_label =
  let counter = ref 0 in
  fun () ->
    let label = Printf.sprintf "L%d" !counter in
    incr counter;
    label

let pointer = Reg R12
let pointer_addr = make_memory_address ~base:R14 ~index:R12 ()

type overflow_strategy =
  | Check
  | WrapAround
  | Nothing


let overflow_strategy check_overflow count n =
  let count = count mod 30000 in
  if not check_overflow then
    if count + n < 0 then
      WrapAround
    else if count + n > 299999 then
      WrapAround
    else
      Nothing
  else
    Check

let should_check_overflow = function
  | Ast.Balanced -> false
  | _ -> true


let compile_left_instr count check_overflow n =
  let strategy = overflow_strategy check_overflow count (-n) in
  match strategy with
  | Check ->
      let left_label = fresh_label () in
      [
        sub ~scale:Qword (imm n) pointer;
        jcc GREATER_EQUAL left_label;
        add ~scale:Qword (imm 30000) pointer; (* wrap around if negative *)
        label left_label;
      ]
  | WrapAround ->
      [
        add ~scale:Qword (imm (30000 - n)) pointer; (* wrap around because we know it will be negative *)
      ]
  | Nothing ->
      [
        sub ~scale:Qword (imm n) pointer;
      ]

let compile_right_instr count check_overflow n =
  let strategy = overflow_strategy check_overflow count n in
  match strategy with
  | Check ->
    let right_label = fresh_label () in
    [
      add ~scale:Qword (imm n) pointer;
      cmp ~scale:Qword (imm 30000) pointer;
      jcc LESS right_label;
      sub ~scale:Qword (imm 30000) pointer; (* wrap around if exceeds 30000 *)
      label right_label;
    ]
  | WrapAround ->
    [
      add ~scale:Qword (imm (30000 - n)) pointer; (* wrap around because we know it will exceed 30000 *)
    ]
  | Nothing ->
    [
      add ~scale:Qword (imm n) pointer;
    ]

let compile_output prev_io =
  (match prev_io with
  | Ast.NoIO -> [
      mov (imm 1) (Reg RAX); (* syscall number for sys_write *)
      mov (imm 1) (Reg RDI); (* file descriptor 1 (stdout) *)
      mov (imm 1) (Reg RDX); (* number of bytes to write *)
    ]
  | Ast.IoInput 
  | Ast.MixedIO -> [
      mov (imm 1) (Reg RAX); (* syscall number for sys_write *)
      mov (imm 1) (Reg RDI); (* file descriptor 1 (stdout) *)
    ]
  | Ast.IoOutput -> []) @ [
    lea RSI pointer_addr;
    syscall ()
  ], Ast.IoOutput
  
let compile_input prev_io =
  (match prev_io with
  | Ast.NoIO -> [
      mov (imm 0) (Reg RAX); (* syscall number for sys_read *)
      mov (imm 0) (Reg RDI); (* file descriptor 0 (stdin) *)
      mov (imm 1) (Reg RDX); (* number of bytes to read *)
    ]
  | Ast.IoOutput 
  | Ast.MixedIO -> [
      mov (imm 0) (Reg RAX); (* syscall number for sys_read *)
      mov (imm 0) (Reg RDI); (* file descriptor 0 (stdin) *)
    ]
  | Ast.IoInput -> []) @ [
    lea RSI pointer_addr;
    syscall ()
  ], Ast.IoInput


let compile (prog: Ast.ast) =
  let rec aux ((count, check_overflow, prev_io) as acc) = function
    | Ast.Add n ->
        [ add ~scale:Byte (imm n) (Mem pointer_addr) ], acc
    | Ast.Sub n ->
        [ sub ~scale:Byte (imm n) (Mem pointer_addr) ], acc
    | Ast.Left n ->
      compile_left_instr count check_overflow n, (count - n, check_overflow, prev_io)
    | Ast.Right n ->
      compile_right_instr count check_overflow n, (count + n, check_overflow, prev_io)
    | Ast.Output ->
        let (output_instr, new_prev_io) = compile_output prev_io in
        output_instr, (count, check_overflow, new_prev_io)
    | Ast.Input ->
        let (input_instr, new_prev_io) = compile_input prev_io in
        input_instr, (count, check_overflow, new_prev_io)
    | Ast.ZeroCell ->
        [ mov ~scale:Byte (imm 0) (Mem pointer_addr) ], (count, check_overflow, prev_io)
    | Ast.Program (_,instrs) ->
      let (body, _, _, _) = List.fold_left (fun (body, count, check_overflow, prev_io) element ->
        let (new_body, (new_count, new_overflow, new_prev_io)) = aux (count, check_overflow, prev_io) element in
        (body @ new_body, new_count, new_overflow || check_overflow, new_prev_io)
      ) ([], count, check_overflow, Ast.NoIO) instrs in
      body, (count, check_overflow, prev_io)
    | Ast.Loop (balance, _, last_io, body) ->
      let start_label = fresh_label () in
      let end_label = start_label ^ "_end" in
      let check_overflow = check_overflow || should_check_overflow balance in
      let (body, _, _, _) = List.fold_left (fun (body, count, check_overflow, prev_io) element -> 
        let (new_body, (new_count, new_overflow, prev_io)) = aux (count, check_overflow, prev_io) element in
        (body @ new_body, new_count, new_overflow, prev_io)
      ) ([], count, check_overflow, Ast.join_io last_io prev_io) body in
      [
        label start_label;
        cmp ~scale:Byte (imm 0) (Mem pointer_addr);
        jcc EQUAL end_label;
      ] 
      @ body
      @ [
        jmp start_label;
        label end_label;
      ], (count, check_overflow, Ast.join_io last_io prev_io)
  in
  let function_begin = [
    mov (Reg RDI) (Reg R14);
    mov (imm 0) (Reg R12);
  ] in
  let function_end = [
    ret ();
  ] in
  let (body, _) = aux (0, false, Ast.NoIO) prog in
  function_begin @ body @ function_end


let output_c_file filename program =
  let oc = open_out filename in
  let fmt = Format.formatter_of_out_channel oc in
  Format.fprintf fmt "#include <termios.h>@.";
  Format.fprintf fmt "extern void bf(unsigned char *memory);@.";
  Format.fprintf fmt "asm(R\"(";
  Format.fprintf fmt "%a" ATTPrinter.pp_program (label "bf" :: program);
  Format.fprintf fmt ")\");@.";
  Format.fprintf fmt "int main()@[<v 1> {@,";
  Format.fprintf fmt "unsigned char data[30000] = {0};@,";
  Format.fprintf fmt "struct termios hold;@,";
  Format.fprintf fmt "if (tcgetattr(0, &hold) == -1)@[<v 1> {@,";
  Format.fprintf fmt "    return 1;@,";
  Format.fprintf fmt "}@]@,";
  Format.fprintf fmt "struct termios term = hold;@,";
  Format.fprintf fmt "term.c_lflag &= ~ICANON;@,";
  Format.fprintf fmt "tcsetattr(0, TCSANOW, &term);@,";
  Format.fprintf fmt "bf(data);@,";
  Format.fprintf fmt "tcsetattr(0, TCSANOW, &hold);@,";
  Format.fprintf fmt "return 0;@,";
  Format.fprintf fmt "}@]@."


let encode_asm program =
  let bin_program = List.fold_left (fun acc instr -> Encoder.encode_instr instr acc) [] program in
  List.rev bin_program

