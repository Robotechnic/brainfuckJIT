(* x86_64 instruction set *)

type reg = 
  | RAX | RBX | RCX | RDX | RSI | RDI | RSP | RBP
  | EAX | EBX | ECX | EDX | ESI | EDI | ESP | EBP
  | AX | BX | CX | DX | SI | DI | SP | BP
  | AL | BL | CL | DL | AH | BH | CH | DH
  | R8 | R9 | R10 | R11 | R12 | R13 | R14 | R15
  | R8D | R9D | R10D | R11D | R12D | R13D | R14D | R15D
  | R8W | R9W | R10W | R11W | R12W | R13W | R14W | R15W
  | R8B | R9B | R10B | R11B | R12B | R13B | R14B | R15B

type scale =
  | Byte
  | Word
  | Dword
  | Qword

type memory_address = {
  base: value;
  offset: value option;
}

and value =
  | Reg of reg (* Register *)
  | Imm of int (* Immediate value *)
  | Mem of memory_address (* Memory address *)

type condition =
  | EQUAL
  | NOT_EQUAL
  | LESS
  | LESS_EQUAL
  | GREATER
  | GREATER_EQUAL
  | ZERO


type instr =
  | Mov of value * value
  | Add of scale option * value * value
  | Sub of scale option * value * value
  | Cmp of scale option * value * value
  | Push of value
  | Pop of value
  | Call of value
  | Ret
  | Lea of reg * memory_address
  | Label of string
  | Jmp of string
  | Jcc of condition * string
  | Syscall

(* AT&T assembly syntax pretty-printer *)
let pp_reg fmt = function
| RAX -> Format.fprintf fmt "%%rax"
| RBX -> Format.fprintf fmt "%%rbx"
| RCX -> Format.fprintf fmt "%%rcx"
| RDX -> Format.fprintf fmt "%%rdx"
| RSI -> Format.fprintf fmt "%%rsi"
| RDI -> Format.fprintf fmt "%%rdi"
| RSP -> Format.fprintf fmt "%%rsp"
| RBP -> Format.fprintf fmt "%%rbp"
| EAX -> Format.fprintf fmt "%%eax"
| EBX -> Format.fprintf fmt "%%ebx"
| ECX -> Format.fprintf fmt "%%ecx"
| EDX -> Format.fprintf fmt "%%edx"
| ESI -> Format.fprintf fmt "%%esi"
| EDI -> Format.fprintf fmt "%%edi"
| ESP -> Format.fprintf fmt "%%esp"
| EBP -> Format.fprintf fmt "%%ebp"
| AX  -> Format.fprintf fmt "%%ax"  
| BX  -> Format.fprintf fmt "%%bx"
| CX  -> Format.fprintf fmt "%%cx"
| DX  -> Format.fprintf fmt "%%dx"
| SI  -> Format.fprintf fmt "%%si"
| DI  -> Format.fprintf fmt "%%di"
| SP  -> Format.fprintf fmt "%%sp"
| BP  -> Format.fprintf fmt "%%bp"
| AL  -> Format.fprintf fmt "%%al"
| BL  -> Format.fprintf fmt "%%bl"
| CL  -> Format.fprintf fmt "%%cl"
| DL  -> Format.fprintf fmt "%%dl"
| AH  -> Format.fprintf fmt "%%ah"
| BH  -> Format.fprintf fmt "%%bh"
| CH  -> Format.fprintf fmt "%%ch"
| DH  -> Format.fprintf fmt "%%dh"
| R8  -> Format.fprintf fmt "%%r8"
| R9  -> Format.fprintf fmt "%%r9"
| R10 -> Format.fprintf fmt "%%r10"
| R11 -> Format.fprintf fmt "%%r11"
| R12 -> Format.fprintf fmt "%%r12"
| R13 -> Format.fprintf fmt "%%r13"
| R14 -> Format.fprintf fmt "%%r14"
| R15 -> Format.fprintf fmt "%%r15"
| R8D -> Format.fprintf fmt "%%r8d"
| R9D -> Format.fprintf fmt "%%r9d"
| R10D -> Format.fprintf fmt "%%r10d"
| R11D -> Format.fprintf fmt "%%r11d"
| R12D -> Format.fprintf fmt "%%r12d"
| R13D -> Format.fprintf fmt "%%r13d"
| R14D -> Format.fprintf fmt "%%r14d"
| R15D -> Format.fprintf fmt "%%r15d"
| R8W -> Format.fprintf fmt "%%r8w"
| R9W -> Format.fprintf fmt "%%r9w"
| R10W -> Format.fprintf fmt "%%r10w"
| R11W -> Format.fprintf fmt "%%r11w"
| R12W -> Format.fprintf fmt "%%r12w"
| R13W -> Format.fprintf fmt "%%r13w"
| R14W -> Format.fprintf fmt "%%r14w"
| R15W -> Format.fprintf fmt "%%r15w"
| R8B -> Format.fprintf fmt "%%r8b"
| R9B -> Format.fprintf fmt "%%r9b"
| R10B -> Format.fprintf fmt "%%r10b"
| R11B -> Format.fprintf fmt "%%r11b"
| R12B -> Format.fprintf fmt "%%r12b"
| R13B -> Format.fprintf fmt "%%r13b"
| R14B -> Format.fprintf fmt "%%r14b"
| R15B -> Format.fprintf fmt "%%r15b"
let rec pp_memory_address fmt { base; offset} =
  match offset with
  | None -> Format.fprintf fmt "(%a)" pp_value base
  | Some off ->
      match off with
      | Reg r -> Format.fprintf fmt "(%a, %a)" pp_value base pp_reg r
      | Imm n -> Format.fprintf fmt "%d(%a)" n pp_value base
      | _ -> assert false
    
and pp_value fmt = function
  | Reg r -> pp_reg fmt r
  | Imm n -> Format.fprintf fmt "$%d" n
  | Mem addr -> pp_memory_address fmt addr

let scale_to_suffix = function
  | Some Byte -> "b" (* 8 bit*)
  | Some Word -> "w" (* 16 bit *)
  | Some Dword -> "l" (* 32 bit *)
  | Some Qword -> "q" (* 64 bit *)
  | None -> ""

let is_memory_address = function
  | Mem _ -> true
  | _ -> false

let is_register = function
  | Reg _ -> true
  | _ -> false

let is_immediate = function
  | Imm _ -> true
  | _ -> false

let make_memory_address ?offset base =
  if is_memory_address base then
    failwith "Base cannot be a memory address"
  else if Option.fold ~none:true ~some:is_memory_address offset then
    failwith "Offset cannot be a memory address"
  else
    Mem { base; offset }


let pp_instr fmt = function
  | Mov (dst, src) -> Format.fprintf fmt "mov %a, %a" pp_value dst pp_value src
  | Add (scale, dst, src) -> Format.fprintf fmt "add%s %a, %a" (scale_to_suffix scale) pp_value dst pp_value src
  | Sub (scale, dst, src) -> Format.fprintf fmt "sub%s %a, %a" (scale_to_suffix scale) pp_value dst pp_value src
  | Push value -> Format.fprintf fmt "push %a" pp_value value
  | Pop value -> Format.fprintf fmt "pop %a" pp_value value
  | Call value -> Format.fprintf fmt "call %a" pp_value value
  | Ret -> Format.fprintf fmt "ret"
  | Jmp label -> Format.fprintf fmt "jmp %s" label
  | Label name -> Format.fprintf fmt "%s:" name
  | Jcc (cond, value) ->
      let cond_str = match cond with
        | EQUAL -> "je"
        | NOT_EQUAL -> "jne"
        | LESS -> "jl"
        | LESS_EQUAL -> "jle"
        | GREATER -> "jg"
        | GREATER_EQUAL -> "jge"
        | ZERO -> "jz"
      in
      Format.fprintf fmt "%s %s" cond_str value
  | Cmp (scale, lop, rop) ->
      Format.fprintf fmt "cmp%s %a, %a" (scale_to_suffix scale) pp_value lop pp_value rop
  | Lea (reg, addr) ->
      Format.fprintf fmt "lea %a, %a" pp_reg reg pp_memory_address addr
  | Syscall -> Format.fprintf fmt "syscall"

let pp_program fmt program =
  Format.fprintf fmt "@[<v>%a@]"
    (Format.pp_print_list ~pp_sep:Format.pp_print_cut pp_instr) program


let mov src dst =
  match src, dst with
  | Reg _, Reg _
  | Reg _, Mem _
  | Mem _, Reg _
  | Imm _, Reg _
  | Imm _, Mem _ -> Mov (src, dst)
  | _ -> failwith "Invalid MOV instruction"

let add ?scale src dst =
  match src, dst with
  | Reg _, Reg _
  | Reg _, Mem _
  | Mem _, Reg _
  | Imm _, Reg _
  | Imm _, Mem _ -> Add (scale, src, dst)
  | _ -> failwith "Invalid ADD instruction"

let sub ?scale src dst =
  match src, dst with
  | Reg _, Reg _
  | Reg _, Mem _
  | Mem _, Reg _
  | Imm _, Reg _
  | Imm _, Mem _ -> Sub (scale, src, dst)
  | _ -> failwith "Invalid SUB instruction"

let push value = Push value

let pop value =
  match value with
  | Reg _ 
  | Mem _ -> Pop value
  | _ -> failwith "Invalid POP instruction"

let call value =
  match value with
  | Reg _
  | Mem _ -> Call value
  | _ -> failwith "Invalid CALL instruction"

let ret () = Ret

let jmp value = Jmp value

let jcc cond value = Jcc (cond, value)

let cmp ?scale lop rop =
  match lop, rop with
  | Reg _, Reg _
  | Reg _, Mem _
  | Mem _, Reg _
  | Imm _, Reg _
  | Imm _, Mem _ -> Cmp (scale, lop, rop)
  | _ -> failwith "Invalid CMP instruction"

let lea reg addr = Lea (reg, addr)

let label name = Label name

let syscall () = Syscall


let fresh_label =
  let counter = ref 0 in
  fun () ->
    let label = Printf.sprintf "L%d" !counter in
    incr counter;
    label

let pointer = Reg R12
let pointer_addr = make_memory_address ~offset:(Reg R12) (Reg RSI)


let compile (prog: Ast.ast) =
  let rec aux = function
    | Ast.Add n ->
        [ add ~scale:Byte (Imm n) pointer_addr ]
    | Ast.Sub n ->
        [ sub ~scale:Byte (Imm n) pointer_addr ]
    | Ast.Left n ->
      let left_label = fresh_label () in
      [
        sub ~scale:Qword (Imm n) pointer;
        jcc GREATER_EQUAL left_label;
        add ~scale:Qword (Imm 30000) pointer; (* wrap around if negative *)
        label left_label;
      ]
    | Ast.Right n ->
      let right_label = fresh_label () in
      [
        add ~scale:Qword (Imm n) pointer;
        cmp ~scale:Qword (Imm 30000) pointer;
        jcc LESS right_label;
        sub ~scale:Qword (Imm 30000) pointer; (* wrap around if exceeds 30000 *)
        label right_label;
      ]
    | Ast.Output ->
        [
          mov (Imm 1) (Reg RAX); (* syscall number for sys_write *)
          mov (Imm 1) (Reg RDI); (* file descriptor 1 (stdout) *)
          mov (Imm 1) (Reg RDX); (* number of bytes to write *)
          syscall ();
        ]
    | Ast.Input ->
        [
          mov (Imm 0) (Reg RAX); (* syscall number for sys_read *)
          mov (Imm 0) (Reg RDI); (* file descriptor 0 (stdin) *)
          mov (Imm 1) (Reg RDX); (* number of bytes to read *)
          syscall ();
        ]
    | Ast.Program (_,instrs) ->
      List.flatten (List.map aux instrs)
    | Ast.Loop (_,_,body) ->
      let start_label = fresh_label () in
      let end_label = start_label ^ "_end" in
      let body = List.flatten (List.map aux body) in
      [
        label start_label;
        cmp ~scale:Byte (Imm 0) pointer_addr;
        jcc EQUAL end_label;
      ] 
      @ body
      @ [
        jmp start_label;
        label end_label;
      ]
  in
  let function_begin = [
    mov (Reg RDI) (Reg RSI);
    mov (Imm 0) (Reg R12);
  ] in
  let function_end = [
    ret ();
  ] in
  let body = aux prog in
  function_begin @ body @ function_end


let output_c_file filename program =
  let oc = open_out filename in
  let fmt = Format.formatter_of_out_channel oc in
  Format.fprintf fmt "#include <termios.h>@.";
  Format.fprintf fmt "extern void bf(unsigned char *memory);@.";
  Format.fprintf fmt "asm(R\"(";
  Format.fprintf fmt "%a" pp_program (label "bf" :: program);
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
  Format.fprintf fmt "}@]@.";