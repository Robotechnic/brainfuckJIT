(* x86_64 instruction set *)
type reg = 
  | RAX | RBX | RCX | RDX | RSI | RDI | RSP | RBP
  | EAX | EBX | ECX | EDX | ESI | EDI | ESP | EBP
  | AX | BX | CX | DX | SI | DI | SP | BP
  | AL | BL | CL | DL | SIL | DIL
  (* AH, BH, CH and DH are not supported here because they lead to edges cases I don't want to deal with *)
  | R8 | R9 | R10 | R11 | R12 | R13 | R14 | R15
  | R8D | R9D | R10D | R11D | R12D | R13D | R14D | R15D
  | R8W | R9W | R10W | R11W | R12W | R13W | R14W | R15W
  | R8B | R9B | R10B | R11B | R12B | R13B | R14B | R15B

type scale =
  | Byte
  | Word
  | Dword
  | Qword

let pp_scale fmt = function
  | Byte -> Format.fprintf fmt "byte"
  | Word -> Format.fprintf fmt "word"
  | Dword -> Format.fprintf fmt "dword"
  | Qword -> Format.fprintf fmt "qword"

type memory_address = 
  | RegAddr of reg * int option (* Register with optional displacement *)
  | DisplacementAddr of {
      displacement: int;
      index: reg option;
      scale: scale option;
    }
  | MemAddr of {
      base: reg;
      index: reg;
      scale: scale option;
      displacement: int option;
    } (* Memory address with optional displacement *)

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
  | FLAG_S
  | FLAG_Z
  | FLAG_P


type instr =
  | NoneInstr (* No operation, won't generate any code *)
  | Mov of scale option * value * value
  | Cmov of scale option * condition * value * value
  | Add of scale option * value * value
  | Sub of scale option * value * value
  | IMul of scale option * reg * value * int option
  | Cmp of scale option * value * value
  | Push of value
  | Pop of value
  | Call of string
  | CallReg of reg
  | Ret
  | Lea of reg * memory_address
  | Label of string
  | Jmp of string
  | Jcc of condition * string
  | Annotation of (Format.formatter -> unit -> unit)
  | Syscall

let is_memory_address = function
  | Mem _ -> true
  | _ -> false

let is_register = function
  | Reg _ -> true
  | _ -> false

let is_immediate = function
  | Imm _ -> true
  | _ -> false

let reg_size = function
  | RAX | RBX | RCX | RDX | RSI | RDI | RSP | RBP
  | R8 | R9 | R10 | R11 | R12 | R13 | R14 | R15 -> 8
  | EAX | EBX | ECX | EDX | ESI | EDI | ESP | EBP
  | R8D | R9D | R10D | R11D | R12D | R13D | R14D | R15D -> 4
  | AX  | BX  | CX  | DX  | SI  | DI  | SP  | BP
  | R8W | R9W | R10W | R11W | R12W | R13W | R14W | R15W -> 2
  | AL  | BL  | CL  | DL  | SIL | DIL
  | R8B | R9B | R10B | R11B | R12B | R13B | R14B | R15B -> 1

let imm_size (imm: int) =
  if imm >= -128 && imm <= 127 then 1
  else if imm >= -32768 && imm <= 32767 then 2
  else if imm >= -0x80000000 && imm <= 0x7FFFFFFF then 4
  else 8

let imm_scale (imm: int) =
  if imm >= -128 && imm <= 127 then Byte
  else if imm >= -32768 && imm <= 32767 then Word
  else if imm >= -0x80000000 && imm <= 0x7FFFFFFF then Dword
  else Qword

let scale_size = function
  | Byte -> 1
  | Word -> 2
  | Dword -> 4
  | Qword -> 8

let reg_scale = function
  | RAX | RBX | RCX | RDX | RSI | RDI | RSP | RBP
  | R8 | R9 | R10 | R11 | R12 | R13 | R14 | R15 -> Qword
  | EAX | EBX | ECX | EDX | ESI | EDI | ESP | EBP
  | R8D | R9D | R10D | R11D | R12D | R13D | R14D | R15D -> Dword
  | AX  | BX  | CX  | DX  | SI  | DI  | SP  | BP
  | R8W | R9W | R10W | R11W | R12W | R13W | R14W | R15W -> Word
  | AL  | BL  | CL  | DL  | SIL | DIL
  | R8B | R9B | R10B | R11B | R12B | R13B | R14B | R15B -> Byte

let reg64bit = function
  | RAX | RBX | RCX | RDX | RSI | RDI | RSP | RBP
  | R8 | R9 | R10 | R11 | R12 | R13 | R14 | R15
  | R8D | R9D | R10D | R11D | R12D | R13D | R14D | R15D
  | R8W | R9W | R10W | R11W | R12W | R13W | R14W | R15W
  | R8B | R9B | R10B | R11B | R12B | R13B | R14B | R15B -> true
  | _ -> false
(* Registers only available in 64-bit mode *)

let need_reg_extension = function
  | R8 | R9 | R10 | R11 | R12 | R13 | R14 | R15
  | R8D | R9D | R10D | R11D | R12D | R13D | R14D | R15D
  | R8W | R9W | R10W | R11W | R12W | R13W | R14W | R15W
  | R8B | R9B | R10B | R11B | R12B | R13B | R14B | R15B -> true
  | _ -> false

let val64bit = function
  | Imm n -> n >= -0x80000000 && n <= 0x7fffffff
  | Reg r -> reg64bit r
  | Mem MemAddr { base; index; scale; _ } ->
    reg64bit base || reg64bit index || Option.fold ~none:false ~some:(fun s -> s = Qword) scale
  | Mem RegAddr (r, _) -> reg64bit r
  | Mem DisplacementAddr _ -> false

let is_64bit_mode instr = 
  match instr with
  | Add (Some Qword, _, _)
  | Sub (Some Qword, _, _)
  | Mov (Some Qword, _, _)
  | Cmp (Some Qword, _, _)-> true
  | Add (_, v1, v2)
  | Sub (_, v1, v2)
  | Mov (_, v1, v2)
  | Cmp (_, v1, v2) ->
    val64bit v1 && val64bit v2
  | Lea (reg, addr) ->
    reg64bit reg || val64bit (Mem addr)
  | Push v
  | Pop v ->
    val64bit v
  | _ -> false


let is_stack_related_reg = function
  | RSP | ESP | SP | RBP | EBP | BP 
  | R12 | R12D | R12W | R12B
  | R13 | R13D | R13W | R13B -> true
  | _ -> false

let is_stack_reg = function
  | RSP | ESP | SP -> true
  | _ -> false

let make_memory_address ?base ?index ?scale ?displacement () =
  match base, index, scale, displacement with
  | Some b, None, None, None
  | Some b, None, None, Some _ -> RegAddr (b, displacement)
  | None, None, None, Some d
  | None, Some _, None, Some d
  | None, Some _, Some _, Some d -> 
    if Option.fold ~none:false ~some:is_stack_reg index then
      failwith "Invalid memory address construction: stack pointer cannot be used as index"
    else
      DisplacementAddr { displacement = d; index; scale }
  | Some b, Some i, None, None
  | Some b, Some i, None, Some _
  | Some b, Some i, Some _, Some _ -> MemAddr { base = b; index = i; scale; displacement }
  | _ -> failwith "Invalid memory address construction"


let check_operands_size ?scale op1 op2 =
  let size_match =
    match op1, op2 with
    | Reg r1, Reg r2 -> reg_size r1 = reg_size r2
    | Mem _, Reg r
    | Reg r, Mem _ -> 
      (match scale with
       | Some s -> reg_size r = scale_size s
       | None -> invalid_arg "Scale must be provided for memory operations")
    | Imm n, Mem _
    | Mem _, Imm n -> 
      (match scale with
       | Some s -> scale_size s >= imm_size n
       | None -> invalid_arg "Scale must be provided for memory operations")
    | Reg r, Imm n
    | Imm n, Reg r -> reg_size r >= imm_size n
    | _ -> invalid_arg "Operands must be either both registers, or one register and one memory address, or one register and one immediate value"
  in
  if not size_match then
    invalid_arg "Operands size mismatch: ensure both operands are of the same size or compatible with the provided scale"

let mov ?scale src dst =
  check_operands_size ?scale src dst;
  match src, dst with
  | Reg _, Reg _
  | Reg _, Mem _
  | Mem _, Reg _
  | Imm _, Reg _
  | Imm _, Mem _ -> Mov (scale, src, dst)
  | _ -> failwith "Invalid MOV instruction"

let cmov ?scale cond src dst =
  check_operands_size ?scale src dst;
  match src, dst with
  | Reg _, Reg _
  | Reg _, Mem _-> Cmov (scale, cond, src, dst)
  | _ -> failwith "Invalid CMOV instruction"

let add ?scale src dst =
  check_operands_size ?scale src dst;
  match src, dst with
  | Reg _, Reg _
  | Reg _, Mem _
  | Mem _, Reg _
  | Imm _, Reg _
  | Imm _, Mem _ -> Add (scale, src, dst)
  | _ -> failwith "Invalid ADD instruction"

let sub ?scale src dst =
  check_operands_size ?scale src dst;
  match src, dst with
  | Reg _, Reg _
  | Reg _, Mem _
  | Mem _, Reg _
  | Imm _, Reg _
  | Imm _, Mem _ -> Sub (scale, src, dst)
  | _ -> failwith "Invalid SUB instruction"

let imul ?scale dst mult =
  check_operands_size ?scale dst mult;
  match dst, mult with
  | Reg r, Reg _ 
  | Reg r, Mem _ -> IMul (scale, r, mult, None)
  | _ -> failwith "Invalid IMUL instruction, if you want to use the three-operand form, use the iml3 function"

let imul3 ?scale dst lop imm =
  check_operands_size ?scale (Reg dst) lop;
  match dst, lop, imm with
  | r, Reg _, Imm n
  | r, Mem _, Imm n ->
    if Sys.int_size <= 32 || 
       (n >= -0x80000000 && n <= 0x7fffffff) then
      IMul (scale, r, lop, Some n)
    else
      failwith "Immediate value out of range: must be within -0x80000000 to 0x7FFFFFFF (ie 32-bit signed integer range)"
  | _ -> failwith "Invalid IMUL instruction, if you want to use the two-operand form, use the imul function"
    
  

let push value =
  match value with
  | Reg _ 
  | Mem _ -> Push value
  | Imm n ->
    match imm_scale n with
    | Qword -> failwith "PUSH with Qword immediate not allowed"
    | _ -> Push (Imm n)

let pop value =
  match value with
  | Reg _ 
  | Mem _ -> Pop value
  | _ -> failwith "Invalid POP instruction"

let call value = Call value

let call_reg reg =
  if not (reg64bit reg) then
    failwith "CALL register must be a 64-bit register";
  CallReg (reg)

let ret () = Ret

let jmp value = Jmp value

let jcc cond value = Jcc (cond, value)

let cmp ?scale lop rop =
  check_operands_size ?scale lop rop;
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

let imm n =
  if Sys.int_size <= 32 || (n >= -0x80000000 && n <= 0x7fffffff) then
    Imm n
  else
    failwith "Immediate value out of range: must be within -0x80000000 to 0x7FFFFFFF (ie 32-bit signed integer range)"

let cond_suffix = function
  | EQUAL -> "e"
  | NOT_EQUAL -> "ne"
  | LESS -> "l"
  | LESS_EQUAL -> "le"
  | GREATER -> "g"
  | GREATER_EQUAL -> "ge"
  | ZERO -> "z"
  | FLAG_S -> "s"
  | FLAG_Z -> "z"
  | FLAG_P -> "p"

module ATTPrinter = struct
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
    | SIL -> Format.fprintf fmt "%%sil"
    | DIL -> Format.fprintf fmt "%%dil"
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

  let scale_to_size = function
    | Byte -> "1"
    | Word -> "2"
    | Dword -> "4"
    | Qword -> "8"

  let rec pp_memory_address fmt = function
    | RegAddr (r, None) -> Format.fprintf fmt "(%a)" pp_reg r
    | RegAddr (r, Some d) -> Format.fprintf fmt "%d(%a)" d pp_reg r
    | DisplacementAddr { displacement; index = None; _ } ->
      Format.fprintf fmt "%d()" displacement
    | DisplacementAddr { displacement; index; scale } ->
      Format.fprintf fmt "%d(,%a, %s)" displacement
        (Format.pp_print_option pp_reg) index
        (Option.fold ~none:"1" ~some:scale_to_size scale)
    | MemAddr { base; index; scale; displacement } ->
      Format.fprintf fmt "%a(%a, %a, %s)"
        (Format.pp_print_option Format.pp_print_int) displacement
        pp_reg base
        pp_reg index
        (Option.fold ~none:"1" ~some:scale_to_size scale)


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


  let pp_instr fmt = function
    | NoneInstr -> ()
    | Mov (scale, src, dst) -> Format.fprintf fmt "mov%s %a, %a" (scale_to_suffix scale) pp_value src pp_value dst
    | Add (scale, src, dst) -> Format.fprintf fmt "add%s %a, %a" (scale_to_suffix scale) pp_value src pp_value dst
    | Sub (scale, src, dst) -> Format.fprintf fmt "sub%s %a, %a" (scale_to_suffix scale) pp_value src pp_value dst
    | IMul (scale, reg, src, dst) ->
      Format.fprintf fmt "imul%s %a, %a%s" (scale_to_suffix scale) pp_reg reg pp_value src
        (match dst with
         | Some d -> Format.asprintf ", $%d" d
         | None -> "")
    | Push value -> Format.fprintf fmt "push %a" pp_value value
    | Pop value -> Format.fprintf fmt "pop %a" pp_value value
    | Call value -> Format.fprintf fmt "call %s" value
    | CallReg (reg) ->
      Format.fprintf fmt "call *%s" (Format.asprintf "%a" pp_reg reg)
    | Ret -> Format.fprintf fmt "ret"
    | Jmp label -> Format.fprintf fmt "jmp %s" label
    | Label name -> Format.fprintf fmt "%s:" name
    | Jcc (cond, value) ->
      Format.fprintf fmt "j%s %s" (cond_suffix cond) value
    | Cmov (scale, cond, src, dst) ->
      Format.fprintf fmt "cmov%s%s %a, %a" (cond_suffix cond) (scale_to_suffix scale) pp_value src pp_value dst
    | Cmp (scale, lop, rop) ->
      Format.fprintf fmt "cmp%s %a, %a" (scale_to_suffix scale) pp_value lop pp_value rop
    | Lea (reg, addr) ->
      Format.fprintf fmt "lea %a, %a" pp_memory_address addr pp_reg reg
    | Syscall -> Format.fprintf fmt "syscall"
    | Annotation formater -> Format.fprintf fmt "# %a" formater ()

  let pp_program fmt program =
    Format.fprintf fmt "@[<v>%a@]"
      (Format.pp_print_list ~pp_sep:Format.pp_print_cut pp_instr) program
end

module IntelPrinter = struct
  (* Intel assembly syntax pretty-printer *)

  let pp_reg fmt = function
    | RAX -> Format.fprintf fmt "rax"
    | RBX -> Format.fprintf fmt "rbx"
    | RCX -> Format.fprintf fmt "rcx"
    | RDX -> Format.fprintf fmt "rdx"
    | RSI -> Format.fprintf fmt "rsi"
    | RDI -> Format.fprintf fmt "rdi"
    | RSP -> Format.fprintf fmt "rsp"
    | RBP -> Format.fprintf fmt "rbp"
    | EAX -> Format.fprintf fmt "eax"
    | EBX -> Format.fprintf fmt "ebx"
    | ECX -> Format.fprintf fmt "ecx"
    | EDX -> Format.fprintf fmt "edx"
    | ESI -> Format.fprintf fmt "esi"
    | EDI -> Format.fprintf fmt "edi"
    | ESP -> Format.fprintf fmt "esp"
    | EBP -> Format.fprintf fmt "ebp"
    | AX  -> Format.fprintf fmt "ax"
    | BX  -> Format.fprintf fmt "bx"
    | CX  -> Format.fprintf fmt "cx"
    | DX  -> Format.fprintf fmt "dx"
    | SI  -> Format.fprintf fmt "si"
    | DI  -> Format.fprintf fmt "di"
    | SIL -> Format.fprintf fmt "sil"
    | DIL -> Format.fprintf fmt "dil"
    | SP  -> Format.fprintf fmt "sp"
    | BP  -> Format.fprintf fmt "bp"
    | AL  -> Format.fprintf fmt "al"
    | BL  -> Format.fprintf fmt "bl"
    | CL  -> Format.fprintf fmt "cl"
    | DL  -> Format.fprintf fmt "dl"
    | R8  -> Format.fprintf fmt "r8"
    | R9  -> Format.fprintf fmt "r9"
    | R10 -> Format.fprintf fmt "r10"
    | R11 -> Format.fprintf fmt "r11"
    | R12 -> Format.fprintf fmt "r12"
    | R13 -> Format.fprintf fmt "r13"
    | R14 -> Format.fprintf fmt "r14"
    | R15 -> Format.fprintf fmt "r15"
    | R8D -> Format.fprintf fmt "r8d"
    | R9D -> Format.fprintf fmt "r9d"
    | R10D -> Format.fprintf fmt "r10d"
    | R11D -> Format.fprintf fmt "r11d"
    | R12D -> Format.fprintf fmt "r12d"
    | R13D -> Format.fprintf fmt "r13d"
    | R14D -> Format.fprintf fmt "r14d"
    | R15D -> Format.fprintf fmt "r15d"
    | R8W -> Format.fprintf fmt "r8w"
    | R9W -> Format.fprintf fmt "r9w"
    | R10W -> Format.fprintf fmt "r10w"
    | R11W -> Format.fprintf fmt "r11w"
    | R12W -> Format.fprintf fmt "r12w"
    | R13W -> Format.fprintf fmt "r13w"
    | R14W -> Format.fprintf fmt "r14w"
    | R15W -> Format.fprintf fmt "r15w"
    | R8B -> Format.fprintf fmt "r8b"
    | R9B -> Format.fprintf fmt "r9b"
    | R10B -> Format.fprintf fmt "r10b"
    | R11B -> Format.fprintf fmt "r11b"
    | R12B -> Format.fprintf fmt "r12b"
    | R13B -> Format.fprintf fmt "r13b"
    | R14B -> Format.fprintf fmt "r14b"
    | R15B -> Format.fprintf fmt "r15b"


  let scale_to_ptr = function
    | Byte -> "BYTE PTR "
    | Word -> "WORD PTR "
    | Dword -> "DWORD PTR "
    | Qword -> "QWORD PTR "

  let scale_to_size = function
    | Byte -> "1"
    | Word -> "2"
    | Dword -> "4"
    | Qword -> "8"


  let rec pp_memory_address operand_scale fmt mem =
    (match operand_scale with
     | Some s -> Format.fprintf fmt "%s" (scale_to_ptr s)
     | None -> Format.fprintf fmt "");
    match mem with
    | RegAddr (r, None) -> Format.fprintf fmt "[%a]" pp_reg r
    | RegAddr (r, Some d) -> Format.fprintf fmt "[%a + %d]" pp_reg r d
    | DisplacementAddr { displacement; index = None; _ } ->
      Format.fprintf fmt "[%d]" displacement
    | DisplacementAddr { displacement; index = Some index; scale } ->
      Format.fprintf fmt "[%d + %a * %s]"
        displacement
        pp_reg index
        (Option.fold ~none:"1" ~some:(fun s -> scale_to_size s) scale)
    | MemAddr { base; index; scale; displacement } ->
      Format.fprintf fmt "[%a + %a * %s%s]"
        pp_reg base
        pp_reg index
        (Option.fold ~none:"1" ~some:(fun s -> scale_to_size s) scale)
        (match displacement with
         | None -> ""
         | Some d -> Format.asprintf " + %d" d)

  and pp_value operand_scale fmt = function
    | Reg r -> pp_reg fmt r
    | Imm n -> Format.fprintf fmt "%d" n
    | Mem addr -> pp_memory_address operand_scale fmt addr


  let pp_instr fmt = function
    | NoneInstr -> ()
    | Mov (scale, src, dst) -> (
        Format.fprintf fmt "mov %a, %a" (pp_value scale) dst (pp_value scale) src
      )
    | Add (scale, src, dst) -> Format.fprintf fmt "add %a, %a" (pp_value scale) dst (pp_value scale) src
    | Sub (scale, src, dst) -> Format.fprintf fmt "sub %a, %a" (pp_value scale) dst (pp_value scale) src
    | IMul (scale, reg, src, dst) ->
      Format.fprintf fmt "imul %a, %a%s" pp_reg reg (pp_value scale) src
        (match dst with
         | Some d -> Format.asprintf ", %d" d
         | None -> "")
    | Push value -> Format.fprintf fmt "push %a" (pp_value None) value
    | Pop value -> Format.fprintf fmt "pop %a" (pp_value None) value
    | Call value -> Format.fprintf fmt "call %s" value
    | CallReg (reg) ->
      Format.fprintf fmt "call %s" (Format.asprintf "%a" pp_reg reg)
    | Ret -> Format.fprintf fmt "ret"
    | Jmp label -> Format.fprintf fmt "jmp %s" label
    | Label name -> Format.fprintf fmt "%s:" name
    | Jcc (cond, value) ->
      Format.fprintf fmt "j%s %s" (cond_suffix cond) value
    | Cmov (scale, cond, src, dst) ->
      Format.fprintf fmt "cmov%s %a, %a" (cond_suffix cond) (pp_value scale) dst (pp_value scale) src
    | Cmp (scale, lop, rop) ->
      Format.fprintf fmt "cmp %a, %a" (pp_value scale) rop (pp_value scale) lop
    | Lea (reg, addr) ->
      Format.fprintf fmt "lea %a, %a" pp_reg reg (pp_memory_address None) addr
    | Syscall -> Format.fprintf fmt "syscall"
    | Annotation formater -> Format.fprintf fmt "# %a" formater ()

  let pp_program fmt program =
    Format.fprintf fmt "@[<v>%a@]"
      (Format.pp_print_list ~pp_sep:Format.pp_print_cut pp_instr) program
end