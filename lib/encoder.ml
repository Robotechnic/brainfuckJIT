(*
  Encodes a REX prefix in the instruction stream.
  [w]: 64 bit mode or automatic mode
  [r]: extension of the reg field
  [x]: extension of the sib index field
  [b]: extension of the r/m, SIB base field or opcode reg field 
*)
let encode_rex ?(w = false) ?(r = false) ?(x = false) ?(b = false) (buff: char list): char list =
  if not w && not r && not x && not b then
    buff
  else
    let w = if w then 1 else 0 in
    let r = if r then 1 else 0 in
    let x = if x then 1 else 0 in
    let b = if b then 1 else 0 in
    (Char.chr ((0x0100 lsl 4) lor (w lsl 3) lor (r lsl 2) lor (x lsl 1) lor b)) :: buff




let encode_immediate (size: int) (imm : int) (buff: char list): char list =
  let size = if size = -1 then
    if imm >= -128 && imm <= 127 then 1
    else 4
  else
    size 
  in
  (* Ensure imm is within 32-bit signed integer range *)
  assert (Sys.int_size <= 32 || imm >= -0x80000000 && imm <= 0x7fffffff);
  let rec encode_bytes acc n size =
    if size = 0 then acc
    else encode_bytes (Char.chr (n land 0xff) :: acc) (n lsr 8) (size - 1)
  in
  let bytes = encode_bytes [] imm size in
  List.rev_append bytes buff (* Change the higher bit order *)


let encode_reg (r: Asm.reg) =
  match r with
  | Asm.RAX | Asm.EAX | Asm.AX | Asm.AL | Asm.R8  | Asm.R8D  | Asm.R8W  | Asm.R8B  -> 0b000
  | Asm.RCX | Asm.ECX | Asm.CX | Asm.CL | Asm.R9  | Asm.R9D  | Asm.R9W  | Asm.R9B  -> 0b001
  | Asm.RDX | Asm.EDX | Asm.DX | Asm.DL | Asm.R10 | Asm.R10D | Asm.R10W | Asm.R10B -> 0b010
  | Asm.RBX | Asm.EBX | Asm.BX | Asm.BL | Asm.R11 | Asm.R11D | Asm.R11W | Asm.R11B -> 0b011
  | Asm.RSP | Asm.ESP | Asm.SP          | Asm.R12 | Asm.R12D | Asm.R12W | Asm.R12B -> 0b100
  | Asm.RBP | Asm.EBP | Asm.BP          | Asm.R13 | Asm.R13D | Asm.R13W | Asm.R13B -> 0b101
  | Asm.RSI | Asm.ESI | Asm.SI          | Asm.R14 | Asm.R14D | Asm.R14W | Asm.R14B -> 0b110
  | Asm.RDI | Asm.EDI | Asm.DI          | Asm.R15 | Asm.R15D | Asm.R15W | Asm.R15B -> 0b111


let encode_SIB_scale = function
  | Asm.Byte -> 0b00
  | Asm.Word -> 0b01
  | Asm.Dword -> 0b10
  | Asm.Qword -> 0b11


let displacement_Mod displacement =
  match displacement with
  | None -> 0b00
  | Some displacement ->
    if displacement = 0 then (* No displacement *)
      0b00
    else if displacement >= -128 && displacement <= 127 then (* 8-bit displacement *)
      0b01
    else if displacement >= -0x80000000 && displacement <= 0x7FFFFFFF then (* 32-bit signed displacement *)
      0b10
    else
      invalid_arg "Invalid displacement value : must be within -0x80000000 to 0x7FFFFFFF (ie 32-bit signed integer range)"

(*
  Encodes a SIB (Scale Index Base) byte
*)
let encode_SIB ?base ?index ?scale () =
  match base, index, scale with
  | Some b, None, None ->
    Char.chr ((0b00 lsl 6) lor (0b100 lsl 3) lor encode_reg b)
  | None, Some i, Some s ->
    Char.chr ((encode_SIB_scale s lsl 6) lor (encode_reg i lsl 3) lor 0b101)
  | Some b, Some i, Some s ->
    Char.chr ((encode_SIB_scale s lsl 6) lor (encode_reg i lsl 3) lor encode_reg b)
  | _ -> 
    let err = Format.asprintf "Invalid SIB encoding, got base: %a, index: %a, scale: %a@."
      (Format.pp_print_option ~none:(fun fmt () -> Format.fprintf fmt "none") Asm.IntelPrinter.pp_reg) base
      (Format.pp_print_option ~none:(fun fmt () -> Format.fprintf fmt "none") Asm.IntelPrinter.pp_reg) index
      (Format.pp_print_option ~none:(fun fmt () -> Format.fprintf fmt "none") Asm.pp_scale) scale in
    invalid_arg err


let encode_modrm mod_ reg rm =
  let modrm = (mod_ lsl 6) lor (reg lsl 3) lor rm in
  Char.chr modrm



let encode_operands_reg_reg (r1: Asm.reg) (r2: Asm.reg) (buff: char list): char list =
  encode_modrm 0b11 (encode_reg r1) (encode_reg r2) :: buff

let encode_operands_reg_mem (r: Asm.reg) (mem: Asm.memory_address) (buff: char list): char list =
  let modrm, sib, disp = (match mem with
    | Asm.RegAddr (base, disp) ->
      if Asm.is_stack_related_reg base then
        encode_modrm (displacement_Mod disp) (encode_reg r) 0b100,
        Option.some @@ encode_SIB ~base (), 
        disp
      else
        encode_modrm (displacement_Mod disp) (encode_reg r) (encode_reg base),
        None, 
        disp
    | Asm.DisplacementAddr { displacement; index = None; scale = None } ->
      encode_modrm 0b00 (encode_reg r) 0b101,
      None, 
      Some displacement
    | Asm.DisplacementAddr { displacement; index = Some index; scale } ->
      encode_modrm 0b01 (encode_reg r) 0b100,
      Option.some @@  encode_SIB ~index ?scale:scale (), 
      Some displacement
    | Asm.MemAddr { base; index; scale; displacement } ->
      encode_modrm (displacement_Mod displacement) (encode_reg r) 0b100,
      Option.some @@ encode_SIB ~base ~index ?scale:scale (),
      displacement
    | _ ->
      assert false
  ) in
  let buff = modrm :: buff in
  let buff = (match sib with
  | None -> buff
  | Some byte ->
    byte :: buff)
  in
  match disp with
  | None -> buff
  | Some d ->
    encode_immediate (-1) d buff



let encode_instr_prefix ?prefix ?rex_w ?rex_r ?rex_x ?rex_b ~opcode buff =
  let buff = match prefix with
    | None -> buff
    | Some p -> Char.chr p :: buff
  in
  let buff = encode_rex ?w:rex_w ?r:rex_r ?x:rex_x ?b:rex_b buff in
  Char.chr opcode :: buff


let (|>>) (f1: char list -> char list) (f2: char list -> char list) =
  fun buff -> f2 (f1 buff)

let add scale src dst =
  let open Asm in
  match src, dst with
  | Reg AL, Imm n ->
    encode_instr_prefix ~opcode:0x04 |>> encode_immediate 1 n
  | Reg AX, Imm n ->
    if imm_size n = 1 then
      encode_instr_prefix ~prefix:0x66 ~opcode:0x05 |>> encode_immediate 1 n
    else
      encode_instr_prefix ~prefix:0x66 ~opcode:0x05 |>> encode_immediate 2 n
  | Reg EAX, Imm n ->
    encode_instr_prefix ~opcode:0x05 |>> encode_immediate 4 n
  | Reg RAX, Imm n ->
    encode_instr_prefix ~rex_w:true ~opcode:0x05 |>> encode_immediate 4 n
  | Reg r, Imm n -> (
    let rex_r = need_reg_extension r in
    match reg_scale r with
    | Byte ->
      encode_instr_prefix ~rex_w:false ~rex_r ~opcode:0x80 |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
    | Word ->
      if imm_size n = 1 then
        encode_instr_prefix ~prefix:0x66 ~rex_r ~opcode:0x83 |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
      else
        encode_instr_prefix ~prefix:0x66 ~rex_r ~opcode:0x81 |>> encode_operands_reg_reg r AX |>> encode_immediate 2 n
    | Dword ->
      if imm_size n = 1 then
        encode_instr_prefix ~rex_r ~opcode:0x83 |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
      else
        encode_instr_prefix ~rex_r ~opcode:0x81 |>> encode_operands_reg_reg r AX |>> encode_immediate 4 n
    | Qword ->
      if imm_size n = 1 then
        encode_instr_prefix ~rex_w:true ~rex_r ~opcode:0x83 |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
      else
        encode_instr_prefix ~rex_w:true ~rex_r ~opcode:0x81 |>> encode_operands_reg_reg r AX |>> encode_immediate 4 n
  )
  | Mem m, Imm n -> (
    match scale with
    | Some Byte ->
      encode_instr_prefix ~opcode:0x80 |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
    | Some Word ->
      if imm_size n = 1 then
        encode_instr_prefix ~prefix:0x66 ~opcode:0x83 |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
      else
        encode_instr_prefix ~prefix:0x66 ~opcode:0x81 |>> encode_operands_reg_mem AX m |>> encode_immediate 2 n
    | Some Dword ->
      if imm_size n = 1 then
        encode_instr_prefix ~opcode:0x83 |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
      else
        encode_instr_prefix ~opcode:0x81 |>> encode_operands_reg_mem AX m |>> encode_immediate 4 n
    | Some Qword ->
      if imm_size n = 1 then
        encode_instr_prefix ~rex_w:true ~opcode:0x83 |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
      else
        encode_instr_prefix ~rex_w:true ~opcode:0x81 |>> encode_operands_reg_mem AX m |>> encode_immediate 4 n
    | None ->
      assert false
  )
  | Reg rsrc, Reg rdst -> (
    let rex_r = need_reg_extension rdst in
    let rex_b = need_reg_extension rsrc in
    match reg_scale rsrc with
    | Byte ->
      encode_instr_prefix ~rex_r ~rex_b ~opcode:0x00 |>> encode_operands_reg_reg rdst rsrc
    | Word ->
      encode_instr_prefix ~rex_r ~rex_b ~prefix:0x66 ~opcode:0x01 |>> encode_operands_reg_reg rdst rsrc
    | Dword ->
      encode_instr_prefix ~rex_r ~rex_b ~opcode:0x01 |>> encode_operands_reg_reg rdst rsrc
    | Qword ->
      encode_instr_prefix ~rex_w:true ~rex_r ~rex_b ~opcode:0x01 |>> encode_operands_reg_reg rdst rsrc
  )
  | Mem m, Reg rdst -> (
    let rex_r = need_reg_extension rdst in
    match scale with
    | Some Byte ->
      encode_instr_prefix ~rex_r ~opcode:0x00 |>> encode_operands_reg_mem rdst m
    | Some Word ->
      encode_instr_prefix ~rex_r ~prefix:0x66 ~opcode:0x01 |>> encode_operands_reg_mem rdst m
    | Some Dword ->
      encode_instr_prefix ~rex_r ~opcode:0x01 |>> encode_operands_reg_mem rdst m
    | Some Qword ->
      encode_instr_prefix ~rex_w:true ~rex_r ~opcode:0x01 |>> encode_operands_reg_mem rdst m
    | None ->
      assert false
  )
  | Reg rsrc, Mem m -> (
    let rex_r = need_reg_extension rsrc in
    match scale with
    | Some Byte ->
      encode_instr_prefix ~rex_r ~opcode:0x02 |>> encode_operands_reg_mem rsrc m
    | Some Word ->
      encode_instr_prefix ~rex_r ~prefix:0x66 ~opcode:0x03 |>> encode_operands_reg_mem rsrc m
    | Some Dword ->
      encode_instr_prefix ~rex_r ~opcode:0x03 |>> encode_operands_reg_mem rsrc m
    | Some Qword ->
      encode_instr_prefix ~rex_w:true ~rex_r ~opcode:0x03 |>> encode_operands_reg_mem rsrc m
    | None ->
      assert false
  )
  | _ -> assert false

let sub scale src dst =
  let open Asm in
  match src, dst with
  | Reg AL, Imm n ->
    encode_instr_prefix ~opcode:0x2C |>> encode_immediate 1 n
  | Reg AX, Imm n ->
    if imm_size n = 1 then
      encode_instr_prefix ~prefix:0x66 ~opcode:0x2D |>> encode_immediate 1 n
    else
      encode_instr_prefix ~prefix:0x66 ~opcode:0x2D |>> encode_immediate 2 n
  | Reg EAX, Imm n ->
    encode_instr_prefix ~opcode:0x2D |>> encode_immediate 4 n
  | Reg RAX, Imm n ->
    encode_instr_prefix ~rex_w:true ~opcode:0x2D |>> encode_immediate 4 n
  | Reg r, Imm n -> (
    let rex_r = need_reg_extension r in
    match reg_scale r with
    | Byte ->
      encode_instr_prefix ~rex_w:false ~rex_r ~opcode:0x80 |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
    | Word ->
      if imm_size n = 1 then
        encode_instr_prefix ~prefix:0x66 ~rex_r ~opcode:0x83 |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
      else
        encode_instr_prefix ~prefix:0x66 ~rex_r ~opcode:0x81 |>> encode_operands_reg_reg r AX |>> encode_immediate 2 n
    | Dword ->
      if imm_size n = 1 then
        encode_instr_prefix ~rex_r ~opcode:0x83 |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
      else
        encode_instr_prefix ~rex_r ~opcode:0x81 |>> encode_operands_reg_reg r AX |>> encode_immediate 4 n
    | Qword ->
      if imm_size n = 1 then
        encode_instr_prefix ~rex_w:true ~rex_r ~opcode:0x83 |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
      else
        encode_instr_prefix ~rex_w:true ~rex_r ~opcode:0x81 |>> encode_operands_reg_reg r AX |>> encode_immediate 4 n
  )
  | Mem m, Imm n -> (
    match scale with
    | Some Byte ->
      encode_instr_prefix ~opcode:0x80 |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
    | Some Word ->
      if imm_size n = 1 then    
        encode_instr_prefix ~prefix:0x66 ~opcode:0x83 |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
      else
        encode_instr_prefix ~prefix:0x66 ~opcode:0x81 |>> encode_operands_reg_mem AX m |>> encode_immediate 2 n
    | Some Dword ->
      if imm_size n = 1 then
        encode_instr_prefix ~opcode:0x83 |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
      else
        encode_instr_prefix ~opcode:0x81 |>> encode_operands_reg_mem AX m |>> encode_immediate 4 n
    | Some Qword ->
      if imm_size n = 1 then
        encode_instr_prefix ~rex_w:true ~opcode:0x83 |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
      else
        encode_instr_prefix ~rex_w:true ~opcode:0x81 |>> encode_operands_reg_mem AX m |>> encode_immediate 4 n
    | None ->
      assert false
  )
  | Reg rsrc, Reg rdst -> (
    let rex_r = need_reg_extension rdst in
    let rex_b = need_reg_extension rsrc in
    match reg_scale rsrc with
    | Byte ->
      encode_instr_prefix ~rex_r ~rex_b ~opcode:0x28 |>> encode_operands_reg_reg rdst rsrc
    | Word ->
      encode_instr_prefix ~rex_r ~rex_b ~prefix:0x66 ~opcode:0x29 |>> encode_operands_reg_reg rdst rsrc
    | Dword ->
      encode_instr_prefix ~rex_r ~rex_b ~opcode:0x29 |>> encode_operands_reg_reg rdst rsrc
    | Qword ->
      encode_instr_prefix ~rex_w:true ~rex_r ~rex_b ~opcode:0x29 |>> encode_operands_reg_reg rdst rsrc
  )
  | Mem m, Reg rdst -> (
    let rex_r = need_reg_extension rdst in
    match scale with
    | Some Byte ->
      encode_instr_prefix ~rex_r ~opcode:0x28 |>> encode_operands_reg_mem rdst m
    | Some Word ->
      encode_instr_prefix ~rex_r ~prefix:0x66 ~opcode:0x29 |>> encode_operands_reg_mem rdst m
    | Some Dword ->
      encode_instr_prefix ~rex_r ~opcode:0x29 |>> encode_operands_reg_mem rdst m
    | Some Qword ->
      encode_instr_prefix ~rex_w:true ~rex_r ~opcode:0x29 |>> encode_operands_reg_mem rdst m
    | None ->
      assert false
  )
  | Reg rsrc, Mem m -> (
    let rex_r = need_reg_extension rsrc in
    match scale with
    | Some Byte ->
      encode_instr_prefix ~rex_r ~opcode:0x2A |>> encode_operands_reg_mem rsrc m
    | Some Word ->
      encode_instr_prefix ~rex_r ~prefix:0x66 ~opcode:0x2B |>> encode_operands_reg_mem rsrc m
    | Some Dword ->
      encode_instr_prefix ~rex_r ~opcode:0x2B |>> encode_operands_reg_mem rsrc m
    | Some Qword ->
      encode_instr_prefix ~rex_w:true ~rex_r ~opcode:0x2B |>> encode_operands_reg_mem rsrc m
    | None ->
      assert false
  )
  | _ -> assert false

let encode_instr (_instr: Asm.instr) (buff: char list): char list =
  buff




