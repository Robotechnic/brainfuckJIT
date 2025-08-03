open ExecutableArray
module LabelMap = Map.Make(String)


type instruction_buffer = {
  buffer: ExecutableArray.t;
  waiting_labels: (int * string) list; (* they are inserted in program order so it will work*)  
  labels: int LabelMap.t; (* Program labels *)
}

let create_buffer () : instruction_buffer = {
  buffer = create_executable_array ();
  labels = LabelMap.empty;
  waiting_labels = [];
}

let push_many (data: char list) (buff: instruction_buffer) =
  List.iter (fun c -> push buff.buffer c) data;
  buff

let push (data: char) (buff: instruction_buffer) =
  push buff.buffer data;
  buff

let get_nth_byte (neg: bool) (n: int) (value: int) =
  let byte = (value lsr (n * 8)) land 0xFF in
  if byte = 0x00 && neg then
    Char.chr 0xFF
  else
    Char.chr byte

let get_buffer (buff: instruction_buffer) : ExecutableArray.t =
  let rec solve_labels = function
  | [] -> buff.buffer
  | (index, label)::rest ->
    match LabelMap.find_opt label buff.labels with
    | None -> 
      invalid_arg (Format.asprintf "Label %s not found at position %d" label index)
    | Some addr ->
      let relative_addr = addr - index - 1 in
      let neg = relative_addr < 0 in
      set buff.buffer (index) (get_nth_byte neg 3 relative_addr);
      set buff.buffer (index - 1) (get_nth_byte neg 2 relative_addr);
      set buff.buffer (index - 2) (get_nth_byte neg 1 relative_addr);
      set buff.buffer (index - 3) (get_nth_byte neg 0 relative_addr);
      solve_labels rest
  in solve_labels buff.waiting_labels


let (|>>) (f1: instruction_buffer -> instruction_buffer) (f2: instruction_buffer -> instruction_buffer) =
  fun buff -> f2 (f1 buff)
  
let return buff = buff

let add_label (label: string) (buff: instruction_buffer) =
  if LabelMap.mem label buff.labels then
    invalid_arg (Format.asprintf "Label %s already exists" label)
  else
    {
      buff with
      labels = LabelMap.add label (length buff.buffer) buff.labels;
    }

let get_relative_address (buff: instruction_buffer) (label: string) (operand_size: int) : instruction_buffer * int =
  match LabelMap.find_opt label buff.labels with
  | Some addr ->
    buff, addr - (length buff.buffer) - operand_size
  | None ->
    {
      buff with
      waiting_labels = ((length buff.buffer) + operand_size - 1, label) :: buff.waiting_labels;
    }, 0


(*
  Encodes a REX prefix in the instruction stream.
  [w]: 64 bit mode or automatic mode
  [r]: extension of the reg field
  [x]: extension of the sib index field
  [b]: extension of the r/m, SIB base field or opcode reg field 
*)
let encode_rex ?(w = false) ?(r = false) ?(x = false) ?(b = false) (buff: instruction_buffer): instruction_buffer =
  if not w && not r && not x && not b then
    buff
  else
    let w = if w then 1 else 0 in
    let r = if r then 1 else 0 in
    let x = if x then 1 else 0 in
    let b = if b then 1 else 0 in
    push (Char.chr ((0b0100 lsl 4) lor (w lsl 3) lor (r lsl 2) lor (x lsl 1) lor b)) buff

let encode_immediate (size: int) (imm : int) =
  let size = if size = -1 then
      if imm >= -128 && imm <= 127 then 1
      else 4
    else
      size 
  in
  (* Ensure imm is within 32-bit signed integer range *)
  assert (Sys.int_size <= 32 || imm >= -0x80000000 && imm <= 0x7fffffff);
  let neg = imm < 0 in
  let rec encode_bytes n size =
    if size = 0 then return
    else if n = 0 then
      if neg then push (Char.chr 0xff) |>> encode_bytes 0 (size - 1)
      else push (Char.chr 0x00) |>> encode_bytes 0 (size - 1)
    else push (Char.chr (n land 0xff)) |>> encode_bytes (n lsr 8) (size - 1)
  in
  encode_bytes imm size


let encode_reg (r: Asm.reg) =
  match r with
  | Asm.RAX | Asm.EAX | Asm.AX | Asm.AL  | Asm.R8  | Asm.R8D  | Asm.R8W  | Asm.R8B  -> 0b000
  | Asm.RCX | Asm.ECX | Asm.CX | Asm.CL  | Asm.R9  | Asm.R9D  | Asm.R9W  | Asm.R9B  -> 0b001
  | Asm.RDX | Asm.EDX | Asm.DX | Asm.DL  | Asm.R10 | Asm.R10D | Asm.R10W | Asm.R10B -> 0b010
  | Asm.RBX | Asm.EBX | Asm.BX | Asm.BL  | Asm.R11 | Asm.R11D | Asm.R11W | Asm.R11B -> 0b011
  | Asm.RSP | Asm.ESP | Asm.SP           | Asm.R12 | Asm.R12D | Asm.R12W | Asm.R12B -> 0b100
  | Asm.RBP | Asm.EBP | Asm.BP           | Asm.R13 | Asm.R13D | Asm.R13W | Asm.R13B -> 0b101
  | Asm.RSI | Asm.ESI | Asm.SI | Asm.SIL | Asm.R14 | Asm.R14D | Asm.R14W | Asm.R14B -> 0b110
  | Asm.RDI | Asm.EDI | Asm.DI | Asm.DIL | Asm.R15 | Asm.R15D | Asm.R15W | Asm.R15B -> 0b111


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
  | Some b, Some i, None ->
    Char.chr ((0b00 lsl 6) lor (encode_reg i lsl 3) lor encode_reg b)
  | _ -> 
    let err = Format.asprintf "Invalid SIB encoding, got base: %a, index: %a, scale: %a@."
        (Format.pp_print_option ~none:(fun fmt () -> Format.fprintf fmt "none") Asm.IntelPrinter.pp_reg) base
        (Format.pp_print_option ~none:(fun fmt () -> Format.fprintf fmt "none") Asm.IntelPrinter.pp_reg) index
        (Format.pp_print_option ~none:(fun fmt () -> Format.fprintf fmt "none") Asm.pp_scale) scale in
    invalid_arg err


let encode_modrm mod_ reg rm =
  let modrm = (mod_ lsl 6) lor (reg lsl 3) lor rm in
  Char.chr modrm



let encode_operands_reg_reg (r1: Asm.reg) (r2: Asm.reg) =
  push @@ encode_modrm 0b11 (encode_reg r1) (encode_reg r2)
  
let encode_operands_ext_reg (ext: int) (r: Asm.reg) =
  if ext < 0 || ext > 7 then
    invalid_arg (Format.asprintf "Invalid extension value: %d, must be between 0 and 7" ext)
  else
    push @@ encode_modrm 0b11 ext (encode_reg r)
  

let encode_operands_reg_mem ?reg ?ext (mem: Asm.memory_address) =
  let reg_field = match ext, reg with
  | None, None -> raise (Invalid_argument "At least one of reg or ext must be provided")
  | Some ext, None -> 
    if ext < 0 || ext > 7 then
      invalid_arg (Format.asprintf "Invalid extension value: %d, must be between 0 and 7" ext)
    else
      ext
  | None, Some reg ->
    encode_reg reg
  | _ ->
    invalid_arg "Both reg and ext cannot be provided at the same time, choose one or the other"
  in
  let modrm, sib, disp = (match mem with
      | Asm.RegAddr (base, disp) ->
        if Asm.is_stack_related_reg base then
          encode_modrm (displacement_Mod disp) reg_field 0b100,
          Option.some @@ encode_SIB ~base (), 
          disp
        else
          encode_modrm (displacement_Mod disp) reg_field (encode_reg base),
          None, 
          disp
      | Asm.DisplacementAddr { displacement; index = None; scale = None } ->
        encode_modrm 0b00 reg_field 0b101,
        None, 
        Some displacement
      | Asm.DisplacementAddr { displacement; index = Some index; scale } ->
        encode_modrm 0b01 reg_field 0b100,
        Option.some @@  encode_SIB ~index ?scale:scale (), 
        Some displacement
      | Asm.MemAddr { base; index; scale; displacement } ->
        encode_modrm (displacement_Mod displacement) reg_field 0b100,
        Option.some @@ encode_SIB ~base ~index ?scale:scale (),
        displacement
      | _ ->
        assert false
    ) in
  push modrm |>>
  (match sib with
   | None -> return
   | Some byte -> push byte) |>>
  match disp with
  | None -> return
  | Some d ->  encode_immediate (-1) d


let encode_instr_prefix ?prefix ?x64 ?reg ?rm ~opcode =
  let reg_r = match reg with
    | None -> false
    | Some r -> Asm.need_reg_extension r in
  let (rex_x, rex_b) =
    let open Asm in
    match rm with
      | None -> (false, false)
      | Some (Reg r) ->
        (false, need_reg_extension r)
      | Some (Imm _) -> (false, false)
      | Some (Mem m) ->
        match m with
          | RegAddr (base, _) -> (false, need_reg_extension base)
          | DisplacementAddr { index=(Some index); _} -> 
            (need_reg_extension index, false)
          | MemAddr { base; index; _} ->
            (need_reg_extension index, need_reg_extension base)
          | _ -> (false, false)
  in
  (match prefix with
    | None -> return
    | Some p -> push @@ Char.chr p) |>>
  encode_rex ?w:x64 ~r:reg_r ~x:rex_x ~b:rex_b |>> push_many (List.map Char.chr opcode)


let add scale src dst =
  let open Asm in
  match src, dst with
  | Reg AL, Imm n ->
    encode_instr_prefix ~opcode:[0x04] |>> encode_immediate 1 n
  | Reg AX, Imm n ->
    if imm_size n = 1 then
      encode_instr_prefix ~prefix:0x66 ~opcode:[0x05] |>> encode_immediate 1 n
    else
      encode_instr_prefix ~prefix:0x66 ~opcode:[0x05] |>> encode_immediate 2 n
  | Reg EAX, Imm n ->
    encode_instr_prefix ~opcode:[0x05] |>> encode_immediate 4 n
  | Reg RAX, Imm n ->
    encode_instr_prefix ~x64:true ~opcode:[0x05] |>> encode_immediate 4 n
  | Imm n, (Reg rdst as reg_dst) -> (
      match reg_scale rdst with
      | Byte ->
        encode_instr_prefix ~rm:reg_dst ~opcode:[0x80] |>> encode_operands_ext_reg 0 rdst |>> encode_immediate 1 n
      | Word ->
        if imm_size n = 1 then
          encode_instr_prefix ~prefix:0x66 ~rm:reg_dst ~opcode:[0x83] |>> encode_operands_ext_reg 0 rdst |>> encode_immediate 1 n
        else
          encode_instr_prefix ~prefix:0x66 ~rm:reg_dst ~opcode:[0x81] |>> encode_operands_ext_reg 0 rdst |>> encode_immediate 2 n
      | Dword ->
        if imm_size n = 1 then
          encode_instr_prefix ~rm:reg_dst ~opcode:[0x83] |>> encode_operands_ext_reg 0 rdst |>> encode_immediate 1 n
        else
          encode_instr_prefix ~rm:reg_dst ~opcode:[0x81] |>> encode_operands_ext_reg 0 rdst |>> encode_immediate 4 n
      | Qword ->
        if imm_size n = 1 then
          encode_instr_prefix ~x64:true ~rm:reg_dst ~opcode:[0x83] |>> encode_operands_ext_reg 0 rdst |>> encode_immediate 1 n
        else
          encode_instr_prefix ~x64:true ~rm:reg_dst ~opcode:[0x81] |>> encode_operands_ext_reg 0 rdst |>> encode_immediate 4 n
    )
  | Imm n, (Mem m as mem)-> (
      match scale with
      | Some Byte ->
        encode_instr_prefix ~rm:mem ~opcode:[0x80] |>> encode_operands_reg_mem ~ext:0 m |>> encode_immediate 1 n
      | Some Word ->
        if imm_size n = 1 then
          encode_instr_prefix ~prefix:0x66 ~rm:mem ~opcode:[0x83] |>> encode_operands_reg_mem ~ext:0 m |>> encode_immediate 1 n
        else
          encode_instr_prefix ~prefix:0x66 ~rm:mem ~opcode:[0x81] |>> encode_operands_reg_mem ~ext:0 m |>> encode_immediate 2 n
      | Some Dword ->
        if imm_size n = 1 then
          encode_instr_prefix ~rm:mem ~opcode:[0x83] |>> encode_operands_reg_mem ~ext:0 m |>> encode_immediate 1 n
        else
          encode_instr_prefix ~rm:mem ~opcode:[0x81] |>> encode_operands_reg_mem ~ext:0 m |>> encode_immediate 4 n
      | Some Qword ->
        if imm_size n = 1 then
          encode_instr_prefix ~x64:true ~opcode:[0x83] |>> encode_operands_reg_mem ~ext:0 m |>> encode_immediate 1 n
        else
          encode_instr_prefix ~x64:true ~opcode:[0x81] |>> encode_operands_reg_mem ~ext:0 m |>> encode_immediate 4 n
      | None ->
        assert false
    )
  | Reg rsrc as reg_src, Reg rdst -> (
      match reg_scale rsrc with
      | Byte ->
        encode_instr_prefix ~opcode:[0x00] ~reg:rdst ~rm:reg_src |>> encode_operands_reg_reg rdst rsrc
      | Word ->
        encode_instr_prefix ~prefix:0x66 ~reg:rdst ~rm:reg_src ~opcode:[0x01] |>> encode_operands_reg_reg rdst rsrc
      | Dword ->
        encode_instr_prefix ~reg:rdst ~rm:reg_src ~opcode:[0x01] |>> encode_operands_reg_reg rdst rsrc
      | Qword ->
        encode_instr_prefix ~x64:true ~reg:rdst ~rm:reg_src ~opcode:[0x01] |>> encode_operands_reg_reg rdst rsrc
    )
  | Mem m as mem_src, Reg rdst -> (
      match scale with
      | Some Byte ->
        encode_instr_prefix ~reg:rdst ~rm:mem_src ~opcode:[0x00] |>> encode_operands_reg_mem ~reg:rdst m
      | Some Word ->
        encode_instr_prefix ~prefix:0x66 ~reg:rdst ~rm:mem_src ~opcode:[0x01] |>> encode_operands_reg_mem ~reg:rdst m
      | Some Dword ->
        encode_instr_prefix ~reg:rdst ~rm:mem_src ~opcode:[0x01] |>> encode_operands_reg_mem ~reg:rdst m
      | Some Qword ->
        encode_instr_prefix ~x64:true ~reg:rdst ~rm:mem_src ~opcode:[0x01] |>> encode_operands_reg_mem ~reg:rdst m
      | None ->
        assert false
    )
  | Reg rsrc, (Mem m as mem_dst) -> (
      match scale with
      | Some Byte ->
        encode_instr_prefix ~reg:rsrc ~rm:mem_dst ~opcode:[0x02] |>> encode_operands_reg_mem ~reg:rsrc m
      | Some Word ->
        encode_instr_prefix ~prefix:0x66 ~reg:rsrc ~rm:mem_dst ~opcode:[0x03] |>> encode_operands_reg_mem ~reg:rsrc m
      | Some Dword ->
        encode_instr_prefix ~reg:rsrc ~rm:mem_dst ~opcode:[0x03] |>> encode_operands_reg_mem ~reg:rsrc m
      | Some Qword ->
        encode_instr_prefix ~x64:true ~reg:rsrc ~rm:mem_dst ~opcode:[0x03] |>> encode_operands_reg_mem ~reg:rsrc m
      | None ->
        assert false
    )
  | _ -> 
    Format.eprintf "Invalid operands for add instruction: %a, %a@." Asm.ATTPrinter.pp_value src Asm.ATTPrinter.pp_value dst;
    assert false

let sub scale src dst =
  let open Asm in
  match src, dst with
  | Reg AL, Imm n ->
    encode_instr_prefix ~opcode:[0x2C] |>> encode_immediate 1 n
  | Reg AX, Imm n ->
    if imm_size n = 1 then
      encode_instr_prefix ~prefix:0x66 ~opcode:[0x2D] |>> encode_immediate 1 n
    else
      encode_instr_prefix ~prefix:0x66 ~opcode:[0x2D] |>> encode_immediate 2 n
  | Reg EAX, Imm n ->
    encode_instr_prefix ~opcode:[0x2D] |>> encode_immediate 4 n
  | Reg RAX, Imm n ->
    encode_instr_prefix ~x64:true ~opcode:[0x2D] |>> encode_immediate 4 n
  | Imm n, (Reg rdst as reg_dst) -> (
      match reg_scale rdst with
      | Byte ->
        encode_instr_prefix ~rm:reg_dst ~opcode:[0x80] |>> encode_operands_ext_reg 5 rdst |>> encode_immediate 1 n
      | Word ->
        if imm_size n = 1 then
          encode_instr_prefix ~prefix:0x66 ~rm:reg_dst ~opcode:[0x83] |>> encode_operands_ext_reg 5 rdst |>> encode_immediate 1 n
        else
          encode_instr_prefix ~prefix:0x66 ~rm:reg_dst ~opcode:[0x81] |>> encode_operands_ext_reg 5 rdst |>> encode_immediate 2 n
      | Dword ->
        if imm_size n = 1 then
          encode_instr_prefix ~rm:reg_dst ~opcode:[0x83] |>> encode_operands_ext_reg 5 rdst |>> encode_immediate 1 n
        else
          encode_instr_prefix ~rm:reg_dst ~opcode:[0x81] |>> encode_operands_ext_reg 5 rdst |>> encode_immediate 4 n
      | Qword ->
        if imm_size n = 1 then
          encode_instr_prefix ~x64:true ~rm:reg_dst ~opcode:[0x83] |>> encode_operands_ext_reg 5 rdst |>> encode_immediate 1 n
        else
          encode_instr_prefix ~x64:true ~rm:reg_dst ~opcode:[0x81] |>> encode_operands_ext_reg 5 rdst |>> encode_immediate 4 n
    )
  | Imm n, (Mem mdst as mem_dst) -> (
      match scale with
      | Some Byte ->
        encode_instr_prefix ~rm:mem_dst ~opcode:[0x80] |>> encode_operands_reg_mem ~ext:5 mdst |>> encode_immediate 1 n
      | Some Word ->
        if imm_size n = 1 then
          encode_instr_prefix ~prefix:0x66 ~rm:mem_dst ~opcode:[0x83] |>> encode_operands_reg_mem ~ext:5 mdst |>> encode_immediate 1 n
        else
          encode_instr_prefix ~prefix:0x66 ~rm:mem_dst ~opcode:[0x81] |>> encode_operands_reg_mem ~ext:5 mdst |>> encode_immediate 2 n
      | Some Dword ->
        if imm_size n = 1 then
          encode_instr_prefix ~rm:mem_dst ~opcode:[0x83] |>> encode_operands_reg_mem ~ext:5 mdst |>> encode_immediate 1 n
        else
          encode_instr_prefix ~rm:mem_dst ~opcode:[0x81] |>> encode_operands_reg_mem ~ext:5 mdst |>> encode_immediate 4 n
      | Some Qword ->
        if imm_size n = 1 then
          encode_instr_prefix ~x64:true ~rm:mem_dst ~opcode:[0x83] |>> encode_operands_reg_mem ~ext:5 mdst |>> encode_immediate 1 n
        else
          encode_instr_prefix ~x64:true ~rm:mem_dst ~opcode:[0x81] |>> encode_operands_reg_mem ~ext:5 mdst |>> encode_immediate 4 n
      | None ->
        assert false
    )
  | Reg rsrc as reg_src, Reg rdst-> (
      match reg_scale rsrc with
      | Byte ->
        encode_instr_prefix ~reg:rdst ~rm:reg_src ~opcode:[0x28] |>> encode_operands_reg_reg rdst rsrc
      | Word ->
        encode_instr_prefix ~prefix:0x66 ~reg:rdst ~rm:reg_src ~opcode:[0x29] |>> encode_operands_reg_reg rdst rsrc
      | Dword ->
        encode_instr_prefix ~reg:rdst ~rm:reg_src ~opcode:[0x29] |>> encode_operands_reg_reg rdst rsrc
      | Qword ->
        encode_instr_prefix ~x64:true ~reg:rdst ~rm:reg_src ~opcode:[0x29] |>> encode_operands_reg_reg rdst rsrc
    )
  | Mem mrsc as mem_src, Reg rdst -> (
      match scale with
      | Some Byte ->
        encode_instr_prefix ~reg:rdst ~rm:mem_src~opcode:[0x28] |>> encode_operands_reg_mem ~reg:rdst mrsc
      | Some Word ->
        encode_instr_prefix ~prefix:0x66 ~reg:rdst ~rm:mem_src~opcode:[0x29] |>> encode_operands_reg_mem ~reg:rdst mrsc
      | Some Dword ->
        encode_instr_prefix ~reg:rdst ~rm:mem_src~opcode:[0x29] |>> encode_operands_reg_mem ~reg:rdst mrsc
      | Some Qword ->
        encode_instr_prefix ~x64:true ~reg:rdst ~rm:mem_src~opcode:[0x29] |>> encode_operands_reg_mem ~reg:rdst mrsc
      | None ->
        assert false
    )
  | Reg rsrc, (Mem mdst as mem_dst) -> (
      match scale with
      | Some Byte ->
        encode_instr_prefix ~reg:rsrc ~rm:mem_dst ~opcode:[0x2A] |>> encode_operands_reg_mem ~reg:rsrc mdst
      | Some Word ->
        encode_instr_prefix ~prefix:0x66 ~reg:rsrc ~rm:mem_dst ~opcode:[0x2B] |>> encode_operands_reg_mem ~reg:rsrc mdst
      | Some Dword ->
        encode_instr_prefix ~reg:rsrc ~rm:mem_dst ~opcode:[0x2B] |>> encode_operands_reg_mem ~reg:rsrc mdst
      | Some Qword ->
        encode_instr_prefix ~x64:true ~reg:rsrc ~rm:mem_dst ~opcode:[0x2B] |>> encode_operands_reg_mem ~reg:rsrc mdst
      | None ->
        assert false
    )
  | _ -> assert false

  
let imul scale dst op1 op2 =
  let open Asm in
  match op1, op2 with
  | Reg op1 as rop1, None ->
    (match reg_scale dst with
    | Word ->
      encode_instr_prefix ~prefix:0x66 ~reg:dst ~rm:rop1 ~opcode:[0x0F; 0xAF] |>> encode_operands_reg_reg dst op1
    | Dword ->
      encode_instr_prefix ~reg:dst ~rm:rop1 ~opcode:[0x0F; 0xAF] |>> encode_operands_reg_reg dst op1
    | Qword ->
      encode_instr_prefix ~x64:true ~reg:dst ~rm:rop1 ~opcode:[0x0F; 0xAF] |>> encode_operands_reg_reg dst op1
    | Byte -> assert false)
  | Mem op1 as mop1, None ->
    (match scale with
    | Some Word ->
      encode_instr_prefix ~prefix:0x66 ~reg:dst ~rm:mop1 ~opcode:[0x0F; 0xAF] |>> encode_operands_reg_mem ~reg:dst op1
    | Some Dword ->
      encode_instr_prefix ~reg:dst ~rm:mop1 ~opcode:[0x0F; 0xAF] |>> encode_operands_reg_mem ~reg:dst op1
    | Some Qword ->
      encode_instr_prefix ~x64:true ~reg:dst ~rm:mop1 ~opcode:[0x0F; 0xAF] |>> encode_operands_reg_mem ~reg:dst op1
    | Some Byte 
    | None-> assert false)
  | Reg op1 as rop1, Some n ->
    (match (reg_scale op1), (imm_scale n) with
      | Word, Byte ->
        encode_instr_prefix ~prefix:0x66 ~reg:dst ~rm:rop1 ~opcode:[0x6B] |>> encode_operands_reg_reg dst op1 |>> encode_immediate 1 n
      | Word, Word
      | Word, Dword ->
        encode_instr_prefix ~prefix:0x66 ~reg:dst ~rm:rop1 ~opcode:[0x69] |>> encode_operands_reg_reg dst op1 |>> encode_immediate 2 n
      | Dword, Byte ->
        encode_instr_prefix ~reg:dst ~rm:rop1 ~opcode:[0x6B] |>> encode_operands_reg_reg dst op1 |>> encode_immediate 1 n
      | Dword, Word
      | Dword, Dword ->
        encode_instr_prefix ~reg:dst ~rm:rop1 ~opcode:[0x69] |>> encode_operands_reg_reg dst op1 |>> encode_immediate 4 n
      | Qword, Byte ->
        encode_instr_prefix ~x64:true ~reg:dst ~rm:rop1 ~opcode:[0x6B] |>> encode_operands_reg_reg dst op1 |>> encode_immediate 1 n
      | Qword, Word
      | Qword, Dword ->
        encode_instr_prefix ~x64:true ~reg:dst ~rm:rop1 ~opcode:[0x69] |>> encode_operands_reg_reg dst op1 |>> encode_immediate 4 n
      | _ -> assert false
    )
  | _ -> assert false


let mov scale src dst =
  let open Asm in
  match src, dst with
  | Reg rsrc, (Reg rdst as reg_dst) ->
    (match reg_scale rsrc with
     | Byte ->
       encode_instr_prefix ~reg:rsrc ~rm:reg_dst ~opcode:[0x88] |>> encode_operands_reg_reg rsrc rdst
     | Word ->
       encode_instr_prefix ~prefix:0x66 ~reg:rsrc ~rm:reg_dst ~opcode:[0x89] |>> encode_operands_reg_reg rsrc rdst
     | Dword ->
       encode_instr_prefix ~reg:rsrc ~rm:reg_dst ~opcode:[0x89] |>> encode_operands_reg_reg rsrc rdst
     | Qword ->
       encode_instr_prefix ~x64:true ~reg:rsrc ~rm:reg_dst ~opcode:[0x89] |>> encode_operands_reg_reg rsrc rdst)
  | Mem msrc as mem_src, Reg rdst ->
    (match scale with
     | Some Byte ->
       encode_instr_prefix ~reg:rdst ~rm:mem_src ~opcode:[0x8A] |>> encode_operands_reg_mem ~reg:rdst msrc
     | Some Word ->
       encode_instr_prefix ~prefix:0x66 ~reg:rdst ~rm:mem_src ~opcode:[0x8B] |>> encode_operands_reg_mem ~reg:rdst msrc
     | Some Dword ->
       encode_instr_prefix ~reg:rdst ~rm:mem_src ~opcode:[0x8B] |>> encode_operands_reg_mem ~reg:rdst msrc
     | Some Qword ->
       encode_instr_prefix ~x64:true ~reg:rdst ~rm:mem_src ~opcode:[0x8B] |>> encode_operands_reg_mem ~reg:rdst msrc
     | None ->
       assert false)
  | Reg rsrc, (Mem mdst as mem_dst) ->
    (match scale with
     | Some Byte ->
       encode_instr_prefix ~reg:rsrc ~rm:mem_dst ~opcode:[0x88] |>> encode_operands_reg_mem ~reg:rsrc mdst
     | Some Word ->
       encode_instr_prefix ~prefix:0x66 ~reg:rsrc ~rm:mem_dst ~opcode:[0x89] |>> encode_operands_reg_mem ~reg:rsrc mdst
     | Some Dword ->
       encode_instr_prefix ~reg:rsrc ~rm:mem_dst ~opcode:[0x89] |>> encode_operands_reg_mem ~reg:rsrc mdst
     | Some Qword ->
       encode_instr_prefix ~x64:true ~reg:rsrc ~rm:mem_dst ~opcode:[0x89] |>> encode_operands_reg_mem ~reg:rsrc mdst
     | None ->
       assert false)
  | Imm n, (Reg rdst as reg_dst) ->
    (match reg_scale rdst with
     | Byte ->
       encode_instr_prefix ~reg:rdst ~opcode:[0xB0] |>> encode_operands_reg_reg rdst AX |>> encode_immediate 1 n
     | Word ->
       encode_instr_prefix ~prefix:0x66 ~reg:rdst ~opcode:[0xB8] |>> encode_operands_reg_reg rdst AX |>> encode_immediate 2 n
     | Dword ->
       encode_instr_prefix ~reg:rdst ~opcode:[0xB8] |>> encode_operands_reg_reg rdst AX |>> encode_immediate 4 n
     | Qword ->
       if imm_size n <= 4 then
          encode_instr_prefix ~x64:true ~rm:reg_dst ~opcode:[0xC7] |>> encode_operands_ext_reg 0 rdst |>> encode_immediate 4 n
       else
          encode_instr_prefix ~x64:true ~reg:rdst ~opcode:[0xB8] |>> encode_operands_reg_reg rdst AX |>> encode_immediate 8 n)
  | Imm n, (Mem m as mem_dst) ->
    (match scale with
     | Some Byte ->
       encode_instr_prefix ~rm:mem_dst ~opcode:[0xC6] |>> encode_operands_reg_mem ~reg:AL m |>> encode_immediate 1 n
     | Some Word ->
       encode_instr_prefix ~prefix:0x66 ~rm:mem_dst ~opcode:[0xC7] |>> encode_operands_reg_mem ~reg:AX m |>> encode_immediate 2 n
     | Some Dword ->
       encode_instr_prefix ~rm:mem_dst ~opcode:[0xC7] |>> encode_operands_reg_mem ~reg:AX m |>> encode_immediate 4 n
     | Some Qword ->
       encode_instr_prefix ~x64:true ~rm:mem_dst ~opcode:[0xC7] |>> encode_operands_reg_mem ~reg:AX m |>> encode_immediate 4 n
     | None ->
       assert false)
  | _ -> assert false

let cmov src dst comp =
  let open Asm in
  let comp = match comp with
    | Asm.LESS -> [0x0F; 0x4C]
    | Asm.LESS_EQUAL -> [0x0F; 0x4E]
    | Asm.GREATER -> [0x0F; 0x4F]
    | Asm.GREATER_EQUAL -> [0x0F; 0x4D]
    | Asm.EQUAL -> [0x0F; 0x44]
    | Asm.NOT_EQUAL -> [0x0F; 0x45]
    | Asm.FLAG_Z
    | Asm.ZERO -> [0x0F; 0x44]
    | Asm.FLAG_P -> [0x0F; 0x4A]
    | Asm.FLAG_S -> [0x0F; 0x48]
  in
  match src, dst with
  | Reg rsrc as reg_src, Reg rdst ->
    encode_instr_prefix ~opcode:comp ~reg:rdst ~rm:reg_src |>> encode_operands_reg_reg rdst rsrc
  | Mem msrc as mem_src, Reg rdst ->
    encode_instr_prefix ~opcode:comp ~reg:rdst ~rm:mem_src |>> encode_operands_reg_mem ~reg:rdst msrc
  | _ -> assert false

let push value =
  let open Asm in
  match value with
  | Reg r ->
    encode_instr_prefix ~opcode:[0xFF] ~rm:(Reg r) |>> encode_operands_ext_reg 6 r
  | Mem m as mem->
    encode_instr_prefix ~opcode:[0xFF] ~rm:mem |>> encode_operands_reg_mem ~ext:6 m
  | Imm n ->
    let size = imm_scale n in
    match size with
    | Byte ->
      encode_instr_prefix ~opcode:[0x6A] |>> encode_immediate 1 n
    | Word ->
      encode_instr_prefix ~prefix:0x66 ~opcode:[0x68] |>> encode_immediate 2 n
    | Dword ->
      encode_instr_prefix ~opcode:[0x68] |>> encode_immediate 4 n
    | Qword ->
      assert false

let pop value =
  let open Asm in
  match value with
  | Reg r as reg_dst ->
    encode_instr_prefix ~opcode:[0x8F] ~rm:reg_dst |>> encode_operands_ext_reg 0 r
  | Mem m as mem_dst ->
    encode_instr_prefix ~opcode:[0x8F] ~rm:mem_dst |>> encode_operands_reg_mem ~ext:0 m
  | _ -> assert false

let ret buff =
  encode_instr_prefix ~opcode:[0xC3] buff

let syscall buff =
  encode_instr_prefix ~x64:true ~opcode:[0x0F; 0x05] buff

let label name =
  add_label name

let call name buff =
  let buff, addr = get_relative_address buff name 5 in
  (match Asm.imm_scale addr with
   | Asm.Byte
   | Asm.Word (* encode_instr_prefix ~prefix:0x66 ~opcode:[0xE8] |>> encode_immediate 2 addr *)
   | Asm.Dword ->
     encode_instr_prefix ~opcode:[0xE8] |>> encode_immediate 4 addr
   | Asm.Qword ->
     invalid_arg "Label is too far away for a call instruction")
    buff

let call_reg reg =
    encode_instr_prefix ~x64:true ~opcode:[0xFF] ~rm:(Reg reg) |>> encode_operands_ext_reg 2 reg

let jmp name buff =
  let buff, addr = get_relative_address buff name 5 in
  (match Asm.imm_scale addr with
   | Asm.Byte (* encode_instr_prefix ~opcode:[0xEB] |>> encode_immediate 1 addr *)
   | Asm.Word
   | Asm.Dword ->
     encode_instr_prefix ~opcode:[0xE9] |>> encode_immediate 4 addr
   | Asm.Qword ->
     invalid_arg "Label is too far away for a jmp instruction")
    buff

let jcc condition name buff =
  let open Asm in
  let buff, addr = get_relative_address buff name 6 in
  (match imm_scale addr with
   | Byte (*-> (
       let opcode = match condition with
         | LESS -> 0x7C
         | LESS_EQUAL -> 0x7E
         | GREATER -> 0x7F
         | GREATER_EQUAL -> 0x7D 
         | FLAG_Z
         | ZERO
         | EQUAL -> 0x74
         | NOT_EQUAL -> 0x75
         | FLAG_P -> 0x7A
         | FLAG_S -> 0x78
       in
       encode_instr_prefix ~opcode:[opcode] |>> encode_immediate 1 addr
     )*)
   | Word
   | Dword -> (
       let opcode = match condition with
         | LESS -> [0x0F; 0x8C]
         | LESS_EQUAL -> [0x0F; 0x8E]
         | GREATER -> [0x0F; 0x8F]
         | GREATER_EQUAL -> [0x0F; 0x8D]
         | FLAG_Z
         | ZERO
         | EQUAL -> [0x0F; 0x84]
         | NOT_EQUAL -> [0x0F; 0x85]
         | FLAG_P -> [0x0F; 0x8A]
         | FLAG_S -> [0x0F; 0x88]
       in
       encode_instr_prefix ~opcode |>> encode_immediate 4 addr
     )
   | Qword ->
     invalid_arg "Label is too far away for a jcc instruction") buff

let lea reg addr =
  encode_instr_prefix ~x64:true ~reg ~rm:(Mem addr) ~opcode:[0x8D] |>> encode_operands_reg_mem ~reg:reg addr

let cmp scale src dst =
  let open Asm in
  match src, dst with
  | Reg AL, Imm n -> 
    encode_instr_prefix ~opcode:[0x3C] |>> encode_immediate 1 n
  | Reg AX, Imm n ->
    if imm_size n = 1 then
      encode_instr_prefix ~prefix:0x66 ~opcode:[0x83] |>> encode_immediate 1 n
    else
      encode_instr_prefix ~prefix:0x66 ~opcode:[0x3D] |>> encode_immediate 2 n
  | Reg EAX, Imm n ->
    encode_instr_prefix ~opcode:[0x3D] |>> encode_immediate 4 n
  | Reg RAX, Imm n ->
    encode_instr_prefix ~x64:true ~opcode:[0x3D] |>> encode_immediate 4 n
  | Imm n, (Reg rdst as reg_dst) -> (
      match reg_scale rdst with
      | Byte ->
        encode_instr_prefix ~rm:reg_dst ~opcode:[0x80] |>> encode_operands_ext_reg 7 rdst |>> encode_immediate 1 n
      | Word ->
        if imm_size n = 1 then
          encode_instr_prefix ~prefix:0x66 ~rm:reg_dst ~opcode:[0x83] |>> encode_operands_ext_reg 7 rdst |>> encode_immediate 1 n
        else
          encode_instr_prefix ~prefix:0x66 ~rm:reg_dst ~opcode:[0x81] |>> encode_operands_ext_reg 7 rdst |>> encode_immediate 2 n
      | Dword ->
        if imm_size n = 1 then 
          encode_instr_prefix ~rm:reg_dst ~opcode:[0x83] |>> encode_operands_ext_reg 7 rdst |>> encode_immediate 1 n
        else
          encode_instr_prefix ~rm:reg_dst ~opcode:[0x81] |>> encode_operands_ext_reg 7 rdst |>> encode_immediate 4 n
      | Qword ->
        if imm_size n = 1 then
          encode_instr_prefix ~x64:true ~rm:reg_dst ~opcode:[0x83] |>> encode_operands_ext_reg 7 rdst |>> encode_immediate 1 n
        else
          encode_instr_prefix ~x64:true ~rm:reg_dst ~opcode:[0x81] |>> encode_operands_ext_reg 7 rdst |>> encode_immediate 4 n
    )
  | Imm n, (Mem mdst as mem_dst)-> (
      match scale with
      | Some Byte ->
        encode_instr_prefix ~rm:mem_dst ~opcode:[0x80] |>> encode_operands_reg_mem ~ext:7 mdst |>> encode_immediate 1 n
      | Some Word ->
        if imm_size n = 1 then
          encode_instr_prefix ~prefix:0x66 ~rm:mem_dst ~opcode:[0x83] |>> encode_operands_reg_mem ~ext:7 mdst |>> encode_immediate 1 n
        else
          encode_instr_prefix ~prefix:0x66 ~rm:mem_dst ~opcode:[0x81] |>> encode_operands_reg_mem ~ext:7 mdst |>> encode_immediate 2 n
      | Some Dword ->
        if imm_size n = 1 then
          encode_instr_prefix ~rm:mem_dst ~opcode:[0x83] |>> encode_operands_reg_mem ~ext:7 mdst |>> encode_immediate 1 n
        else
          encode_instr_prefix ~rm:mem_dst ~opcode:[0x81] |>> encode_operands_reg_mem ~ext:7 mdst |>> encode_immediate 4 n
      | Some Qword ->
        if imm_size n = 1 then
          encode_instr_prefix ~x64:true ~rm:mem_dst ~opcode:[0x83] |>> encode_operands_reg_mem ~ext:7 mdst |>> encode_immediate 1 n
        else
          encode_instr_prefix ~x64:true ~rm:mem_dst ~opcode:[0x81] |>> encode_operands_reg_mem ~ext:7 mdst |>> encode_immediate 4 n
      | None ->
        assert false)
  | Reg rsrc as reg_src, Reg rdst -> (
      match reg_scale rsrc with
      | Byte ->
        encode_instr_prefix ~reg:rdst ~rm:reg_src ~opcode:[0x38] |>> encode_operands_reg_reg rdst rsrc
      | Word ->
        encode_instr_prefix ~prefix:0x66 ~reg:rdst ~rm:reg_src ~opcode:[0x39] |>> encode_operands_reg_reg rdst rsrc
      | Dword ->
        encode_instr_prefix ~reg:rdst ~rm:reg_src ~opcode:[0x39] |>> encode_operands_reg_reg rdst rsrc
      | Qword ->
        encode_instr_prefix ~x64:true ~reg:rdst ~rm:reg_src ~opcode:[0x39] |>> encode_operands_reg_reg rdst rsrc
    )
  | Mem msrc as mem_src, Reg rdst -> (
      match scale with
      | Some Byte ->
        encode_instr_prefix ~reg:rdst ~rm:mem_src ~opcode:[0x38] |>> encode_operands_reg_mem ~reg:rdst msrc
      | Some Word ->
        encode_instr_prefix ~prefix:0x66 ~reg:rdst ~rm:mem_src ~opcode:[0x39] |>> encode_operands_reg_mem ~reg:rdst msrc
      | Some Dword ->
        encode_instr_prefix ~reg:rdst ~rm:mem_src ~opcode:[0x39] |>> encode_operands_reg_mem ~reg:rdst msrc
      | Some Qword ->
        encode_instr_prefix ~x64:true ~reg:rdst ~rm:mem_src ~opcode:[0x39] |>> encode_operands_reg_mem ~reg:rdst msrc
      | None ->
        assert false)
  | Reg rsrc, (Mem mdst as mem_dst)-> (
      match scale with
      | Some Byte ->
        encode_instr_prefix ~reg:rsrc ~rm:mem_dst ~opcode:[0x3A] |>> encode_operands_reg_mem ~reg:rsrc mdst
      | Some Word ->
        encode_instr_prefix ~prefix:0x66 ~reg:rsrc ~rm:mem_dst ~opcode:[0x3B] |>> encode_operands_reg_mem ~reg:rsrc mdst
      | Some Dword ->
        encode_instr_prefix ~reg:rsrc ~rm:mem_dst ~opcode:[0x3B] |>> encode_operands_reg_mem ~reg:rsrc mdst
      | Some Qword ->
        encode_instr_prefix ~x64:true ~reg:rsrc ~rm:mem_dst ~opcode:[0x3B] |>> encode_operands_reg_mem ~reg:rsrc mdst
      | None ->
        assert false)
  | _ -> assert false

let encode_asm (instr: Asm.instr list): ExecutableArray.t =
  let buff = create_buffer () in
  let aux = function
    | Asm.NoneInstr -> return
    | Asm.Add (scale, src, dst) -> add scale src dst
    | Asm.Sub (scale, src, dst) -> sub scale src dst
    | Asm.IMul (scale, dst, op1, op2) -> imul scale dst op1 op2
    | Asm.Mov (scale, src, dst) -> mov scale src dst
    | Asm.Cmov (_, condition, src, dst) -> cmov src dst condition
    | Asm.Push value -> push value
    | Asm.Pop value -> pop value
    | Asm.Ret -> ret
    | Asm.Syscall -> syscall
    | Asm.Label name -> label name
    | Asm.Call name -> call name
    | Asm.CallReg reg -> call_reg reg
    | Asm.Jmp name -> jmp name
    | Asm.Jcc (condition, name) -> jcc condition name
    | Asm.Lea (reg, addr) -> lea reg addr
    | Asm.Cmp (scale, src, dst) -> cmp scale src dst
    | Asm.Annotation _ -> return
  in
  get_buffer @@ List.fold_left (fun acc instr -> aux instr acc) buff instr 


let pp_buffer fmt chars =
  Format.fprintf fmt "@[<hov>%a@]"
    (Format.pp_print_iter ExecutableArray.iter ~pp_sep:Format.pp_print_space Utils.pp_hex_char) chars
