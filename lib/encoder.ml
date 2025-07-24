type instruction_buffer = {
  mutable buffer: char list;
  mutable size: int;
  labels: (string, int) Hashtbl.t;
}

let create_buffer () : instruction_buffer = {
  buffer = [];
  size = 0;
  labels = Hashtbl.create 16;
}

let push (buff: instruction_buffer) (data: char) =
  buff.buffer <- data :: buff.buffer;
  buff.size <- buff.size + 1

let push_many (buff: instruction_buffer) (data: char list) =
  buff.buffer <- List.rev_append data buff.buffer;
  buff.size <- buff.size + List.length data

let get_buffer (buff: instruction_buffer) : char list =
  List.rev buff.buffer

let add_label (buff: instruction_buffer) (label: string) =
  if Hashtbl.mem buff.labels label then
    invalid_arg (Format.asprintf "Label %s already exists" label)
  else
    Hashtbl.add buff.labels label buff.size

let get_relative_address (buff: instruction_buffer) (label: string) : int =
  try
    let addr = Hashtbl.find buff.labels label in
    addr - buff.size
  with Not_found ->
    invalid_arg (Format.asprintf "Label %s not found, available labels: %a"
      label
      (Format.pp_print_seq ~pp_sep:Format.pp_print_space Format.pp_print_string)
      (Hashtbl.to_seq_keys buff.labels))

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
    push buff (Char.chr ((0b0100 lsl 4) lor (w lsl 3) lor (r lsl 2) lor (x lsl 1) lor b));
    buff




let encode_immediate (size: int) (imm : int) (buff: instruction_buffer): instruction_buffer =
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
    if size = 0 then ()
    else if n = 0 then
      if neg then (push buff (Char.chr 0xff); encode_bytes 0 (size - 1))
      else (push buff (Char.chr 0x00); encode_bytes 0 (size - 1))
    else (push buff (Char.chr (n land 0xff)); encode_bytes (n lsr 8) (size - 1))
  in
  encode_bytes imm size;
  buff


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



let encode_operands_reg_reg (r1: Asm.reg) (r2: Asm.reg) (buff: instruction_buffer): instruction_buffer =
  push buff @@ encode_modrm 0b11 (encode_reg r1) (encode_reg r2); buff

let encode_operands_reg_mem (r: Asm.reg) (mem: Asm.memory_address) (buff: instruction_buffer): instruction_buffer =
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
  push buff modrm;
  (match sib with
   | None -> ()
   | Some byte -> push buff byte);
  match disp with
  | None -> buff
  | Some d ->  encode_immediate (-1) d buff


let encode_instr_prefix ?prefix ?rex_w ?rex_r ?rex_x ?rex_b ~opcode (buff: instruction_buffer): instruction_buffer =
  (match prefix with
   | None -> ()
   | Some p -> push buff @@ Char.chr p);
  encode_rex ?w:rex_w ?r:rex_r ?x:rex_x ?b:rex_b buff |> ignore;
  push_many buff (List.map Char.chr opcode);
  buff


let (|>>) (f1: instruction_buffer -> instruction_buffer) (f2: instruction_buffer -> instruction_buffer) =
  fun buff -> f2 (f1 buff)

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
    encode_instr_prefix ~rex_w:true ~opcode:[0x05] |>> encode_immediate 4 n
  | Reg r, Imm n -> (
      let rex_r = need_reg_extension r in
      match reg_scale r with
      | Byte ->
        encode_instr_prefix ~rex_w:false ~rex_r ~opcode:[0x80] |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
      | Word ->
        if imm_size n = 1 then
          encode_instr_prefix ~prefix:0x66 ~rex_r ~opcode:[0x83] |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
        else
          encode_instr_prefix ~prefix:0x66 ~rex_r ~opcode:[0x81] |>> encode_operands_reg_reg r AX |>> encode_immediate 2 n
      | Dword ->
        if imm_size n = 1 then
          encode_instr_prefix ~rex_r ~opcode:[0x83] |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
        else
          encode_instr_prefix ~rex_r ~opcode:[0x81] |>> encode_operands_reg_reg r AX |>> encode_immediate 4 n
      | Qword ->
        if imm_size n = 1 then
          encode_instr_prefix ~rex_w:true ~rex_r ~opcode:[0x83] |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
        else
          encode_instr_prefix ~rex_w:true ~rex_r ~opcode:[0x81] |>> encode_operands_reg_reg r AX |>> encode_immediate 4 n
    )
  | Imm n, Mem m -> (
      match scale with
      | Some Byte ->
        encode_instr_prefix ~opcode:[0x80] |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
      | Some Word ->
        if imm_size n = 1 then
          encode_instr_prefix ~prefix:0x66 ~opcode:[0x83] |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
        else
          encode_instr_prefix ~prefix:0x66 ~opcode:[0x81] |>> encode_operands_reg_mem AX m |>> encode_immediate 2 n
      | Some Dword ->
        if imm_size n = 1 then
          encode_instr_prefix ~opcode:[0x83] |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
        else
          encode_instr_prefix ~opcode:[0x81] |>> encode_operands_reg_mem AX m |>> encode_immediate 4 n
      | Some Qword ->
        if imm_size n = 1 then
          encode_instr_prefix ~rex_w:true ~opcode:[0x83] |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
        else
          encode_instr_prefix ~rex_w:true ~opcode:[0x81] |>> encode_operands_reg_mem AX m |>> encode_immediate 4 n
      | None ->
        assert false
    )
  | Reg rsrc, Reg rdst -> (
      let rex_r = need_reg_extension rdst in
      let rex_b = need_reg_extension rsrc in
      match reg_scale rsrc with
      | Byte ->
        encode_instr_prefix ~rex_r ~rex_b ~opcode:[0x00] |>> encode_operands_reg_reg rdst rsrc
      | Word ->
        encode_instr_prefix ~rex_r ~rex_b ~prefix:0x66 ~opcode:[0x01] |>> encode_operands_reg_reg rdst rsrc
      | Dword ->
        encode_instr_prefix ~rex_r ~rex_b ~opcode:[0x01] |>> encode_operands_reg_reg rdst rsrc
      | Qword ->
        encode_instr_prefix ~rex_w:true ~rex_r ~rex_b ~opcode:[0x01] |>> encode_operands_reg_reg rdst rsrc
    )
  | Mem m, Reg rdst -> (
      let rex_r = need_reg_extension rdst in
      match scale with
      | Some Byte ->
        encode_instr_prefix ~rex_r ~opcode:[0x00] |>> encode_operands_reg_mem rdst m
      | Some Word ->
        encode_instr_prefix ~rex_r ~prefix:0x66 ~opcode:[0x01] |>> encode_operands_reg_mem rdst m
      | Some Dword ->
        encode_instr_prefix ~rex_r ~opcode:[0x01] |>> encode_operands_reg_mem rdst m
      | Some Qword ->
        encode_instr_prefix ~rex_w:true ~rex_r ~opcode:[0x01] |>> encode_operands_reg_mem rdst m
      | None ->
        assert false
    )
  | Reg rsrc, Mem m -> (
      let rex_r = need_reg_extension rsrc in
      match scale with
      | Some Byte ->
        encode_instr_prefix ~rex_r ~opcode:[0x02] |>> encode_operands_reg_mem rsrc m
      | Some Word ->
        encode_instr_prefix ~rex_r ~prefix:0x66 ~opcode:[0x03] |>> encode_operands_reg_mem rsrc m
      | Some Dword ->
        encode_instr_prefix ~rex_r ~opcode:[0x03] |>> encode_operands_reg_mem rsrc m
      | Some Qword ->
        encode_instr_prefix ~rex_w:true ~rex_r ~opcode:[0x03] |>> encode_operands_reg_mem rsrc m
      | None ->
        assert false
    )
  | _ -> assert false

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
    encode_instr_prefix ~rex_w:true ~opcode:[0x2D] |>> encode_immediate 4 n
  | Reg r, Imm n -> (
      let rex_r = need_reg_extension r in
      match reg_scale r with
      | Byte ->
        encode_instr_prefix ~rex_w:false ~rex_r ~opcode:[0x80] |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
      | Word ->
        if imm_size n = 1 then
          encode_instr_prefix ~prefix:0x66 ~rex_r ~opcode:[0x83] |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
        else
          encode_instr_prefix ~prefix:0x66 ~rex_r ~opcode:[0x81] |>> encode_operands_reg_reg r AX |>> encode_immediate 2 n
      | Dword ->
        if imm_size n = 1 then
          encode_instr_prefix ~rex_r ~opcode:[0x83] |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
        else
          encode_instr_prefix ~rex_r ~opcode:[0x81] |>> encode_operands_reg_reg r AX |>> encode_immediate 4 n
      | Qword ->
        if imm_size n = 1 then
          encode_instr_prefix ~rex_w:true ~rex_r ~opcode:[0x83] |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
        else
          encode_instr_prefix ~rex_w:true ~rex_r ~opcode:[0x81] |>> encode_operands_reg_reg r AX |>> encode_immediate 4 n
    )
  | Imm n, Mem m -> (
      match scale with
      | Some Byte ->
        encode_instr_prefix ~opcode:[0x80] |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
      | Some Word ->
        if imm_size n = 1 then    
          encode_instr_prefix ~prefix:0x66 ~opcode:[0x83] |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
        else
          encode_instr_prefix ~prefix:0x66 ~opcode:[0x81] |>> encode_operands_reg_mem AX m |>> encode_immediate 2 n
      | Some Dword ->
        if imm_size n = 1 then
          encode_instr_prefix ~opcode:[0x83] |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
        else
          encode_instr_prefix ~opcode:[0x81] |>> encode_operands_reg_mem AX m |>> encode_immediate 4 n
      | Some Qword ->
        if imm_size n = 1 then
          encode_instr_prefix ~rex_w:true ~opcode:[0x83] |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
        else
          encode_instr_prefix ~rex_w:true ~opcode:[0x81] |>> encode_operands_reg_mem AX m |>> encode_immediate 4 n
      | None ->
        assert false
    )
  | Reg rsrc, Reg rdst -> (
      let rex_r = need_reg_extension rdst in
      let rex_b = need_reg_extension rsrc in
      match reg_scale rsrc with
      | Byte ->
        encode_instr_prefix ~rex_r ~rex_b ~opcode:[0x28] |>> encode_operands_reg_reg rdst rsrc
      | Word ->
        encode_instr_prefix ~rex_r ~rex_b ~prefix:0x66 ~opcode:[0x29] |>> encode_operands_reg_reg rdst rsrc
      | Dword ->
        encode_instr_prefix ~rex_r ~rex_b ~opcode:[0x29] |>> encode_operands_reg_reg rdst rsrc
      | Qword ->
        encode_instr_prefix ~rex_w:true ~rex_r ~rex_b ~opcode:[0x29] |>> encode_operands_reg_reg rdst rsrc
    )
  | Mem m, Reg rdst -> (
      let rex_r = need_reg_extension rdst in
      match scale with
      | Some Byte ->
        encode_instr_prefix ~rex_r ~opcode:[0x28] |>> encode_operands_reg_mem rdst m
      | Some Word ->
        encode_instr_prefix ~rex_r ~prefix:0x66 ~opcode:[0x29] |>> encode_operands_reg_mem rdst m
      | Some Dword ->
        encode_instr_prefix ~rex_r ~opcode:[0x29] |>> encode_operands_reg_mem rdst m
      | Some Qword ->
        encode_instr_prefix ~rex_w:true ~rex_r ~opcode:[0x29] |>> encode_operands_reg_mem rdst m
      | None ->
        assert false
    )
  | Reg rsrc, Mem m -> (
      let rex_r = need_reg_extension rsrc in
      match scale with
      | Some Byte ->
        encode_instr_prefix ~rex_r ~opcode:[0x2A] |>> encode_operands_reg_mem rsrc m
      | Some Word ->
        encode_instr_prefix ~rex_r ~prefix:0x66 ~opcode:[0x2B] |>> encode_operands_reg_mem rsrc m
      | Some Dword ->
        encode_instr_prefix ~rex_r ~opcode:[0x2B] |>> encode_operands_reg_mem rsrc m
      | Some Qword ->
        encode_instr_prefix ~rex_w:true ~rex_r ~opcode:[0x2B] |>> encode_operands_reg_mem rsrc m
      | None ->
        assert false
    )
  | _ -> assert false


let mov scale src dst =
  let open Asm in
  match src, dst with
  | Reg r, Reg r' ->
    let rex_r = need_reg_extension r' in
    let rex_b = need_reg_extension r in
    (match reg_scale r with
     | Byte ->
       encode_instr_prefix ~rex_r ~rex_b ~opcode:[0x88] |>> encode_operands_reg_reg r' r
     | Word ->
       encode_instr_prefix ~rex_r ~rex_b ~prefix:0x66 ~opcode:[0x89] |>> encode_operands_reg_reg r' r
     | Dword ->
       encode_instr_prefix ~rex_r ~rex_b ~opcode:[0x89] |>> encode_operands_reg_reg r' r
     | Qword ->
       encode_instr_prefix ~rex_w:true ~rex_r ~rex_b ~opcode:[0x89] |>> encode_operands_reg_reg r' r)
  | Mem m, Reg r' ->
    let rex_r = need_reg_extension r' in
    (match scale with
     | Some Byte ->
       encode_instr_prefix ~rex_r ~opcode:[0x8A] |>> encode_operands_reg_mem r' m
     | Some Word ->
       encode_instr_prefix ~rex_r ~prefix:0x66 ~opcode:[0x8B] |>> encode_operands_reg_mem r' m
     | Some Dword ->
       encode_instr_prefix ~rex_r ~opcode:[0x8B] |>> encode_operands_reg_mem r' m
     | Some Qword ->
       encode_instr_prefix ~rex_w:true ~rex_r ~opcode:[0x8B] |>> encode_operands_reg_mem r' m
     | None ->
       assert false)
  | Reg r, Mem m ->
    let rex_r = need_reg_extension r in
    (match scale with
     | Some Byte ->
       encode_instr_prefix ~rex_r ~opcode:[0x88] |>> encode_operands_reg_mem r m
     | Some Word ->
       encode_instr_prefix ~rex_r ~prefix:0x66 ~opcode:[0x89] |>> encode_operands_reg_mem r m
     | Some Dword ->
       encode_instr_prefix ~rex_r ~opcode:[0x89] |>> encode_operands_reg_mem r m
     | Some Qword ->
       encode_instr_prefix ~rex_w:true ~rex_r ~opcode:[0x89] |>> encode_operands_reg_mem r m
     | None ->
       assert false)
  | Imm n, Reg r' ->
    let rex_r = need_reg_extension r' in
    (match reg_scale r' with
     | Byte ->
       encode_instr_prefix ~rex_r ~opcode:[0xB0] |>> encode_immediate 1 n
     | Word ->
       encode_instr_prefix ~rex_r ~prefix:0x66 ~opcode:[0xB8] |>> encode_immediate 2 n
     | Dword ->
       encode_instr_prefix ~rex_r ~opcode:[0xB8] |>> encode_immediate 4 n
     | Qword ->
       encode_instr_prefix ~rex_w:true ~rex_r ~opcode:[0xB8] |>> encode_immediate 4 n)
  | Imm n, Mem m ->
    (match scale with
     | Some Byte ->
       encode_instr_prefix ~opcode:[0xC6] |>> encode_operands_reg_mem AL m |>> encode_immediate 1 n
     | Some Word ->
       encode_instr_prefix ~prefix:0x66 ~opcode:[0xC7] |>> encode_operands_reg_mem AX m |>> encode_immediate 2 n
     | Some Dword ->
       encode_instr_prefix ~opcode:[0xC7] |>> encode_operands_reg_mem AX m |>> encode_immediate 4 n
     | Some Qword ->
       encode_instr_prefix ~rex_w:true ~opcode:[0xC7] |>> encode_operands_reg_mem AX m |>> encode_immediate 4 n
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
  | Reg rsrc, Reg rdst ->
    let rex_r = need_reg_extension rdst in
    let rex_b = need_reg_extension rsrc in
    let rex_w = need_reg_extension rdst in
    encode_instr_prefix ~rex_w ~rex_r ~rex_b ~opcode:comp |>> encode_operands_reg_reg rdst rsrc
  | Mem m, Reg rdst ->
    let rex_r = need_reg_extension rdst in
    let rex_w = need_reg_extension rdst in
    encode_instr_prefix ~rex_w ~rex_r ~opcode:comp |>> encode_operands_reg_mem rdst m
  | _ -> assert false

let push value =
  let open Asm in
  match value with
  | Reg r ->
    let rex_r = need_reg_extension r in
    encode_instr_prefix ~rex_r ~opcode:[0x50] |>> encode_operands_reg_reg r RAX
  | Mem m ->
    encode_instr_prefix ~opcode:[0xFF] |>> encode_operands_reg_mem AX m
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
  | Reg r ->
    let rex_r = need_reg_extension r in
    encode_instr_prefix ~rex_r ~opcode:[0x58] |>> encode_operands_reg_reg RAX r
  | Mem m ->
    encode_instr_prefix ~opcode:[0x8F] |>> encode_operands_reg_mem AX m
  | _ -> assert false

let ret buff =
  encode_instr_prefix ~opcode:[0xC3] buff

let syscall buff =
  encode_instr_prefix ~rex_w:true ~opcode:[0x0F; 0x05] buff

let label name buff =
  add_label buff name;
  buff

let call name buff =
  let addr = get_relative_address buff name in
  (match Asm.imm_scale addr with
   | Asm.Byte
   | Asm.Word ->
     encode_instr_prefix ~prefix:0x66 ~opcode:[0xE8] |>> encode_immediate 2 addr
   | Asm.Dword ->
     encode_instr_prefix ~opcode:[0xE8] |>> encode_immediate 4 addr
   | Asm.Qword ->
     invalid_arg "Label is too far away for a call instruction")
    buff


let jmp name buff =
  let addr = get_relative_address buff name in
  (match Asm.imm_scale addr with
   | Asm.Byte ->
     encode_instr_prefix ~opcode:[0xEB] |>> encode_immediate 1 addr
   | Asm.Word ->
     encode_instr_prefix ~prefix:0x66 ~opcode:[0xE9] |>> encode_immediate 2 addr
   | Asm.Dword ->
     encode_instr_prefix ~opcode:[0xE9] |>> encode_immediate 4 addr
   | Asm.Qword ->
     invalid_arg "Label is too far away for a jmp instruction")
    buff

let jcc condition name buff =
  let open Asm in
  let addr = get_relative_address buff name in
  (match imm_scale addr with
   | Byte -> (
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
     )
   | Word
   | Dword as s-> (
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
       match s with
       | Word ->
         encode_instr_prefix ~prefix:0x66 ~opcode |>> encode_immediate 2 addr
       | Dword ->
         encode_instr_prefix ~opcode |>> encode_immediate 4 addr
       | _ -> assert false
     )
   | Qword ->
     invalid_arg "Label is too far away for a jcc instruction") buff

let lea reg addr =
  (* For now only support 64 bits address *)
  encode_instr_prefix ~rex_w:true ~opcode:[0x8D] |>> encode_operands_reg_mem reg addr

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
    encode_instr_prefix ~rex_w:true ~opcode:[0x3D] |>> encode_immediate 4 n
  | Reg r, Imm n -> (
      let rex_r = need_reg_extension r in
      match reg_scale r with
      | Byte ->
        encode_instr_prefix ~rex_w:false ~rex_r ~opcode:[0x80] |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
      | Word ->
        if imm_size n = 1 then
          encode_instr_prefix ~prefix:0x66 ~rex_r ~opcode:[0x83] |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
        else
          encode_instr_prefix ~prefix:0x66 ~rex_r ~opcode:[0x81] |>> encode_operands_reg_reg r AX |>> encode_immediate 2 n
      | Dword ->
        if imm_size n = 1 then 
          encode_instr_prefix ~rex_r ~opcode:[0x83] |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
        else
          encode_instr_prefix ~rex_r ~opcode:[0x81] |>> encode_operands_reg_reg r AX |>> encode_immediate 4 n
      | Qword ->
        if imm_size n = 1 then
          encode_instr_prefix ~rex_w:true ~rex_r ~opcode:[0x83] |>> encode_operands_reg_reg r AX |>> encode_immediate 1 n
        else
          encode_instr_prefix ~rex_w:true ~rex_r ~opcode:[0x81] |>> encode_operands_reg_reg r AX |>> encode_immediate 4 n
    )
  | Imm n, Mem m -> (
      match scale with
      | Some Byte ->
        encode_instr_prefix ~opcode:[0x80] |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
      | Some Word ->
        if imm_size n = 1 then
          encode_instr_prefix ~prefix:0x66 ~opcode:[0x83] |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
        else
          encode_instr_prefix ~prefix:0x66 ~opcode:[0x81] |>> encode_operands_reg_mem AX m |>> encode_immediate 2 n
      | Some Dword ->
        if imm_size n = 1 then
          encode_instr_prefix ~opcode:[0x83] |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
        else
          encode_instr_prefix ~opcode:[0x81] |>> encode_operands_reg_mem AX m |>> encode_immediate 4 n
      | Some Qword ->
        if imm_size n = 1 then
          encode_instr_prefix ~rex_w:true ~opcode:[0x83] |>> encode_operands_reg_mem AX m |>> encode_immediate 1 n
        else
          encode_instr_prefix ~rex_w:true ~opcode:[0x81] |>> encode_operands_reg_mem AX m |>> encode_immediate 4 n
      | None ->
        assert false)
  | Reg rsrc, Reg rdst -> (
      let rex_r = need_reg_extension rdst in
      let rex_b = need_reg_extension rsrc in
      match reg_scale rsrc with
      | Byte ->
        encode_instr_prefix ~rex_r ~rex_b ~opcode:[0x38] |>> encode_operands_reg_reg rdst rsrc
      | Word ->
        encode_instr_prefix ~rex_r ~rex_b ~prefix:0x66 ~opcode:[0x39] |>> encode_operands_reg_reg rdst rsrc
      | Dword ->
        encode_instr_prefix ~rex_r ~rex_b ~opcode:[0x39] |>> encode_operands_reg_reg rdst rsrc
      | Qword ->
        encode_instr_prefix ~rex_w:true ~rex_r ~rex_b ~opcode:[0x39] |>> encode_operands_reg_reg rdst rsrc
    )
  | Mem m, Reg rdst -> (
      let rex_r = need_reg_extension rdst in
      match scale with
      | Some Byte ->
        encode_instr_prefix ~rex_r ~opcode:[0x38] |>> encode_operands_reg_mem rdst m
      | Some Word ->
        encode_instr_prefix ~rex_r ~prefix:0x66 ~opcode:[0x39] |>> encode_operands_reg_mem rdst m
      | Some Dword ->
        encode_instr_prefix ~rex_r ~opcode:[0x39] |>> encode_operands_reg_mem rdst m
      | Some Qword ->
        encode_instr_prefix ~rex_w:true ~rex_r ~opcode:[0x39] |>> encode_operands_reg_mem rdst m
      | None ->
        assert false)
  | Reg rsrc, Mem m -> (
      let rex_r = need_reg_extension rsrc in
      match scale with
      | Some Byte ->
        encode_instr_prefix ~rex_r ~opcode:[0x3A] |>> encode_operands_reg_mem rsrc m
      | Some Word ->
        encode_instr_prefix ~rex_r ~prefix:0x66 ~opcode:[0x3B] |>> encode_operands_reg_mem rsrc m
      | Some Dword ->
        encode_instr_prefix ~rex_r ~opcode:[0x3B] |>> encode_operands_reg_mem rsrc m
      | Some Qword ->
        encode_instr_prefix ~rex_w:true ~rex_r ~opcode:[0x3B] |>> encode_operands_reg_mem rsrc m
      | None ->
        assert false)
  | _ -> assert false

let encode_asm (instr: Asm.instr list): char list =
  let buff = create_buffer () in
  let aux = function
    | Asm.Add (scale, src, dst) -> ignore @@ add scale src dst buff
    | Asm.Sub (scale, src, dst) -> ignore @@ sub scale src dst buff
    | Asm.Mov (scale, src, dst) -> ignore @@ mov scale src dst buff
    | Asm.Cmov (_, condition, src, dst) -> ignore @@ cmov src dst condition buff
    | Asm.Push value -> ignore @@ push value buff
    | Asm.Pop value -> ignore @@ pop value buff
    | Asm.Ret -> ignore @@ ret buff
    | Asm.Syscall -> ignore @@ syscall buff
    | Asm.Label name -> ignore @@ label name buff
    | Asm.Call name -> ignore @@ call name buff
    | Asm.Jmp name -> ignore @@ jmp name buff
    | Asm.Jcc (condition, name) -> ignore @@ jcc condition name buff
    | Asm.Lea (reg, addr) -> ignore @@ lea reg addr buff
    | Asm.Cmp (scale, src, dst) -> ignore @@ cmp scale src dst buff
    | Asm.Annotation _ -> ()
  in
  List.iter aux instr;
  get_buffer buff


let pp_hex_char fmt c =
  Format.fprintf fmt "0x%02X" (Char.code c)

let pp_buffer fmt chars =
  Format.fprintf fmt "@[<hov>%a@]"
    (Format.pp_print_list ~pp_sep:Format.pp_print_space pp_hex_char) chars

