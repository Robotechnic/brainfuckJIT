(** Module for encoding assembly instructions into an executable format. *)

val encode_asm : Asm.instr list -> ExecutableArray.t
(* Encode a list of assembly instructions into an executable array *)

val pp_buffer : Format.formatter -> ExecutableArray.t -> unit
(* Pretty-print a buffer of hexadecimal characters *)