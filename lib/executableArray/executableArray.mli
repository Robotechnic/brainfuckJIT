type t

exception ExecutableArrayError of bool
(** Raised when an operation is attempted on an executable array that is not allowed. 
    If the array is executable, the error carries [true]; otherwise, it carries [false]. 
*)

val create_executable_array : unit -> t
(** Create a new executable array. *)

val set : t -> int -> char -> unit
(** 
	Set the nth element of the executable array.
	Raise Invalid_argument if n is out of bounds.
	Raise ExecutableArrayError if the array is executable.
*)
	
val push : t -> char -> unit
(** 
	Push a character onto the executable array.
	Raise ExecutableArrayError if the array is executable.
*)

val get : t -> int -> char
(** Get the nth element of the executable array *)

val clear : t -> unit
(** 
	Clear the executable array, removing all elements. 
	Raise ExecutableArrayError if the array is executable.
*)

val length : t -> int
(** Get the length of the executable array. *)

val is_executable : t -> bool
(** Check if the executable array is executable. *)

val set_executable : t -> bool
(** 
	Set the executable status of the array. Returns [true] if the array is now executable
	and [false] if it was already executable.
*)

val execute : ?flush_output:bool -> t -> unit -> (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t
(** 
	Execute the function stored in the executable array.
	If the array is not executable, it also set the executable status to [true].
	If [flush_output] is [true], it flushes the output after execution.
*)

val iter : (char -> unit) -> t -> unit
(** 
	Iterate over the elements of the executable array, applying the given function to each element.
	Raise ExecutableArrayError if the array is executable.
*)

val forall : (char -> bool) -> t -> bool
(** 
	Check if all elements of the executable array satisfy the given predicate.
*)

val forall2 : (char -> char -> bool) -> t -> t -> bool
(** 
	Check if all pairs of elements from two executable arrays satisfy the given predicate.
*)
