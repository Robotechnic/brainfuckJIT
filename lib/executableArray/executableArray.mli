type executable_array

exception ExecutableArrayError of bool
(** Raised when an operation is attempted on an executable array that is not allowed. 
    If the array is executable, the error carries [true]; otherwise, it carries [false]. 
*)

val create_executable_array : unit -> executable_array
(** Create a new executable array. *)

val set : executable_array -> int -> char -> unit
(** 
	Set the nth element of the executable array.
	Raise Invalid_argument if n is out of bounds.
	Raise ExecutableArrayError if the array is executable.
*)
	
val push : executable_array -> char -> unit
(** 
	Push a character onto the executable array.
	Raise ExecutableArrayError if the array is executable.
*)

val get : executable_array -> int -> char
(** Get the nth element of the executable array *)

val clear : executable_array -> unit
(** 
	Clear the executable array, removing all elements. 
	Raise ExecutableArrayError if the array is executable.
*)

val length : executable_array -> int
(** Get the length of the executable array. *)

val is_executable : executable_array -> bool
(** Check if the executable array is executable. *)

val set_executable : executable_array -> bool
(** 
	Set the executable status of the array. Returns [true] if the array is now executable
	and [false] if it was already executable.
*)

val execute : executable_array -> unit -> (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t
(** 
	Execute the function stored in the executable array.
	If the array is not executable, it also set the executable status to [true].
*)

val iter : (char -> unit) -> executable_array -> unit
(** 
	Iterate over the elements of the executable array, applying the given function to each element.
	Raise ExecutableArrayError if the array is executable.
*)