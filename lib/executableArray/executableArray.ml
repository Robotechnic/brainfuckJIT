type executable_array

exception ExecutableArrayError of bool
let _ = Callback.register_exception "executable_array_error" (ExecutableArrayError true)

external create_executable_array : unit -> executable_array = "caml_executable_array_create"
external is_executable : executable_array -> bool = "caml_executable_array_is_executable"
external length : executable_array -> int = "caml_executable_array_length"
external set : executable_array -> int -> char -> unit = "caml_executable_array_set"
external push : executable_array -> char -> unit = "caml_executable_array_push"

external get : executable_array -> int -> char = "caml_executable_array_get"
external clear : executable_array -> unit = "caml_executable_array_clear"
external set_executable : executable_array -> bool = "caml_executable_array_set_executable"

external execute : executable_array -> (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t = "caml_executable_array_run_function"

let execute array : unit -> (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Genarray.t =
  fun () ->
    execute array

let iter f (array: executable_array) =
  let len = length array in
  for i = 0 to len - 1 do
    f (get array i)
  done