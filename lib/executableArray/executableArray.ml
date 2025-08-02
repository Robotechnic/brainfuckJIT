type t

exception ExecutableArrayError of bool
let _ = Callback.register_exception "executable_array_error" (ExecutableArrayError true)

external create_executable_array : unit -> t = "caml_executable_array_create"
external is_executable : t -> bool = "caml_executable_array_is_executable"
external length : t -> int = "caml_executable_array_length"
external set : t -> int -> char -> unit = "caml_executable_array_set"
external push : t -> char -> unit = "caml_executable_array_push"

external get : t -> int -> char = "caml_executable_array_get"
external clear : t -> unit = "caml_executable_array_clear"
external set_executable : t -> bool = "caml_executable_array_set_executable"

external execute : t -> (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t = "caml_executable_array_run_function"

let execute array : unit -> (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t =
  fun () ->
    execute array

let iter f (array: t) =
  let len = length array in
  for i = 0 to len - 1 do
    f (get array i)
  done

let forall f (array: t) =
  let len = length array in
  let rec aux i =
    if i >= len then true
    else if f (get array i) then aux (i + 1)
    else false
  in
  aux 0

let forall2 f (array1: t) (array2: t) =
  let len1 = length array1 in
  let len2 = length array2 in
  if len1 <> len2 then false
  else
    let rec aux i =
      if i >= len1 then true
      else if f (get array1 i) (get array2 i) then aux (i + 1)
      else false
    in
    aux 0
