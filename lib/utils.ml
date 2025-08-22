let pp_print_bigarray ?(sep = Format.pp_print_space) elements_printer fmt array =
  let len = Bigarray.Array1.dim array in
  let rec aux i =
    if i >= len then ()
    else begin
      elements_printer fmt (Bigarray.Array1.get array i);
      if i < len - 1 then sep fmt ();
      aux (i + 1)
    end
  in
  aux 0

let signmod a b =
  let res = a mod b in
  if res < 0 then res + b else res

let sign n = if n < 0 then -1 else if n > 0 then 1 else 0

let pp_hex_char fmt c =
  Format.fprintf fmt "0x%02X" (Char.code c)

let pp_string_hex fmt s =
  Format.fprintf fmt "\"";
  String.iter (fun c -> Format.fprintf fmt "%a " pp_hex_char c) s;
  Format.fprintf fmt "\""