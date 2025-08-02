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