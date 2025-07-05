type ast =
  | Program of ast list
  | Left of int
  | Right of int
  | Add of int
  | Sub of int
  | Loop of ast list
  | Input
  | Output


let rec pp fmt ast =
  match ast with
  | Program stmts ->
      Format.fprintf fmt "@[<v 2>Program:@,%a@]@."
        (Format.pp_print_list ~pp_sep:Format.pp_print_cut pp) stmts
  | Left n -> Format.fprintf fmt "Left %d" n
  | Right n -> Format.fprintf fmt "Right %d" n
  | Add n -> Format.fprintf fmt "Add %d" n
  | Sub n -> Format.fprintf fmt "Sub %d" n
  | Loop stmts ->
      Format.fprintf fmt "@[<v 4>Loop:@,%a@]"
        (Format.pp_print_list ~pp_sep:Format.pp_print_cut pp) stmts
  | Input -> Format.fprintf fmt "Input"
  | Output -> Format.fprintf fmt "Output"