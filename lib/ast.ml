type balance =
  | Balanced
  | Unbalanced
  | Unknown of int

type io =
  | NoIO
  | MixedIO
  | IoOutput
  | IoInput

let join_io a b =
  match (a, b) with
  | a,b when a = b -> a
  | NoIO, _
  | _, NoIO -> NoIO
  | _ -> MixedIO

let pp_balance fmt = function
  | Balanced -> Format.fprintf fmt "balanced"
  | Unbalanced -> Format.fprintf fmt "unbalanced"
  | Unknown n -> Format.fprintf fmt "unknown %d" n


type ast =
  | Program of int * ast list
  | Left of int
  | Right of int
  | Add of int
  | Sub of int
  | Loop of balance * int * ast list
  | ZeroCell
  | AddMultCellToLeft of (int * int) list
  | AddMultCellToRight of (int * int) list
  | Input
  | Output


let rec pp fmt ast =
  match ast with
  | Program (lr, stmts) ->
    Format.fprintf fmt "@[<v 2>Program (%d):@,%a@]@." lr
      (Format.pp_print_list ~pp_sep:Format.pp_print_cut pp) stmts
  | Left n -> Format.fprintf fmt "Left %d" n
  | Right n -> Format.fprintf fmt "Right %d" n
  | Add n -> Format.fprintf fmt "Add %d" n
  | Sub n -> Format.fprintf fmt "Sub %d" n
  | Loop (balance, max_amplitude, stmts) ->
    Format.fprintf fmt "@[<v 4>Loop (%a, %d):@,%a@]"
      pp_balance balance
      max_amplitude
      (Format.pp_print_list ~pp_sep:Format.pp_print_cut pp) stmts
  | Input -> Format.fprintf fmt "Input"
  | Output -> Format.fprintf fmt "Output"
  | ZeroCell -> Format.fprintf fmt "ZeroCell"
  | AddMultCellToLeft lst ->
    Format.fprintf fmt "AddMultCellToLeft @[<hov 1>%a@]"
      (Format.pp_print_list ~pp_sep:Format.pp_print_space
         (fun fmt (src, dst) -> Format.fprintf fmt "(-%d × %d)" src dst)) lst
  | AddMultCellToRight lst ->
    Format.fprintf fmt "AddMultCellToRight @[<hov 1>%a@]"
      (Format.pp_print_list ~pp_sep:Format.pp_print_space
         (fun fmt (src, dst) -> Format.fprintf fmt "(%d × %d)" src dst)) lst