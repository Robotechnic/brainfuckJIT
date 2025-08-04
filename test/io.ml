open QCheck2
open QCheck2.Gen

let test_io_plus_one =
  Test.make ~name:"IO Plus One Test" ~print:Utils.program_printer_with_input
    (tup2 (return ",+.") (printable >>= fun c -> return (String.make 1 c)))
    (fun (code, input) -> Utils.interpreted__optimized_compare ~input code)



let tests = [
  QCheck_alcotest.to_alcotest test_io_plus_one;
]