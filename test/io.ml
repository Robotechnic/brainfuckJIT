open QCheck2
open QCheck2.Gen

let test_io_plus_one_interpreted_optimized =
  Test.make ~name:"IO Plus One Test (Interpreted / Optimized)" ~print:Utils.program_printer_with_input
    (tup2 (return ",+.") (printable >>= fun c -> return (String.make 1 c)))
    (fun (code, input) -> Utils.interpreted__optimized_compare ~input code)

let test_io_plus_one_interpreted_compiled =
  Test.make ~name:"IO Plus One Test (Interpreted / Compiled)" ~print:Utils.program_printer_with_input
    (tup2 (return ",+.") (printable >>= fun c -> return (String.make 1 c)))
    (fun (code, input) -> Utils.interpreted__compiled_compare ~input code)

let test_io_plus_one_compiled_optimized =
  Test.make ~name:"IO Plus One Test (Compiled / Optimized)" ~print:Utils.program_printer_with_input
    (tup2 (return ",+.") (printable >>= fun c -> return (String.make 1 c)))
    (fun (code, input) -> Utils.compiled__optimized_compare ~input code)

let tests = [
  QCheck_alcotest.to_alcotest test_io_plus_one_interpreted_optimized;
  QCheck_alcotest.to_alcotest test_io_plus_one_interpreted_compiled;
  QCheck_alcotest.to_alcotest test_io_plus_one_compiled_optimized;
]