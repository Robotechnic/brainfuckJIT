open QCheck2
open QCheck2.Gen

let left_right_generator = string_small_of (oneof [return '<'; return '>'])
let add_sub_generator = string_small_of (oneof [return '+'; return '-'])
let random_no_loop_generator = string_small_of (
    frequency [
      (10, return '<');
      (10, return '>');
      (10, return '+');
      (10, return '-');
      (1,  return '.');
      (1,  return ',');
    ]
  )


let left_right_test_compiled_optimized =
  Test.make ~name:"Left/Right Movement Test (Compiled/Optimized)" ~print:Utils.program_printer left_right_generator Utils.compiled__optimized_compare
let left_right_test_interpreted_optimized =
  Test.make ~name:"Left/Right Movement Test (Interpreted/Optimized)" ~print:Utils.program_printer left_right_generator Utils.interpreted__optimized_compare
let left_right_test_compiled_interpreted =
  Test.make ~name:"Left/Right Movement Test (Compiled/Interpreted)" ~print:Utils.program_printer left_right_generator Utils.interpreted__compiled_compare

let add_sub_test_compiled_optimized =
  Test.make ~name:"Add/Subtract Test (Compiled/Optimized)" ~print:Utils.program_printer add_sub_generator Utils.compiled__optimized_compare
let add_sub_test_interpreted_optimized =
  Test.make ~name:"Add/Subtract Test (Interpreted/Optimized)" ~print:Utils.program_printer add_sub_generator Utils.interpreted__optimized_compare
let add_sub_test_compiled_interpreted =
  Test.make ~name:"Add/Subtract Test (Compiled/Interpreted)" ~print:Utils.program_printer add_sub_generator Utils.interpreted__compiled_compare

let tests = [
  QCheck_alcotest.to_alcotest left_right_test_compiled_optimized;
  QCheck_alcotest.to_alcotest left_right_test_interpreted_optimized;
  QCheck_alcotest.to_alcotest left_right_test_compiled_interpreted;
  QCheck_alcotest.to_alcotest add_sub_test_compiled_optimized;
  QCheck_alcotest.to_alcotest add_sub_test_interpreted_optimized;
  QCheck_alcotest.to_alcotest add_sub_test_compiled_interpreted;
]