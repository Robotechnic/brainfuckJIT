let () =
  let open Alcotest in
  run "Brainfuck_Compiler_Tests" [
    "no-loop-tests", NoLoopTests.tests;
    "io-tests", Io.tests;
    "balanced-loop-tests", BalancedLoopTests.tests;
  ]