


let () =
  let open Alcotest in
  run "Brainfuck Compiler Tests" [
    "no-loop-tests", NoLoopTests.tests;
    "io-tests", Io.tests;
  ]