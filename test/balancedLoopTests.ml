let tests = [
  "right_add", "++++>+++<[>+<-].>.";
  "right_sub", "++++>+++<[>-<-].>.";
  "left_add", "++++>+++[-<+>].<.";
  "left_sub", "++++>+++[-<->].<.";
  "left_sub'", "++++[-<->].<.";
  "duplicate_right", "++++[>+>+<<-].>.>.";
  "duplicate_left", "++++[<+<+>>-].<.<.";
  "unsure_wrap_right_add", "[>]++++>+++<[>+<-].>.";
  "unsure_wrap_right_sub", "[>]++++>+++<[>-<-].>.";
  "unsure_wrap_left_add", "[>]++++>+++[-<+>].>.<<.";
  "unsure_wrap_left_sub", "[>]++++>+++[-<->].<.";
  "unsure_wrap_left_sub'", "[>]++++[-<->].<.";
  "unsure_wrap_duplicate_right", "[>]++++[>+>+<<-].>.>.";
  "unsure_wrap_duplicate_left", "[>]++++[<+<+>>-].<.<.";
]

let tests = 
  List.rev @@ List.fold_left (fun acc (name,test) -> 
    Alcotest.test_case (name ^ " interpreted vs optimized") `Quick (fun () ->
      Alcotest.(check bool) "same bool" true @@ Utils.interpreted__optimized_compare test
    ) ::
    Alcotest.test_case (name ^ " interpreted vs compiled") `Quick (fun () ->
      Alcotest.(check bool) "same bool" true @@ Utils.interpreted__compiled_compare test
    ) ::
    Alcotest.test_case (name ^ " compiled vs optimized") `Quick (fun () ->
      Alcotest.(check bool) "same bool" true @@ Utils.compiled__optimized_compare test
    ) :: acc
  ) [] tests
