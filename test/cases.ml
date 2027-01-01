(* Copyright (c) Tadorna Authors - All Rights Reserved *)

(* 1 test per row: its name, the input of `f`, and the output.
   Like `parametrize` of pytest. *)
let cases kind f rows =
  let test (name, input, output) =
    let check () = Alcotest.check kind name output (f input) in
    Alcotest.test_case name `Quick check
  in
  rows |> List.map test
