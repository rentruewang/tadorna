(* Copyright (c) Tadorna Authors - All Rights Reserved *)

(* 1 test per row: (test name, input of `f`, output of `f`).
   Like `parametrize` of pytest.

   {[
     let double = cases Alcotest.int (fun x -> 2 * x) [ ("one", 1, 2); ("zero", 0, 0) ]
     let add = cases Alcotest.int (fun (x, y) -> x + y) [ ("small", (1, 2), 3) ]
     let () = Alcotest.run "math" [ ("double", double); ("add", add) ]
   ]} *)
let cases kind f rows =
  let test (name, input, output) =
    let check () = Alcotest.check kind name output (f input) in
    Alcotest.test_case name `Quick check
  in
  rows |> List.map test
