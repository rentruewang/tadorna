(* Copyright (c) Tadorna Authors - All Rights Reserved *)

open Tadorna.Lines

let point (x, y) = Point { x; y }

let line_t =
  let pp fmt (Line l) = Format.fprintf fmt "y = %gt + %g" l.m l.b in
  Alcotest.testable pp line_equal

(* Tests ==== *)

let slope () =
  let line = Line { m = 2.; b = 1. } in
  Alcotest.(check bool) "on" true (on_line line (point (3., 7.)));
  Alcotest.(check bool) "off" false (on_line line (point (3., 8.)))

let intercept () =
  let line = intercept_form 2. 3. in
  Alcotest.(check bool) "x" true (on_line line (point (2., 0.)));
  Alcotest.(check bool) "y" true (on_line line (point (0., 3.)))

let general () =
  let line = ax_by_c 3. 2. (-6.) in
  Alcotest.(check bool) "x" true (on_line line (point (2., 0.)));
  Alcotest.(check bool) "y" true (on_line line (point (0., 3.)))

let equal () =
  let same = Alcotest.check line_t in
  same "sloped" (Line { m = 2.; b = 1. }) (Line { m = 2.; b = 1. });
  same "forms" (Line { m = -1.5; b = 3. }) (intercept_form 2. 3.);
  same "scaled" (ax_by_c 1. 2. 3.) (ax_by_c 3. 6. 9.);
  same "horizontal" (Line { m = 0.; b = 5. }) (Line { m = 0.; b = 5. })

let not_equal () =
  let differ = Alcotest.(check (neg line_t)) in
  differ "parallel" (Line { m = 2.; b = 0. }) (Line { m = 2.; b = 1. });
  differ "slope" (Line { m = 2.; b = 1. }) (Line { m = 3.; b = 1. })

let close () =
  let l = Line { m = 2.; b = 0. } in
  let r = Line { m = 2.; b = 0.01 } in
  Alcotest.(check bool) "default" false (line_equal l r);
  Alcotest.(check bool) "loose" true (line_equal ~close:0.1 l r)

(* `discover`, with the points and the lines it should find. *)
let finds points lines () =
  let found = points |> List.map point |> discover in
  let missing =
    lines |> List.filter (fun line -> not (List.exists (line_equal line) found))
  in
  Alcotest.(check (list line_t)) "missing" [] missing;
  Alcotest.(check int) "count" (List.length lines) (List.length found)

let grid =
  let ( let* ) list f = List.concat_map f list in
  let* x = [ 0.; 1.; 2. ] in
  let* y = [ 0.; 1.; 2. ] in
  [ (x, y) ]

let count () =
  let points = [ (0., 0.); (1., 1.); (2., 2.) ] |> List.map point in
  let found count = points |> discover ~count |> List.length in
  Alcotest.(check int) "3" 1 (found 3);
  Alcotest.(check int) "4" 0 (found 4)

(* Main ==== *)

let () =
  let test name f = Alcotest.test_case name `Quick f in
  Alcotest.run "lines"
    [
      ( "line",
        [
          test "slope" slope;
          test "intercept" intercept;
          test "general" general;
          test "equal" equal;
          test "not equal" not_equal;
          test "close" close;
        ] );
      ( "discover",
        [
          test "empty" (finds [] []);
          test "none" (finds [ (0., 0.); (1., 1.); (2., 5.) ] []);
          test "duplicates" (finds [ (0., 0.); (0., 0.); (1., 1.) ] []);
          test "sloped"
            (finds
               [ (0., 1.); (1., 3.); (2., 5.); (1., 0.) ]
               [ Line { m = 2.; b = 1. } ]);
          test "vertical" (finds [ (2., 0.); (2., 1.); (2., 5.) ] []);
          test "horizontal"
            (finds [ (0., 4.); (1., 4.); (7., 4.) ] [ Line { m = 0.; b = 4. } ]);
          test "grid"
            (finds grid
               [
                 Line { m = 0.; b = 0. };
                 Line { m = 0.; b = 1. };
                 Line { m = 0.; b = 2. };
                 Line { m = 1.; b = 0. };
                 Line { m = -1.; b = 2. };
               ]);
          test "count" count;
        ] );
    ]
