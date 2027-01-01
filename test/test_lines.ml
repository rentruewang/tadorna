(* Copyright (c) Tadorna Authors - All Rights Reserved *)

open Tadorna.Lines
open Cases

(* Types ==== *)

let line_t =
  let pp fmt (Line l) = Format.fprintf fmt "y = %gt + %g" l.m l.b in
  Alcotest.testable pp line_equal

(* In any order. *)
let lines_t = Alcotest.slist line_t compare
let times_t = Alcotest.(list (float 0.))

(* Data ==== *)

let point (x, y) = Point { x; y }
let line m b = Line { m; b }

(* y = 2t + 1 *)
let base = line 2. 1.

(* Almost the same. *)
let near = line 2. 1.01

(* Tests ==== *)

(* A point is on the line, or above it. *)
let on_line =
  cases Alcotest.bool
    (fun (line, xy) -> on_line line (point xy))
    [ ("on", (base, (3., 7.)), true); ("off", (base, (3., 8.)), false) ]

(* From where the line crosses t and y. *)
let intercept_form =
  cases line_t
    (fun (a, b) -> intercept_form a b)
    [ ("down", (2., 3.), line (-1.5) 3.); ("up", (-1., 2.), line 2. 2.) ]

(* From at + by + c = 0, where scaling all 3 gives the same line. *)
let ax_by_c =
  cases line_t
    (fun (a, b, c) -> ax_by_c a b c)
    [
      ("sloped", (3., 2., -6.), line (-1.5) 3.);
      ("scaled", (6., 4., -12.), line (-1.5) 3.);
      ("horizontal", (0., 1., -5.), line 0. 5.);
    ]

(* From 2 points, in any order. *)
let through =
  cases line_t
    (fun (p, q) -> through (point p) (point q))
    [
      ("sloped", ((1., 3.), (3., 7.)), base);
      ("backwards", ((3., 7.), (1., 3.)), base);
      ("horizontal", ((1., 5.), (3., 5.)), line 0. 5.);
    ]

(* Same slope and height, within `close`. *)
let line_equal =
  cases Alcotest.bool
    (fun (close, l, r) -> line_equal ?close l r)
    [
      ("same", (None, base, base), true);
      ("parallel", (None, base, line 2. 0.), false);
      ("slope", (None, base, line 3. 1.), false);
      ("near", (None, base, near), false);
      ("near, loose", (Some 0.1, base, near), true);
    ]

(* The times from 1 to 5 that are inside, ends included. *)
let in_range =
  cases times_t
    (fun (start, stop) ->
      [ 1.; 2.; 3.; 4.; 5. ] |> List.filter (in_range (maybe_range start stop)))
    [
      ("line", (None, None), [ 1.; 2.; 3.; 4.; 5. ]);
      ("ray from", (Some 2., None), [ 2.; 3.; 4.; 5. ]);
      ("ray to", (None, Some 4.), [ 1.; 2.; 3.; 4. ]);
      ("segment", (Some 2., Some 4.), [ 2.; 3.; 4. ]);
    ]

(* Lines with at least `count` points on them, 3 by default. *)
let discover =
  cases lines_t
    (fun (count, points) -> points |> List.map point |> discover ?count)
    [
      ("empty", (None, []), []);
      ("none", (None, [ (0., 0.); (1., 1.); (2., 5.) ]), []);
      ("duplicates", (None, [ (0., 0.); (0., 0.); (1., 1.) ]), []);
      ("sloped", (None, [ (0., 1.); (1., 3.); (2., 5.); (1., 0.) ]), [ base ]);
      ("vertical", (None, [ (2., 0.); (2., 1.); (2., 5.) ]), []);
      ("horizontal", (None, [ (0., 4.); (1., 4.); (7., 4.) ]), [ line 0. 4. ]);
      ("count 3", (Some 3, [ (0., 1.); (1., 3.); (2., 5.) ]), [ base ]);
      ("count 4", (Some 4, [ (0., 1.); (1., 3.); (2., 5.) ]), []);
      ( "grid",
        ( None,
          [
            (0., 0.);
            (0., 1.);
            (0., 2.);
            (1., 0.);
            (1., 1.);
            (1., 2.);
            (2., 0.);
            (2., 1.);
            (2., 2.);
          ] ),
        [ line 0. 0.; line 0. 1.; line 0. 2.; line 1. 0.; line (-1.) 2. ] );
    ]

(* Main ==== *)

let () =
  Alcotest.run "lines"
    [
      ("on_line", on_line);
      ("intercept_form", intercept_form);
      ("ax_by_c", ax_by_c);
      ("through", through);
      ("line_equal", line_equal);
      ("in_range", in_range);
      ("discover", discover);
    ]
