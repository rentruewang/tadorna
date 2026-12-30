(* Copyright (c) Tadorna Authors - All Rights Reserved *)

type point = Point of { x : float; y : float }

(* ax + by + c = 0 *)
type line = Line of { a : float; b : float; c : float }

(* y = mx + b -> mx - y + b = 0 *)
let slope_intercept m b = Line { a = m; b = -1.; c = b }

(* x/a + y/b = 1 -> bx + ay - ab = 0 *)
let intercept_form a b = Line { a = b; b = a; c = -.(a *. b) }

(* Same line if the coefficients are proportional. *)
let line_equal ?(close = 1e-9) (Line l) (Line r) =
  let same x y = Float.abs (x -. y) <= close in
  same (l.a *. r.b) (l.b *. r.a)
  && same (l.b *. r.c) (l.c *. r.b)
  && same (l.a *. r.c) (l.c *. r.a)
