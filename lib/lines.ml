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

(* The line that goes through 2 different points. *)
let through (Point p) (Point q) =
  Line { a = q.y -. p.y; b = p.x -. q.x; c = (q.x *. p.y) -. (p.x *. q.y) }

let on_line ?(close = 1e-9) (Line l) (Point p) =
  Float.abs ((l.a *. p.x) +. (l.b *. p.y) +. l.c) <= close

(* Every 2 different points, once. n x n output. *)
let pairs points =
  let ( let* ) list f = List.concat_map f list in
  let* p = points in
  let* q = points in
  if p < q then [ (p, q) ] else []

(* Drop the lines equal to an earlier one. *)
let distinct ?close lines =
  let add kept line =
    if List.exists (line_equal ?close line) kept then kept else line :: kept
  in
  lines |> List.fold_left add []

(* Every line with at least `count` points on it. O(n^3). *)
let discover ?close ?(count = 3) points =
  let points = points |> List.sort_uniq compare in

  (* Loop over pairs: n^2 lines. *)
  let lines = points |> pairs |> List.map (fun (p, q) -> through p q) in

  (* Loop over points, for each line: n^3. *)
  let touches line =
    points |> List.filter (on_line ?close line) |> List.length
  in

  lines |> List.filter (fun line -> touches line >= count) |> distinct ?close
