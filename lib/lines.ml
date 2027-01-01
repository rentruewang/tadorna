(* Copyright (c) Tadorna Authors - All Rights Reserved *)

type point = Point of { x : float; y : float }

(* y = mt + b. Here t is time, the x of a point, so a line is never vertical. *)
type line = Line of { m : float; b : float }

(* Times. Without a start or a stop, it goes on forever on that side. *)
type range = Range of { start : float option; stop : float option }

(* A line inside of a range: 0 ends is a line, 1 is a ray, 2 is a segment. *)
type part = Part of { line : line; range : range }

let in_range (Range r) t =
  let after start = start <= t in
  let before stop = t <= stop in
  Option.fold r.start ~none:true ~some:after
  && Option.fold r.stop ~none:true ~some:before

(* t/a + y/b = 1 -> y = -(b/a)t + b *)
let intercept_form a b = Line { m = -.b /. a; b }

(* at + by + c = 0 -> y = -(a/b)t - c/b *)
let ax_by_c a b c = Line { m = -.a /. b; b = -.c /. b }

let line_equal ?(close = 1e-9) (Line l) (Line r) =
  let same x y = Float.abs (x -. y) <= close in
  same l.m r.m && same l.b r.b

(* The line that goes through 2 points at different times. *)
let through (Point p) (Point q) =
  let m = (q.y -. p.y) /. (q.x -. p.x) in
  Line { m; b = p.y -. (m *. p.x) }

(* `close` is the vertical distance. *)
let on_line ?(close = 1e-9) (Line l) (Point p) =
  Float.abs ((l.m *. p.x) +. l.b -. p.y) <= close

(* Every 2 points at different times, once. n x n output. *)
let pairs points =
  let ( let* ) list f = List.concat_map f list in
  let before (Point p) (Point q) = p.x < q.x in
  let* p = points in
  let* q = points in
  if before p q then [ (p, q) ] else []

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
