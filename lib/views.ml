(* Copyright (c) Tadorna Authors - All Rights Reserved *)

(* Displays charts, by filling the data in chart.html.
    Note that the chart is AI generated, but it's read only so should be fine.
    As a result, this file is mostly AI generated as well to match the schemas. *)

open Candles
open Lines

(* What 1 button shows. The x of lines and points is the time of the candles. *)
type view = View of { chart : chart; lines : part list; points : point list }

(* The page wants columns, as they are faster to draw than rows. *)
let column name value rows = (name, `List (List.map value rows))

let json_of_candles candles =
  `Assoc
    [
      candles |> column "time" (fun (Candle { time = Time t; _ }) -> `Int t);
      candles
      |> column "opening" (fun (Candle { opening = Price p; _ }) -> `Float p);
      candles |> column "high" (fun (Candle { high = Price p; _ }) -> `Float p);
      candles |> column "low" (fun (Candle { low = Price p; _ }) -> `Float p);
      candles
      |> column "closing" (fun (Candle { closing = Price p; _ }) -> `Float p);
      candles
      |> column "volume" (fun (Candle { volume = Qty q; _ }) -> `Float q);
    ]

(* The ends of a range, if it has them. *)
let start_of = function
  | Range { start; _ } | Start start -> Some start
  | Stop _ | Unbounded -> None

let stop_of = function
  | Range { stop; _ } | Stop stop -> Some stop
  | Start _ | Unbounded -> None

let json_of_time = function None -> `Null | Some t -> `Float t

let json_of_lines parts =
  `Assoc
    [
      parts |> column "m" (fun (Part { line = Line l; _ }) -> `Float l.m);
      parts |> column "b" (fun (Part { line = Line l; _ }) -> `Float l.b);
      parts |> column "start" (fun (Part p) -> json_of_time (start_of p.range));
      parts |> column "stop" (fun (Part p) -> json_of_time (stop_of p.range));
    ]

let json_of_points points =
  `Assoc
    [
      points |> column "x" (fun (Point p) -> `Float p.x);
      points |> column "y" (fun (Point p) -> `Float p.y);
    ]

let json_of_view (View { chart = Chart { scale; candles }; lines; points }) =
  ( scale_to_string scale,
    `Assoc
      [
        ("candles", json_of_candles candles);
        ("lines", json_of_lines lines);
        ("points", json_of_points points);
      ] )

(* A page with the data inside, so that it opens from anywhere. *)
let write path views =
  let json = `Assoc (List.map json_of_view views) |> Yojson.Basic.to_string in
  let page =
    Template.html
    |> Str.substitute_first (Str.regexp_string "__DATA__") (fun _ -> json)
  in
  Out_channel.with_open_text path (fun file ->
      Out_channel.output_string file page)

(* Linux has `xdg-open`, macOS has `open`. *)
let open_browser path =
  let opens command =
    let quiet = Filename.null in
    Filename.quote_command command [ path ] ~stdout:quiet ~stderr:quiet
    |> Sys.command = 0
  in
  List.exists opens [ "xdg-open"; "open" ]

(* Print where the page is, if there is no browser. *)
let show views =
  (* Not deleted, as the browser reads it after we exit. *)
  let path = Filename.temp_file "tadorna" ".html" in
  write path views;
  if not (open_browser path) then print_endline path
