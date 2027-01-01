(* Copyright (c) Tadorna Authors - All Rights Reserved *)

open Tadorna.Candles
open Tadorna.Lines
open Tadorna.Views
open Cases

(* Types ==== *)

let json_t = Alcotest.testable Yojson.Basic.pp Yojson.Basic.equal

(* Data ==== *)

let candle time price =
  Candle
    {
      time = Time time;
      opening = Price price;
      high = Price (price +. 2.);
      low = Price (price -. 2.);
      closing = Price (price +. 1.);
      volume = Qty 10.;
    }

(* A line, 2 rays and a segment. *)
let parts =
  [ Unbounded; Start 3.; Stop 4.; Range { start = 3.; stop = 4. } ]
  |> List.map (fun range -> Part { line = Line { m = 2.; b = 1. }; range })

let view =
  View
    {
      chart = Chart { scale = M15; candles = [ candle 1 5.; candle 2 6. ] };
      lines = parts;
      points = [ Point { x = 1.; y = 2. } ];
    }

let empty scale =
  View { chart = Chart { scale; candles = [] }; lines = []; points = [] }

(* The data inside of the page that `write` makes. *)
let written views =
  let path = Filename.temp_file "tadorna" ".html" in
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  write path views;
  let rows = In_channel.with_open_text path In_channel.input_lines in
  let start = "const DATA = " in
  let row = rows |> List.find (String.starts_with ~prefix:start) in
  let from = String.length start in
  (* Without the `;`. *)
  String.sub row from (String.length row - from - 1) |> Yojson.Basic.from_string

(* Tests ==== *)

(* What the page gets for 1 view, by kind and column. *)
let columns =
  let open Yojson.Basic.Util in
  cases json_t
    (fun (kind, name) ->
      written [ view ] |> member "15m" |> member kind |> member name)
    [
      ("time", ("candles", "time"), `List [ `Int 1; `Int 2 ]);
      ("opening", ("candles", "opening"), `List [ `Float 5.; `Float 6. ]);
      ("high", ("candles", "high"), `List [ `Float 7.; `Float 8. ]);
      ("low", ("candles", "low"), `List [ `Float 3.; `Float 4. ]);
      ("closing", ("candles", "closing"), `List [ `Float 6.; `Float 7. ]);
      ("volume", ("candles", "volume"), `List [ `Float 10.; `Float 10. ]);
      ("m", ("lines", "m"), `List [ `Float 2.; `Float 2.; `Float 2.; `Float 2. ]);
      ("b", ("lines", "b"), `List [ `Float 1.; `Float 1.; `Float 1.; `Float 1. ]);
      ("start", ("lines", "start"), `List [ `Null; `Float 3.; `Null; `Float 3. ]);
      ("stop", ("lines", "stop"), `List [ `Null; `Null; `Float 4.; `Float 4. ]);
      ("x", ("points", "x"), `List [ `Float 1. ]);
      ("y", ("points", "y"), `List [ `Float 2. ]);
    ]

(* The buttons are in the order of the views. *)
let buttons =
  cases
    Alcotest.(list string)
    (fun scales ->
      scales |> List.map empty |> written |> Yojson.Basic.Util.keys)
    [ ("none", [], []); ("order", [ H4; M1; D1 ], [ "4h"; "1m"; "1d" ]) ]

(* Main ==== *)

let () = Alcotest.run "views" [ ("columns", columns); ("buttons", buttons) ]
