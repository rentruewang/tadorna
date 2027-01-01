(* Copyright (c) Tadorna Authors - All Rights Reserved *)

open Tadorna.Candles
open Tadorna.Binance
open Cases

(* Data ==== *)

(* A real row. The time is in us. *)
let row =
  "1795996800000000,60013.02,60652.01,59644.06,60437.61,3078.48343,1796011199999999,185214900.8,991567,1637.3,98537687.7,0"

(* Time in ms, then opening, high, low, closing, volume. *)
let candle =
  (1795996800000, [ 60013.02; 60652.01; 59644.06; 60437.61; 3078.48343 ])

let numbers (Candle c) =
  let (Time time) = c.time in
  let (Qty volume) = c.volume in
  let prices =
    [ c.opening; c.high; c.low; c.closing ] |> List.map (fun (Price p) -> p)
  in
  (time, prices @ [ volume ])

(* `None` if it cannot be read. *)
let read_rows rows =
  let path = Filename.temp_file "tadorna" ".csv" in
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  Out_channel.with_open_text path (fun file ->
      rows |> List.iter (Printf.fprintf file "%s\n"));
  match read path with
  | candles -> Some (List.map numbers candles)
  | exception Failure _ -> None

(* Tests ==== *)

(* A file with these rows. 1 bad row fails the entire file. *)
let read =
  cases
    Alcotest.(option (list (pair int (list (float 0.)))))
    read_rows
    [
      ("empty", [], Some []);
      ("rows", [ row; row ], Some [ candle; candle ]);
      ("bad row", [ row; "1,2" ], None);
    ]

(* Main ==== *)

let () = Alcotest.run "binance" [ ("read", read) ]
