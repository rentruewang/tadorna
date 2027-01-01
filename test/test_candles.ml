(* Copyright (c) Tadorna Authors - All Rights Reserved *)

open Tadorna.Candles
open Cases

(* Types ==== *)

let price_t =
  let pp fmt (Price p) = Format.fprintf fmt "Price %g" p in
  Alcotest.testable pp ( = )

let scale_t =
  let pp fmt scale = Format.pp_print_string fmt (scale_to_string scale) in
  Alcotest.testable pp ( = )

let candle_t =
  let pp fmt
      (Candle
         {
           time = Time t;
           opening = Price o;
           high = Price h;
           low = Price l;
           closing = Price c;
           volume = Qty v;
         }) =
    Format.fprintf fmt "t=%d o=%g h=%g l=%g c=%g v=%g" t o h l c v
  in
  Alcotest.testable pp ( = )

(* Data ==== *)

let trade (time, price, qty) =
  Trade { time = Time time; price = Price price; qty = Qty qty }

(* Opening, high, low, closing. *)
let candle time (o, h, l, c) volume =
  Candle
    {
      time = Time time;
      opening = Price o;
      high = Price h;
      low = Price l;
      closing = Price c;
      volume = Qty volume;
    }

let up =
  Candle
    {
      time = Time 0;
      opening = Price 3.;
      high = Price 10.;
      low = Price 0.;
      closing = Price 5.;
      volume = Qty 1.;
    }

let down =
  Candle
    {
      time = Time 0;
      opening = Price 5.;
      high = Price 10.;
      low = Price 0.;
      closing = Price 3.;
      volume = Qty 1.;
    }

(* Tests ==== *)

(* The top of the body, not of the wick. *)
let box_high =
  cases price_t box_high [ ("up", up, Price 5.); ("down", down, Price 5.) ]

(* The bottom of the body, not of the wick. *)
let box_low =
  cases price_t box_low [ ("up", up, Price 3.); ("down", down, Price 3.) ]

(* The names Binance uses. *)
let scale_to_string =
  cases Alcotest.string scale_to_string
    [
      ("M1", M1, "1m");
      ("M5", M5, "5m");
      ("M15", M15, "15m");
      ("H1", H1, "1h");
      ("H4", H4, "4h");
      ("D1", D1, "1d");
    ]

(* How long 1 candle is. *)
let minutes =
  cases Alcotest.int minutes
    [
      ("M1", M1, 1);
      ("M5", M5, 5);
      ("M15", M15, 15);
      ("H1", H1, 60);
      ("H4", H4, 240);
      ("D1", D1, 1440);
    ]

(* Same as the minutes, times 60. *)
let seconds =
  cases Alcotest.int seconds_in_scale [ ("M1", M1, 60); ("D1", D1, 86400) ]

(* Same as the seconds, times 1000. *)
let ms_of_scale =
  cases Alcotest.int ms_of_scale [ ("M1", M1, 60_000); ("D1", D1, 86_400_000) ]

(* The opposite of `ms_of_scale`, if a scale is exactly that long. *)
let ms_to_scale =
  cases (Alcotest.option scale_t) ms_to_scale
    [
      ("M1", 60_000, Some M1);
      ("D1", 86_400_000, Some D1);
      ("2 hours", 7_200_000, None);
      ("almost M1", 60_001, None);
    ]

(* 1 candle per window with trades. A trade is (time in ms, price, quantity). *)
let candles_of_trades =
  cases (Alcotest.list candle_t)
    (fun (scale, trades) -> trades |> List.map trade |> candles_of_trades scale)
    [
      ("empty", (M1, []), []);
      ( "single",
        (M1, [ (61_000, 5., 2.) ]),
        [ candle 60_000 (5., 5., 5., 5.) 2. ] );
      ( "window",
        (M1, [ (0, 5., 1.); (10, 9., 2.); (20, 2., 3.); (59_999, 6., 4.) ]),
        [ candle 0 (5., 9., 2., 6.) 10. ] );
      ( "gap",
        (M1, [ (59_999, 5., 1.); (60_000, 6., 1.); (180_000, 7., 1.) ]),
        [
          candle 0 (5., 5., 5., 5.) 1.;
          candle 60_000 (6., 6., 6., 6.) 1.;
          candle 180_000 (7., 7., 7., 7.) 1.;
        ] );
      ( "M5",
        (M5, [ (0, 5., 1.); (299_999, 6., 1.); (300_000, 7., 1.) ]),
        [ candle 0 (5., 6., 5., 6.) 2.; candle 300_000 (7., 7., 7., 7.) 1. ] );
    ]

(* Main ==== *)

let () =
  Alcotest.run "candles"
    [
      ("box_high", box_high);
      ("box_low", box_low);
      ("scale_to_string", scale_to_string);
      ("minutes", minutes);
      ("seconds", seconds);
      ("ms_of_scale", ms_of_scale);
      ("ms_to_scale", ms_to_scale);
      ("candles_of_trades", candles_of_trades);
    ]
