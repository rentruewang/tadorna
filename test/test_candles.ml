(* Copyright (c) Tadorna Authors - All Rights Reserved *)

open Tadorna.Candles
open Cases

(* Types ==== *)

let price_t =
  let pp fmt (Price p) = Format.fprintf fmt "Price %g" p in
  Alcotest.testable pp ( = )

(* Data ==== *)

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

let box_high =
  cases price_t box_high [ ("up", up, Price 5.); ("down", down, Price 5.) ]

let box_low =
  cases price_t box_low [ ("up", up, Price 3.); ("down", down, Price 3.) ]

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

let seconds = cases Alcotest.int seconds [ ("M1", M1, 60); ("D1", D1, 86400) ]

(* Main ==== *)

let () =
  Alcotest.run "candles"
    [
      ("box_high", box_high);
      ("box_low", box_low);
      ("scale_to_string", scale_to_string);
      ("minutes", minutes);
      ("seconds", seconds);
    ]
