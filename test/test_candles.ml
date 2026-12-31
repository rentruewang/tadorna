(* Copyright (c) Tadorna Authors - All Rights Reserved *)

open Tadorna.Candles

let candle opening closing =
  Candle
    {
      time = Time 0;
      opening = Price opening;
      high = Price 10.;
      low = Price 0.;
      closing = Price closing;
      volume = Qty 1.;
    }

let price_t =
  let pp fmt (Price p) = Format.fprintf fmt "Price %g" p in
  Alcotest.testable pp ( = )

(* Tests ==== *)

let box opening closing () =
  let candle = candle opening closing in
  Alcotest.check price_t "high" (Price 5.) (box_high candle);
  Alcotest.check price_t "low" (Price 3.) (box_low candle)

let scale scale name length () =
  Alcotest.(check string) "name" name (scale_to_string scale);
  Alcotest.(check int) "minutes" length (minutes scale);
  Alcotest.(check int) "seconds" (length * 60) (seconds scale)

(* Main ==== *)

let () =
  let test name f = Alcotest.test_case name `Quick f in
  Alcotest.run "candles"
    [
      ("box", [ test "up" (box 3. 5.); test "down" (box 5. 3.) ]);
      ( "scale",
        [
          test "M1" (scale M1 "1m" 1);
          test "M5" (scale M5 "5m" 5);
          test "M15" (scale M15 "15m" 15);
          test "H1" (scale H1 "1h" 60);
          test "H4" (scale H4 "4h" 240);
          test "D1" (scale D1 "1d" 1440);
        ] );
    ]
