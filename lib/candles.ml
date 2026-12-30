(* Copyright (c) Tadorna Authors - All Rights Reserved *)

type price = Price of float
type qty = Qty of float

(* Unix time in ms, like Binance. *)
type time = Time of int

(* Executed trades (history), not the order book. *)
type trade = Trade of { time : time; qty : qty; price : price }

(* `time` is the open time. *)
type candle =
  | Candle of {
      time : time;
      opening : price;
      high : price;
      low : price;
      closing : price;
      volume : qty;
    }

let box_high (Candle c) = max c.opening c.closing
let box_low (Candle c) = min c.opening c.closing

type scale = M1 | M5 | M15 | H1 | H4 | D1

let scale_to_string = function
  | M1 -> "1m"
  | M5 -> "5m"
  | M15 -> "15m"
  | H1 -> "1h"
  | H4 -> "4h"
  | D1 -> "1d"

let minutes = function
  | M1 -> 1
  | M5 -> 5
  | M15 -> 15
  | H1 -> 60
  | H4 -> 240
  | D1 -> 60 * 24

let seconds scale = 60 * minutes scale

(* Oldest candle first. *)
type chart = Chart of { scale : scale; candles : candle list }
