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

let seconds_in_scale scale = 60 * minutes scale

let seconds_to_scale secs =
  let matches scale = seconds_in_scale scale = secs in
  [ M1; M5; M15; H1; H4; D1 ] |> List.find_opt matches

(* The same in ms, like `time`. *)
let ms_of_scale scale = 1_000 * seconds_in_scale scale

let ms_to_scale ms =
  if ms mod 1_000 = 0 then seconds_to_scale (ms / 1_000) else None

(* Oldest candle first. *)
type chart = Chart of { scale : scale; candles : candle list }

let time_at_candle_start scale (Time time) =
  (* Get number of ms per scale, so we remove the modulo. *)
  let ms_per = ms_of_scale scale in
  Time (time - (time mod ms_per))

let start scale (Trade trade) = time_at_candle_start scale trade.time

(* `trade` is older than everything in the candle. *)
let add_older (Trade trade) (Candle head) =
  let (Qty qty) = trade.qty in
  let (Qty volume) = head.volume in
  Candle
    {
      head with
      opening = trade.price;
      volume = Qty (qty +. volume);
      high = max head.high trade.price;
      low = min head.low trade.price;
    }

(* Trades are sorted, oldest first. 1 candle per window, oldest first.
   Windows start at a multiple of the scale. Skip the empty ones. *)
let candles_of_trades (scale : scale) (trades : trade list) : candle list =
  (* Group by trades with same stamps, then compute min max and head and tail for the candles. *)
  let merge_acc (Trade trade) (candles : candle list) : candle list =
    let t0 = start scale (Trade trade) in
    let candle_of_trade (Trade { qty; price; _ }) =
      Candle
        {
          time = t0;
          opening = price;
          closing = price;
          volume = qty;
          high = price;
          low = price;
        }
    in
    match candles with
    | [] -> [ candle_of_trade (Trade trade) ]
    | Candle head :: others ->
        (* New candle, or update the existing one. *)
        if t0 <> head.time then candle_of_trade (Trade trade) :: candles
        else add_older (Trade trade) (Candle head) :: others
  in
  List.fold_right merge_acc trades []
