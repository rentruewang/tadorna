(* Copyright (c) Tadorna Authors - All Rights Reserved *)

(* Candle files of https://data.binance.vision. *)

open Candles

(* The other columns are not needed. Their time is in us, ours in ms. *)
let candle_of_row row =
  match String.split_on_char ',' row with
  | time :: opening :: high :: low :: closing :: volume :: _ ->
      Candle
        {
          time = Time (int_of_string time / 1000);
          opening = Price (float_of_string opening);
          high = Price (float_of_string high);
          low = Price (float_of_string low);
          closing = Price (float_of_string closing);
          volume = Qty (float_of_string volume);
        }
  | _ -> failwith ("Not a candle: " ^ row)

let read path =
  In_channel.with_open_text path In_channel.input_lines
  |> List.map candle_of_row
