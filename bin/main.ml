(* Copyright (c) Tadorna Authors - All Rights Reserved *)

(* Shows candle files in the browser, 1 button per file.
   Usage: tadorna <file.csv> ... *)

open Tadorna
open Candles

(* The time between the first 2 candles tells the scale. *)
let scale_of (list : candle list) =
  (* Find the scale. *)
  let find_scale_of = function
    | Candle { time = Time first; _ } :: Candle { time = Time second; _ } :: _
      ->
        seconds_to_scale @@ (second - first)
    | _ -> None
  in
  let found = find_scale_of list in

  (* Validate scale *)
  let rec check_scale_of list =
    match find_scale_of list with
    | None -> ()
    (* Scan over list, check if all are the same. *)
    | scale when scale = found -> check_scale_of @@ List.drop 1 list
    | _ -> failwith "Scale mismatch found within candles."
  in
  check_scale_of list;

  found

let view path =
  let candles = Binance.read path in
  match scale_of candles with
  | Some scale ->
      Views.View { chart = Chart { scale; candles }; lines = []; points = [] }
  | None -> failwith ("Unknown scale: " ^ path)

let () =
  match Array.to_list Sys.argv with
  | [] | [ _ ] -> prerr_endline "Usage: tadorna <file.csv> ..."
  | _ :: paths -> paths |> List.map view |> Views.show
