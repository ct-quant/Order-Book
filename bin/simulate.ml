(** Run a market simulation with one market maker, one momentum trader,
    and one noise trader. Dumps the price series to ./simulation.csv and
    prints a summary line. *)

open Core
open Order_book_lib

let () =
  let ticks =
    match Sys.get_argv () |> Array.to_list with
    | _ :: n :: _ ->
      Int.of_string n
    | _ -> 5_000
  in
  let output =
    match Sys.get_argv () |> Array.to_list with
    | _ :: _ :: path :: _ -> path
    | _ -> "simulation.csv"
  in
  let agents =
    [ Simulation.pack (module Agents.Market_maker) (Agents.Market_maker.create ())
    ; Simulation.pack (module Agents.Noise_trader) (Agents.Noise_trader.create ())
    ; Simulation.pack (module Agents.Momentum_trader) (Agents.Momentum_trader.create ())
    ]
  in
  let _book, samples = Simulation.run ~ticks agents in
  Simulation.write_csv ~path:output samples;
  printf "wrote %d samples to %s\n" (List.length samples) output;
  let summary = Simulation.summarize samples in
  printf "%s\n" (Simulation.summary_to_string summary)
;;
