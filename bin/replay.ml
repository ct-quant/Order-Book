(** LOBSTER replay driver. Usage:

    {[ replay path/to/_message.csv [--metrics] ]}

    Reads the file, applies every event to a fresh book, and prints a
    summary at the end. With [--metrics], also dumps the final
    microstructure summary. *)

open Core
open Order_book_lib

let () =
  let argv = Sys.get_argv () |> Array.to_list in
  match argv with
  | _ :: path :: rest ->
    let want_metrics = List.mem rest "--metrics" ~equal:String.equal in
    let t0 = Time_float.now () in
    let book, n_events, n_trades = Lobster.replay_file path in
    let t1 = Time_float.now () in
    let dt = Time_float.diff t1 t0 in
    printf
      "replayed %d events from %s in %.3f s -> %d trades, %d trades in book\n"
      n_events
      path
      (Time_float.Span.to_sec dt)
      n_trades
      (Order_book.n_trades book);
    if want_metrics then printf "%s\n" (Metrics.to_string book);
    if n_events > 0
    then (
      let ev_per_s = Float.of_int n_events /. Time_float.Span.to_sec dt in
      printf "throughput: %.0f events/s\n" ev_per_s)
  | _ -> eprintf "usage: %s PATH/TO/message.csv [--metrics]\n" (List.hd_exn argv)
;;
