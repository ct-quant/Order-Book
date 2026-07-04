(** End-to-end LOBSTER replay test against the synthetic fixture.

    The fixture exercises:
    - new limit orders on both sides
    - a marketable limit that produces a trade
    - a delete (cancel)
    - a visible-execution event (which we must skip, not double-count) *)

open Core
open Order_book_lib

let fixture_path = "fixtures/synthetic_message.csv"

let test_replay_synthetic () =
  let book, n_events, n_trades = Lobster.replay_file fixture_path in
  Alcotest.(check int) "events parsed" 10 n_events;
  Alcotest.(check int) "trades produced" 1 n_trades;
  (* After replay:
     bids: 99.98 (75), 99.95 (150), 99.90 (250)
     asks: 100.05 (150), 100.10 (300)
     1 trade at 100.05 for 50 shares *)
  let best_bid = Order_book.best_bid book |> Option.map ~f:Types.Price.to_int in
  let best_ask = Order_book.best_ask book |> Option.map ~f:Types.Price.to_int in
  Alcotest.(check (option int)) "best bid 99.98" (Some 999800) best_bid;
  Alcotest.(check (option int)) "best ask 100.05" (Some 1000500) best_ask;
  Alcotest.(check int) "engine trades = 1" 1 (Order_book.n_trades book);
  Alcotest.(check bool) "invariants" true (Order_book.invariants_hold book)
;;

let test_replay_empty_lines () =
  let path = Filename_unix.temp_file "lobster_empty" ".csv" in
  Out_channel.write_all path ~data:"\n\n\n";
  let book, n_events, n_trades = Lobster.replay_file path in
  Sys_unix.remove path;
  Alcotest.(check int) "no events from blank file" 0 n_events;
  Alcotest.(check int) "no trades" 0 n_trades;
  Alcotest.(check bool) "invariants on empty book" true (Order_book.invariants_hold book)
;;

let suite =
  [ Alcotest.test_case "replay synthetic fixture" `Quick test_replay_synthetic
  ; Alcotest.test_case "empty / blank file" `Quick test_replay_empty_lines
  ]
;;

let () = Alcotest.run "lobster" [ "replay", suite ]
