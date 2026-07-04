(** Hand-computed reference values for the microstructure metrics. *)

open Core
open Order_book_lib
open Types

let p i = Price.of_int i
let q i = Quantity.of_int i
let oid i = Order_id.of_int i
let ts i = Timestamp.of_int i

let limit_buy id ~price ~qty ~ts:t ~seq =
  Order.limit ~id:(oid id) ~side:Side.Buy ~price:(p price) ~quantity:(q qty)
    ~timestamp:(ts t) ~sequence:seq
;;

let limit_sell id ~price ~qty ~ts:t ~seq =
  Order.limit ~id:(oid id) ~side:Side.Sell ~price:(p price) ~quantity:(q qty)
    ~timestamp:(ts t) ~sequence:seq
;;

let test_obi_symmetric () =
  let book = Order_book.create () in
  let _ = Order_book.submit book (limit_buy 1 ~price:100 ~qty:50 ~ts:1 ~seq:1) in
  let _ = Order_book.submit book (limit_sell 2 ~price:102 ~qty:50 ~ts:2 ~seq:2) in
  let obi = Metrics.order_book_imbalance ~levels:1 book in
  Alcotest.(check (option (float 1e-6))) "OBI balanced = 0" (Some 0.0) obi
;;

let test_obi_buy_heavy () =
  let book = Order_book.create () in
  let _ = Order_book.submit book (limit_buy 1 ~price:100 ~qty:100 ~ts:1 ~seq:1) in
  let _ = Order_book.submit book (limit_sell 2 ~price:102 ~qty:10 ~ts:2 ~seq:2) in
  let obi = Metrics.order_book_imbalance ~levels:1 book in
  let expected = (100. -. 10.) /. (100. +. 10.) in
  Alcotest.(check (option (float 1e-6))) "OBI buy-heavy" (Some expected) obi
;;

let test_microprice_balanced () =
  let book = Order_book.create () in
  let _ = Order_book.submit book (limit_buy 1 ~price:100 ~qty:50 ~ts:1 ~seq:1) in
  let _ = Order_book.submit book (limit_sell 2 ~price:102 ~qty:50 ~ts:2 ~seq:2) in
  let mp = Metrics.microprice book in
  (* (100*50 + 102*50) / 100 = 101 *)
  Alcotest.(check (option (float 1e-6))) "balanced microprice = mid" (Some 101.0) mp
;;

let test_microprice_buy_heavy () =
  (* Heavier bid pulls microprice toward the ASK (the next likely trade
     direction is a buy market eating the small ask). *)
  let book = Order_book.create () in
  let _ = Order_book.submit book (limit_buy 1 ~price:100 ~qty:90 ~ts:1 ~seq:1) in
  let _ = Order_book.submit book (limit_sell 2 ~price:102 ~qty:10 ~ts:2 ~seq:2) in
  let mp = Metrics.microprice book in
  (* (100*10 + 102*90) / 100 = (1000 + 9180) / 100 = 101.80 *)
  Alcotest.(check (option (float 1e-6))) "buy-heavy microprice -> ask" (Some 101.8) mp
;;

let test_vwap () =
  let book = Order_book.create () in
  let _ = Order_book.submit book (limit_sell 1 ~price:100 ~qty:10 ~ts:1 ~seq:1) in
  let _ = Order_book.submit book (limit_sell 2 ~price:102 ~qty:30 ~ts:2 ~seq:2) in
  let _ = Order_book.submit book (limit_buy 3 ~price:102 ~qty:40 ~ts:3 ~seq:3) in
  let vw = Metrics.vwap book in
  (* trades: 10@100 + 30@102 -> (1000 + 3060) / 40 = 4060/40 = 101.5 *)
  Alcotest.(check (option (float 1e-6))) "vwap 101.5" (Some 101.5) vw
;;

let test_obi_empty () =
  let book = Order_book.create () in
  let obi = Metrics.order_book_imbalance book in
  Alcotest.(check (option (float 1e-6))) "OBI on empty book" None obi
;;

let test_microprice_empty () =
  let book = Order_book.create () in
  let mp = Metrics.microprice book in
  Alcotest.(check (option (float 1e-6))) "microprice on empty book" None mp
;;

let suite =
  [ Alcotest.test_case "OBI symmetric" `Quick test_obi_symmetric
  ; Alcotest.test_case "OBI buy-heavy" `Quick test_obi_buy_heavy
  ; Alcotest.test_case "microprice balanced" `Quick test_microprice_balanced
  ; Alcotest.test_case "microprice buy-heavy" `Quick test_microprice_buy_heavy
  ; Alcotest.test_case "vwap" `Quick test_vwap
  ; Alcotest.test_case "OBI empty" `Quick test_obi_empty
  ; Alcotest.test_case "microprice empty" `Quick test_microprice_empty
  ]
;;

let () = Alcotest.run "metrics" [ "microstructure", suite ]
