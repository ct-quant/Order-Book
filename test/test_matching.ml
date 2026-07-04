(** Scenario tests covering the matching engine semantics:

    - simple non-crossing limit orders just sit in the book
    - a marketable limit consumes opposite-side liquidity at maker's price
    - market orders walk price levels in best-first order
    - partial fills update the resting order's quantity, not its place in
      the FIFO queue
    - cancel removes by id from either side
    - price-time priority: at the same level, the older order trades first *)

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

let market_buy id ~qty ~ts:t ~seq =
  Order.market ~id:(oid id) ~side:Side.Buy ~quantity:(q qty) ~timestamp:(ts t) ~sequence:seq
;;

let market_sell id ~qty ~ts:t ~seq =
  Order.market ~id:(oid id) ~side:Side.Sell ~quantity:(q qty) ~timestamp:(ts t) ~sequence:seq
;;

let check_invariants ~name book =
  Alcotest.(check bool) (name ^ ": invariants") true (Order_book.invariants_hold book)
;;

let test_non_crossing_limits () =
  let book = Order_book.create () in
  let trades1 = Order_book.submit book (limit_buy 1 ~price:100 ~qty:10 ~ts:1 ~seq:1) in
  let trades2 = Order_book.submit book (limit_sell 2 ~price:101 ~qty:10 ~ts:2 ~seq:2) in
  Alcotest.(check int) "no trades on bid" 0 (List.length trades1);
  Alcotest.(check int) "no trades on ask" 0 (List.length trades2);
  Alcotest.(check (option int)) "best bid"
    (Some 100) (Order_book.best_bid book |> Option.map ~f:Price.to_int);
  Alcotest.(check (option int)) "best ask"
    (Some 101) (Order_book.best_ask book |> Option.map ~f:Price.to_int);
  check_invariants ~name:"non-crossing" book
;;

let test_marketable_limit_full_fill () =
  let book = Order_book.create () in
  let _ = Order_book.submit book (limit_sell 1 ~price:100 ~qty:50 ~ts:1 ~seq:1) in
  let trades = Order_book.submit book (limit_buy 2 ~price:100 ~qty:50 ~ts:2 ~seq:2) in
  Alcotest.(check int) "one trade" 1 (List.length trades);
  let trade = List.hd_exn trades in
  Alcotest.(check int) "trade price = maker's" 100 (Price.to_int trade.price);
  Alcotest.(check int) "trade qty" 50 (Quantity.to_int trade.quantity);
  Alcotest.(check (option int)) "ask empty" None
    (Order_book.best_ask book |> Option.map ~f:Price.to_int);
  Alcotest.(check (option int)) "bid empty" None
    (Order_book.best_bid book |> Option.map ~f:Price.to_int);
  check_invariants ~name:"full fill" book
;;

let test_marketable_limit_partial_taker () =
  (* Taker is bigger than the resting maker; taker's residual rests. *)
  let book = Order_book.create () in
  let _ = Order_book.submit book (limit_sell 1 ~price:100 ~qty:30 ~ts:1 ~seq:1) in
  let trades = Order_book.submit book (limit_buy 2 ~price:100 ~qty:50 ~ts:2 ~seq:2) in
  Alcotest.(check int) "one trade" 1 (List.length trades);
  Alcotest.(check int) "filled 30" 30 (Quantity.to_int (List.hd_exn trades).quantity);
  Alcotest.(check (option int)) "ask empty" None
    (Order_book.best_ask book |> Option.map ~f:Price.to_int);
  Alcotest.(check (option int)) "residual bid rests" (Some 100)
    (Order_book.best_bid book |> Option.map ~f:Price.to_int);
  Alcotest.(check int) "residual qty 20" 20
    (Quantity.to_int (Order_book.best_bid_qty book));
  check_invariants ~name:"partial taker" book
;;

let test_marketable_limit_partial_maker () =
  (* Maker is bigger than taker; maker stays in book with reduced quantity. *)
  let book = Order_book.create () in
  let _ = Order_book.submit book (limit_sell 1 ~price:100 ~qty:80 ~ts:1 ~seq:1) in
  let _ = Order_book.submit book (limit_buy 2 ~price:100 ~qty:30 ~ts:2 ~seq:2) in
  Alcotest.(check (option int)) "ask still there" (Some 100)
    (Order_book.best_ask book |> Option.map ~f:Price.to_int);
  Alcotest.(check int) "maker reduced to 50" 50
    (Quantity.to_int (Order_book.best_ask_qty book));
  check_invariants ~name:"partial maker" book
;;

let test_market_walks_levels () =
  (* Several ask levels; a big market buy must consume them in ascending price order. *)
  let book = Order_book.create () in
  let _ = Order_book.submit book (limit_sell 1 ~price:100 ~qty:10 ~ts:1 ~seq:1) in
  let _ = Order_book.submit book (limit_sell 2 ~price:101 ~qty:10 ~ts:2 ~seq:2) in
  let _ = Order_book.submit book (limit_sell 3 ~price:102 ~qty:10 ~ts:3 ~seq:3) in
  let trades = Order_book.submit book (market_buy 4 ~qty:25 ~ts:4 ~seq:4) in
  Alcotest.(check int) "3 trades" 3 (List.length trades);
  let prices = List.map trades ~f:(fun t -> Price.to_int t.price) in
  Alcotest.(check (list int)) "prices in ascending order" [ 100; 101; 102 ] prices;
  let qtys = List.map trades ~f:(fun t -> Quantity.to_int t.quantity) in
  Alcotest.(check (list int)) "qtys 10+10+5" [ 10; 10; 5 ] qtys;
  Alcotest.(check int) "5 left at 102" 5 (Quantity.to_int (Order_book.best_ask_qty book));
  check_invariants ~name:"market walk" book
;;

let test_fifo_at_same_price () =
  let book = Order_book.create () in
  let _ = Order_book.submit book (limit_sell 1 ~price:100 ~qty:10 ~ts:1 ~seq:1) in
  let _ = Order_book.submit book (limit_sell 2 ~price:100 ~qty:10 ~ts:2 ~seq:2) in
  let trades = Order_book.submit book (market_buy 3 ~qty:5 ~ts:3 ~seq:3) in
  Alcotest.(check int) "1 trade" 1 (List.length trades);
  let trade = List.hd_exn trades in
  Alcotest.(check int) "older maker (id=1) filled first" 1
    (Order_id.to_int trade.maker_id);
  check_invariants ~name:"fifo" book
;;

let test_cancel_resting () =
  let book = Order_book.create () in
  let _ = Order_book.submit book (limit_buy 1 ~price:100 ~qty:10 ~ts:1 ~seq:1) in
  let _ = Order_book.submit book (limit_buy 2 ~price:99 ~qty:10 ~ts:2 ~seq:2) in
  Alcotest.(check bool) "cancel found" true (Order_book.cancel book (oid 1));
  Alcotest.(check (option int)) "best bid moved down" (Some 99)
    (Order_book.best_bid book |> Option.map ~f:Price.to_int);
  Alcotest.(check bool) "cancel again returns false" false
    (Order_book.cancel book (oid 1));
  check_invariants ~name:"cancel" book
;;

let test_market_into_empty () =
  let book = Order_book.create () in
  let trades = Order_book.submit book (market_buy 1 ~qty:10 ~ts:1 ~seq:1) in
  Alcotest.(check int) "no trades" 0 (List.length trades);
  Alcotest.(check (option int)) "still empty bid" None
    (Order_book.best_bid book |> Option.map ~f:Price.to_int);
  Alcotest.(check (option int)) "still empty ask" None
    (Order_book.best_ask book |> Option.map ~f:Price.to_int);
  check_invariants ~name:"market empty" book
;;

let test_marketable_limit_walks_then_rests () =
  (* A buy limit at 102 against asks at 100, 101, 103.
     It consumes 100 and 101, then rests at 102 because 103 is too high. *)
  let book = Order_book.create () in
  let _ = Order_book.submit book (limit_sell 1 ~price:100 ~qty:5 ~ts:1 ~seq:1) in
  let _ = Order_book.submit book (limit_sell 2 ~price:101 ~qty:5 ~ts:2 ~seq:2) in
  let _ = Order_book.submit book (limit_sell 3 ~price:103 ~qty:5 ~ts:3 ~seq:3) in
  let trades = Order_book.submit book (limit_buy 4 ~price:102 ~qty:20 ~ts:4 ~seq:4) in
  Alcotest.(check int) "2 trades" 2 (List.length trades);
  Alcotest.(check (option int)) "best ask still 103" (Some 103)
    (Order_book.best_ask book |> Option.map ~f:Price.to_int);
  Alcotest.(check (option int)) "residual rests at 102" (Some 102)
    (Order_book.best_bid book |> Option.map ~f:Price.to_int);
  Alcotest.(check int) "residual qty 10" 10
    (Quantity.to_int (Order_book.best_bid_qty book));
  check_invariants ~name:"walks then rests" book
;;

let test_quantity_conservation () =
  (* Total submitted quantity must equal traded volume + resting volume. *)
  let book = Order_book.create () in
  let submitted_qty = ref 0 in
  let traded_volume = ref 0 in
  let submit_o o =
    submitted_qty := !submitted_qty + Quantity.to_int (Order.quantity o);
    let trades = Order_book.submit book o in
    List.iter trades ~f:(fun t ->
      traded_volume := !traded_volume + Quantity.to_int t.quantity)
  in
  submit_o (limit_sell 1 ~price:100 ~qty:30 ~ts:1 ~seq:1);
  submit_o (limit_sell 2 ~price:101 ~qty:20 ~ts:2 ~seq:2);
  submit_o (limit_buy 3 ~price:99 ~qty:10 ~ts:3 ~seq:3);
  submit_o (limit_buy 4 ~price:100 ~qty:15 ~ts:4 ~seq:4);
  submit_o (market_sell 5 ~qty:5 ~ts:5 ~seq:5);
  let resting_bids =
    Quantity.to_int (Side_book.total_quantity (Order_book.bids book))
  in
  let resting_asks =
    Quantity.to_int (Side_book.total_quantity (Order_book.asks book))
  in
  (* Each trade removes [qty] from both the taker (transient) AND from the maker side.
     Conservation: submitted = resting + 2 * traded (taker side never rested but
     was 'submitted'). *)
  let bookkept = resting_bids + resting_asks + (2 * !traded_volume) in
  Alcotest.(check int)
    "submitted = resting_both_sides + 2*traded"
    !submitted_qty bookkept;
  check_invariants ~name:"conservation" book
;;

let matching_suite =
  [ Alcotest.test_case "non-crossing limits rest" `Quick test_non_crossing_limits
  ; Alcotest.test_case "marketable limit full fill" `Quick test_marketable_limit_full_fill
  ; Alcotest.test_case "partial taker residual rests" `Quick test_marketable_limit_partial_taker
  ; Alcotest.test_case "partial maker stays" `Quick test_marketable_limit_partial_maker
  ; Alcotest.test_case "market walks levels" `Quick test_market_walks_levels
  ; Alcotest.test_case "FIFO at same price" `Quick test_fifo_at_same_price
  ; Alcotest.test_case "cancel resting" `Quick test_cancel_resting
  ; Alcotest.test_case "market into empty book" `Quick test_market_into_empty
  ; Alcotest.test_case "marketable limit walks then rests" `Quick test_marketable_limit_walks_then_rests
  ; Alcotest.test_case "quantity conservation" `Quick test_quantity_conservation
  ]
;;

let () = Alcotest.run "matching" [ "engine semantics", matching_suite ]
