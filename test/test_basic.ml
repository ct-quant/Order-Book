(** Sanity checks for the foundational types. Verifies that constructors,
    comparators, and basic conversions behave as expected. *)

open Core
open Order_book_lib
open Types

let test_price_round_trip () =
  let p = Price.of_int 12345 in
  Alcotest.(check int) "price round-trip" 12345 (Price.to_int p)
;;

let test_price_compare () =
  let p1 = Price.of_int 100 in
  let p2 = Price.of_int 200 in
  Alcotest.(check bool) "100 < 200" true (Price.compare p1 p2 < 0);
  Alcotest.(check bool) "200 > 100" true (Price.compare p2 p1 > 0);
  Alcotest.(check bool) "100 = 100" true (Price.equal p1 p1)
;;

let test_side_opposite () =
  Alcotest.(check bool) "Buy opposite" true (Side.equal Side.Sell (Side.opposite Side.Buy));
  Alcotest.(check bool) "Sell opposite" true (Side.equal Side.Buy (Side.opposite Side.Sell))
;;

let test_order_constructors () =
  let id = Order_id.of_int 1 in
  let limit_o =
    Order.limit
      ~id
      ~side:Side.Buy
      ~price:(Price.of_int 100)
      ~quantity:(Quantity.of_int 50)
      ~timestamp:(Timestamp.of_int 0)
      ~sequence:0
  in
  Alcotest.(check bool) "limit is limit" true (Order.is_limit limit_o);
  Alcotest.(check bool) "limit not market" false (Order.is_market limit_o);
  let market_o =
    Order.market
      ~id
      ~side:Side.Sell
      ~quantity:(Quantity.of_int 10)
      ~timestamp:(Timestamp.of_int 0)
      ~sequence:1
  in
  Alcotest.(check bool) "market is market" true (Order.is_market market_o);
  Alcotest.(check bool) "market not limit" false (Order.is_limit market_o)
;;

let test_empty_book () =
  let book = Order_book.create () in
  Alcotest.(check (option int)) "empty bid" None (Order_book.best_bid book |> Option.map ~f:Price.to_int);
  Alcotest.(check (option int)) "empty ask" None (Order_book.best_ask book |> Option.map ~f:Price.to_int);
  Alcotest.(check bool) "invariants" true (Order_book.invariants_hold book);
  Alcotest.(check bool) "cancel nothing" false (Order_book.cancel book (Order_id.of_int 999))
;;

let test_engine_isolation () =
  let engine = Engine.create () in
  let aapl = Symbol.of_string "AAPL" in
  let msft = Symbol.of_string "MSFT" in
  let make_buy ~id ~price ~qty =
    Order.limit
      ~id:(Order_id.of_int id)
      ~side:Side.Buy
      ~price:(Price.of_int price)
      ~quantity:(Quantity.of_int qty)
      ~timestamp:(Timestamp.of_int id)
      ~sequence:id
  in
  let make_sell ~id ~price ~qty =
    Order.limit
      ~id:(Order_id.of_int id)
      ~side:Side.Sell
      ~price:(Price.of_int price)
      ~quantity:(Quantity.of_int qty)
      ~timestamp:(Timestamp.of_int id)
      ~sequence:id
  in
  let t1 = Engine.submit engine ~symbol:aapl (make_buy ~id:1 ~price:100 ~qty:10) in
  let t2 = Engine.submit engine ~symbol:msft (make_sell ~id:2 ~price:50 ~qty:10) in
  Alcotest.(check int) "no aapl trades yet" 0 (List.length t1);
  Alcotest.(check int) "no msft trades yet" 0 (List.length t2);
  (* A buy on AAPL must NOT match a sell on MSFT, even at a crossing price. *)
  let t3 = Engine.submit engine ~symbol:aapl (make_sell ~id:3 ~price:99 ~qty:10) in
  Alcotest.(check int) "aapl crosses on aapl" 1 (List.length t3);
  Alcotest.(check bool) "engine invariants" true (Engine.invariants_hold engine);
  Alcotest.(check int) "engine total trades" 1 (Engine.total_trades engine)
;;

let basic_suite =
  [ Alcotest.test_case "price round-trip" `Quick test_price_round_trip
  ; Alcotest.test_case "price compare" `Quick test_price_compare
  ; Alcotest.test_case "side opposite" `Quick test_side_opposite
  ; Alcotest.test_case "order constructors" `Quick test_order_constructors
  ; Alcotest.test_case "empty book" `Quick test_empty_book
  ; Alcotest.test_case "engine isolation per symbol" `Quick test_engine_isolation
  ]
;;

let () = Alcotest.run "basic" [ "types and constructors", basic_suite ]
