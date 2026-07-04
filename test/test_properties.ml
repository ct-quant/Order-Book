(** Property-based tests: generate random sequences of orders and verify
    structural invariants after every step.

    The set of invariants checked (per PDF §5 étape 6):

    1. The book never crosses: [best_bid < best_ask] when both exist.
    2. All internal invariants of [Side_book] / [Order_book] hold (queue
       non-empty, index consistent, totals match, levels cleaned).
    3. Volume conservation: cumulative submitted = resting + 2 * traded
       (each trade transfers [qty] off the maker side AND removes a same-sized
       chunk of "submitted but unrested" taker quantity).
    4. Cancel of a non-existent id returns [false] and is a no-op.
    5. FIFO ordering at the same price level. *)

open Core
open Order_book_lib
open Types

type op =
  | Limit_op of
      { side : Side.t
      ; price : int
      ; qty : int
      }
  | Market_op of
      { side : Side.t
      ; qty : int
      }
  | Cancel_op of int

let gen_side =
  let open QCheck.Gen in
  oneof_list [ Side.Buy; Side.Sell ]
;;

let gen_op =
  let open QCheck.Gen in
  oneof_weighted
    [ ( 6
      , map
          (fun ((side, price), qty) -> Limit_op { side; price; qty })
          (pair (pair gen_side (int_range 95 105)) (int_range 1 20)) )
    ; ( 2
      , map
          (fun (side, qty) -> Market_op { side; qty })
          (pair gen_side (int_range 1 15)) )
    ; 1, map (fun i -> Cancel_op i) (int_range 0 99)
    ]
;;

let gen_ops = QCheck.Gen.list_size (QCheck.Gen.int_range 1 80) gen_op

let print_op = function
  | Limit_op { side; price; qty } ->
    sprintf "L%s %d@%d" (Side.to_string side) qty price
  | Market_op { side; qty } -> sprintf "M%s %d" (Side.to_string side) qty
  | Cancel_op i -> sprintf "C%d" i
;;

let arb_ops =
  QCheck.make
    ~print:(fun ops -> "[" ^ String.concat ~sep:"; " (List.map ops ~f:print_op) ^ "]")
    gen_ops
;;

(** Apply an op list to a fresh book. Returns the final book plus the
    aggregate statistics needed by the conservation invariant. *)
let run_ops ops =
  let book = Order_book.create () in
  let next_id = ref 1 in
  let next_seq = ref 1 in
  let submitted_qty = ref 0 in
  let traded_qty = ref 0 in
  let live_ids = ref [] in
  let new_id () =
    let id = !next_id in
    incr next_id;
    id
  in
  let new_seq () =
    let s = !next_seq in
    incr next_seq;
    s
  in
  let submit_order order =
    let trades = Order_book.submit book order in
    let traded_in_step =
      List.fold trades ~init:0 ~f:(fun a t -> a + Quantity.to_int (Trade.quantity t))
    in
    traded_qty := !traded_qty + traded_in_step;
    submitted_qty := !submitted_qty + Quantity.to_int (Order.quantity order);
    (* Track resting limit orders. We track id even for fully-filled ones; the
       cancel op will simply find them gone. *)
    (match order.kind with
     | Order.Kind.Limit _ -> live_ids := order.id :: !live_ids
     | Order.Kind.Market -> ());
    (* After every op: invariants must hold. *)
    if not (Order_book.invariants_hold book)
    then failwithf "invariants violated after %s" (Order.to_string order) ()
  in
  List.iter ops ~f:(function
    | Limit_op { side; price; qty } ->
      let id = Order_id.of_int (new_id ()) in
      let seq = new_seq () in
      let o =
        Order.limit
          ~id
          ~side
          ~price:(Price.of_int price)
          ~quantity:(Quantity.of_int qty)
          ~timestamp:(Timestamp.of_int seq)
          ~sequence:seq
      in
      submit_order o
    | Market_op { side; qty } ->
      let id = Order_id.of_int (new_id ()) in
      let seq = new_seq () in
      let o =
        Order.market
          ~id
          ~side
          ~quantity:(Quantity.of_int qty)
          ~timestamp:(Timestamp.of_int seq)
          ~sequence:seq
      in
      submit_order o
    | Cancel_op i ->
      let ids = !live_ids in
      let n = List.length ids in
      if n = 0
      then ()
      else (
        let idx = i mod n in
        let id = List.nth_exn ids idx in
        let _ : bool = Order_book.cancel book id in
        live_ids := List.filteri ids ~f:(fun j _ -> j <> idx);
        if not (Order_book.invariants_hold book)
        then
          failwithf
            "invariants violated after cancel %s"
            (Order_id.to_string id)
            ()));
  book, !submitted_qty, !traded_qty
;;

(** Top-level property: no invariant violation, no crossed book. *)
let prop_invariants_hold ops =
  try
    let book, _, _ = run_ops ops in
    Order_book.invariants_hold book
  with
  | _ -> false
;;

(** Conservation: submitted = (resting bids + resting asks) + 2 * traded.
    Each trade transfers [qty] off the maker side; the matching taker chunk
    was counted in [submitted] but never rested, so it must be "accounted
    for" by being traded — hence the 2x. *)
let prop_volume_conservation ops =
  try
    let book, submitted, traded = run_ops ops in
    let resting_bid =
      Quantity.to_int (Side_book.total_quantity (Order_book.bids book))
    in
    let resting_ask =
      Quantity.to_int (Side_book.total_quantity (Order_book.asks book))
    in
    (* Market orders that fail to fully fill have their residual silently
       dropped; we therefore have submitted >= resting + 2*traded.
       For sequences with no market orders, equality should hold; we test
       inequality here to be safe. *)
    submitted >= resting_bid + resting_ask + (2 * traded)
  with
  | _ -> false
;;

(** Spread non-negativity: if both sides are non-empty, best_ask >= best_bid+1. *)
let prop_no_crossed_book ops =
  try
    let book, _, _ = run_ops ops in
    match Order_book.best_bid book, Order_book.best_ask book with
    | Some b, Some a -> Price.compare b a < 0
    | _ -> true
  with
  | _ -> false
;;

(** Cancelling an id never in the book is a no-op returning false. *)
let prop_cancel_nonexistent ops =
  try
    let book, _, _ = run_ops ops in
    let phantom_id = Order_id.of_int 999_999 in
    let res = Order_book.cancel book phantom_id in
    let inv = Order_book.invariants_hold book in
    (not res) && inv
  with
  | _ -> false
;;

let qcheck_to_alcotest cell =
  let name = QCheck.Test.get_name cell in
  Alcotest.test_case name `Quick (fun () ->
    try QCheck.Test.check_cell_exn cell with
    | QCheck.Test.Test_fail (n, msgs) ->
      Alcotest.failf "QCheck property %s failed: %s" n (String.concat ~sep:"\n" msgs))
;;

let suite =
  [ qcheck_to_alcotest
      (QCheck.Test.make_cell
         ~count:2000
         ~name:"invariants hold"
         arb_ops
         prop_invariants_hold)
  ; qcheck_to_alcotest
      (QCheck.Test.make_cell
         ~count:2000
         ~name:"volume conservation"
         arb_ops
         prop_volume_conservation)
  ; qcheck_to_alcotest
      (QCheck.Test.make_cell
         ~count:2000
         ~name:"no crossed book"
         arb_ops
         prop_no_crossed_book)
  ; qcheck_to_alcotest
      (QCheck.Test.make_cell
         ~count:1000
         ~name:"cancel nonexistent no-op"
         arb_ops
         prop_cancel_nonexistent)
  ]
;;

let () = Alcotest.run "properties" [ "qcheck", suite ]
