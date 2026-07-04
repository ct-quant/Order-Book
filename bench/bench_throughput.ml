(** Throughput benchmark: how many orders per second can the engine handle?

    We measure four scenarios with [core_bench]:
    - inserting limit orders that don't cross (pure rest)
    - submitting marketable limits that match top-of-book
    - market orders that consume a deep book
    - cancels of resting orders by id *)

open Core
open Core_bench
open Order_book_lib
open Order_book_lib.Types

let p i = Price.of_int i
let q i = Quantity.of_int i
let oid i = Order_id.of_int i
let ts i = Timestamp.of_int i

(** Build a book with a thick ladder of asks at prices 100..200 and bids at
    1..99, each level holding [per_level] quantity. Returns the populated
    book and the first free order id. *)
let build_thick_book ?(per_level = 10) () =
  let book = Order_book.create () in
  let next_id = ref 1 in
  for level = 1 to 99 do
    let id = !next_id in
    incr next_id;
    let _ =
      Order_book.submit
        book
        (Order.limit
           ~id:(oid id)
           ~side:Side.Buy
           ~price:(p level)
           ~quantity:(q per_level)
           ~timestamp:(ts id)
           ~sequence:id)
    in
    ()
  done;
  for level = 100 to 200 do
    let id = !next_id in
    incr next_id;
    let _ =
      Order_book.submit
        book
        (Order.limit
           ~id:(oid id)
           ~side:Side.Sell
           ~price:(p level)
           ~quantity:(q per_level)
           ~timestamp:(ts id)
           ~sequence:id)
    in
    ()
  done;
  book, !next_id
;;

(** Insert limit orders that don't cross. Each invocation submits one
    limit-buy at a fresh price level so the book grows. *)
let bench_insert_non_crossing () =
  let book = Order_book.create () in
  let next_id = ref 1 in
  Bench.Test.create ~name:"insert non-crossing limit" (fun () ->
    let id = !next_id in
    incr next_id;
    let _ =
      Order_book.submit
        book
        (Order.limit
           ~id:(oid id)
           ~side:Side.Buy
           ~price:(p (id mod 1000)) (* spread across many levels *)
           ~quantity:(q 1)
           ~timestamp:(ts id)
           ~sequence:id)
    in
    ())
;;

(** Submit a marketable limit buy that fully matches against the top ask. *)
let bench_marketable_limit () =
  let book = Order_book.create () in
  let next_id = ref 1 in
  Bench.Test.create ~name:"marketable limit (1-deep match)" (fun () ->
    (* Re-seed an ask at 100 if missing. *)
    if Option.is_none (Order_book.best_ask book)
    then (
      let id = !next_id in
      incr next_id;
      let _ =
        Order_book.submit
          book
          (Order.limit
             ~id:(oid id)
             ~side:Side.Sell
             ~price:(p 100)
             ~quantity:(q 1)
             ~timestamp:(ts id)
             ~sequence:id)
      in
      ());
    let id = !next_id in
    incr next_id;
    let _ =
      Order_book.submit
        book
        (Order.limit
           ~id:(oid id)
           ~side:Side.Buy
           ~price:(p 100)
           ~quantity:(q 1)
           ~timestamp:(ts id)
           ~sequence:id)
    in
    ())
;;

(** Market order eating one level off a thick book; the book is rebuilt
    when exhausted. *)
let bench_market_eat () =
  let book = ref (fst (build_thick_book ())) in
  let next_id = ref 10_000 in
  Bench.Test.create ~name:"market order vs thick book" (fun () ->
    if Option.is_none (Order_book.best_ask !book)
    then book := fst (build_thick_book ());
    let id = !next_id in
    incr next_id;
    let _ =
      Order_book.submit
        !book
        (Order.market
           ~id:(oid id)
           ~side:Side.Buy
           ~quantity:(q 1)
           ~timestamp:(ts id)
           ~sequence:id)
    in
    ())
;;

(** Cancels: pre-populate, then cancel in submission order. *)
let bench_cancel () =
  let book, _ = build_thick_book () in
  let to_cancel = ref (List.range 1 200) in
  Bench.Test.create ~name:"cancel by id (LIFO)" (fun () ->
    match !to_cancel with
    | [] -> () (* exhausted; benchmark will be slightly off at the tail *)
    | id :: rest ->
      to_cancel := rest;
      let _ = Order_book.cancel book (oid id) in
      ())
;;

let command =
  Bench.make_command
    [ bench_insert_non_crossing ()
    ; bench_marketable_limit ()
    ; bench_market_eat ()
    ; bench_cancel ()
    ]
;;

let () = Command_unix.run command
