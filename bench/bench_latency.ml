(** Latency distribution benchmark: measure per-order processing time
    using the CPU time-stamp counter, then print percentiles.

    [Core_bench] (used by [bench_throughput]) reports mean time per call,
    which is great for throughput. For tail latency (p50/p99/p99.9) we need
    individual sample times — that's what this driver does. *)

open Core
open Order_book_lib
open Order_book_lib.Types
module Tsc = Time_stamp_counter

let p i = Price.of_int i
let q i = Quantity.of_int i
let oid i = Order_id.of_int i
let ts i = Timestamp.of_int i

let percentile sorted_array pct =
  let n = Array.length sorted_array in
  if n = 0
  then 0.0
  else (
    let idx = Int.min (n - 1) (Float.to_int (Float.of_int n *. pct)) in
    sorted_array.(idx))
;;

let calibration = Tsc.Calibrator.create ()

let measure_ns f =
  let t0 = Tsc.now () in
  f ();
  let t1 = Tsc.now () in
  Tsc.Span.to_ns (Tsc.diff t1 t0) ~calibrator:calibration |> Int63.to_float
;;

let summarize ~name samples =
  Array.sort samples ~compare:Float.compare;
  let n = Array.length samples in
  let mean = Array.fold samples ~init:0.0 ~f:( +. ) /. Float.of_int n in
  printf
    "%-32s  n=%d  mean=%6.1fns  p50=%6.1fns  p90=%6.1fns  p99=%6.1fns  p99.9=%6.1fns  max=%6.1fns\n"
    name
    n
    mean
    (percentile samples 0.50)
    (percentile samples 0.90)
    (percentile samples 0.99)
    (percentile samples 0.999)
    samples.(n - 1)
;;

(** Run [f] [n_samples] times, after [warmup] warmup iterations. *)
let benchmark ~name ~warmup ~n_samples f =
  for _ = 1 to warmup do
    f ()
  done;
  let samples = Array.create ~len:n_samples 0.0 in
  for i = 0 to n_samples - 1 do
    samples.(i) <- measure_ns f
  done;
  summarize ~name samples
;;

let bench_insert () =
  let book = Order_book.create () in
  let next_id = ref 1 in
  benchmark ~name:"limit insert (non-crossing)" ~warmup:1_000 ~n_samples:100_000 (fun () ->
    let id = !next_id in
    incr next_id;
    let _ =
      Order_book.submit
        book
        (Order.limit
           ~id:(oid id)
           ~side:Side.Buy
           ~price:(p (id mod 1000))
           ~quantity:(q 1)
           ~timestamp:(ts id)
           ~sequence:id)
    in
    ())
;;

let bench_match () =
  let book = Order_book.create () in
  let next_id = ref 1 in
  let ensure_ask () =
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
             ~quantity:(q 1_000_000)
             ~timestamp:(ts id)
             ~sequence:id)
      in
      ())
  in
  ensure_ask ();
  benchmark ~name:"marketable limit match" ~warmup:1_000 ~n_samples:100_000 (fun () ->
    ensure_ask ();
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

let bench_cancel () =
  let book = Order_book.create () in
  (* Pre-populate, then cancel. *)
  let n = 200_000 in
  for id = 1 to n do
    let _ =
      Order_book.submit
        book
        (Order.limit
           ~id:(oid id)
           ~side:Side.Buy
           ~price:(p (id mod 1000))
           ~quantity:(q 1)
           ~timestamp:(ts id)
           ~sequence:id)
    in
    ()
  done;
  let next = ref 1 in
  benchmark ~name:"cancel by id" ~warmup:1_000 ~n_samples:100_000 (fun () ->
    let id = !next in
    incr next;
    let _ = Order_book.cancel book (oid id) in
    ())
;;

let () =
  Tsc.Calibrator.calibrate calibration;
  print_endline "# Latency benchmarks (per-call, nanoseconds)";
  print_endline "";
  bench_insert ();
  bench_match ();
  bench_cancel ();
  print_endline ""
;;
