(** Web demo: start an [Order_book], drive it with the three agents in a
    background thread, and serve a live view on [http://127.0.0.1:8080].

    Usage: [web_demo [PORT] [SLEEP_MS]]
      PORT      defaults to 8080
      SLEEP_MS  delay between simulation ticks (default 50)

    Open the URL in a browser. The page polls /book every 200 ms. *)

module Real_thread = Thread
module Real_mutex = Mutex

open Core
open Order_book_lib

module Thread = Real_thread
module Mutex = Real_mutex

let () =
  let port =
    match Sys.get_argv () |> Array.to_list with
    | _ :: p :: _ -> Int.of_string p
    | _ -> 8080
  in
  let sleep_ms =
    match Sys.get_argv () |> Array.to_list with
    | _ :: _ :: ms :: _ -> Int.of_string ms
    | _ -> 50
  in
  let book = Order_book.create () in
  let book_mu = Mutex.create () in
  (* Seed the book with an initial 99/101 spread so agents have a mid. *)
  let id_counter = ref 1 in
  let seq_counter = ref 1 in
  let next_id () =
    let i = !id_counter in
    incr id_counter;
    i
  in
  let next_seq () =
    let i = !seq_counter in
    incr seq_counter;
    i
  in
  let p i = Types.Price.of_int i in
  let q i = Types.Quantity.of_int i in
  let ts i = Types.Timestamp.of_int i in
  let oid i = Types.Order_id.of_int i in
  let seed () =
    let s1 = next_seq () in
    let s2 = next_seq () in
    let _ =
      Order_book.submit
        book
        (Order.limit
           ~id:(oid (next_id ()))
           ~side:Buy
           ~price:(p 9950)
           ~quantity:(q 100)
           ~timestamp:(ts s1)
           ~sequence:s1)
    in
    let _ =
      Order_book.submit
        book
        (Order.limit
           ~id:(oid (next_id ()))
           ~side:Sell
           ~price:(p 10050)
           ~quantity:(q 100)
           ~timestamp:(ts s2)
           ~sequence:s2)
    in
    ()
  in
  Mutex.lock book_mu;
  seed ();
  Mutex.unlock book_mu;
  let agents =
    [ Simulation.pack (module Agents.Market_maker) (Agents.Market_maker.create ())
    ; Simulation.pack (module Agents.Noise_trader) (Agents.Noise_trader.create ())
    ; Simulation.pack (module Agents.Momentum_trader) (Agents.Momentum_trader.create ())
    ]
  in
  let _sim_thread =
    Thread.create
      (fun () ->
        let rec loop () =
          List.iter agents ~f:(fun (Simulation.Packed a) ->
            Mutex.lock book_mu;
            (try
               let submissions, cancels =
                 a.step a.state ~book ~next_id ~next_seq
               in
               List.iter cancels ~f:(fun id ->
                 let (_ : bool) = Order_book.cancel book id in
                 ());
               List.iter submissions ~f:(fun order ->
                 let (_ : Trade.t list) = Order_book.submit book order in
                 ())
             with
             | _ -> ());
            Mutex.unlock book_mu);
          Thread.delay (Float.of_int sleep_ms /. 1000.0);
          loop ()
        in
        loop ())
      ()
  in
  Web_server.run ~port ~book ~book_mu ()
;;
