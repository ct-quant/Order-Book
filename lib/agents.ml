(** Stylized agents that interact with an [Order_book] in a simulation
    driver. They exist to stress-test the engine and to produce the kind
    of price-series that exhibit known stylized facts (fat tails,
    volatility clustering) — useful for both interview demos and for the
    "synergy with the OBI Python paper" story. *)

open Core
open Types

(** Common signature: an agent owns a private state and, given the public
    book + a random source, decides what orders to submit and which of
    its previously-submitted orders to cancel. *)
module type AGENT = sig
  type state

  val name : string
  val create : ?seed:int -> unit -> state

  val step
    :  state
    -> book:Order_book.t
    -> next_id:(unit -> int)
    -> next_seq:(unit -> int)
    -> Order.t list * Order_id.t list
end

(** ------------------------------------------------------------------------
    Noise trader: at each tick submits a small market order with random
    side and quantity drawn from a uniform 1..[max_size] distribution.

    Probability of acting at all per tick is [activity]. *)
module Noise_trader : AGENT = struct
  type state =
    { rng : Random.State.t
    ; max_size : int
    ; activity : float
    }

  let name = "noise"

  let create ?(seed = 42) () =
    { rng = Random.State.make [| seed |]; max_size = 5; activity = 0.6 }
  ;;

  let step st ~book:_ ~next_id ~next_seq =
    if Float.( >= ) (Random.State.float st.rng 1.0) st.activity
    then [], []
    else (
      let side = if Random.State.bool st.rng then Side.Buy else Side.Sell in
      let qty = 1 + Random.State.int st.rng st.max_size in
      let id = Order_id.of_int (next_id ()) in
      let seq = next_seq () in
      [ Order.market
          ~id
          ~side
          ~quantity:(Quantity.of_int qty)
          ~timestamp:(Timestamp.of_int seq)
          ~sequence:seq
      ]
      , [])
  ;;
end

(** ------------------------------------------------------------------------
    Market maker: quotes a symmetric pair of limit orders around the
    reference price. The reference defaults to the current mid; if the
    book is empty, it uses a fallback [reference_price]. The maker
    cancels its outstanding pair before quoting fresh prices — a coarse
    model of typical HFT requoting.

    The agent also skews its prices based on order-book imbalance, which
    makes the demo more interesting (and ties into the OBI literature). *)
module Market_maker : AGENT = struct
  type state =
    { spread_ticks : int (* half-spread on each side *)
    ; reference_price : int
    ; size : int
    ; mutable outstanding : Order_id.t list
    ; mutable tick : int
    }

  let name = "mm"

  let create ?(seed = 7) () =
    let _ = seed in
    { spread_ticks = 5
    ; reference_price = 10_000
    ; size = 20
    ; outstanding = []
    ; tick = 0
    }
  ;;

  let step st ~book ~next_id ~next_seq =
    st.tick <- st.tick + 1;
    (* re-quote every tick *)
    let cancels = st.outstanding in
    st.outstanding <- [];
    let center =
      match Order_book.mid_price book with
      | Some m -> Price.to_int m
      | None -> st.reference_price
    in
    let obi =
      Metrics.order_book_imbalance ~levels:5 book |> Option.value ~default:0.0
    in
    (* Skew center by up to 2 ticks based on imbalance; positive OBI means
       buy pressure -> we lift our quotes by skew. *)
    let skew = Float.to_int (Float.round_nearest (obi *. 2.0)) in
    let skewed_center = center + skew in
    let bid_price = Price.of_int (skewed_center - st.spread_ticks) in
    let ask_price = Price.of_int (skewed_center + st.spread_ticks) in
    let qty = Quantity.of_int st.size in
    let bid_id = Order_id.of_int (next_id ()) in
    let ask_id = Order_id.of_int (next_id ()) in
    let seq = next_seq () in
    let bid =
      Order.limit
        ~id:bid_id
        ~side:Side.Buy
        ~price:bid_price
        ~quantity:qty
        ~timestamp:(Timestamp.of_int seq)
        ~sequence:seq
    in
    let seq2 = next_seq () in
    let ask =
      Order.limit
        ~id:ask_id
        ~side:Side.Sell
        ~price:ask_price
        ~quantity:qty
        ~timestamp:(Timestamp.of_int seq2)
        ~sequence:seq2
    in
    st.outstanding <- [ bid_id; ask_id ];
    [ bid; ask ], cancels
  ;;
end

(** ------------------------------------------------------------------------
    Momentum trader: looks at the last [window] mid-prices and submits a
    market order in the direction of the trend if it exceeds a magnitude
    threshold. *)
module Momentum_trader : AGENT = struct
  type state =
    { window : int
    ; threshold : int
    ; size : int
    ; mids : int Queue.t
    }

  let name = "momentum"

  let create ?(seed = 13) () =
    let _ = seed in
    { window = 20
    ; threshold = 3 (* in ticks *)
    ; size = 3
    ; mids = Queue.create ()
    }
  ;;

  let step st ~book ~next_id ~next_seq =
    match Order_book.mid_price book with
    | None -> [], []
    | Some mid ->
      let mid_v = Price.to_int mid in
      Queue.enqueue st.mids mid_v;
      while Queue.length st.mids > st.window do
        ignore (Queue.dequeue_exn st.mids : int)
      done;
      if Queue.length st.mids < st.window
      then [], []
      else (
        let first = Queue.get st.mids 0 in
        let delta = mid_v - first in
        if abs delta < st.threshold
        then [], []
        else (
          let side = if delta > 0 then Side.Buy else Side.Sell in
          let id = Order_id.of_int (next_id ()) in
          let seq = next_seq () in
          [ Order.market
              ~id
              ~side
              ~quantity:(Quantity.of_int st.size)
              ~timestamp:(Timestamp.of_int seq)
              ~sequence:seq
          ]
          , []))
  ;;
end
