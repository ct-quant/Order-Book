(** Microstructure metrics derived from an order book.

    All quantities are pure functions of the current book state (or the
    journal of trades); the [Order_book] itself stays agnostic of these. *)

open Core
open Types

(** Sum of resting quantity across the top [n] levels of a side. *)
let cumulative_depth ?(levels = 5) side_book =
  Side_book.levels_best_first side_book
  |> Fn.flip Sequence.take levels
  |> Sequence.fold ~init:0 ~f:(fun acc (_p, q, _n) -> acc + Quantity.to_int q)
;;

(** Order Book Imbalance over the first [levels] price levels:

    {[ OBI = (V_b - V_a) / (V_b + V_a) ]}

    Returns a float in [-1, 1]. Sign convention: positive means more buy
    pressure (bid volume dominates). Returns [None] if the relevant
    volumes are both zero. *)
let order_book_imbalance ?(levels = 5) book =
  let vb = cumulative_depth ~levels (Order_book.bids book) in
  let va = cumulative_depth ~levels (Order_book.asks book) in
  if vb = 0 && va = 0
  then None
  else Some (Float.of_int (vb - va) /. Float.of_int (vb + va))
;;

(** Microprice: mid-price weighted by top-of-book volume imbalance.

    {[ microprice = (best_bid * V_a + best_ask * V_b) / (V_b + V_a) ]}

    Note the cross — heavier opposite-side volume pulls the price toward
    that side's quote, since the next trade is more likely to occur there.
    Returns [None] if either side is empty. *)
let microprice book =
  match Order_book.best_bid book, Order_book.best_ask book with
  | Some bb, Some ba ->
    let vb = Quantity.to_int (Order_book.best_bid_qty book) in
    let va = Quantity.to_int (Order_book.best_ask_qty book) in
    if vb + va = 0
    then None
    else (
      let bbf = Float.of_int (Price.to_int bb) in
      let baf = Float.of_int (Price.to_int ba) in
      Some
        (((bbf *. Float.of_int va) +. (baf *. Float.of_int vb))
         /. Float.of_int (vb + va)))
  | _ -> None
;;

(** Volume-Weighted Average Price computed over the trades currently
    recorded by the book (or a filtered subset). Returns [None] if no
    trades match. *)
let vwap ?(filter = fun _ -> true) book =
  let trades = Order_book.trades_in_order book |> List.filter ~f:filter in
  let total_qty, total_value =
    List.fold trades ~init:(0, 0) ~f:(fun (q_acc, v_acc) t ->
      let q = Quantity.to_int (Trade.quantity t) in
      let p = Price.to_int (Trade.price t) in
      q_acc + q, v_acc + (q * p))
  in
  if total_qty = 0 then None else Some (Float.of_int total_value /. Float.of_int total_qty)
;;

(** Effective spread for a single trade against the mid at execution time:

    {[ effective_spread = 2 * |trade_price - mid| ]}

    The mid here is the *current* book mid (this function is most useful
    when called right after a trade in a simulation). Returns [None] if
    the book has no mid. *)
let effective_spread book trade =
  Order_book.mid_price book
  |> Option.map ~f:(fun mid ->
    let diff = abs (Price.to_int (Trade.price trade) - Price.to_int mid) in
    2 * diff)
;;

(** Realized volatility = standard deviation of returns of consecutive
    mid-prices. [`Mid_series] is a precomputed list of mid prices snapped
    at chosen intervals (we don't snap automatically — that's a higher-
    level responsibility). *)
let realized_volatility mid_series =
  let mids = List.filter_map mid_series ~f:Fn.id in
  match mids with
  | [] | [ _ ] -> None
  | first :: rest ->
    let returns =
      List.folding_map rest ~init:first ~f:(fun prev cur ->
        let r =
          Float.log
            (Float.of_int (Price.to_int cur) /. Float.of_int (Price.to_int prev))
        in
        cur, r)
    in
    let n = List.length returns in
    if n = 0
    then None
    else (
      let mean = List.sum (module Float) returns ~f:Fn.id /. Float.of_int n in
      let var =
        List.sum
          (module Float)
          returns
          ~f:(fun r -> (r -. mean) *. (r -. mean))
        /. Float.of_int n
      in
      Some (Float.sqrt var))
;;

(** Pretty summary string for logging. *)
let to_string ?(levels = 5) book =
  let bb = Order_book.best_bid book |> Option.map ~f:Price.to_int in
  let ba = Order_book.best_ask book |> Option.map ~f:Price.to_int in
  let spread = Order_book.spread book |> Option.map ~f:Price.to_int in
  let mid = Order_book.mid_price book |> Option.map ~f:Price.to_int in
  let obi = order_book_imbalance ~levels book in
  let mp = microprice book in
  let vw = vwap book in
  let fmt_opt = function
    | None -> "n/a"
    | Some v -> Int.to_string v
  in
  let fmt_optf = function
    | None -> "n/a"
    | Some v -> sprintf "%.4f" v
  in
  sprintf
    "bid=%s ask=%s spread=%s mid=%s obi=%s microprice=%s vwap=%s trades=%d"
    (fmt_opt bb)
    (fmt_opt ba)
    (fmt_opt spread)
    (fmt_opt mid)
    (fmt_optf obi)
    (fmt_optf mp)
    (fmt_optf vw)
    (Order_book.n_trades book)
;;
