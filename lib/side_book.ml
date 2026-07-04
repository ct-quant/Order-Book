(** One side of the order book — either all bids or all asks.

    Data structure layout:
    - [levels] : [Map] from [Price.t] to a FIFO queue of resting orders.
      Sorted ascending; for a [Buy] side we read it descending.
    - Each level is a [Doubly_linked] list, which gives O(1) middle removal
      provided we hold an [Elt.t] handle to the cell.
    - [order_index] : [Hashtbl] from [Order_id.t] to (cell handle, price). Lets
      cancel reach an arbitrary order in O(1) expected.

    Cells hold orders mutably so that partial fills don't have to re-allocate
    the FIFO node.

    Complexity (n = number of price levels):
    - [insert]      : O(log n)
    - [cancel]      : O(log n) (Map lookup to find the queue)
    - [best_price]  : O(log n) via [Map.min_elt]/[Map.max_elt]
    - [match_against] : O(log n + k) where k is the number of resting orders
      consumed *)

open Core
open Types

(** A mutable cell holding the current state of one resting order. *)
type cell = { mutable order : Order.t }

type t =
  { side : Side.t
  ; mutable levels : (Price.t, cell Doubly_linked.t, Price.comparator_witness) Map.t
  ; order_index : (cell Doubly_linked.Elt.t * Price.t) Order_id.Table.t
  ; mutable total_quantity : Quantity.t
  ; mutable total_orders : int
  }

let create ~side =
  { side
  ; levels = Map.empty (module Price)
  ; order_index = Order_id.Table.create ()
  ; total_quantity = Quantity.zero
  ; total_orders = 0
  }
;;

let side t = t.side
let is_empty t = Map.is_empty t.levels
let total_quantity t = t.total_quantity
let total_orders t = t.total_orders

let best_price t =
  match t.side with
  | Side.Buy -> Map.max_elt t.levels |> Option.map ~f:fst
  | Side.Sell -> Map.min_elt t.levels |> Option.map ~f:fst
;;

(** Quantity at one specific level (0 if no orders rest there). *)
let depth_at t price =
  match Map.find t.levels price with
  | None -> Quantity.zero
  | Some queue ->
    Doubly_linked.fold queue ~init:Quantity.zero ~f:(fun acc cell ->
      Quantity.(acc + cell.order.quantity))
;;

(** Return the top-of-book quantity at the best price, or zero if empty. *)
let best_quantity t =
  match best_price t with
  | None -> Quantity.zero
  | Some p -> depth_at t p
;;

(** All price levels ordered best-first (highest for buy, lowest for sell). *)
let levels_best_first t =
  let order =
    match t.side with
    | Side.Buy -> `Decreasing_key
    | Side.Sell -> `Increasing_key
  in
  Map.to_sequence ~order t.levels
  |> Sequence.map ~f:(fun (price, queue) ->
    let qty =
      Doubly_linked.fold queue ~init:Quantity.zero ~f:(fun acc cell ->
        Quantity.(acc + cell.order.quantity))
    in
    price, qty, Doubly_linked.length queue)
;;

(** Insert a limit order at its price level (appended to the FIFO tail).

    Raises if [order.kind] is not [Limit] or if [order.id] is already in
    this side. *)
let insert t (order : Order.t) =
  let price =
    match order.kind with
    | Order.Kind.Limit { price } -> price
    | Order.Kind.Market ->
      failwithf "Side_book.insert: cannot insert market order #%s" (Order_id.to_string order.id) ()
  in
  if Hashtbl.mem t.order_index order.id
  then
    failwithf "Side_book.insert: order #%s already in book" (Order_id.to_string order.id) ();
  let queue =
    match Map.find t.levels price with
    | Some q -> q
    | None ->
      let q = Doubly_linked.create () in
      t.levels <- Map.set t.levels ~key:price ~data:q;
      q
  in
  let cell = { order } in
  let elt = Doubly_linked.insert_last queue cell in
  Hashtbl.set t.order_index ~key:order.id ~data:(elt, price);
  t.total_quantity <- Quantity.(t.total_quantity + order.quantity);
  t.total_orders <- t.total_orders + 1
;;

(** Cancel by id. Returns [true] if the order was found and removed,
    [false] if no such order rests in this side. *)
let cancel t order_id =
  match Hashtbl.find t.order_index order_id with
  | None -> false
  | Some (elt, price) ->
    let queue = Map.find_exn t.levels price in
    let cell = Doubly_linked.Elt.value elt in
    Doubly_linked.remove queue elt;
    Hashtbl.remove t.order_index order_id;
    t.total_quantity <- Quantity.(t.total_quantity - cell.order.quantity);
    t.total_orders <- t.total_orders - 1;
    if Doubly_linked.is_empty queue then t.levels <- Map.remove t.levels price;
    true
;;

(** Whether a resting price on this side is acceptable to a taker with the
    given limit. Market takers accept anything; a buy taker with limit P
    accepts asks at <= P, a sell taker with limit P accepts bids at >= P. *)
let level_acceptable t (taker_kind : Order.Kind.t) level_price =
  match taker_kind with
  | Order.Kind.Market -> true
  | Order.Kind.Limit { price = limit } ->
    (match t.side with
     | Side.Sell -> Price.compare level_price limit <= 0
     | Side.Buy -> Price.compare level_price limit >= 0)
;;

(** Match an incoming taker against this side, consuming resting orders in
    price-time priority until the taker is exhausted or no acceptable price
    remains. Returns the list of generated trades (in execution order) and
    the taker's remaining unfilled quantity. *)
let match_against
  t
  ~taker_id
  ~taker_side
  ~(taker_kind : Order.Kind.t)
  ~taker_quantity
  ~timestamp
  =
  let trades = ref [] in
  let remaining = ref taker_quantity in
  let continue = ref true in
  while !continue && Quantity.is_positive !remaining do
    match best_price t with
    | None -> continue := false
    | Some level_price ->
      if not (level_acceptable t taker_kind level_price)
      then continue := false
      else (
        let queue = Map.find_exn t.levels level_price in
        match Doubly_linked.first_elt queue with
        | None ->
          (* Map invariant: queues stored in [t.levels] are non-empty. *)
          assert false
        | Some elt ->
          let cell = Doubly_linked.Elt.value elt in
          let maker = cell.order in
          let fill_qty = Quantity.min !remaining maker.quantity in
          let trade =
            Trade.create
              ~taker_id
              ~maker_id:maker.id
              ~price:level_price
              ~quantity:fill_qty
              ~taker_side
              ~timestamp
          in
          trades := trade :: !trades;
          remaining := Quantity.( - ) !remaining fill_qty;
          t.total_quantity <- Quantity.( - ) t.total_quantity fill_qty;
          let new_maker_qty = Quantity.( - ) maker.quantity fill_qty in
          if Quantity.is_zero new_maker_qty
          then (
            Doubly_linked.remove queue elt;
            Hashtbl.remove t.order_index maker.id;
            t.total_orders <- t.total_orders - 1;
            if Doubly_linked.is_empty queue
            then t.levels <- Map.remove t.levels level_price)
          else cell.order <- Order.with_quantity maker new_maker_qty)
  done;
  List.rev !trades, !remaining
;;

(** Snapshot the top [n] levels (best-first) as (price, total_qty, n_orders). *)
let snapshot ?(levels = 10) t =
  levels_best_first t |> Fn.flip Sequence.take levels |> Sequence.to_list
;;

(** Walk every resting order, best-price-first and FIFO within each level.
    Used by the persistence layer to capture a snapshot. *)
let fold_orders t ~init ~f =
  let order =
    match t.side with
    | Side.Buy -> `Decreasing_key
    | Side.Sell -> `Increasing_key
  in
  Map.to_sequence ~order t.levels
  |> Sequence.fold ~init ~f:(fun acc (_price, queue) ->
    Doubly_linked.fold queue ~init:acc ~f:(fun acc cell -> f acc cell.order))
;;

(** True iff every internal invariant holds. Used only in tests. *)
let invariants_hold t =
  let actual_orders = ref 0 in
  let actual_qty = ref Quantity.zero in
  let queues_nonempty =
    Map.for_alli t.levels ~f:(fun ~key:_ ~data:queue ->
      not (Doubly_linked.is_empty queue))
  in
  let index_consistent =
    Hashtbl.for_alli t.order_index ~f:(fun ~key:_ ~data:(_elt, price) ->
      Map.mem t.levels price)
  in
  Map.iteri t.levels ~f:(fun ~key:_ ~data:queue ->
    Doubly_linked.iter queue ~f:(fun cell ->
      incr actual_orders;
      actual_qty := Quantity.( + ) !actual_qty cell.order.quantity));
  queues_nonempty
  && index_consistent
  && !actual_orders = t.total_orders
  && Quantity.equal !actual_qty t.total_quantity
  && Hashtbl.length t.order_index = t.total_orders
;;
