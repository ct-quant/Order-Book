(** An order submitted to the engine.

    [Limit] orders carry a price and rest in the book if not fully matched;
    [Market] orders consume best-priced liquidity until exhausted and never
    rest. The [sequence] field breaks ties when two orders share a timestamp
    — without it priority-time ordering becomes non-deterministic. *)

open Core
open Types

module Kind = struct
  type t =
    | Limit of { price : Price.t }
    | Market
  [@@deriving compare, equal, sexp, bin_io]
end

type t =
  { id : Order_id.t
  ; side : Side.t
  ; kind : Kind.t
  ; quantity : Quantity.t
  ; timestamp : Timestamp.t
  ; sequence : int
  }
[@@deriving compare, equal, sexp, fields, bin_io]

let create ~id ~side ~kind ~quantity ~timestamp ~sequence =
  { id; side; kind; quantity; timestamp; sequence }
;;

let limit ~id ~side ~price ~quantity ~timestamp ~sequence =
  create ~id ~side ~kind:(Kind.Limit { price }) ~quantity ~timestamp ~sequence
;;

let market ~id ~side ~quantity ~timestamp ~sequence =
  create ~id ~side ~kind:Kind.Market ~quantity ~timestamp ~sequence
;;

let is_limit t =
  match t.kind with
  | Kind.Limit _ -> true
  | Kind.Market -> false
;;

let is_market t =
  match t.kind with
  | Kind.Market -> true
  | Kind.Limit _ -> false
;;

let limit_price t =
  match t.kind with
  | Kind.Limit { price } -> Some price
  | Kind.Market -> None
;;

let with_quantity t quantity = { t with quantity }

let to_string t =
  let kind_str =
    match t.kind with
    | Kind.Limit { price } -> sprintf "LIMIT @ %s" (Price.to_string price)
    | Kind.Market -> "MARKET"
  in
  sprintf
    "Order #%s %s %s qty=%s ts=%s seq=%d"
    (Order_id.to_string t.id)
    (Side.to_string t.side)
    kind_str
    (Quantity.to_string t.quantity)
    (Timestamp.to_string t.timestamp)
    t.sequence
;;
