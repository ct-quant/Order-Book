(** A trade is the execution resulting from matching two opposing orders.

    The [maker] is the resting order (the one that was already in the book);
    the [taker] is the incoming order that triggered the match. The trade
    price is always the maker's price — that's the price-time-priority rule
    expressed as an invariant. *)

open Core
open Types

type t =
  { taker_id : Order_id.t
  ; maker_id : Order_id.t
  ; price : Price.t
  ; quantity : Quantity.t
  ; taker_side : Side.t
  ; timestamp : Timestamp.t
  }
[@@deriving compare, equal, sexp, fields, bin_io]

let create ~taker_id ~maker_id ~price ~quantity ~taker_side ~timestamp =
  { taker_id; maker_id; price; quantity; taker_side; timestamp }
;;

let to_string t =
  sprintf
    "Trade taker=#%s maker=#%s %s qty=%s @ %s ts=%s"
    (Order_id.to_string t.taker_id)
    (Order_id.to_string t.maker_id)
    (Side.to_string t.taker_side)
    (Quantity.to_string t.quantity)
    (Price.to_string t.price)
    (Timestamp.to_string t.timestamp)
;;
