(** Multi-symbol engine: a [Hashtbl] from [Symbol.t] to an [Order_book.t].

    A real exchange runs hundreds of independent books in parallel — orders
    for AAPL must never see liquidity from MSFT. This thin layer lets a
    single process serve any number of symbols. *)

open Core
open Types

type t = { books : Order_book.t Symbol.Table.t }

let create () = { books = Symbol.Table.create () }

let book_for t symbol =
  Hashtbl.find_or_add t.books symbol ~default:(fun () -> Order_book.create ())
;;

let book_for_existing t symbol = Hashtbl.find t.books symbol
let symbols t = Hashtbl.keys t.books

let submit t ~symbol order =
  let book = book_for t symbol in
  Order_book.submit book order
;;

let cancel t ~symbol order_id =
  match book_for_existing t symbol with
  | None -> false
  | Some book -> Order_book.cancel book order_id
;;

let total_trades t =
  Hashtbl.fold t.books ~init:0 ~f:(fun ~key:_ ~data:book acc ->
    acc + Order_book.n_trades book)
;;

let invariants_hold t = Hashtbl.for_alli t.books ~f:(fun ~key:_ ~data:book ->
  Order_book.invariants_hold book)
;;
