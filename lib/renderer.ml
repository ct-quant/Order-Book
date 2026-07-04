(** Human-readable rendering of an [Order_book] snapshot — the same kind of
    side-by-side bid/ask table you see in trader terminals. *)

open Core
open Types

let print_book ?(levels = 10) ?(price_scale = 1) buf book =
  let bids, asks = Order_book.snapshot ~levels book in
  let format_price p =
    if price_scale <= 1
    then Price.to_string p
    else (
      let v = Price.to_int p in
      let int_part = v / price_scale in
      let frac_part = abs (v mod price_scale) in
      let width = String.length (Int.to_string (price_scale - 1)) in
      sprintf "%d.%0*d" int_part width frac_part)
  in
  let format_row idx =
    let bid =
      match List.nth bids idx with
      | Some (p, q, _) ->
        sprintf "%10s | %8s" (format_price p) (Quantity.to_string q)
      | None -> sprintf "%10s | %8s" "" ""
    in
    let ask =
      match List.nth asks idx with
      | Some (p, q, _) ->
        sprintf "%10s | %8s" (format_price p) (Quantity.to_string q)
      | None -> sprintf "%10s | %8s" "" ""
    in
    sprintf "%s | %s" bid ask
  in
  let line = String.make 48 '=' in
  Buffer.add_string buf line;
  Buffer.add_char buf '\n';
  Buffer.add_string buf "              ORDER BOOK SNAPSHOT\n";
  Buffer.add_string buf line;
  Buffer.add_char buf '\n';
  Buffer.add_string buf
    (sprintf "%10s | %8s | %10s | %8s\n" "BID Price" "Qty" "ASK Price" "Qty");
  Buffer.add_string buf (String.make 48 '-');
  Buffer.add_char buf '\n';
  let max_rows = max (List.length bids) (List.length asks) in
  let max_rows = if max_rows = 0 then 1 else max_rows in
  for i = 0 to max_rows - 1 do
    Buffer.add_string buf (format_row i);
    Buffer.add_char buf '\n'
  done;
  Buffer.add_string buf line;
  Buffer.add_char buf '\n';
  let stat name value = sprintf "%s: %s" name value in
  let spread_str =
    match Order_book.spread book with
    | None -> "n/a"
    | Some s -> format_price s
  in
  let mid_str =
    match Order_book.mid_price book with
    | None -> "n/a"
    | Some m -> format_price m
  in
  Buffer.add_string buf
    (sprintf
       "%s | %s | %s\n"
       (stat "Spread" spread_str)
       (stat "Mid" mid_str)
       (stat "Trades" (Int.to_string (Order_book.n_trades book))));
  Buffer.add_string buf line;
  Buffer.add_char buf '\n'
;;

let book_to_string ?levels ?price_scale book =
  let buf = Buffer.create 1024 in
  print_book ?levels ?price_scale buf book;
  Buffer.contents buf
;;

let print ?levels ?price_scale book =
  print_string (book_to_string ?levels ?price_scale book)
;;
