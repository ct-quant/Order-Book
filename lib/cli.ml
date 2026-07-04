(** Small command parser + interactive loop driving an [Order_book].

    Supported commands (case-insensitive):

    - [LIMIT BUY <qty> @ <price>]   — submit a limit buy
    - [LIMIT SELL <qty> @ <price>]  — submit a limit sell
    - [MARKET BUY <qty>]            — submit a market buy
    - [MARKET SELL <qty>]           — submit a market sell
    - [CANCEL <id>]                 — cancel an order by id
    - [PRINT]                       — show the book snapshot
    - [HELP]                        — list commands
    - [QUIT] / [EXIT]               — stop the loop

    Order ids are auto-assigned (incrementing counter); timestamps are also
    auto-assigned (incrementing counter). The CLI uses a fixed tick size of
    100, so price "99.50" is stored internally as 9950. *)

open Core
open Types

let tick_scale = 100

type command =
  | Limit of
      { side : Side.t
      ; qty : Quantity.t
      ; price : Price.t
      }
  | Market of
      { side : Side.t
      ; qty : Quantity.t
      }
  | Cancel of Order_id.t
  | Print
  | Help
  | Quit

let parse_side = function
  | "BUY" | "buy" -> Some Side.Buy
  | "SELL" | "sell" -> Some Side.Sell
  | _ -> None
;;

(** Parse a decimal price like "99.50" into an integer tick count. *)
let parse_price s =
  match String.split s ~on:'.' with
  | [ int_part ] ->
    Option.try_with (fun () -> Int.of_string int_part * tick_scale)
  | [ int_part; frac_part ] ->
    let pad_or_trunc frac =
      let len = String.length (Int.to_string (tick_scale - 1)) in
      if String.length frac > len
      then String.sub frac ~pos:0 ~len
      else frac ^ String.make (len - String.length frac) '0'
    in
    let frac = pad_or_trunc frac_part in
    Option.try_with (fun () ->
      let int_v = Int.of_string int_part in
      let frac_v = Int.of_string frac in
      (int_v * tick_scale) + frac_v)
  | _ -> None
;;

let parse_qty s = Option.try_with (fun () -> Int.of_string s |> Quantity.of_int)
let parse_id s = Option.try_with (fun () -> Int.of_string s |> Order_id.of_int)
let parse_price_t s = parse_price s |> Option.map ~f:Price.of_int

let parse_line line =
  let tokens =
    String.split line ~on:' '
    |> List.filter ~f:(fun s -> not (String.is_empty s))
  in
  match tokens with
  | [] -> Error "empty line"
  | cmd :: rest ->
    (match String.uppercase cmd, rest with
     | "LIMIT", [ side; qty; "@"; price ] | "LIMIT", [ side; qty; price ] ->
       (match parse_side side, parse_qty qty, parse_price_t price with
        | Some side, Some qty, Some price -> Ok (Limit { side; qty; price })
        | _ -> Error "syntax: LIMIT <BUY|SELL> <qty> @ <price>")
     | "MARKET", [ side; qty ] ->
       (match parse_side side, parse_qty qty with
        | Some side, Some qty -> Ok (Market { side; qty })
        | _ -> Error "syntax: MARKET <BUY|SELL> <qty>")
     | "CANCEL", [ id ] ->
       (match parse_id id with
        | Some id -> Ok (Cancel id)
        | None -> Error "syntax: CANCEL <id>")
     | "PRINT", [] -> Ok Print
     | "HELP", [] -> Ok Help
     | ("QUIT" | "EXIT"), [] -> Ok Quit
     | _ -> Error (sprintf "unknown command: %s" cmd))
;;

type state =
  { book : Order_book.t
  ; mutable next_id : int
  ; mutable next_seq : int
  }

let create_state () = { book = Order_book.create (); next_id = 1; next_seq = 1 }

let new_id st =
  let id = Order_id.of_int st.next_id in
  st.next_id <- st.next_id + 1;
  id
;;

let new_seq_and_ts st =
  let seq = st.next_seq in
  st.next_seq <- st.next_seq + 1;
  seq, Timestamp.of_int seq
;;

let print_help () =
  print_endline {|
Commands:
  LIMIT  BUY|SELL <qty> @ <price>   Submit a limit order
  MARKET BUY|SELL <qty>             Submit a market order
  CANCEL <id>                       Cancel order by id
  PRINT                             Show book snapshot
  HELP                              This message
  QUIT                              Exit
|}
;;

let format_price p =
  let v = Price.to_int p in
  sprintf "%d.%02d" (v / tick_scale) (abs v mod tick_scale)
;;

let format_trade (t : Trade.t) =
  sprintf
    "Trade taker=#%s maker=#%s %s qty=%s @ %s ts=%s"
    (Order_id.to_string t.taker_id)
    (Order_id.to_string t.maker_id)
    (Side.to_string t.taker_side)
    (Quantity.to_string t.quantity)
    (format_price t.price)
    (Timestamp.to_string t.timestamp)
;;

let print_trades trades =
  List.iter trades ~f:(fun t -> printf "  -> %s\n" (format_trade t))
;;

let exec_command st cmd =
  match cmd with
  | Help ->
    print_help ();
    `Continue
  | Quit -> `Stop
  | Print ->
    Renderer.print ~price_scale:tick_scale st.book;
    `Continue
  | Cancel id ->
    let removed = Order_book.cancel st.book id in
    printf
      (if removed then "cancelled #%s\n" else "no such resting order: #%s\n")
      (Order_id.to_string id);
    `Continue
  | Limit { side; qty; price } ->
    let id = new_id st in
    let seq, ts = new_seq_and_ts st in
    let order = Order.limit ~id ~side ~price ~quantity:qty ~timestamp:ts ~sequence:seq in
    let trades = Order_book.submit st.book order in
    printf "submitted #%s\n" (Order_id.to_string id);
    print_trades trades;
    `Continue
  | Market { side; qty } ->
    let id = new_id st in
    let seq, ts = new_seq_and_ts st in
    let order = Order.market ~id ~side ~quantity:qty ~timestamp:ts ~sequence:seq in
    let trades = Order_book.submit st.book order in
    printf "submitted #%s\n" (Order_id.to_string id);
    print_trades trades;
    `Continue
;;

let run_loop ?(prompt = "> ") () =
  let st = create_state () in
  print_endline "Order Book Engine — type HELP for commands.";
  let rec loop () =
    print_string prompt;
    Out_channel.flush stdout;
    match In_channel.input_line In_channel.stdin with
    | None -> () (* EOF *)
    | Some line ->
      let line = String.strip line in
      if String.is_empty line
      then loop ()
      else (
        (match parse_line line with
         | Error msg -> printf "error: %s\n" msg
         | Ok cmd ->
           (match exec_command st cmd with
            | `Stop -> raise Exit
            | `Continue -> ()));
        loop ())
  in
  try loop () with
  | Exit -> ()
;;
