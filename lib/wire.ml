(** Compact binary wire protocol — a FIX/ITCH-style framing.

    Each frame is a fixed 40-byte big-endian record:

    {v
      offset  size  field
      0       1     msg_type   (1=Limit, 2=Market, 3=Cancel)
      1       1     side       (0=Buy, 1=Sell — ignored for Cancel)
      2       6     padding    (zero-filled, reserved)
      8       8     order_id   (signed int64)
      16      8     price      (signed int64, in ticks; ignored for Market and Cancel)
      24      8     quantity   (signed int64; ignored for Cancel)
      32      8     timestamp  (signed int64; ignored for Cancel)
    v}

    Fixed-size frames are how NASDAQ's ITCH-5.0 and most exchange feeds
    do it: no length prefix, no escaping, no parsing ambiguity, and the
    decoder is a couple of integer reads. *)

open Core
open Types
module SysUnix = Caml_unix

let frame_size = 40

module Msg_type = struct
  type t =
    | Limit
    | Market
    | Cancel
  [@@deriving compare, equal, sexp]

  let to_byte = function
    | Limit -> 1
    | Market -> 2
    | Cancel -> 3
  ;;

  let of_byte = function
    | 1 -> Some Limit
    | 2 -> Some Market
    | 3 -> Some Cancel
    | _ -> None
  ;;
end

module Frame = struct
  type t =
    | New_limit of
        { id : Order_id.t
        ; side : Side.t
        ; price : Price.t
        ; quantity : Quantity.t
        ; timestamp : Timestamp.t
        }
    | New_market of
        { id : Order_id.t
        ; side : Side.t
        ; quantity : Quantity.t
        ; timestamp : Timestamp.t
        }
    | Cancel of { id : Order_id.t }
  [@@deriving compare, equal, sexp]

  let side_to_byte = function
    | Side.Buy -> 0
    | Side.Sell -> 1
  ;;

  let side_of_byte = function
    | 0 -> Some Side.Buy
    | 1 -> Some Side.Sell
    | _ -> None
  ;;

  let encode (frame : t) : Bytes.t =
    let buf = Stdlib.Bytes.make frame_size '\x00' in
    let set_b pos byte = Stdlib.Bytes.set buf pos (Char.of_int_exn byte) in
    let set_i64 pos v = Stdlib.Bytes.set_int64_be buf pos (Int64.of_int v) in
    (match frame with
     | New_limit { id; side; price; quantity; timestamp } ->
       set_b 0 (Msg_type.to_byte Limit);
       set_b 1 (side_to_byte side);
       set_i64 8 (Order_id.to_int id);
       set_i64 16 (Price.to_int price);
       set_i64 24 (Quantity.to_int quantity);
       set_i64 32 (Timestamp.to_int timestamp)
     | New_market { id; side; quantity; timestamp } ->
       set_b 0 (Msg_type.to_byte Market);
       set_b 1 (side_to_byte side);
       set_i64 8 (Order_id.to_int id);
       set_i64 24 (Quantity.to_int quantity);
       set_i64 32 (Timestamp.to_int timestamp)
     | Cancel { id } ->
       set_b 0 (Msg_type.to_byte Cancel);
       set_i64 8 (Order_id.to_int id));
    buf
  ;;

  let decode (buf : Bytes.t) : t option =
    if Bytes.length buf < frame_size
    then None
    else (
      let get_i64 pos = Stdlib.Bytes.get_int64_be buf pos |> Int64.to_int_exn in
      let msg = Char.to_int (Stdlib.Bytes.get buf 0) in
      let side_byte = Char.to_int (Stdlib.Bytes.get buf 1) in
      let id = Order_id.of_int (get_i64 8) in
      match Msg_type.of_byte msg with
      | None -> None
      | Some Limit ->
        (match side_of_byte side_byte with
         | None -> None
         | Some side ->
           Some
             (New_limit
                { id
                ; side
                ; price = Price.of_int (get_i64 16)
                ; quantity = Quantity.of_int (get_i64 24)
                ; timestamp = Timestamp.of_int (get_i64 32)
                }))
      | Some Market ->
        (match side_of_byte side_byte with
         | None -> None
         | Some side ->
           Some
             (New_market
                { id
                ; side
                ; quantity = Quantity.of_int (get_i64 24)
                ; timestamp = Timestamp.of_int (get_i64 32)
                }))
      | Some Cancel -> Some (Cancel { id }))
  ;;

  (** Convert a parsed frame into a domain action. The [sequence] is
      supplied by the receiver since the wire format doesn't carry one. *)
  let to_action (frame : t) ~sequence : [ `Submit of Order.t | `Cancel of Order_id.t ] =
    match frame with
    | New_limit { id; side; price; quantity; timestamp } ->
      `Submit (Order.limit ~id ~side ~price ~quantity ~timestamp ~sequence)
    | New_market { id; side; quantity; timestamp } ->
      `Submit (Order.market ~id ~side ~quantity ~timestamp ~sequence)
    | Cancel { id } -> `Cancel id
  ;;
end

(** ----------------------------------------------------------------------
    TCP server: accepts wire-frame connections and feeds them into a
    shared [Order_book]. Synchronous, single-connection-at-a-time for
    simplicity — that's enough to demonstrate the end-to-end story. *)

module Server = struct
  let read_full fd buf len =
    let rec loop pos =
      if pos = len
      then true
      else (
        let n =
          try SysUnix.read fd buf pos (len - pos) with
          | _ -> 0
        in
        if n = 0 then false else loop (pos + n))
    in
    loop 0
  ;;

  (** Handle a single connection: read frames until EOF. *)
  let handle_client ?(on_frame = fun _ _ _ -> ()) ~book fd =
    let seq = ref 0 in
    let buf = Stdlib.Bytes.create frame_size in
    let continue = ref true in
    while !continue do
      if not (read_full fd buf frame_size)
      then continue := false
      else (
        match Frame.decode buf with
        | None -> continue := false
        | Some frame ->
          incr seq;
          let trades =
            match Frame.to_action frame ~sequence:!seq with
            | `Submit order -> Order_book.submit book order
            | `Cancel id ->
              let (_ : bool) = Order_book.cancel book id in
              []
          in
          on_frame book frame trades)
    done
  ;;

  (** Run a TCP server on [port] that funnels every incoming frame into
      [book]. Blocks; intended to be called from a binary. *)
  let run ?(host = "127.0.0.1") ?(port = 9001) ?on_frame ~book () =
    let inet_addr =
      try SysUnix.inet_addr_of_string host with
      | _ -> SysUnix.inet_addr_loopback
    in
    let sock = SysUnix.socket SysUnix.PF_INET SysUnix.SOCK_STREAM 0 in
    SysUnix.setsockopt sock SysUnix.SO_REUSEADDR true;
    SysUnix.bind sock (SysUnix.ADDR_INET (inet_addr, port));
    SysUnix.listen sock 8;
    eprintf "wire server listening on %s:%d\n%!" host port;
    let continue = ref true in
    while !continue do
      let client, _addr = SysUnix.accept sock in
      (try handle_client ?on_frame ~book client with
       | _ -> ());
      (try SysUnix.close client with
       | _ -> ())
    done;
    SysUnix.close sock
  ;;
end

(** ----------------------------------------------------------------------
    Convenience client helpers used by tests and bench. *)

module Client = struct
  let connect ~host ~port =
    let inet_addr =
      try SysUnix.inet_addr_of_string host with
      | _ -> SysUnix.inet_addr_loopback
    in
    let sock = SysUnix.socket SysUnix.PF_INET SysUnix.SOCK_STREAM 0 in
    SysUnix.connect sock (SysUnix.ADDR_INET (inet_addr, port));
    sock
  ;;

  let send fd frame =
    let buf = Frame.encode frame in
    let n = SysUnix.write fd buf 0 frame_size in
    if n <> frame_size then failwithf "wire: short write %d/%d" n frame_size ()
  ;;

  let close fd =
    try SysUnix.close fd with
    | _ -> ()
  ;;
end
