(** Append-only journal and snapshot/restore for an [Order_book].

    The persistence layer follows the standard write-ahead-log pattern:

    1. Every state-mutating operation is encoded as a [Command.t] and
       written to disk *before* it is applied to the in-memory book.
    2. A [Snapshot.t] is the compact "rest state" of the book at a
       moment in time — namely, the list of resting limit orders.
    3. To restart after a crash: load the most recent snapshot, then
       replay any commands logged after it.

    Commands and snapshots are [bin_prot]-encoded, length-prefixed,
    so a partially-written entry at the tail of a file is detected
    and dropped instead of crashing the recovery. *)

open Core
open Types

module Command = struct
  type t =
    | Submit of Order.t
    | Cancel of Order_id.t
  [@@deriving bin_io, sexp]
end

(** ----------------------------------------------------------------------
    Length-prefixed bin_prot framing.

    Each entry on disk is:

    {v
      4 bytes  big-endian unsigned size N
      N bytes  bin_prot-encoded payload
    v}

    Reading checks that exactly N bytes follow the size header; a short
    read at the tail (which can happen after a crash mid-write) is
    silently treated as end-of-stream. *)

let bigstring_to_bytes buf =
  let n = Bigstring.length buf in
  let b = Bytes.create n in
  Bigstring.To_bytes.blit ~src:buf ~src_pos:0 ~dst:b ~dst_pos:0 ~len:n;
  b
;;

let write_framed
  (type a)
  (oc : Out_channel.t)
  (writer : a Bin_prot.Type_class.writer)
  (value : a)
  =
  let size = writer.size value in
  let buf = Bigstring.create size in
  let written = writer.write buf ~pos:0 value in
  assert (written = size);
  let header = Bytes.create 4 in
  Stdlib.Bytes.set_int32_be header 0 (Int32.of_int_exn size);
  Out_channel.output_bytes oc header;
  Out_channel.output_bytes oc (bigstring_to_bytes buf)
;;

let try_read_framed
  (type a)
  (ic : In_channel.t)
  (reader : a Bin_prot.Type_class.reader)
  : a option
  =
  let header = Bytes.create 4 in
  match In_channel.really_input ic ~buf:header ~pos:0 ~len:4 with
  | None -> None
  | Some () ->
    let size = Stdlib.Bytes.get_int32_be header 0 |> Int32.to_int_exn in
    if size <= 0
    then None
    else (
      let payload = Bytes.create size in
      match In_channel.really_input ic ~buf:payload ~pos:0 ~len:size with
      | None -> None (* truncated tail entry — skip *)
      | Some () ->
        let buf = Bigstring.create size in
        Bigstring.From_bytes.blit
          ~src:payload
          ~src_pos:0
          ~dst:buf
          ~dst_pos:0
          ~len:size;
        let pos_ref = ref 0 in
        (try Some (reader.read buf ~pos_ref) with
         | _ -> None))
;;

(** ----------------------------------------------------------------------
    Journal: append-only log of commands. *)

module Journal = struct
  type t =
    { path : string
    ; mutable oc : Out_channel.t option
    }

  let open_for_append ~path =
    let oc = Out_channel.create ~append:true ~binary:true path in
    { path; oc = Some oc }
  ;;

  let close t =
    match t.oc with
    | None -> ()
    | Some oc ->
      Out_channel.close oc;
      t.oc <- None
  ;;

  let log t (cmd : Command.t) =
    match t.oc with
    | None -> failwithf "Journal: %s is closed" t.path ()
    | Some oc ->
      write_framed oc Command.bin_writer_t cmd;
      Out_channel.flush oc
  ;;

  let read_all ~path : Command.t list =
    if not (Sys_unix.file_exists_exn path)
    then []
    else
      In_channel.with_file ~binary:true path ~f:(fun ic ->
        let acc = ref [] in
        let continue = ref true in
        while !continue do
          match try_read_framed ic Command.bin_reader_t with
          | Some cmd -> acc := cmd :: !acc
          | None -> continue := false
        done;
        List.rev !acc)
  ;;

  let truncate ~path =
    Out_channel.write_all path ~data:""
  ;;
end

(** ----------------------------------------------------------------------
    Snapshot: the durable "compact" state of the book.

    A snapshot is just the multiset of resting limit orders — once you
    have those you can rebuild the book deterministically by submitting
    each one in turn. We don't snapshot the trade journal because
    [Order_book] re-derives [last_trade_price] and counts from trades
    produced during restore. *)

module Snapshot = struct
  type t = { resting : Order.t list } [@@deriving bin_io, sexp]

  let collect_side sb =
    Side_book.fold_orders sb ~init:[] ~f:(fun acc o -> o :: acc) |> List.rev
  ;;

  let of_book (book : Order_book.t) : t =
    { resting = collect_side (Order_book.bids book) @ collect_side (Order_book.asks book)
    }
  ;;

  let write ~path snap =
    let tmp = path ^ ".tmp" in
    Out_channel.with_file ~binary:true tmp ~f:(fun oc ->
      write_framed oc bin_writer_t snap;
      Out_channel.flush oc);
    Sys_unix.rename tmp path
  ;;

  let read ~path : t option =
    if not (Sys_unix.file_exists_exn path)
    then None
    else
      In_channel.with_file ~binary:true path ~f:(fun ic ->
        try_read_framed ic bin_reader_t)
  ;;

  (** Replay a snapshot into a fresh book. We submit each resting order
      in turn; since the book is empty no order can match, so they all
      land back in the same FIFO position. *)
  let apply (snap : t) book =
    List.iter snap.resting ~f:(fun order ->
      let (_ : Trade.t list) = Order_book.submit book order in
      ())
  ;;
end

(** ----------------------------------------------------------------------
    Persistent book: an [Order_book] paired with a journal. Every
    submit/cancel writes to the journal before mutating the in-memory
    book. *)

module Persistent_book = struct
  type t =
    { book : Order_book.t
    ; journal : Journal.t
    }

  let book t = t.book

  let open_ ?snapshot_path ~journal_path () =
    let book = Order_book.create () in
    (match snapshot_path with
     | Some p ->
       (match Snapshot.read ~path:p with
        | Some snap -> Snapshot.apply snap book
        | None -> ())
     | None -> ());
    (* Replay the journal. *)
    List.iter (Journal.read_all ~path:journal_path) ~f:(fun cmd ->
      let trades =
        match cmd with
        | Command.Submit o -> Order_book.submit book o
        | Command.Cancel id ->
          let (_ : bool) = Order_book.cancel book id in
          []
      in
      ignore trades);
    let journal = Journal.open_for_append ~path:journal_path in
    { book; journal }
  ;;

  let close t = Journal.close t.journal

  let submit t order =
    Journal.log t.journal (Command.Submit order);
    Order_book.submit t.book order
  ;;

  let cancel t id =
    Journal.log t.journal (Command.Cancel id);
    Order_book.cancel t.book id
  ;;

  let snapshot t ~path =
    let snap = Snapshot.of_book t.book in
    Snapshot.write ~path snap
  ;;

  (** Compact: write a snapshot, then truncate the journal in place.
      The Journal's [oc] field is mutable so we can swap it out without
      replacing the [Persistent_book.t] record itself. *)
  let compact t ~snapshot_path =
    let jpath = t.journal.path in
    Journal.close t.journal;
    snapshot t ~path:snapshot_path;
    Journal.truncate ~path:jpath;
    t.journal.oc <- Some (Out_channel.create ~append:true ~binary:true jpath)
  ;;
end
