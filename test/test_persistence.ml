(** Crash-recovery test: write a sequence of commands, kill the live
    book, reopen, and verify the state matches what it had before "the
    crash". *)

open Core
open Order_book_lib
open Types

let p i = Price.of_int i
let q i = Quantity.of_int i
let oid i = Order_id.of_int i
let ts i = Timestamp.of_int i

let limit_buy id ~price ~qty ~ts:t ~seq =
  Order.limit
    ~id:(oid id)
    ~side:Side.Buy
    ~price:(p price)
    ~quantity:(q qty)
    ~timestamp:(ts t)
    ~sequence:seq
;;

let limit_sell id ~price ~qty ~ts:t ~seq =
  Order.limit
    ~id:(oid id)
    ~side:Side.Sell
    ~price:(p price)
    ~quantity:(q qty)
    ~timestamp:(ts t)
    ~sequence:seq
;;

let with_tempfile f =
  let path = Filename_unix.temp_file "order_book_test" ".log" in
  Sys_unix.remove path;
  let result = try Ok (f path) with e -> Error e in
  if Sys_unix.file_exists_exn path then Sys_unix.remove path;
  match result with
  | Ok v -> v
  | Error e -> raise e
;;

let snapshot_state book =
  let bids =
    Side_book.fold_orders (Order_book.bids book) ~init:[] ~f:(fun acc o -> o :: acc)
    |> List.rev
  in
  let asks =
    Side_book.fold_orders (Order_book.asks book) ~init:[] ~f:(fun acc o -> o :: acc)
    |> List.rev
  in
  bids, asks
;;

let test_journal_replay () =
  with_tempfile (fun journal_path ->
    (* Run 1: open empty journal, submit a few orders, close. *)
    let pb1 = Persistence.Persistent_book.open_ ~journal_path () in
    let _t1 =
      Persistence.Persistent_book.submit
        pb1
        (limit_buy 1 ~price:100 ~qty:10 ~ts:1 ~seq:1)
    in
    let _t2 =
      Persistence.Persistent_book.submit
        pb1
        (limit_sell 2 ~price:102 ~qty:20 ~ts:2 ~seq:2)
    in
    let _ = Persistence.Persistent_book.cancel pb1 (oid 1) in
    let _t3 =
      Persistence.Persistent_book.submit
        pb1
        (limit_buy 3 ~price:99 ~qty:30 ~ts:3 ~seq:3)
    in
    let bids_before, asks_before =
      snapshot_state (Persistence.Persistent_book.book pb1)
    in
    Persistence.Persistent_book.close pb1;
    (* Run 2: reopen with same journal; must recover identical state. *)
    let pb2 = Persistence.Persistent_book.open_ ~journal_path () in
    let bids_after, asks_after =
      snapshot_state (Persistence.Persistent_book.book pb2)
    in
    Persistence.Persistent_book.close pb2;
    Alcotest.(check int) "same #bids" (List.length bids_before) (List.length bids_after);
    Alcotest.(check int) "same #asks" (List.length asks_before) (List.length asks_after);
    let ids_eq xs ys =
      List.equal (fun a b -> Order_id.equal (Order.id a) (Order.id b)) xs ys
    in
    Alcotest.(check bool) "bid ids match" true (ids_eq bids_before bids_after);
    Alcotest.(check bool) "ask ids match" true (ids_eq asks_before asks_after))
;;

let test_snapshot_compact () =
  with_tempfile (fun journal_path ->
    let snapshot_path = journal_path ^ ".snap" in
    let cleanup () =
      if Sys_unix.file_exists_exn snapshot_path then Sys_unix.remove snapshot_path
    in
    Exn.protect ~finally:cleanup ~f:(fun () ->
      let pb = Persistence.Persistent_book.open_ ~journal_path () in
      let _ =
        Persistence.Persistent_book.submit
          pb
          (limit_buy 1 ~price:100 ~qty:10 ~ts:1 ~seq:1)
      in
      let _ =
        Persistence.Persistent_book.submit
          pb
          (limit_sell 2 ~price:102 ~qty:20 ~ts:2 ~seq:2)
      in
      Persistence.Persistent_book.compact pb ~snapshot_path;
      (* After compact, journal is empty but snapshot has the state. *)
      let _ =
        Persistence.Persistent_book.submit
          pb
          (limit_buy 3 ~price:99 ~qty:30 ~ts:3 ~seq:3)
      in
      let before_b, before_a =
        snapshot_state (Persistence.Persistent_book.book pb)
      in
      Persistence.Persistent_book.close pb;
      let pb2 =
        Persistence.Persistent_book.open_ ~snapshot_path ~journal_path ()
      in
      let after_b, after_a =
        snapshot_state (Persistence.Persistent_book.book pb2)
      in
      Persistence.Persistent_book.close pb2;
      Alcotest.(check int)
        "bids count survives compact"
        (List.length before_b)
        (List.length after_b);
      Alcotest.(check int)
        "asks count survives compact"
        (List.length before_a)
        (List.length after_a)))
;;

let test_truncated_tail () =
  with_tempfile (fun journal_path ->
    let pb = Persistence.Persistent_book.open_ ~journal_path () in
    let _ =
      Persistence.Persistent_book.submit
        pb
        (limit_buy 1 ~price:100 ~qty:10 ~ts:1 ~seq:1)
    in
    Persistence.Persistent_book.close pb;
    (* Simulate a crash mid-write: append some garbage that doesn't form
       a complete frame. The recovery must ignore it. *)
    Out_channel.with_file
      ~append:true
      ~binary:true
      journal_path
      ~f:(fun oc -> Out_channel.output_string oc "\x00\x00\x10");
    let pb2 = Persistence.Persistent_book.open_ ~journal_path () in
    let b, _ = snapshot_state (Persistence.Persistent_book.book pb2) in
    Persistence.Persistent_book.close pb2;
    Alcotest.(check int) "one bid survived" 1 (List.length b))
;;

let suite =
  [ Alcotest.test_case "journal replay" `Quick test_journal_replay
  ; Alcotest.test_case "snapshot + compact" `Quick test_snapshot_compact
  ; Alcotest.test_case "truncated tail ignored" `Quick test_truncated_tail
  ]
;;

let () = Alcotest.run "persistence" [ "journal and snapshot", suite ]
