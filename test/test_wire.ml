(** Wire-format tests: encode/decode round-trip on every frame type, plus
    a live TCP server smoke test that submits a few orders over a socket
    and verifies the engine state. *)

module Real_thread = Thread
open Core
module Thread = Real_thread
open Order_book_lib
open Types

let p i = Price.of_int i
let q i = Quantity.of_int i
let oid i = Order_id.of_int i
let ts i = Timestamp.of_int i

let frames_to_check =
  [ Wire.Frame.New_limit
      { id = oid 42
      ; side = Side.Buy
      ; price = p 10050
      ; quantity = q 100
      ; timestamp = ts 1234567890
      }
  ; Wire.Frame.New_limit
      { id = oid 7
      ; side = Side.Sell
      ; price = p 99999
      ; quantity = q 1
      ; timestamp = ts 0
      }
  ; Wire.Frame.New_market
      { id = oid 100; side = Side.Buy; quantity = q 50; timestamp = ts 100 }
  ; Wire.Frame.Cancel { id = oid 999 }
  ]
;;

let test_round_trip () =
  List.iter frames_to_check ~f:(fun frame ->
    let buf = Wire.Frame.encode frame in
    Alcotest.(check int) "frame size 40" Wire.frame_size (Bytes.length buf);
    match Wire.Frame.decode buf with
    | None -> Alcotest.failf "decode returned None"
    | Some decoded ->
      Alcotest.(check bool)
        "round-trip equal"
        true
        (Wire.Frame.equal frame decoded))
;;

let test_decode_short_buffer () =
  let buf = Bytes.create 10 in
  Alcotest.(check bool)
    "short buffer rejected"
    true
    (Option.is_none (Wire.Frame.decode buf))
;;

let test_decode_invalid_type () =
  let buf = Bytes.create Wire.frame_size in
  Bytes.fill buf ~pos:0 ~len:Wire.frame_size '\x00';
  Bytes.set buf 0 (Char.of_int_exn 99);
  Alcotest.(check bool)
    "unknown type rejected"
    true
    (Option.is_none (Wire.Frame.decode buf))
;;

(** ----- live TCP test ----- *)

module SysUnix = Caml_unix

let pick_free_port () =
  (* Bind to port 0 to let the OS pick, then close to release. *)
  let s = SysUnix.socket SysUnix.PF_INET SysUnix.SOCK_STREAM 0 in
  SysUnix.bind s (SysUnix.ADDR_INET (SysUnix.inet_addr_loopback, 0));
  let port =
    match SysUnix.getsockname s with
    | SysUnix.ADDR_INET (_, p) -> p
    | _ -> failwith "expected INET address"
  in
  SysUnix.close s;
  port
;;

let test_tcp_round_trip () =
  let port = pick_free_port () in
  let book = Order_book.create () in
  (* The server runs in a Thread; we use Caml_unix's basic threading via
     fork-like... actually let's just use a child Thread via Unix.create_process
     or via setting up a non-blocking server. Simplest: spawn a thread. *)
  let server_thread =
    Thread.create
      (fun () ->
        (* Bind manually and accept one connection, so we don't need a
           clean way to shut Wire.Server.run down from the test. *)
        let sock = SysUnix.socket SysUnix.PF_INET SysUnix.SOCK_STREAM 0 in
        SysUnix.setsockopt sock SysUnix.SO_REUSEADDR true;
        SysUnix.bind
          sock
          (SysUnix.ADDR_INET (SysUnix.inet_addr_loopback, port));
        SysUnix.listen sock 1;
        let client, _ = SysUnix.accept sock in
        Wire.Server.handle_client ~book client;
        (try SysUnix.close client with
         | _ -> ());
        (try SysUnix.close sock with
         | _ -> ()))
      ()
  in
  (* Give the server a moment to bind. *)
  Thread.delay 0.05;
  let fd = Wire.Client.connect ~host:"127.0.0.1" ~port in
  (* Submit: sell limit, buy market that crosses. *)
  Wire.Client.send
    fd
    (Wire.Frame.New_limit
       { id = oid 1
       ; side = Side.Sell
       ; price = p 100
       ; quantity = q 10
       ; timestamp = ts 1
       });
  Wire.Client.send
    fd
    (Wire.Frame.New_market
       { id = oid 2; side = Side.Buy; quantity = q 5; timestamp = ts 2 });
  Wire.Client.close fd;
  Thread.join server_thread;
  Alcotest.(check int) "1 trade via TCP" 1 (Order_book.n_trades book);
  Alcotest.(check int)
    "5 left at best ask"
    5
    (Quantity.to_int (Order_book.best_ask_qty book))
;;

let suite =
  [ Alcotest.test_case "frame round-trip" `Quick test_round_trip
  ; Alcotest.test_case "decode short buffer" `Quick test_decode_short_buffer
  ; Alcotest.test_case "decode invalid type" `Quick test_decode_invalid_type
  ; Alcotest.test_case "tcp server round-trip" `Quick test_tcp_round_trip
  ]
;;

let () = Alcotest.run "wire" [ "binary protocol", suite ]
