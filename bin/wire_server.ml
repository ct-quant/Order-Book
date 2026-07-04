(** Launch the binary wire-protocol TCP server.

    Usage: [wire_server [PORT]]   (defaults to 9001)

    The server listens on [127.0.0.1:PORT] and feeds every received
    40-byte frame into a single shared [Order_book]. It prints a one-
    line summary for every accepted frame so you can see traffic
    arrive from a client. *)

open Core
open Order_book_lib

let () =
  let port =
    match Sys.get_argv () |> Array.to_list with
    | _ :: p :: _ -> Int.of_string p
    | _ -> 9001
  in
  let book = Order_book.create () in
  let on_frame _ frame trades =
    let frame_str =
      match frame with
      | Wire.Frame.New_limit { id; side; price; quantity; _ } ->
        sprintf
          "LIMIT %s #%s qty=%s @ %s"
          (Types.Side.to_string side)
          (Types.Order_id.to_string id)
          (Types.Quantity.to_string quantity)
          (Types.Price.to_string price)
      | Wire.Frame.New_market { id; side; quantity; _ } ->
        sprintf
          "MARKET %s #%s qty=%s"
          (Types.Side.to_string side)
          (Types.Order_id.to_string id)
          (Types.Quantity.to_string quantity)
      | Wire.Frame.Cancel { id } ->
        sprintf "CANCEL #%s" (Types.Order_id.to_string id)
    in
    printf "[wire] %s -> %d trades, book trades=%d\n%!"
      frame_str (List.length trades) (Order_book.n_trades book)
  in
  Wire.Server.run ~port ~on_frame ~book ()
;;
