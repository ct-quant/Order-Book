(** Drive an [Order_book] with multiple agents and record the resulting
    price history. Each tick:

    1. Every agent is asked for its set of cancels and submissions.
    2. Cancels are applied first, then submissions.
    3. The current mid (or last trade price) is appended to the history. *)

open Core
open Types

type sample =
  { tick : int
  ; mid : float option
  ; last_trade_price : float option
  ; n_trades : int
  ; best_bid : int option
  ; best_ask : int option
  ; obi : float option
  ; microprice : float option
  }

let header_csv =
  "tick,mid,last_trade_price,n_trades,best_bid,best_ask,obi,microprice"
;;

let sample_to_csv s =
  let f_opt = function
    | None -> ""
    | Some v -> sprintf "%.6f" v
  in
  let i_opt = function
    | None -> ""
    | Some v -> Int.to_string v
  in
  sprintf
    "%d,%s,%s,%d,%s,%s,%s,%s"
    s.tick
    (f_opt s.mid)
    (f_opt s.last_trade_price)
    s.n_trades
    (i_opt s.best_bid)
    (i_opt s.best_ask)
    (f_opt s.obi)
    (f_opt s.microprice)
;;

let observe book ~tick =
  let f_of_price = Option.map ~f:(fun p -> Float.of_int (Price.to_int p)) in
  { tick
  ; mid = f_of_price (Order_book.mid_price book)
  ; last_trade_price = f_of_price (Order_book.last_trade_price book)
  ; n_trades = Order_book.n_trades book
  ; best_bid = Order_book.best_bid book |> Option.map ~f:Price.to_int
  ; best_ask = Order_book.best_ask book |> Option.map ~f:Price.to_int
  ; obi = Metrics.order_book_imbalance book
  ; microprice = Metrics.microprice book
  }
;;

(** Reified agent: an existential wrapping a state and its [step] function. *)
type packed_agent =
  | Packed :
      { name : string
      ; state : 's
      ; step :
            's
         -> book:Order_book.t
         -> next_id:(unit -> int)
         -> next_seq:(unit -> int)
         -> Order.t list * Order_id.t list
      }
      -> packed_agent

let pack (type s) (module A : Agents.AGENT with type state = s) (st : s) =
  Packed { name = A.name; state = st; step = A.step }
;;

(** Seed the book with an initial bid/ask pair so agents that read the mid
    have something to look at on the very first tick. *)
let seed_book book ~reference_price ~half_spread ~size ~next_id ~next_seq =
  let bid_id = Order_id.of_int (next_id ()) in
  let ask_id = Order_id.of_int (next_id ()) in
  let s1 = next_seq () in
  let s2 = next_seq () in
  let bid =
    Order.limit
      ~id:bid_id
      ~side:Side.Buy
      ~price:(Price.of_int (reference_price - half_spread))
      ~quantity:(Quantity.of_int size)
      ~timestamp:(Timestamp.of_int s1)
      ~sequence:s1
  in
  let ask =
    Order.limit
      ~id:ask_id
      ~side:Side.Sell
      ~price:(Price.of_int (reference_price + half_spread))
      ~quantity:(Quantity.of_int size)
      ~timestamp:(Timestamp.of_int s2)
      ~sequence:s2
  in
  let (_ : Trade.t list) = Order_book.submit book bid in
  let (_ : Trade.t list) = Order_book.submit book ask in
  ()
;;

(** Run [ticks] iterations and return the full series of samples. *)
let run ?(reference_price = 10_000) ?(half_spread = 5) ?(seed_size = 100) ~ticks agents =
  let book = Order_book.create () in
  let id_counter = ref 1 in
  let seq_counter = ref 1 in
  let next_id () =
    let i = !id_counter in
    incr id_counter;
    i
  in
  let next_seq () =
    let s = !seq_counter in
    incr seq_counter;
    s
  in
  seed_book book ~reference_price ~half_spread ~size:seed_size ~next_id ~next_seq;
  let samples = ref [] in
  for tick = 1 to ticks do
    List.iter agents ~f:(fun (Packed a) ->
      let submissions, cancels = a.step a.state ~book ~next_id ~next_seq in
      List.iter cancels ~f:(fun id ->
        let (_ : bool) = Order_book.cancel book id in
        ());
      List.iter submissions ~f:(fun order ->
        let (_ : Trade.t list) = Order_book.submit book order in
        ()));
    samples := observe book ~tick :: !samples
  done;
  book, List.rev !samples
;;

(** Dump samples to a CSV file at [path]. *)
let write_csv ~path samples =
  Out_channel.with_file path ~f:(fun oc ->
    Out_channel.output_string oc (header_csv ^ "\n");
    List.iter samples ~f:(fun s ->
      Out_channel.output_string oc (sample_to_csv s);
      Out_channel.output_char oc '\n'))
;;

(** Summary statistics of a run, useful for asserting on stylized facts in
    tests and for a one-line interview-ready string. *)
type summary =
  { n_samples : int
  ; n_trades : int
  ; final_mid : float option
  ; min_mid : float option
  ; max_mid : float option
  ; mean_log_return : float option
  ; vol_log_return : float option
  }

let summarize samples =
  let mids = List.filter_map samples ~f:(fun s -> s.mid) in
  match mids with
  | [] | [ _ ] ->
    { n_samples = List.length samples
    ; n_trades = (match List.last samples with None -> 0 | Some s -> s.n_trades)
    ; final_mid = None
    ; min_mid = None
    ; max_mid = None
    ; mean_log_return = None
    ; vol_log_return = None
    }
  | first :: rest ->
    let pairs = List.zip_exn (first :: List.drop_last_exn rest) rest in
    let returns =
      List.map pairs ~f:(fun (a, b) -> Float.log (b /. a))
      |> List.filter ~f:Float.is_finite
    in
    let n = List.length returns in
    let mean = List.sum (module Float) returns ~f:Fn.id /. Float.of_int (Int.max 1 n) in
    let var =
      List.sum (module Float) returns ~f:(fun r -> (r -. mean) *. (r -. mean))
      /. Float.of_int (Int.max 1 n)
    in
    let min_mid = List.min_elt mids ~compare:Float.compare in
    let max_mid = List.max_elt mids ~compare:Float.compare in
    let final = List.last mids in
    { n_samples = List.length samples
    ; n_trades = (match List.last samples with None -> 0 | Some s -> s.n_trades)
    ; final_mid = final
    ; min_mid
    ; max_mid
    ; mean_log_return = (if n = 0 then None else Some mean)
    ; vol_log_return = (if n = 0 then None else Some (Float.sqrt var))
    }
;;

let summary_to_string s =
  let f_opt = function
    | None -> "n/a"
    | Some v -> sprintf "%.4f" v
  in
  sprintf
    "samples=%d trades=%d final_mid=%s range=[%s, %s] mean_logret=%s vol_logret=%s"
    s.n_samples
    s.n_trades
    (f_opt s.final_mid)
    (f_opt s.min_mid)
    (f_opt s.max_mid)
    (f_opt s.mean_log_return)
    (f_opt s.vol_log_return)
;;
