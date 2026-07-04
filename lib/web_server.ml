(** Tiny HTTP server that exposes a live order book over JSON, plus a
    single embedded HTML page that polls and draws the depth.

    The book is shared with a background simulation thread; access is
    serialised through a [Mutex] so a request handler never sees a
    half-mutated structure.

    There is one HTTP server thread (the [tiny_httpd] event loop) and
    typically one simulator thread. The mutex makes both safe. *)

module Stdlib_mutex = Mutex
open Core

(** Acquire [mu], run [f], release. Re-raises on exception. *)
let with_mutex (mu : Stdlib_mutex.t) f =
  Stdlib_mutex.lock mu;
  Exn.protect ~f ~finally:(fun () -> Stdlib_mutex.unlock mu)
;;

(** Render the current book + microstructure metrics as JSON. *)
let snapshot_json ~book =
  let bids, asks = Order_book.snapshot ~levels:10 book in
  let bid_arr =
    List.map bids ~f:(fun (p, q, _) ->
      sprintf "[%d,%d]" (Types.Price.to_int p) (Types.Quantity.to_int q))
    |> String.concat ~sep:","
  in
  let ask_arr =
    List.map asks ~f:(fun (p, q, _) ->
      sprintf "[%d,%d]" (Types.Price.to_int p) (Types.Quantity.to_int q))
    |> String.concat ~sep:","
  in
  let recent =
    Order_book.trades_in_order book
    |> List.rev
    |> Fn.flip List.take 20
    |> List.map ~f:(fun (t : Trade.t) ->
      sprintf
        "{\"price\":%d,\"qty\":%d,\"side\":\"%s\",\"ts\":%d}"
        (Types.Price.to_int (Trade.price t))
        (Types.Quantity.to_int (Trade.quantity t))
        (Types.Side.to_string (Trade.taker_side t))
        (Types.Timestamp.to_int (Trade.timestamp t)))
    |> String.concat ~sep:","
  in
  let f_opt = function
    | None -> "null"
    | Some v -> sprintf "%.6f" v
  in
  let i_opt = function
    | None -> "null"
    | Some v -> Int.to_string v
  in
  sprintf
    {|{"best_bid":%s,"best_ask":%s,"spread":%s,"mid":%s,"trades":%d,"obi":%s,"microprice":%s,"bids":[%s],"asks":[%s],"recent_trades":[%s]}|}
    (i_opt (Order_book.best_bid book |> Option.map ~f:Types.Price.to_int))
    (i_opt (Order_book.best_ask book |> Option.map ~f:Types.Price.to_int))
    (i_opt (Order_book.spread book |> Option.map ~f:Types.Price.to_int))
    (i_opt (Order_book.mid_price book |> Option.map ~f:Types.Price.to_int))
    (Order_book.n_trades book)
    (f_opt (Metrics.order_book_imbalance book))
    (f_opt (Metrics.microprice book))
    bid_arr
    ask_arr
    recent
;;

(** Built-in HTML page. Uses Chart.js from a CDN; depth is rendered as
    two bar series (bids left, asks right) and the recent trade tape
    scrolls below. *)
let index_html =
  {html|<!doctype html>
<html>
<head>
  <meta charset="utf-8" />
  <title>Order Book — live</title>
  <script src="https://cdn.jsdelivr.net/npm/chart.js"></script>
  <style>
    body { font-family: -apple-system, system-ui, sans-serif; background: #111; color: #eee; margin: 0; padding: 16px; }
    .grid { display: grid; grid-template-columns: 2fr 1fr; gap: 16px; }
    .card { background: #1c1c1c; border-radius: 8px; padding: 12px; }
    .stat { display: flex; justify-content: space-between; padding: 4px 0; border-bottom: 1px solid #2a2a2a; }
    .stat:last-child { border: 0; }
    .stat span:first-child { color: #999; }
    .trades { font-family: ui-monospace, monospace; font-size: 12px; max-height: 360px; overflow: auto; }
    .trades div { padding: 2px 0; }
    .trade-buy { color: #5cdc8a; }
    .trade-sell { color: #ff7676; }
    h2 { margin: 0 0 8px; font-size: 14px; color: #aaa; font-weight: 600; text-transform: uppercase; letter-spacing: 0.05em; }
  </style>
</head>
<body>
  <h1 style="margin-top:0">Order Book Engine — live view</h1>
  <div class="grid">
    <div class="card">
      <h2>Depth</h2>
      <canvas id="depth" height="320"></canvas>
    </div>
    <div class="card">
      <h2>State</h2>
      <div id="stats"></div>
      <h2 style="margin-top: 16px">Recent trades</h2>
      <div id="tape" class="trades"></div>
    </div>
  </div>
  <script>
    const tickScale = 100;
    const fmtPrice = p => p == null ? "—" : (p / tickScale).toFixed(2);
    const chart = new Chart(document.getElementById('depth'), {
      type: 'bar',
      data: { labels: [], datasets: [
        { label: 'Bid', data: [], backgroundColor: '#3b8c52' },
        { label: 'Ask', data: [], backgroundColor: '#b03434' }
      ]},
      options: {
        responsive: true,
        animation: false,
        scales: {
          x: { stacked: false, ticks: { color: '#bbb' }, grid: { color: '#222' } },
          y: { beginAtZero: true, ticks: { color: '#bbb' }, grid: { color: '#222' } }
        },
        plugins: { legend: { labels: { color: '#ddd' } } }
      }
    });
    async function tick() {
      try {
        const r = await fetch('/book');
        const j = await r.json();
        // depth
        const allLevels = [
          ...j.bids.slice().reverse().map(([p,q]) => ({p, b:q, a:0})),
          ...j.asks.map(([p,q]) => ({p, b:0, a:q}))
        ];
        chart.data.labels = allLevels.map(x => fmtPrice(x.p));
        chart.data.datasets[0].data = allLevels.map(x => x.b);
        chart.data.datasets[1].data = allLevels.map(x => x.a);
        chart.update('none');
        // stats
        const stats = document.getElementById('stats');
        stats.innerHTML = `
          <div class="stat"><span>Best bid</span><span>${fmtPrice(j.best_bid)}</span></div>
          <div class="stat"><span>Best ask</span><span>${fmtPrice(j.best_ask)}</span></div>
          <div class="stat"><span>Spread</span><span>${fmtPrice(j.spread)}</span></div>
          <div class="stat"><span>Mid</span><span>${fmtPrice(j.mid)}</span></div>
          <div class="stat"><span>Microprice</span><span>${j.microprice == null ? '—' : (j.microprice/tickScale).toFixed(4)}</span></div>
          <div class="stat"><span>OBI</span><span>${j.obi == null ? '—' : j.obi.toFixed(3)}</span></div>
          <div class="stat"><span>Trades</span><span>${j.trades}</span></div>
        `;
        // tape
        const tape = document.getElementById('tape');
        tape.innerHTML = j.recent_trades.map(t =>
          `<div class="trade-${t.side.toLowerCase()}">${t.ts.toString().padStart(6)}  ${t.side.padEnd(4)}  ${t.qty.toString().padStart(6)} @ ${fmtPrice(t.price)}</div>`
        ).reverse().join('');
      } catch (e) {
        console.warn(e);
      }
    }
    setInterval(tick, 200);
    tick();
  </script>
</body>
</html>
|html}
;;

(** Build and start the HTTP server. [book_mu] guards [book]. Blocks. *)
let run ?(host = "127.0.0.1") ?(port = 8080) ~book ~book_mu () =
  let server = Tiny_httpd.create ~addr:host ~port () in
  Tiny_httpd.add_route_handler server
    Tiny_httpd.Route.(return)
    (fun _req ->
       Tiny_httpd.Response.make_string ~headers:[ "Content-Type", "text/html" ] (Ok index_html));
  Tiny_httpd.add_route_handler server
    Tiny_httpd.Route.(exact "book" @/ return)
    (fun _req ->
       let body = with_mutex book_mu (fun () -> snapshot_json ~book) in
       Tiny_httpd.Response.make_string
         ~headers:[ "Content-Type", "application/json" ]
         (Ok body));
  eprintf "web demo listening on http://%s:%d\n%!" host port;
  match Tiny_httpd.run server with
  | Ok () -> ()
  | Error e -> raise e
;;
