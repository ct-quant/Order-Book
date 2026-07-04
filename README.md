# Order Book Matching Engine

A limit order book with price-time priority, written in OCaml. It matches
`LIMIT`, `MARKET` and `CANCEL` orders the way an exchange does:

1. Best price wins.
2. At equal price, the older resting order trades first (FIFO).

I built this to understand how a matching engine works from the data
structures up, so the parts I care most about are how the book is stored
and how orders are matched against it — the rest is built around that core.

The engine is single-threaded and synchronous: every submitted order returns
the list of trades it generated. On top of the book sit the microstructure
metrics you'd normally want — spread, mid-price, order-book imbalance,
microprice, VWAP, effective spread, realized volatility — all computed on
demand from the current state. Around the core there's crash-recoverable
persistence, a fixed-size binary wire protocol over TCP, an agent-based
market simulation, and a small live web view of the running book.

[![OCaml](https://img.shields.io/badge/OCaml-5.1%2B-orange)](https://ocaml.org)
[![License](https://img.shields.io/badge/license-MIT-blue)](#license)

## Quick start

```bash
opam install . --deps-only -y
dune build
dune runtest                              # 36 tests
```

Then try one of the entry points:

| Binary               | Use                                                                            |
|----------------------|--------------------------------------------------------------------------------|
| `bin/main.exe`       | Interactive CLI for typing orders                                              |
| `bin/replay.exe`     | Replay a LOBSTER `_message.csv` file through the engine                        |
| `bin/simulate.exe`   | Run agent-based simulation, dump CSV of mid/OBI/microprice                     |
| `bin/wire_server.exe`| Bind a TCP socket and accept 40-byte binary frames                             |
| `bin/web_demo.exe`   | Spawn agents + serve a live web view at `http://127.0.0.1:8080`                |
| `bench/bench_latency.exe` | Per-op latency distribution                                               |
| `bench/bench_throughput.exe` | core_bench throughput                                                  |

## CLI demo (30 seconds)

```
> LIMIT BUY 100 @ 99.50
submitted #1
> LIMIT SELL 150 @ 100.50
submitted #2
> PRINT
================================================
              ORDER BOOK SNAPSHOT
================================================
 BID Price |      Qty |  ASK Price |      Qty
------------------------------------------------
     99.50 |      100 |     100.50 |      150
================================================
Spread: 1.00 | Mid: 100.00 | Trades: 0
================================================
> MARKET SELL 50
submitted #3
  -> Trade taker=#3 maker=#1 SELL qty=50 @ 99.50 ts=3
```

## Architecture

```
bin/                       Executables
  main.ml                  Interactive CLI
  simulate.ml              Agent-based market simulation
  replay.ml                LOBSTER message-file replay
  wire_server.ml           Binary-protocol TCP server
  web_demo.ml              Live web view

lib/
  types.ml                 Price, Quantity, Side, Order_id, Symbol, Timestamp
                           — phantom-typed ints with bin_io derivation
                           (prices are NEVER floats)
  order.ml / trade.ml      Domain value types
  side_book.ml             One side: Map<Price, Doubly_linked<cell>>
                           + Hashtbl<Order_id, handle> for O(log n) cancel
  order_book.ml            Bids + asks + submit/cancel/match
  metrics.ml               OBI, microprice, VWAP, effective spread, vol
  engine.ml                Multi-symbol wrapper
  agents.ml                Market_maker, Noise_trader, Momentum_trader
  simulation.ml            Driver that ticks agents and records samples
  lobster.ml               NASDAQ-LOBSTER event parser + replay
  persistence.ml           bin_prot journal + atomic snapshot + restore
  wire.ml                  40-byte binary frame + TCP server/client
  web_server.ml            tiny_httpd routes serving HTML + /book JSON
  renderer.ml              Pretty-printed book snapshot
  cli.ml                   Command parser and REPL

test/
  test_basic.ml            Types, constructors, engine isolation
  test_matching.ml         10 scenario tests (FIFO, partial fills, walking)
  test_metrics.ml          7 hand-computed reference values
  test_properties.ml       4 QCheck properties × 2000 random sequences each
  test_lobster.ml          Synthetic LOBSTER fixture replay
  test_persistence.ml      Journal replay, snapshot+compact, truncated-tail
  test_wire.ml             Frame round-trip + live TCP server-client round-trip

bench/
  bench_throughput.ml      core_bench: ops/sec
  bench_latency.ml         per-call wall time → p50/p90/p99/p99.9
```

## Performance (single-thread, WSL2/Linux)

| Operation                       | p50    | p99    | implied ops/s @ p50 |
|---------------------------------|-------:|-------:|--------------------:|
| limit insert (non-crossing)     | 171 ns | 449 ns |              ~5.8 M |
| marketable limit (1-deep match) |  53 ns |  90 ns |               ~19 M |
| cancel by id                    | 245 ns | 569 ns |              ~4.0 M |

Numbers from `dune exec --profile=release bench/bench_latency.exe` on the
machine noted above; treat them as ballpark rather than a claim about any
particular hardware.

## Microstructure metrics

```ocaml
open Order_book_lib

let book = Order_book.create () in
(* ... submit some orders ... *)
let obi          = Metrics.order_book_imbalance ~levels:5 book in
let microprice   = Metrics.microprice book in
let vwap         = Metrics.vwap book in
let summary_str  = Metrics.to_string book in
```

Order-book imbalance (OBI) in particular is a well-studied short-horizon
return predictor in the microstructure literature; here it is computed
directly from the live book state.

## LOBSTER replay

```bash
dune exec bin/replay.exe -- test/fixtures/synthetic_message.csv --metrics
# replayed 10 events from ... in 0.000 s -> 1 trades, 1 trades in book
# bid=999800 ask=1000500 spread=700 mid=1000150 obi=0.0270 ...
# throughput: 77816 events/s
```

For real data, download a mini-sample from `lobsterdata.com` and feed
the `_message.csv` file directly. The parser handles the 6-field event
format (`time, type, order_id, size, price, direction`).

## Persistence

```ocaml
let pb = Persistence.Persistent_book.open_ ~journal_path:"./book.log" () in
let _trades = Persistence.Persistent_book.submit pb my_order in
let _ok = Persistence.Persistent_book.cancel pb (Order_id.of_int 1) in
Persistence.Persistent_book.compact pb ~snapshot_path:"./book.snap";
Persistence.Persistent_book.close pb;

(* After a crash: just re-open and the book is restored. *)
let pb2 = Persistence.Persistent_book.open_
  ~snapshot_path:"./book.snap" ~journal_path:"./book.log" ()
```

Commands are bin_prot-encoded with a 4-byte length prefix; a partial
write at the tail of the journal is detected on recovery and dropped.
Snapshots are written via temp-file + rename so a crash mid-snapshot
leaves the previous snapshot intact.

## Binary wire protocol

A fixed 40-byte big-endian frame:

```
offset  size  field
0       1     msg_type  (1=Limit, 2=Market, 3=Cancel)
1       1     side      (0=Buy, 1=Sell)
8       8     order_id  (int64)
16      8     price     (int64, in ticks)
24      8     quantity  (int64)
32      8     timestamp (int64)
```

This is the same shape NASDAQ-ITCH and most exchange feeds use — no
length prefix, no escaping, fixed parse cost. There's a TCP server
(`bin/wire_server.exe`) and a `Wire.Client` helper for tests.

## Agent simulation

The simulator wires three stylized agents into one book:

- **Market maker** — quotes a symmetric pair around the mid, skewed by OBI.
- **Noise trader** — Bernoulli-activated random market orders.
- **Momentum trader** — buys/sells when the moving mid trends above a
  threshold.

A 5 000-tick run typically produces ~7 000 trades, with trending bursts
where the momentum trader amplifies a move until the market maker absorbs
it — so the price series shows heavier tails than a random walk, without
that being coded in explicitly.

```bash
dune exec --profile=release bin/simulate.exe -- 5000 sim.csv
# wrote 5000 samples to sim.csv
# samples=5000 trades=7903 final_mid=6614.0000 ...
```

## Web view

```bash
dune exec --profile=release bin/web_demo.exe
# web demo listening on http://127.0.0.1:8080
```

Open the URL in a browser. The page is one HTML file embedded in the
binary; it polls `/book` every 200 ms and updates a Chart.js depth bar
chart and a recent-trades tape. The same agents from `bin/simulate.exe`
run in a background thread.

## Roadmap

Reasonable next steps if you keep iterating:

- Real-data LOBSTER regression tests (download a sample day, diff
  against the published reference book snapshots).
- Self-trade prevention (single-line check in the matcher once we add a
  `participant_id` field).
- Zero-allocation hot path (arena-allocate cells, reuse `Trade.t`
  buffers).
- Multi-symbol benchmarks.
- WebSocket push instead of HTTP polling (out of `tiny_httpd`'s scope —
  would need `cohttp` or hand-rolled).

## Acknowledgments

- Cartea, Jaimungal, Penalva — *Algorithmic and High-Frequency Trading*
  for the microstructure foundation.
- Jane Street's [Core](https://github.com/janestreet/core),
  [core_bench](https://github.com/janestreet/core_bench), and
  [bin_prot](https://github.com/janestreet/bin_prot).
- LOBSTER (`lobsterdata.com`) for the public NASDAQ event format.
- Simon Cruanes's [tiny_httpd](https://github.com/c-cube/tiny_httpd)
  for the no-system-dep HTTP server.

## License

MIT.
