(lang dune 3.10)

(name order_book)

(generate_opam_files true)

(version 0.1.0)

(source
 (github christrandafir/order_book))

(authors "Christian Trandafir")

(maintainers "Christian Trandafir")

(license MIT)

(package
 (name order_book)
 (synopsis "Limit order book matching engine in OCaml")
 (description
  "A price-time-priority limit order book matching engine supporting limit, market, and cancel orders. Includes microstructure metrics (OBI, microprice, VWAP), property-based testing, benchmarks, and an agent-based market simulation.")
 (depends
  (ocaml
   (>= 5.0))
  (dune
   (>= 3.10))
  (core
   (>= v0.17))
  (ppx_jane
   (>= v0.17))
  (alcotest
   (>= 1.7))
  (qcheck-core
   (>= 0.21))
  (core_bench
   (>= v0.17))
  (odoc :with-doc))
 (tags
  ("order book" "matching engine" "microstructure" "trading" "finance")))
