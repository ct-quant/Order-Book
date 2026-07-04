(** Core domain types — Price, Quantity, Order_id, Symbol, Timestamp, Side.

    Each numeric type is a distinct nominal type ("newtype" / phantom-typed
    abstract type) wrapping an [int], so the type system prevents mixing a
    price with a quantity or an order id. Prices are integers in ticks
    (smallest price increment); never floats. *)

open Core

module Side = struct
  type t =
    | Buy
    | Sell
  [@@deriving compare, equal, sexp, hash, bin_io]

  let opposite = function
    | Buy -> Sell
    | Sell -> Buy
  ;;

  let to_string = function
    | Buy -> "BUY"
    | Sell -> "SELL"
  ;;
end

module Price : sig
  type t [@@deriving compare, equal, sexp, hash, bin_io]

  include Comparable.S with type t := t
  include Hashable.S with type t := t

  val of_int : int -> t
  val to_int : t -> int
  val zero : t
  val ( + ) : t -> t -> t
  val ( - ) : t -> t -> t
  val to_string : t -> string
end = struct
  module T = struct
    type t = int [@@deriving compare, equal, sexp, hash, bin_io]
  end

  include T
  include Comparable.Make (T)
  include Hashable.Make (T)

  let of_int x = x
  let to_int x = x
  let zero = 0
  let ( + ) = Int.( + )
  let ( - ) = Int.( - )
  let to_string = Int.to_string
end

module Quantity : sig
  type t [@@deriving compare, equal, sexp, hash, bin_io]

  include Comparable.S with type t := t

  val of_int : int -> t
  val to_int : t -> int
  val zero : t
  val is_zero : t -> bool
  val is_positive : t -> bool
  val ( + ) : t -> t -> t
  val ( - ) : t -> t -> t
  val min : t -> t -> t
  val to_string : t -> string
end = struct
  module T = struct
    type t = int [@@deriving compare, equal, sexp, hash, bin_io]
  end

  include T
  include Comparable.Make (T)

  let of_int x = x
  let to_int x = x
  let zero = 0
  let is_zero x = x = 0
  let is_positive x = x > 0
  let ( + ) = Int.( + )
  let ( - ) = Int.( - )
  let min = Int.min
  let to_string = Int.to_string
end

module Order_id : sig
  type t [@@deriving compare, equal, sexp, hash, bin_io]

  include Comparable.S with type t := t
  include Hashable.S with type t := t

  val of_int : int -> t
  val to_int : t -> int
  val to_string : t -> string
end = struct
  module T = struct
    type t = int [@@deriving compare, equal, sexp, hash, bin_io]
  end

  include T
  include Comparable.Make (T)
  include Hashable.Make (T)

  let of_int x = x
  let to_int x = x
  let to_string = Int.to_string
end

module Symbol : sig
  type t [@@deriving compare, equal, sexp, hash, bin_io]

  include Hashable.S with type t := t

  val of_string : string -> t
  val to_string : t -> string
end = struct
  module T = struct
    type t = string [@@deriving compare, equal, sexp, hash, bin_io]
  end

  include T
  include Hashable.Make (T)

  let of_string s = s
  let to_string s = s
end

(** Monotonic timestamp (nanoseconds since some epoch). For deterministic
    ordering of orders arriving in the same nanosecond, we couple it with a
    sequence number elsewhere. *)
module Timestamp : sig
  type t [@@deriving compare, equal, sexp, hash, bin_io]

  include Comparable.S with type t := t

  val of_int : int -> t
  val to_int : t -> int
  val zero : t
  val to_string : t -> string
end = struct
  module T = struct
    type t = int [@@deriving compare, equal, sexp, hash, bin_io]
  end

  include T
  include Comparable.Make (T)

  let of_int x = x
  let to_int x = x
  let zero = 0
  let to_string = Int.to_string
end
