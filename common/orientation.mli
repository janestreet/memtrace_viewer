type t =
  | Callers
  | Callees
[@@deriving sexp, equal ~localize]

val flip : t -> t
