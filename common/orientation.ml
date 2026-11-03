type t =
  | Callers
  | Callees
[@@deriving sexp, equal ~localize]

let flip = function
  | Callers -> Callees
  | Callees -> Callers
;;
