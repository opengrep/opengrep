include module type of Int64

type t = Int64.t [@@deriving hash, show, eq, sexp]

val power : int64 -> int64 -> int64

(* The integer that [s] is in decimal: an optional sign and decimal digits,
   in the range of int64. Unlike [of_string_opt], no other base, no '_'. *)
val of_decimal_string_opt : string -> int64 option

(* This module exists to be opened locally, so that normal arithmetic
   operations on 64-bit integers can be used with familiar operators.
*)

val ( + ) : int64 -> int64 -> int64
val ( - ) : int64 -> int64 -> int64
val ( * ) : int64 -> int64 -> int64
val ( / ) : int64 -> int64 -> int64
val ( mod ) : int64 -> int64 -> int64
val ( asr ) : int64 -> int -> int64
val ( lsl ) : int64 -> int -> int64
val ( lor ) : int64 -> int64 -> int64
val ( land ) : int64 -> int64 -> int64
val ( lxor ) : int64 -> int64 -> int64
val ( =|= ) : int64 -> int64 -> bool
val ( > ) : int64 -> int64 -> bool
val ( < ) : int64 -> int64 -> bool
val ( >= ) : int64 -> int64 -> bool
val ( <= ) : int64 -> int64 -> bool
