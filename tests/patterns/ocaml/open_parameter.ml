open A.B

let unbound () =
  (* ERROR: *)
  use helper

(* The parameter shadows the opened module. *)
let shadowed helper =
  use helper
