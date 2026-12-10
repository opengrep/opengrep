(* The open is written after the binding of the module and hides it. *)
let system x = print_endline x

open Unix

(* MATCH: *)
let () = ignore (system "rm")
