(* This file is mostly deprecated. You should use osemgrep text output instead *)

(* this can also display metavars and taint traces. The matches are
 * printed in their order. The lines of the matches and of the steps of
 * their taint traces are cut out of their files before the printing, each
 * file read once. *)
val print_matches :
  < Cap.stdout > -> Semgrep_output_v1_j.core_match list -> unit

(* used also in Metavar_replacement.ml *)
val join_with_space_if_needed : string list -> string
