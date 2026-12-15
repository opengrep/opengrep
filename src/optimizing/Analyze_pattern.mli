module MvarSet = Common2.StringSet

type mvars = MvarSet.t

(* A string that a pattern requires. The matcher compares a
   [String_of_require] with the constant value of the argument of a
   `require`, which the source code need not contain. *)
type word = Text of string | String_of_require of string

val string_of_word : word -> string
val extract_specific_strings : ?lang:Lang.t -> Pattern.t -> string list

(*
   Extract strings and metavariables that occur in the source code.
*)
val extract_strings_and_mvars :
  ?lang:Lang.t -> Pattern.t -> word list * Metavariable.mvar list

(*
   Extract metavariables that occur in an "id position" so that, if we
   encounter a `metavariable-regex` operator on any of those metavariables,
   we can use the corresponding `regex` for pre-filtering.
*)
val extract_mvars_in_id_position : ?lang:Lang.t -> Pattern.t -> mvars

(*
   Extract metavariables that are the content of a string literal. Such a
   metavariable can be bound to a string that the matcher computes.
*)
val extract_mvars_in_string_position : Pattern.t -> mvars
