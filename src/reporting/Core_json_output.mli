module Out = Semgrep_output_v1_j

val core_output_of_matches_and_errors :
  ?inline:bool ->
  ?interfile_dedup_by:Core_match.interfile_dedup_by ->
  Core_result.t ->
  Out.core_output

(* Can return an Error when we get a NoTokenLocation exn when
 * trying to get the range of a match or metavar, and when the range of a
 * step of the dataflow trace of a match is not in its file. The results are
 * in the order of the matches. The contents of the steps of their dataflow
 * traces are cut out of their files before the matches are converted, each
 * file read once, in the order of the steps.
 *)
val matches_to_matches :
  ?inline:bool ->
  Core_result.processed_match list ->
  (Out.core_match, Core_error.t) result list


(* now used also in osemgrep *)
val error_to_error : Core_error.t -> Out.core_error
val dedup_and_sort :
  interfile_dedup_by:Core_match.interfile_dedup_by ->
  Core_match.rule_id_options Rule_ID.Map.t -> Out.core_match list -> Out.core_match list

(* For unit testing *)
type key [@@deriving show]

val test_core_unique_key : Out.core_match -> key
