(* this type is used both for Skipped_report.ml and Summary_report.ml *)
type skipped_targets_grouped = {
  (* targets skipped because of file targeting semantic *)
  ignored : Semgrep_output_v1_t.skipped_target list;
  size : Semgrep_output_v1_t.skipped_target list;
  include_ : Semgrep_output_v1_t.skipped_target list;
  exclude : Semgrep_output_v1_t.skipped_target list;
  always : Semgrep_output_v1_t.skipped_target list;
  permissions : Semgrep_output_v1_t.skipped_target list;
  other : Semgrep_output_v1_t.skipped_target list;
  (* targets skipped because there was parsing/matching
   * errors while running the engine on it
   * (see errors_skipped())
   *)
  errors : Semgrep_output_v1_t.skipped_target list;
}

(* the text that replaces a list cut short by --max-log-list-entries *)
val too_much_data : string

(* one entry per error on a scan target; an error raised while a rule is
   loaded points at the rule file, which no scan analysed, and is left out *)
val errors_to_skipped :
  Semgrep_output_v1_t.core_error list -> Semgrep_output_v1_t.skipped_target list

(* the files of the errors group, sorted, each with the ids of the rules
   that failed on it *)
val group_errors_by_file :
  Semgrep_output_v1_t.skipped_target list -> (Fpath.t * Rule_ID.t list) list

(* the entries on directories, on files some rule of these languages would
   scan, and on the files that failed while being scanned *)
val for_languages :
  extra_exts:(Lang.t * string list) list ->
  Xlang.t list ->
  Semgrep_output_v1_t.skipped_target list ->
  Semgrep_output_v1_t.skipped_target list

val group_skipped :
  Semgrep_output_v1_t.skipped_target list -> skipped_targets_grouped

val pp_skipped :
  too_many_entries:int ->
  Format.formatter ->
  bool * Maturity.t * int * skipped_targets_grouped ->
  unit
