(* The language label of a path in the --time per-language summary: its
 * built-in language if it has one, else a language whose extension was added
 * with --lang-ext (matched as in targeting, by the file-name suffix), else
 * "generic". Exposed for testing. *)
val lang_of_path :
  extra_exts:Lang.extra_exts -> Fpath.t -> string

(* The --time summary of the text output, from the "time" field of the
 * output and its errors. *)
val pp_time_summary :
  lang_extra_exts:Lang.extra_exts ->
  Format.formatter ->
  Semgrep_output_v1_t.profile ->
  Semgrep_output_v1_t.cli_error list ->
  unit
