(*
   'semgrep test' command-line parsing.
*)

(* The result of parsing a 'semgrep test' command. This is also used in
 * Scan_CLI.ml to transform legacy commands such as 'semgrep scan --tests <dir>'
 * into the new 'semgrep test <dir>'
 *)
type conf = {
  target : target_kind;
  json : bool;
  (* --force-color, which wins over $NO_COLOR like it does for a scan *)
  force_color : bool;
  (* --lang-ext: extra target extensions per language, as for a scan *)
  lang_extra_exts : Lang.extra_exts;
  optimizations : bool;
  strict : bool;
  (* Whether to emit "matching diagnosis", which analyzes failing
     test annotation cases and matching explanations to determine
     why a rule did or did not match.
  *)
  matching_diagnosis : bool;
  taint_intrafile : bool;
  disable_intrafile : bool;
  enable_interfile : bool;
  taint_interfile_depth : int option;
  (* false with --no-taint-liveness *)
  taint_liveness : bool;
  (* the ignore annotations of a scan apply to a test run too *)
  opengrep_ignore_pattern : string option;
  (* None when the flag was not given, in which case the engine defaults
     apply, and those set no limit
  *)
  timeout : float option;
  timeout_threshold : int option;
  max_memory_mb : int option;
  common : CLI_common.conf;
}

and target_kind =
  | Dir of Fpath.t * Rules_config.config_string option (* optional --config *)
  | Files of Fpath.t list * Rules_config.config_string (* mandatory --config *)
[@@deriving show]

(*
   Usage: parse_argv [| "semgrep-test"; <args> |]

   Turn argv into a conf structure.

   This function may raise an exn in case of an error parsing argv
   but this should be caught by CLI.safe_run.
*)
val parse_argv : string array -> conf

(* the flags of 'opengrep test' that opengrep does not support, see
   CLI_common.o_common; used also in cli_scan for --test *)
val unsupported_flags : string list

val target_kind_of_roots_and_config :
  Fpath.t list -> Rules_config.config_string list -> target_kind
