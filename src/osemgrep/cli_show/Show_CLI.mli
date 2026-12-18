(*
   'semgrep show' command-line parsing.
*)

(*
   The result of parsing a 'semgrep show' command.
   This is also used in Scan_CLI.ml to transform legacy
   commands such as 'semgrep scan --show-supported-languages' into the
   new 'semgrep show supported-languages'
*)
type conf = {
  common : CLI_common.conf;
  (* mix of --dump-ast/--dump-rule/... *)
  show_kind : show_kind;
  json : bool;
  html : bool;
}

and show_kind =
  | Version
  | SupportedLanguages
  (* dumpers *)
  | DumpPattern of string * Lang.t
  | DumpCST of Fpath.t * Lang.t
  | DumpAST of Fpath.t * Lang.t
  | DumpIL  of Fpath.t * Lang.t
  | DumpILPP of Fpath.t * Lang.t
  | DumpConfig of Rules_config.config_string
  | DumpRule of Fpath.t
  | DumpRuleV2 of Fpath.t
  | DumpPatternsOfRule of Fpath.t
  | DumpIntrafileGraph of Fpath.t * Lang.t * graph_dump
  | DumpTaintSignatures of Fpath.t * Fpath.t
  | DumpInterfileGraph of Fpath.t * Lang.t * graph_dump

(* --format and --output of the graph dumps: without [format],
   dump-interfile-graph prints its text dump and dump-intrafile-graph the
   dot export *)
and graph_dump = {
  format : Graph_export.format option;
  output : Fpath.t option;
  (* the files of the project that dump-interfile-graph indexes *)
  includes : string list;
  excludes : string list;
}
[@@deriving show]

(*
   Usage: parse_argv [| "semgrep-show"; <args> |]

   Turn argv into a conf structure.

   This function may raise an exn in case of an error parsing argv
   but this should be caught by CLI.safe_run.
*)
val parse_argv : string array -> conf
