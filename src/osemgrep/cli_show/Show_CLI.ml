open Common
module Arg = Cmdliner.Arg
module Term = Cmdliner.Term
module Cmd = Cmdliner.Cmd

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(*
   'semgrep show' command-line arguments processing.
*)

(*****************************************************************************)
(* Types and constants *)
(*****************************************************************************)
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

(* coupling: if you add a command you probably need to modify [combine]
 * below and also the doc in [man] further below
 *)
and show_kind =
  | Version
  (* 'semgrep show supported-languages'
   * accessible also as `semgrep scan --show-supported-languages
   *)
  | SupportedLanguages
  (* 'semgrep show dump-pattern'
   * accessible also as 'semgrep scan --dump-ast -e <pattern>'
   * alt: we could accept XLang.t to dump extended patterns *)
  | DumpPattern of string * Lang.t
  (* 'semgrep show dump-ast
   * accessible also as 'semgrep scan --lang <lang> --dump-ast <target>
   * alt: we could accept multiple Files via multiple target_roots *)
  | DumpCST of Fpath.t * Lang.t
  | DumpAST of Fpath.t * Lang.t
  | DumpIL  of Fpath.t * Lang.t
  | DumpILPP of Fpath.t * Lang.t
  | DumpConfig of Rules_config.config_string
  | DumpRule of Fpath.t
  | DumpRuleV2 of Fpath.t
  | DumpPatternsOfRule of Fpath.t
  (* 'semgrep show dump-intrafile-graph' *)
  | DumpIntrafileGraph of Fpath.t * Lang.t * graph_dump
  (* 'semgrep show dump-taint-signatures' *)
  | DumpTaintSignatures of Fpath.t * Fpath.t (* rule_file * target_file *)
  (* 'semgrep show dump-interfile-graph' *)
  | DumpInterfileGraph of Fpath.t * Lang.t * graph_dump (* project root *)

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

(*************************************************************************)
(* Command-line flags *)
(*************************************************************************)

(* ------------------------------------------------------------------ *)
(* Flags *)
(* ------------------------------------------------------------------ *)

let o_json : bool Term.t =
  let info = Arg.info [ "json" ] ~doc:{|Output results in JSON format.|} in
  Arg.value (Arg.flag info)

let o_html : bool Term.t =
  let info = Arg.info [ "html" ] ~doc:{|Output results as an HTML page.|} in
  Arg.value (Arg.flag info)

let o_format : Graph_export.format option Term.t =
  let info =
    Arg.info [ "format" ] ~docv:"FORMAT"
      ~doc:
        (spf
           {|Format of dump-intrafile-graph and dump-interfile-graph: one of %s.
Without it, dump-interfile-graph prints its text dump and
dump-intrafile-graph the dot export.|}
           (String.concat ", " (List.map fst Graph_export.formats)))
  in
  Arg.value (Arg.opt (Arg.some (Arg.enum Graph_export.formats)) None info)

let o_output : Fpath.t option Term.t =
  let info =
    Arg.info [ "o"; "output" ] ~docv:"PATH"
      ~doc:
        {|File to write a graph dump to, instead of the standard output; a
directory for the csv format, which writes nodes.csv and edges.csv.|}
  in
  let path =
    Arg.conv'
      ( (fun (s : string) ->
          Result.map_error (fun (`Msg (msg : string)) -> msg) (Fpath.of_string s)),
        Fpath.pp )
  in
  Arg.value (Arg.opt (Arg.some path) None info)

let o_include : string list Term.t =
  let info =
    Arg.info [ "include" ] ~docv:"PATH"
      ~doc:
        {|Index only the files under this path of the project root, relative
to the root or absolute (dump-interfile-graph; repeatable).|}
  in
  Arg.value (Arg.opt_all Arg.string [] info)

let o_exclude : string list Term.t =
  let info =
    Arg.info [ "exclude" ] ~docv:"PATH"
      ~doc:
        {|Do not index the files under this path of the project root, relative
to the root or absolute (dump-interfile-graph; repeatable).|}
  in
  Arg.value (Arg.opt_all Arg.string [] info)

 (* ------------------------------------------------------------------ *)
(* Positional arguments *)
(* ------------------------------------------------------------------ *)
let o_args : string list Term.t =
  let info =
    Arg.info [] ~docv:"STRINGS"
      ~doc:{|Commands used to show internal information.|}
  in
  Arg.value (Arg.pos_all Arg.string [] info)

(*************************************************************************)
(* Command-line parsing: turn argv into conf *)
(*************************************************************************)
let cmdline_term : conf Term.t =
  (* !The parameters must be in alphabetic orders to match the order
   * of the corresponding '$ o_xx $' further below! *)
  let combine (args : string list) (common : CLI_common.conf)
      (excludes : string list) (format : Graph_export.format option)
      (html : bool) (includes : string list) (json : bool)
      (output : Fpath.t option) =
    let graph_dump : graph_dump = { format; output; includes; excludes } in
    let show_kind =
      (* coupling: if you add a command here, update also the man page
       * further below
       *)
      match args with
      | [ "version" ] -> Version
      | [ "dump-config"; config_str ] -> DumpConfig config_str
      | [ "dump-rule"; file ] -> DumpRule (Fpath.v file)
      | [ "dump-rule-v2"; file ] -> DumpRuleV2 (Fpath.v file)
      | [ "dump-patterns-of-rule"; file ] -> DumpPatternsOfRule (Fpath.v file)
      | [ "dump-cst"; file ] ->
          let path = Fpath.v file in
          let lang = Lang.lang_of_filename_exn path in
          DumpCST (path, lang)
      | [ "dump-cst"; lang_str; file ] ->
          let lang = Lang.of_string lang_str in
          DumpCST (Fpath.v file, lang)
      | [ "dump-ast"; file ] ->
          let path = Fpath.v file in
          let lang = Lang.lang_of_filename_exn path in
          DumpAST (path, lang)
      | [ "dump-ast"; lang_str; file ] ->
          let lang = Lang.of_string lang_str in
          DumpAST (Fpath.v file, lang)
      | [ "dump-il"; file ] ->
          let path = Fpath.v file in
          let lang = Lang.lang_of_filename_exn path in
          DumpIL (path, lang)
      | [ "dump-il"; lang_str; file ] ->
          let lang = Lang.of_string lang_str in
          DumpIL (Fpath.v file, lang)
      | [ "dump-il-pp"; file ] ->
          let path = Fpath.v file in
          let lang = Lang.lang_of_filename_exn path in
          DumpILPP (path, lang)
      | [ "dump-il-pp"; lang_str; file ] ->
          let lang = Lang.of_string lang_str in
          DumpILPP (Fpath.v file, lang)
      | [ "dump-pattern"; lang_str; pattern ] ->
          let lang = Lang.of_string lang_str in
          DumpPattern (pattern, lang)
      | [ "dump-intrafile-graph"; file ] ->
          let path = Fpath.v file in
          let lang = Lang.lang_of_filename_exn path in
          DumpIntrafileGraph (path, lang, graph_dump)
      | [ "dump-intrafile-graph"; lang_str; file ] ->
          let lang = Lang.of_string lang_str in
          DumpIntrafileGraph (Fpath.v file, lang, graph_dump)
      | [ "dump-taint-signatures"; rule_file; target_file ] ->
          DumpTaintSignatures (Fpath.v rule_file, Fpath.v target_file)
      | [ "dump-interfile-graph"; lang_str; file ] ->
          let lang = Lang.of_string lang_str in
          DumpInterfileGraph (Fpath.v file, lang, graph_dump)
      | [ "supported-languages" ] -> SupportedLanguages
      | [] ->
          Error.abort
            (spf
               "'opengrep show' expects a subcommand. Try 'opengrep show --help'.")
      | _ :: _ ->
          Error.abort
            (spf "show command not supported: %s" (String.concat " " args))
    in
    (match show_kind with
     | DumpIntrafileGraph _ | DumpInterfileGraph _ -> ()
     | _ ->
         if
           Option.is_some format || Option.is_some output
           || not (List.is_empty includes && List.is_empty excludes)
         then
           Error.abort
             "--format, --output, --include and --exclude apply to \
              dump-intrafile-graph and dump-interfile-graph only");
    { show_kind; json; html; common }
  in

  Term.(
    const combine $ o_args
    $ CLI_common.o_common ~unsupported_flags:[]
    $ o_exclude $ o_format $ o_html $ o_include $ o_json $ o_output)

let doc = "Show various types of information"

let man : Cmdliner.Manpage.block list =
  [
    `S Cmdliner.Manpage.s_description;
    `P "Display various types of information";
    `P "Here are the different subcommands";
    (* the sub(sub)commands *)
    `Pre "opengrep show version";
    `P "Print the Opengrep version";
    `Pre "opengrep show supported-languages";
    (* coupling: Scan_CLI.o_show_supported_languages help *)
    `P "Print a list of languages that are currently supported by Opengrep.";
    `Pre "opengrep show dump-config <STRING>";
    `P "Dump the internal representation of the result of --config=<STRING>";
    `Pre "opengrep show dump-rule <FILE>";
    `P "Dump the internal representation of a rule";
    `Pre "opengrep show dump-rule-v2 <FILE>";
    `P "Dump the internal representation of a rule using the new (v2) syntax";
    `Pre "opengrep show dump-patterns-of-rule <FILE>";
    `P "Dump the internal representation of all patterns found in a rule";
    `Pre "opengrep show dump-ast [<LANG>] <FILE>";
    `P
      "Dump the abstract syntax tree of the file (with some names/types \
       resolved)";
    `Pre "opengrep show dump-il [<LANG>] <FILE>";
    `P "Dump the internal representation of the file";
    `Pre "opengrep show dump-il-pp [<LANG>] <FILE>";
    `P "Dump the IL of the file in C-like syntax (human-readable pretty-print)";
    `Pre "opengrep show dump-cst [<LANG>] <FILE>";
    `P "Dump the concrete syntax tree of the file (tree sitter only)";
    `Pre "opengrep show dump-pattern <LANG> <STRING>";
    `P "Dump the abstract syntax tree of the pattern string";
    `Pre "opengrep show dump-intrafile-graph [<LANG>] <FILE> [--format <FORMAT>] [--output <PATH>]";
    `P "Dump the intrafile call graph, in DOT format or in --format";
    `Pre "opengrep show dump-interfile-graph <LANG> <PROJECT_ROOT> [--format <FORMAT>] [--output <PATH>] [--include <PATH>]... [--exclude <PATH>]...";
    `P "Dump the interfile call graph built from the project root, as text or in --format";
    `P "The formats are dot (Graphviz), graphml, networkx (node-link JSON) \
        and csv. Each node is a function with its name, file, \
        line, column and byte offset; a call edge goes from caller to callee \
        with its call site, and a dispatch edge from a method to an \
        implementation of it. The interfile \
        export also carries modules, classes, external modules and unresolved \
        callees, with contains, inherits, imports and unresolved_call edges.";
    `Pre "opengrep show dump-taint-signatures <RULE_FILE> <TARGET_FILE>";
    `P "Dump taint signatures for all functions in target file using the taint rule";
  ]
  @ CLI_common.help_page_bottom

let cmdline_info : Cmd.info = Cmd.info "opengrep show" ~doc ~man ~exits:CLI_common.exits_show

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)

let parse_argv (argv : string array) : conf =
  let cmd : conf Cmd.t = Cmd.v cmdline_info cmdline_term in
  CLI_common.eval_value ~argv cmd
