(*
   Shared flags across the different Semgrep commands and utilities to help
   with command-line parsing and handling (relies on the cmdliner library)

   The o_ below stands for option (as in command-line argument option).
*)

type conf = {
  (* mix of --debug, --quiet, --verbose *)
  logging_level : Logs.level option;
  profile : bool;
  (* --develop *)
  maturity : Maturity.t;
  (* the flags inherited from Semgrep that opengrep accepts but does not
   * support and warns about, as given on the command line *)
  unsupported_flags : string list;
}
[@@deriving show]

(* handles logging arguments (--quiet/--verbose/--debug) *)
val o_logging : Logs.level option Cmdliner.Term.t

(* for --force-color/--no-force-color and $SEMGREP_FORCE_COLOR;
 * [default] is the force_color of the caller's default output
 * configuration *)
val o_force_color : default:bool -> bool Cmdliner.Term.t

(* small wrapper around Logs_helper.setup_logging and Logging_helpers.setup;
 * [pp_message] is that of Logs_.setup, from the skin of the report. The
 * level is that of the conf; once logging is set up, it logs one warning per
 * flag of the conf's [unsupported_flags]. *)
val setup_logging :
  force_color:bool ->
  pp_message:(Logs.level -> string Fmt.t) option ->
  conf ->
  unit

(* for --profile *)
val o_profile : bool Cmdliner.Term.t

(* for --opengrep-ignore-pattern, shared by 'scan', 'ci' and 'test' *)
val o_opengrep_ignore_pattern : string option Cmdliner.Term.t

(* for --enable-interfile, shared by 'scan', 'ci' and 'test' *)
val o_enable_interfile : bool Cmdliner.Term.t

(* for --taint-intrafile, shared by 'scan', 'ci' and 'test' *)
val o_taint_intrafile : bool Cmdliner.Term.t

(* for --disable-intrafile, shared by 'scan', 'ci' and 'test' *)
val o_disable_intrafile : bool Cmdliner.Term.t

(* for --interfile-depth, shared by 'scan', 'ci' and 'test' *)
val o_interfile_depth : int option Cmdliner.Term.t

(* for --no-taint-liveness, shared by 'scan', 'ci' and 'test' *)
val o_no_taint_liveness : bool Cmdliner.Term.t

(* --lang-ext "LANG:.ext,...", shared by 'scan', 'ci' and 'test'; already
   parsed and validated by the option's cmdliner converter into per-language
   extension lists; a malformed or unknown entry stops the command. *)
val o_lang_ext : Lang.extra_exts Cmdliner.Term.t

(* gather all the common flags under one term; [unsupported_flags] are the
 * long names of the subcommand's own flags inherited from Semgrep that
 * opengrep does not support, accepted, left out of the help and warned
 * about by setup_logging. --experimental is accepted and left out of the
 * help too, without a warning. *)
val o_common : unsupported_flags:string list -> conf Cmdliner.Term.t

(* the exit codes a subcommand can return, to document in its man page;
   pass them to Cmdliner.Cmd.info ~exits, otherwise cmdliner documents its
   own defaults *)
val exits_scan : Cmdliner.Cmd.Exit.info list
val exits_ci : Cmdliner.Cmd.Exit.info list
val exits_test : Cmdliner.Cmd.Exit.info list
val exits_validate : Cmdliner.Cmd.Exit.info list
val exits_show : Cmdliner.Cmd.Exit.info list
val exits_lsp : Cmdliner.Cmd.Exit.info list
val exits_install_ci : Cmdliner.Cmd.Exit.info list
val help_page_bottom : Cmdliner.Manpage.block list

(* small wrapper around Cmdliner.Cmd.eval_value *)
val eval_value : argv:string array -> 'a Cmdliner.Cmd.t -> 'a
