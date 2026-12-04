(* Martin Jambon, Yoann Padioleau
 *
 * Copyright (C) 2023 Semgrep Inc.
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Lesser General Public License
 * version 2.1 as published by the Free Software Foundation, with the
 * special exception on linking described in file LICENSE.
 *
 * This library is distributed in the hope that it will be useful, but
 * WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the file
 * LICENSE for more details.
 *)
module Http_helpers_ = Http_helpers
module Env = Semgrep_envvars

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(*
   (O)Semgrep command-line entry point.

   This module determines the subcommand invoked on the command line
   and has another module handle it as if it was an independent command.
   Exceptions are caught and turned into an appropriate exit code,
   with --debug adding their backtrace to the log.

   alt: we don't use Cmdliner to dispatch subcommands because it's too
   complicated and anyway we want full control on the main help message.

   Translated from cli.py and commands/wrapper.py and parts of metrics.py
*)

(*****************************************************************************)
(* Types and constants *)
(*****************************************************************************)

type caps =
  < Cap.stdout
  ; Cap.network
  ; Cap.exec
  ; Cap.random
  ; Cap.signal
  ; Cap.tmp
  ; Cap.chdir
  ; Cap.fork
  ; Cap.time_limit
  ; Cap.memory_limit >

let default_subcommand = "scan"

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

(* Placeholder for adaptation of pysemgrep state.terminal.init_for_cli() *)
(* TOPORT:
     1. GITHUB_ACTIONS specific output requirements
   NO_COLOR / SEMGREP_FORCE_NO_COLOR are handled in CLI_common.setup_logging.
*)
(* let init_for_cli () : unit =
   ()
*)

(*****************************************************************************)
(* Subcommands dispatch *)
(*****************************************************************************)

(* This is used to determine if we should fall back to assuming 'scan'.
 * coupling: if you modify the set of subcommands, you probably need to
 * update Help.ml messages.
 *)
let known_subcommands =
  [
    "ci";
    "lsp";
    "scan";
    (* osemgrep-only *)
    "show";
    "test";
    "validate";
  ]

(* Global flags that main below detects on the whole argv and that may
 * legitimately precede the subcommand. *)
let global_flags = [ "--experimental"; "--debug"; "--profile" ]

let dispatch_subcommand (caps : caps) (argv : string array) =
  match Array.to_list argv with
  (* impossible because argv[0] contains the program name *)
  | [] -> assert false
  (* new: without any argument, we default to the help message now that
   * we removed support for the .semgrep.yml implicit config in pysemgrep.
   *)
  | [ _ ]
  | [ _; "--experimental" ] ->
      Help.print_help caps#stdout;
      Migration.abort_if_use_of_legacy_dot_semgrep_yml ();
      Exit_code.ok ~__LOC__
  | [ _; ("-h" | "--help") ]
  (* ugly: this --experimental management here is a bit ugly, to allow the
   * different combination.
   * alt: remove --experimental from argv, but it's useful to pass it down
   * to the subcommands too.
   *)
  | [ _; ("-h" | "--help"); "--experimental" ]
  | [ _; "--experimental"; ("-h" | "--help") ] ->
      Help.print_semgrep_dashdash_help caps#stdout;
      Exit_code.ok ~__LOC__
  | argv0 :: args ->
      (* the subcommand may be preceded by global flags, e.g.
       * 'opengrep --experimental ci' *)
      let leading_flags, rest =
        let rec split acc = function
          | arg :: tl when List.mem arg global_flags -> split (arg :: acc) tl
          | tl -> (List.rev acc, tl)
        in
        split [] args
      in
      let subcmd, subcmd_args =
        match rest with
        | arg1 :: other_args when List.mem arg1 known_subcommands ->
            (arg1, leading_flags @ other_args)
        | _else_ ->
            (* No valid subcommand was found.
               Assume the 'scan' subcommand was omitted and insert it. *)
            (default_subcommand, args)
      in
      let subcmd_argv =
        let subcmd_argv0 = argv0 ^ "-" ^ subcmd in
        subcmd_argv0 :: subcmd_args |> Array.of_list
      in
      (* coupling: with known_subcommands if you add an entry below.
       * coupling: with Help.ml if you add an entry below.
       *)
      match subcmd with
      | "scan" -> Scan_subcommand.main caps subcmd_argv
      | "ci" -> Ci_subcommand.main caps subcmd_argv
      | "lsp" -> Lsp_subcommand.main caps subcmd_argv
      (* | "logout" ->
             Logout_subcommand.main (caps :> < Cap.stdout >) subcmd_argv *)
      | "show" -> Show_subcommand.main caps subcmd_argv
      | "test" -> Test_subcommand.main caps subcmd_argv
      | "validate" -> Validate_subcommand.main caps subcmd_argv
      | _ ->
          (* this should never happen because we default to 'scan',
           * but better to be safe than sorry.
           *)
          Error.abort (Printf.sprintf "unknown opengrep command: %s" subcmd)
[@@profiling]

(*****************************************************************************)
(* Error management *)
(*****************************************************************************)

(* Wrapper that catches exceptions and turns them into an exit code
 * TOPORT? "Enforces that exit code 1 is only for findings"
 *
 * --debug is the run a user is asked for when reporting a problem, so it
 * must not change the message or the exit code: the backtrace is logged in
 * addition to the normal handling, not instead of it.
 *)
let safe_run f : Exit_code.t =
  (* only shown with --debug, which sets the Debug log level *)
  let log_backtrace () : unit =
    Logs.debug (fun m -> m "%s" (Printexc.get_backtrace ()))
  in
  try f () with
  (* say nothing and return the conventional code for a closed pipe *)
  | exn when Error.is_broken_pipe exn ->
      Error.silence_std_formatter ();
      Exit_code.broken_pipe ~__LOC__
  | Error.Semgrep_error (s, opt_exit_code) -> (
      Logs.err (fun m -> m "%s" s);
      log_backtrace ();
      match opt_exit_code with
      | None -> Exit_code.fatal ~__LOC__
      | Some code -> code)
  | Error.Exit_code code -> code
  (* a failed git command is already explained by Git_wrapper's own
   * warning; no backtrace needed *)
  | Git_wrapper.Error msg ->
      Logs.err (fun m -> m "%s" msg);
      log_backtrace ();
      Exit_code.fatal ~__LOC__
  (* should never happen, you should prefer Error.Exit to Common.UnixExit
   * but just in case *)
  | Common.UnixExit i ->
      Exit_code.of_int ~__LOC__ ~code:i ~description:"rogue UnixExit"
  (* TOPORT: PLEASE_FILE_ISSUE_TEXT for unexpected exn *)
  | Failure msg ->
      Logs.err (fun m -> m "Error: %s%!" msg);
      log_backtrace ();
      Exit_code.fatal ~__LOC__
  | e ->
      let trace = Printexc.get_backtrace () in
      Logs.err (fun m ->
          m "Error: exception %s\n%s%!" (Printexc.to_string e) trace);
      Exit_code.fatal ~__LOC__

let before_exit ~profile caps : unit =
  (* alt: could be done in Main.ml instead, just before the call to exit() *)
  !Hooks.exit |> List.iter (fun f -> f ());
  (* mostly a copy of Profiling.main_boilerplate finalize code *)
  if profile then Profiling.log_diagnostics_and_gc_stats ();
  (* alt: could use Logs.debug, but --profile would require then --debug *)
  CapTmp.erase_temp_files caps#tmp;
  ()

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)

(* Called from ../../main/Main.ml. main() mostly does some preliminary logging,
 * profiling, debugging, and metrics initializations before calling
 * dispatch_subcommand().
 *)
let main (caps : caps) (argv : string array) : Exit_code.t =
  Printexc.record_backtrace true;
  let profile = Array.mem "--profile" argv in

  (* LATER: move this function from Core_CLI to here at some point.
   * alt: we could have each module defining exns register exns from the
   * toplevel, but it's better to avoid toplevel inits so we have better
   * control and can better monitor the startup time.
   *)
  Core_CLI.register_exception_printers ();

  (* Some copy-pasted code from Core_CLI.ml *)
  (* SIGXFSZ (file size limit exceeded)
   * ----------------------------------
   * By default this signal will kill the process, which is not good. If we
   * would raise an exception from within the handler, the exception could
   * appear anywhere, which is not good either if you want to recover from it
   * gracefully. So, we ignore it, and that causes the syscalls to fail and
   * we get a `Sys_error` or some other exception. Apparently this is standard
   * behavior under both Linux and MacOS:
   *
   * > The SIGXFSZ signal is sent to the process. If the process is holding or
   * > ignoring SIGXFSZ, continued attempts to increase the size of a file
   * > beyond the limit will fail with errno set to EFBIG.
   *)
  if Sys.unix then CapSys.set_signal caps#signal Sys.sigxfsz Sys.Signal_ignore;

  (* TODO? We used to tune the garbage collector but from profiling
     we found that the effect was small. Meanwhile, the memory
     consumption causes some machines to freeze. We may want to
     tune these parameters in the future/do more testing, but
     for now just turn it off.
     (* if !Flag.gc_tuning && config.max_memory_mb = 0
        then Core_CLI.set_gc ();
     *)
  *)

  (* The precise Logs_.setup() is done in CLI_Common.setup_logging()
   * called from the different Xxx_subcommand.ml
   * because that's when we have a conf object which contains
   * the --quiet/--verbose/--debug options. In the mean time, we still
   * enable some basic logging so you can call logging functions
   * even before we fully parse the command-line arguments.
   * alt: we could analyze [argv] and do it sooner for all subcommands here.
   *)
  Logs_.setup_basic ();
  (* TOADAPT: profile_start := Unix.gettimeofday (); *)
  (* pad poor's man profiler *)
  if profile then Profiling.profile := Profiling.ProfAll;

  Parsing_init.init ();
  let proxy_uri (upper : string) (lower : string) : Uri.t option =
    List.find_map Opengrep_env.getenv_nonempty [ upper; lower ]
    |> Option.map Http_helpers_.proxy_uri
  in
  let https_proxy = proxy_uri "HTTPS_PROXY" "https_proxy" in
  let scheme_proxy =
    List.filter_map
      (fun ((scheme : string), (proxy : Uri.t option)) ->
        Option.map (fun (uri : Uri.t) -> (scheme, uri)) proxy)
      [ ("http", proxy_uri "HTTP_PROXY" "http_proxy"); ("https", https_proxy) ]
  in
  let all_proxy = proxy_uri "ALL_PROXY" "all_proxy" in
  let no_proxy =
    List.find_map Opengrep_env.getenv_nonempty [ "NO_PROXY"; "no_proxy" ]
  in
  (* cohttp tunnels only https destinations, through the https proxy or else
     [all_proxy], and sends the same [proxy_headers] on the CONNECT of every
     tunnel. *)
  let tunnel_proxy : Uri.t option =
    match https_proxy with
    | Some _ -> https_proxy
    | None -> all_proxy
  in
  let proxy_headers = Option.map Http_helpers_.proxy_headers tunnel_proxy in
  let proxy_cache =
    lazy
      (Cohttp_lwt_unix.Connection_proxy.create ~scheme_proxy ?all_proxy
         ?no_proxy ?proxy_headers ())
  in
  Cohttp_lwt_unix.Client.set_cache
    (fun ?headers ?body ?absolute_form (meth : Cohttp.Code.meth) (uri : Uri.t) ->
      Cohttp_lwt_unix.Connection_proxy.call (Lazy.force proxy_cache) ?headers
        ?body ?absolute_form meth uri);
  Http_helpers_.set_client_ref (module Cohttp_lwt_unix.Client);

  (* TOPORT: maybe_set_git_safe_directories() *)
  (* TOADAPT? adapt more of Common.boilerplate? *)

  (* !The main call! dispatching a subcommand *)
  let exit_code = safe_run (fun () -> dispatch_subcommand caps argv) in

  before_exit ~profile (caps :> < Cap.tmp >);
  exit_code
