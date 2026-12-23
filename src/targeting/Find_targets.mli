(*
   Find target files suitable to be analyzed by semgrep,
   regardless of rules or languages.
 *)

type project_root = Filesystem of Rfpath.t [@@deriving show]

(*
   Abstract type designed for quickly determining whether a path is in the
   set of explicit targets. An explicit target is a target file passed directly
   on the command line.
*)
module Explicit_targets : sig
  type t

  val empty : t
  val of_list : Fpath.t list -> t
  val to_list : t -> Fpath.t list

  (* Fast O(1) operation *)
  val mem : t -> Fpath.t -> bool
  val pp : Format.formatter -> t -> unit
end

(* What a differential scan diffs against. The constructors record what the
 * producer knows about the ref:
 * - Merge_base_of: any git rev; Diff_scan first computes
 *   merge-base(HEAD, rev). This is 'opengrep scan --baseline-commit'.
 * - Commit: a resolved commit that already is the wanted base, diffed
 *   against directly. 'opengrep ci' produces these from its CI-provider
 *   merge-base machinery (python: BaselineHandler is_mergebase).
 * - Rev: a symbolic rev used directly as the base, no merge-base
 *   computation. 'opengrep ci --baseline-commit main' is this.
 *)
type baseline_ref =
  | Merge_base_of of string
  | Commit of Digestif.SHA1.t
  | Rev of string
[@@deriving show]

type conf = {
  (* global exclude list, passed via semgrep --exclude (a glob) *)
  exclude : string list;
  (* global include list, passed via semgrep --include (a glob)
   * Those are flags copied from grep (and ripgrep).
   *)
  include_ : string list option;
  apply_includes_excludes_to_file_targets: bool;
  max_target_bytes : int;
  (* Whether git leaves out the untracked files that its ignore rules
     ('.gitignore' files and Git's other sources of ignore patterns)
     exclude when it lists the files of a git project. *)
  respect_gitignore : bool;
  (* Whether to respect or ignore the '.semgrepignore' files found
     in the project. *)
  respect_semgrepignore_files : bool;
  (* Built-in semgrepignore patterns applied on top of project '.semgrepignore'
     files.  [Semgrep_scan_legacy] (the default) excludes common test-paths,
     package-manager folders, etc.; [Empty] opts out (e.g. for the projidx
     file discovery, which wants raw targeting). *)
  default_semgrepignore_patterns : Semgrepignore.default_semgrepignore_patterns;
  (* Custom semgrepignore filename to use instead of '.semgrepignore' *)
  semgrepignore_filename : string option;
  (* Language-specific filtering: CLI option '--scan-unknown-extensions'
     allows explicit targets (files on the command line) to bypass
     normal language detection.
     This forces all target files passed explicitly on the
     command line to be analyzed any analyzer specified in rules (--config) or
     command-line patterns (-e/-f):

       semgrep scan --scan-unknown-extensions dockerfiles/*

     Target files discovered by scanning folders are not affected by
     this option.
  *)
  always_select_explicit_targets : bool;
  (* Paths to target files specified directly on the command-line.
     For the purpose of --scan-unknown-extensions, this
     could also be stored as a bool alongside each target file.
     It's a hash table for fast access.
  *)
  explicit_targets : Explicit_targets.t;
  (* Extra extensions that make a file a target of a language, beyond the
     language's own extensions, as set by '--lang-ext'. *)
  lang_extra_exts : (Lang.t * string list) list;
  (* osemgrep-only: option (see Git_project.ml and the force_root parameter) *)
  force_project_root : project_root option;
  (* force the project to not use git or other VCS to list files.
     The special folders '.git', '.hg', etc. may still be used to guess the
     project root. To impose the project root as well, set
     'force_project_root = true'. *)
  force_novcs_project : bool;
  (* osemgrep-only: exclude scanning large files based on
      max_target_bytes, default true *)
  exclude_minified_files : bool;
  (* TODO: not used for now *)
  baseline_commit : baseline_ref option;
}
[@@deriving show]

val default_conf : conf

type 'a targets = {
  selected : 'a list;
  skipped : Semgrep_output_v1_t.skipped_target list;
  git_repo : bool;
  roots : Scanning_root.directory list
}

(* Entry point used by osemgrep.

   Take a set of scanning roots which are files or folders (directories) and
   expand them into the set of files that could be targets for some
   rules. Return a list of deduplicated paths to regular files.

   If a scanning root is a symbolic link, it is dereferenced recursively
   until it results in a regular file or a directory. However, we
   don't follow symbolic links discovered when listing directories.

   The order of the files isn't guaranteed to be anything special
   at the moment but we could obey some ordering if it makes sense to do it
   here.

   This may raise Unix.Unix_error if the scanning root does not exist.
*)
val get_targets :
  conf ->
  Scanning_root.t list ->
  Fppath.t targets

(* Same as get_targets but drop the ppath (path within the project) *)
val get_target_fpaths :
  conf ->
  Scanning_root.t list ->
  Fpath.t targets

(* Like [get_target_fpaths] but also returns the absolute project root
   for each target, threaded from the scanning root discovery phase. *)
val get_target_fpaths_with_project_roots :
  conf ->
  Scanning_root.t list ->
  Target_and_root.t targets

(* internals used also in Find_targets_old.ml *)
val get_reason_for_exclusion :
  Gitignore.selection_event list -> Semgrep_output_v1_t.skip_reason
