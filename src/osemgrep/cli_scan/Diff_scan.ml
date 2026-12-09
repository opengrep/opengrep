(* Heejong Lee
 *
 * Copyright (C) 2024 Semgrep Inc.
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
open Common
open Fpath_.Operators
module SS = Set.Make (String)

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* A differential scan is when we run Semgrep two times:
 *  - once on a "baseline" commit (e.g., develop)
 *  - once on a "current" commit (e.g., HEAD)
 * Semgrep then reports only the new findings, that is findings that occur
 * in the current commit but not in the baseline.
 *
 * This helps a lot to migrate gradually to semgrep and to new rules by
 * not having to deal with all the findings that occur in a baseline.
 *
 * history: similar to my 'cmf --only-new-errors' at Facebook :)
 *)

(*****************************************************************************)
(* Types *)
(*****************************************************************************)
type diff_scan_func =
  ?explicit_targets:Find_targets.Explicit_targets.t ->
  ?content_path:(Fpath.t -> Fpath.t) ->
  scanning_roots:Scanning_root.directory list ->
  Target_and_root.t list ->
  Rule.rules ->
  Core_result.result_or_exn

type replay_input = {
  replay_targets : Target_and_root.t list;
  replay_roots : Scanning_root.directory list;
}

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

(* This function removes duplicated matches from the results of the
   head commit scan if they are also present in the results of the
   baseline commit scan. Matches are considered identical if the
   tuples containing the rule ID, file path, and matched code snippet
   are equal. *)
(* The path component is taken relative to the current directory, by the
   same [from_cwd] the targets went through: a match carries the target
   path as given, relative or absolute, through a symlink or not,
   and the two scans must agree on it or a finding could never be
   deduplicated. *)
let extract_sig ~(from_cwd : Fpath.t -> Fpath.t)
    (renamed : (string * string) list option)
    (file_lines : string array Lazy.t) (m : Core_match.t) :
    Core_match.rule_id * string * string list =
  let rule_id = m.rule_id in
  let abs_path = m.path.internal_path_to_content in
  let rel_path = from_cwd abs_path in
  let path =
    !!rel_path |> fun p ->
    Option.bind renamed
      (List_.find_some_opt (fun (before, after) ->
           if String.equal after p then Some before else None))
    |> Option.value ~default:p
  in
  let start_range, end_range = m.range_loc in
  (* TODO: what if we get an exn? *)
  let syntactic_ctx =
    UFile.lines_of_array_exn
      (start_range.pos.line, end_range.pos.line)
      abs_path (Lazy.force file_lines)
  in
  (rule_id, path, syntactic_ctx)

(* The signatures of [matches], in their order, with the lines of each file
   read once. *)
let sigs_of_matches ~(from_cwd : Fpath.t -> Fpath.t)
    (renamed : (string * string) list option)
    (matches : Core_result.processed_match list) :
    ((Core_match.rule_id * string * string list)
    * Core_result.processed_match)
    list =
  matches
  |> UFile.map_with_file_lines
       (fun ({ pm; _ } : Core_result.processed_match) ->
         pm.path.internal_path_to_content)
       (fun (file_lines : string array Lazy.t)
            (match_ : Core_result.processed_match) ->
         (extract_sig ~from_cwd renamed file_lines match_.pm, match_))

(* [baseline_sigs] must have been built inside the worktree that produced the
   baseline matches: reading a match's lines needs its file, and an interfile
   match's path is absolute into that worktree, which is gone by the time we
   get here. *)
let remove_matches_in_baseline ~(from_cwd : Fpath.t -> Fpath.t) sigs
    (head : Core_result.t)
    (renamed : (string (* filename *) * string (* filename *)) list) =
  let removed = ref 0 in
  let processed_matches =
    List_.filter_map
      (fun (s, (pm : Core_result.processed_match)) ->
        if Hashtbl.mem sigs s then (
          Hashtbl.remove sigs s;
          incr removed;
          None)
        else Some pm)
      (head.processed_matches
       (* Sort the matches in ascending order according to their byte positions.
          This ensures that duplicated matches are not removed arbitrarily;
          rather, priority is given to removing matches positioned closer to the
          beginning of the file. *)
      |> List.sort
           (fun ({ pm = x; _ } : Core_result.processed_match) { pm = y; _ } ->
             let x_start_range, x_end_range = x.range_loc in
             let y_start_range, y_end_range = y.range_loc in
             let start_compare =
               x_start_range.pos.bytepos - y_start_range.pos.bytepos
             in
             if start_compare <> 0 then start_compare
             else x_end_range.pos.bytepos - y_end_range.pos.bytepos)
      |> sigs_of_matches ~from_cwd (Some renamed))
  in
  Logs.app (fun m ->
      m "Removed %s that were in baseline scan"
        (String_.unit_str !removed "finding"));
  { head with processed_matches }

(* Execute the engine again on the baseline checkout, utilizing only
   the files and rules linked with matches from the head checkout
   scan. Subsequently, eliminate any previously identified matches
   from the results of the head checkout scan. *)
let scan_baseline_and_remove_duplicates (caps : < Cap.chdir ; Cap.tmp >)
    (conf : Scan_CLI.conf) (profiler : Profiler.t)
    ~(cwd : Fpath.t) ~(from_cwd : Fpath.t -> Fpath.t)
    ~(explicit_targets : Find_targets.Explicit_targets.t)
    ~(head_targets : Target_and_root.t list)
    (result_or_exn : Core_result.result_or_exn) (rules : Rule.rules)
    (commit : string) (status : Git_wrapper.status)
    (core : diff_scan_func) : Core_result.result_or_exn =
  let/ r = result_or_exn in
  if r.processed_matches <> [] then
    let added = SS.of_list status.added in
    let files_in_match =
      r.processed_matches
      |> List_.map (fun ({ pm; _ } : Core_result.processed_match) ->
             !!(from_cwd pm.path.internal_path_to_content))
      |> SS.of_list
    in
    (* The head targets that carry a match. The replay keeps their path and
       [target_proj_path], so rule paths: are matched as in the head scan,
       and reads their content from the baseline worktree. Each comes with
       its path relative to the current directory, the form git lists. *)
    let head_targets_in_match : (string * Target_and_root.t) list =
      head_targets
      |> List_.filter_map (fun (target : Target_and_root.t) ->
             let path = !!(from_cwd target.target_fpath) in
             if SS.mem path files_in_match then Some (path, target) else None)
    in
    (* The old name of a renamed file that carries a match, as a target of
       the same project as its new name: a file found under a directory
       target is matched by the old name's path relative to the project
       root, and is not replayed when the old name lies outside that root. *)
    let renamed_targets : Target_and_root.t list =
      status.renamed
      |> List_.filter_map (fun ((before, after) : string * string) ->
             match
               List.find_map
                 (fun ((path : string), (target : Target_and_root.t)) ->
                   if String.equal path after then Some target else None)
                 head_targets_in_match
             with
             | None -> None
             | Some (_ : Target_and_root.t) when SS.mem before added -> None
             | Some (head : Target_and_root.t) -> (
                 let target_fpath = Fpath.v before in
                 let target_proj_path : Target_and_root.target_proj_path option =
                   match (head.target_proj_path, head.project_root) with
                   | Not_in_project, (_ : Fpath.t option) -> Some Not_in_project
                   | In_project (_ : Ppath.t), None -> None
                   | In_project (_ : Ppath.t), Some (root : Fpath.t) -> (
                       match
                         Fpath.rem_prefix (Fpath.to_dir_path root)
                           (Fpath.normalize Fpath.(cwd // target_fpath))
                       with
                       | Some (rel : Fpath.t) ->
                           Some (In_project (Ppath.of_relative_fpath rel))
                       | None -> None)
                 in
                 match target_proj_path with
                 | None -> None
                 | Some (target_proj_path : Target_and_root.target_proj_path) ->
                     Some
                       ({ target_fpath; project_root = None; target_proj_path }
                         : Target_and_root.t)))
    in
    let rules_in_match =
      r.processed_matches
      |> List_.map (fun ({ pm; _ } : Core_result.processed_match) ->
             pm.rule_id.id |> Rule_ID.to_string)
      |> SS.of_list
    in
    (* only use the rules that have been identified within the existing
       matches. *)
    let baseline_rules =
      rules
      |> List.filter (fun x ->
             SS.mem (x.Rule.id |> fst |> Rule_ID.to_string) rules_in_match)
    in
    (* The targets of the command line in the form of the paths that
       [interfile_targets] finds and [replay] reads in the baseline
       worktree, relative to the current directory, so that they are still
       recognised as given on the command line there. *)
    let baseline_explicit_targets =
      Find_targets.Explicit_targets.to_list explicit_targets
      |> List_.map from_cwd |> Find_targets.Explicit_targets.of_list
    in
    (* a target of the command line found again in the baseline worktree
       gets back the form it was given in *)
    let given_of_baseline : Fpath.t Fpath.Map.t =
      Find_targets.Explicit_targets.to_list explicit_targets
      |> List.fold_left
           (fun (acc : Fpath.t Fpath.Map.t) (given : Fpath.t) ->
             Fpath.Map.add (from_cwd given) given acc)
           Fpath.Map.empty
    in
    let baseline_result =
      Profiler.record profiler ~name:"baseline_core_time" (fun () ->
          Git_wrapper.run_with_worktree caps ~commit (fun () ->
              Globals.reset ();
              (* the baseline worktree holds the same directories as the
                 repository, so a target relative to the current directory
                 names the same file there; an absolute one would name the
                 file of the head instead *)
              let in_baseline ({ target_fpath; _ } : Target_and_root.t) : bool =
                let x = !!(from_cwd target_fpath) in
                Sys.file_exists x
                &&
                match (Unix.lstat x).st_kind with
                | S_LNK -> false
                | _ -> true
              in
              (* Per-target replay targets carry [project_root = None]: the
                 per-target engine does not consult it.  Interfile replay
                 targets get real roots below instead — see
                 [baseline_targets]. *)
              let targets_in_match =
                List_.filter_map
                  (fun ((path : string), (target : Target_and_root.t)) ->
                    if SS.mem path added then None
                    else Some { target with project_root = None })
                  head_targets_in_match
                @ renamed_targets
                |> List.filter in_baseline
              in
              (* The interfile rules replay over the baseline's full target
                 set, every other rule over the files that carry a match:
                 one interfile rule does not make every rule rescan the
                 tree. *)
              let interfile_rules, other_rules =
                List.partition Interfile_dispatch.rule_is_interfile
                  baseline_rules
              in
              let interfile_targets () : replay_input =
                  (* An interfile match depends on files that carry no match of
                     their own — the caller supplying the taint — so replaying
                     only [targets_in_match] cannot reproduce it: the baseline
                     comes up empty and every pre-existing cross-file finding
                     gets reported as newly introduced.  The head's scanned set
                     is no help either, since a diff scan already narrowed the
                     head to the changed files, so take the baseline's own full
                     target set. *)
                  (* Rediscover targets AND project roots inside the baseline
                     worktree, exactly as the head scan discovered them in the
                     real checkout.  Rebuilding targets from bare paths with
                     [project_root = None] would make interfile dispatch fall
                     back to [cwd] as the root — and [run_with_worktree] enters
                     the worktree at the subdirectory matching the launch cwd,
                     so a scan launched from a repo subdirectory would build
                     the baseline graph without the companion files outside
                     that subdirectory, resurrecting pre-existing cross-file
                     findings as "new".  Multi-root scans lose their per-target
                     roots the same way. *)
                  (* the roots relative to the current directory, as the
                     targets are: an absolute root is the head checkout, and
                     the replay would scan that, not the baseline *)
                  let baseline_roots =
                    conf.target_roots
                    |> List_.map (fun (root : Scanning_root.t) ->
                           (* as a directory: relativised as a plain path,
                              the current directory itself comes out as
                              "../<its name>", which names a sibling of the
                              worktree, not the worktree *)
                           Scanning_root.to_fpath root
                           |> Fpath.to_dir_path |> from_cwd
                           |> Fpath.rem_empty_seg |> Scanning_root.of_fpath)
                  in
                  let { Find_targets.selected = all_in_baseline;
                        roots = resolved_baseline_roots; _ } =
                    Find_targets.get_target_fpaths_with_project_roots
                      { conf.targeting_conf with
                        explicit_targets = baseline_explicit_targets }
                      baseline_roots
                  in
                  let replay_targets =
                    all_in_baseline
                    |> List_.map (fun (target : Target_and_root.t) ->
                           match
                             Fpath.Map.find_opt target.target_fpath
                               given_of_baseline
                           with
                           | Some (given : Fpath.t) ->
                               { target with target_fpath = given }
                           | None -> target)
                  in
                  { replay_targets;
                    replay_roots = resolved_baseline_roots }
              in
              (* [targets] is computed only when there is a rule to replay:
                 the interfile set is a rediscovery of the whole tree *)
              let replay (rules : Rule.rules)
                  (targets : unit -> replay_input)
                  : Core_result.result_or_exn option =
                match rules with
                | [] -> None
                | _ ->
                    let input = targets () in
                    Some
                      (core ~explicit_targets:baseline_explicit_targets
                         ~content_path:from_cwd
                         ~scanning_roots:input.replay_roots
                         input.replay_targets rules)
              in
              let res : Core_result.result_or_exn =
                let merge (a : Core_result.result_or_exn option)
                    (b : Core_result.result_or_exn option) =
                  match (a, b) with
                  | None, None -> Ok (Core_result.mk_result_with_just_errors [])
                  | Some r, None | None, Some r -> r
                  | Some (Error e), _ | _, Some (Error e) -> Error e
                  | Some (Ok ra), Some (Ok rb) ->
                      Ok
                        { ra with
                          processed_matches =
                            ra.processed_matches @ rb.processed_matches }
                in
                merge
                  (replay other_rules (fun () : replay_input ->
                       { replay_targets = targets_in_match;
                         replay_roots = [] }))
                  (replay interfile_rules interfile_targets)
              in
              (* Build the signatures HERE, still inside the worktree that
                 produced these matches: an interfile match's path is absolute
                 into this worktree, and it is removed as soon as we return. *)
              let sigs =
                match res with
                | Ok (baseline_r : Core_result.t) ->
                  let tbl =
                    Hashtbl.create
                      (List.length baseline_r.processed_matches)
                  in
                  (* one binding per baseline occurrence: identical findings
                     at several places of a file each remove one head finding *)
                  List.iter
                    (fun (sig_, (_ : Core_result.processed_match)) ->
                       Hashtbl.add tbl sig_ true)
                    (sigs_of_matches ~from_cwd None
                       baseline_r.processed_matches);
                  tbl
                | Error _ -> Hashtbl.create 0
              in
              (res, sigs)))
    in
    (* The baseline work is over and its worktree is gone. The caches the
       baseline scan filled hold that worktree's file contents under the paths
       the head shares with it, so the head's findings must not be rendered
       before they are cleared: they would be rendered from the baseline's
       bytes, or fail on a baseline file shorter than the head's. *)
    Globals.reset ();
    match baseline_result with
    | res, _sigs when Result.is_error res -> res
    | _res, sigs ->
        Ok (remove_matches_in_baseline ~from_cwd sigs r status.renamed)
  else Ok r

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)

let scan_baseline (caps : < Cap.chdir ; Cap.tmp >) (conf : Scan_CLI.conf)
    (profiler : Profiler.t) (baseline : Find_targets.baseline_ref)
    (targets : Target_and_root.t list) (rules : Rule.rules)
    ~(explicit_targets : Find_targets.Explicit_targets.t)
    ~(scanning_roots : Scanning_root.directory list)
    ~(head_scan_func : diff_scan_func)
    ~(baseline_scan_func : diff_scan_func) : Core_result.result_or_exn =
  Logs.info (fun m ->
      m "running differential scan on baseline %s"
        (Find_targets.show_baseline_ref baseline));
  (* Commit and Rev already are the wanted base ('opengrep ci' hands those
   * out; python: BaselineHandler is_mergebase): recomputing the merge-base
   * can fail on the shallow clones CI providers hand out *)
  let commit =
    match baseline with
    | Find_targets.Merge_base_of rev -> Git_wrapper.merge_base rev
    | Find_targets.Commit sha -> Digestif.SHA1.to_hex sha
    | Find_targets.Rev rev -> rev
  in
  let status = Git_wrapper.status ~cwd:(Fpath.v ".") ~commit () in
  (* The differential scan works on paths relative to the current directory:
     that is the form git lists (Git_wrapper.status) and the form the
     baseline worktree is scanned in. The targets of an absolute scanning
     root are absolute, and those of a root above the current directory keep
     its '../' prefix; both are made relative to the current directory to be
     matched against git's paths, and are scanned and reported as the user
     wrote them, exactly as without a baseline. Without this they match none
     of git's paths and the scan reports no finding and no error. *)
  let cwd = Rpath.getcwd () |> Rpath.to_fpath |> Fpath.to_dir_path in
  (* the current directory above is free of symbolic links; a root that
     goes through one ('/tmp' on macOS, a junction on Windows) is not,
     and the two cannot be relativized against each other.
     Only the directory is resolved, so a target that is itself a symlink
     keeps the name git lists it under. The targets share a few directories,
     each resolved once. *)
  let resolved_dirs : (Fpath.t, Fpath.t) Hashtbl.t = Hashtbl.create 16 in
  let resolve_dir (dir : Fpath.t) : Fpath.t =
    match Hashtbl.find_opt resolved_dirs dir with
    | Some real -> real
    | None ->
        let real =
          match Rpath.of_fpath dir with
          | Ok real -> Rpath.to_fpath real
          | Error (_ : string) -> dir
        in
        Hashtbl.add resolved_dirs dir real;
        real
  in
  let relative_to_cwd (path : Fpath.t) : Fpath.t =
    let absolute = fst (Fpath_.absolutify ~cwd path) in
    let resolved =
      let dir, last_segment = Fpath.split_base absolute in
      Fpath.(resolve_dir dir // last_segment)
    in
    match Fpath.relativize ~root:cwd resolved with
    | Some rel -> Fpath.normalize rel
    | None -> Fpath.normalize path
  in
  (* git reports plain relative paths; a "./"-prefixed scanning root would
     otherwise never match them *)
  let targets =
    let added_or_modified =
      status.added @ status.modified
      |> List_.map (fun (p : string) -> Fpath.v p |> Fpath.normalize)
    in
    let added_or_modified_set = Fpath.Set.of_list added_or_modified in
    List.filter
      (fun ({ Target_and_root.target_fpath; _ }) ->
        Fpath.Set.mem (relative_to_cwd target_fpath) added_or_modified_set)
      targets
  in
  let (head_scan_result : Core_result.result_or_exn) =
    Profiler.record profiler ~name:"head_core_time" (fun () ->
        head_scan_func ~scanning_roots targets rules)
  in
  scan_baseline_and_remove_duplicates caps conf profiler ~cwd
    ~from_cwd:relative_to_cwd ~explicit_targets ~head_targets:targets
    head_scan_result rules commit status baseline_scan_func
