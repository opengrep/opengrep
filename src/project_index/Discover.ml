let read_pyrefly_includes_excludes (path : string)
  : string list * string list =
  let toml = Otoml.Parser.from_file path in
  let array_at_key key =
    match Otoml.find_opt toml (Otoml.get_array Otoml.get_string) [key] with
    | None -> []
    | Some xs -> xs
  in
  (array_at_key "project-includes",
   array_at_key "project-excludes")

(* The scan's own test of a file for a language: the index covers exactly
   the files the rule's targets are drawn from. *)
let lang_matches ~(extra_exts : (Lang.t * string list) list)
    (lang : Lang.t) (file : Fpath.t) : bool =
  Nonfatal.catch ~default:false (fun () ->
      Guess_lang.inspect_file_p ~extra_exts lang file)

(* Matching a compiled [Re.re] mutates its lazily-built DFA cache, so a
   shared pattern must not be matched from parallel domains. Safe here:
   matchers stay local to [apply_include_exclude], and discovery runs
   serially on the coordinator before [run_pipeline] spawns workers. *)
type matcher =
  | Prefix of string
  | Glob of Re.re

let has_glob_meta (pat : string) : bool =
  String.contains pat '*' || String.contains pat '?' || String.contains pat '['

(* A path that is not a glob is matched in its normal form, so [./pkg] and
   [pkg/] select [pkg]. *)
let compile_pattern (pat : string) : matcher =
  if has_glob_meta pat then
    Glob (Re.compile (Re.Glob.glob ~anchored:true ~double_asterisk:true pat))
  else
    match Fpath.of_string pat with
    | Ok (path : Fpath.t) ->
        Prefix (Fpath.to_string (Fpath.rem_empty_seg (Fpath.normalize path)))
    | Error _ -> Prefix pat

let project_root_abs_of (project_root : Fpath.t) : Fpath.t =
  fst (Fpath_.absolutify ~cwd:(Fpath.v (Sys.getcwd ())) project_root)

(* An --include or --exclude selects files of the project: it is a path under
   the project root. The root and the selection are compared with their
   symbolic links resolved, so that a link under the root to a directory
   outside it is refused. The result is the selection relative to the root,
   the form the paths of the files are matched in; a glob is a path too. *)
let selection_under_root ~(project_root_abs : Fpath.t) (selection : string) :
    string option =
  let root_real = Fpath.v (Unix.realpath (Fpath.to_string project_root_abs)) in
  match Fpath.of_string selection with
  | Ok (path : Fpath.t) ->
      let selected = Fpath.normalize (Fpath.append project_root_abs path) in
      if
        Fpath.is_prefix project_root_abs selected
        && ((not (Sys.file_exists (Fpath.to_string selected)))
           || Fpath.is_prefix root_real
                (Fpath.v (Unix.realpath (Fpath.to_string selected))))
      then
        Option.map Fpath.to_string
          (Fpath.relativize ~root:project_root_abs selected)
      else None
  | Error _ -> None

let selections_under_root ~(project_root : Fpath.t) (selections : string list)
    : (string list, string) result =
  let project_root_abs = Fpath.normalize (project_root_abs_of project_root) in
  List.fold_right
    (fun (selection : string) (relative : (string list, string) result) ->
      match selection_under_root ~project_root_abs selection with
      | Some (under_root : string) ->
          Result.map (List.cons under_root) relative
      | None ->
          Error
            (Printf.sprintf
               "--include and --exclude take a path under the project root \
                %s: %s is not"
               (Fpath.to_string project_root) selection))
    selections (Ok [])

(* Patterns are '/'-separated on every platform (glob convention); [Ppath]
   guarantees the same for the matched path. *)
let path_matches_any (matchers : matcher list) (rel_path : Ppath.t) : bool =
  let rel_str = String.concat "/" (Ppath.relative_segments rel_path) in
  List.exists (fun matcher ->
    match matcher with
    | Prefix pat ->
      String.equal pat rel_str
      || (String.length rel_str > String.length pat
          && String.sub rel_str 0 (String.length pat + 1) = pat ^ "/")
    | Glob re -> Re.execp re rel_str
  ) matchers

let manifest_dirs ~(project_root : Fpath.t) ~(manifest : string)
    (files : Fpath.t list) : Fpath.t list =
  let root = Fpath.normalize project_root in
  let rec walk ((seen : Common.SSet.t), (dirs : Fpath.t list))
      (dir : Fpath.t) : Common.SSet.t * Fpath.t list =
    let dir = Fpath.normalize dir in
    let key = Fpath.to_string dir in
    if Common.SSet.mem key seen then (seen, dirs)
    else
      let seen = Common.SSet.add key seen in
      let dirs =
        if Sys.file_exists (Fpath.to_string (Fpath.add_seg dir manifest))
        then dir :: dirs
        else dirs
      in
      let parent = Fpath.parent dir in
      if Fpath.is_prefix root dir && not (Fpath.equal parent dir)
      then walk (seen, dirs) parent
      else (seen, dirs)
  in
  snd
    (List.fold_left
       (fun (state : Common.SSet.t * Fpath.t list) (file : Fpath.t) ->
         walk state (Fpath.parent file))
       (Common.SSet.empty, []) files)

let relative_to ~(project_root : Fpath.t) (file : Fpath.t) : Fpath.t =
  match Fpath.relativize ~root:project_root file with
  | Some rel -> rel
  | None -> file

let apply_include_exclude ~(project_root : Fpath.t)
    ~(includes : string list) ~(excludes : string list)
    (files : Fpath.t list) : Fpath.t list =
  let inc = List.map compile_pattern includes in
  let exc = List.map compile_pattern excludes in
  (* [None] when the file has no project-relative form (not under
     [project_root]); the project-relative patterns cannot classify it. *)
  let project_ppath (file : Fpath.t) : Ppath.t option =
    let rel = relative_to ~project_root file in
    if Fpath.is_abs rel then None
    else
      match Ppath.of_relative_fpath rel with
      | ppath -> Some ppath
      | exception Invalid_argument _ -> None
  in
  List.filter (fun file ->
    match project_ppath file with
    | None -> (match includes with [] -> true | _ -> false)
    | Some rel ->
      let included = match includes with
        | [] -> true
        | _ -> path_matches_any inc rel
      in
      included && not (path_matches_any exc rel)
  ) files

let scanning_roots_from_includes ~(project_root : Fpath.t)
    (includes : string list) : Scanning_root.t list * string list =
  let simple, glob =
    List.partition (fun pat -> not (has_glob_meta pat)) includes in
  match simple, glob with
  | [], _ -> ([Scanning_root.of_fpath project_root], glob)
  | _, [] ->
    let roots = List.map (fun pat ->
      Scanning_root.of_fpath
        (Fpath.append project_root (Fpath.v pat) |> Fpath.normalize)
    ) simple in
    (roots, [])
  | _ ->
    ([Scanning_root.of_fpath project_root], includes)

let discover_files ~(targeting_conf : Find_targets.conf)
    ~(lang : Lang.t) ~(project_root : Fpath.t)
    ~(includes : string list) ~(excludes : string list) : Fpath.t list =
  let roots, residual_includes =
    scanning_roots_from_includes ~project_root includes
  in
  let { Find_targets.selected; _ } =
    Find_targets.get_target_fpaths targeting_conf roots
  in
  (* [Find_targets] emits paths relative to the process cwd, but every
     consumer resolves them against [project_root] — module-path
     derivation, the parse workers, [make_paths_absolute].  The two
     conventions only coincide when the scan is launched from the project
     root; from a subdirectory the files fail to read and the index comes
     out empty.  Return absolute paths so no consumer has to guess. *)
  let cwd = Fpath.v (Sys.getcwd ()) in
  let selected =
    List_.map (fun (file : Fpath.t) -> fst (Fpath_.absolutify ~cwd file))
      selected
  in
  let lang_files =
    List.filter
      (lang_matches ~extra_exts:targeting_conf.lang_extra_exts lang)
      selected
  in
  (* the files are absolute, so they are classified against the absolute
     root *)
  apply_include_exclude
    ~project_root:(Fpath.normalize (project_root_abs_of project_root))
    ~includes:residual_includes ~excludes lang_files

let projidx_default_targeting_conf : Find_targets.conf =
  { Find_targets.default_conf with
    default_semgrepignore_patterns = Semgrepignore.Empty;
    max_target_bytes = -1 }
