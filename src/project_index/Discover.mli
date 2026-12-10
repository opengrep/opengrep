(* Read [project-includes]/[project-excludes] arrays from [pyrefly.toml]. *)
val read_pyrefly_includes_excludes : string -> string list * string list

val manifest_dirs :
  project_root:Fpath.t -> manifest:string -> Fpath.t list -> Fpath.t list

(* [file] unchanged when it is not under [project_root]. *)
val relative_to : project_root:Fpath.t -> Fpath.t -> Fpath.t

(* Standalone-CLI conf: no size cap, ignores [.semgrepignore] but not [.gitignore]. *)
val projidx_default_targeting_conf : Find_targets.conf

(* [Error] with the message for the first of the --include and --exclude
   [selections] that is not a path under [project_root], once symbolic links
   are resolved. *)
(* [project_root] made absolute against the working directory *)
val project_root_abs_of : Fpath.t -> Fpath.t

val check_selections :
  project_root:Fpath.t -> string list -> (unit, string) result

val discover_files :
  targeting_conf : Find_targets.conf ->
  lang : Lang.t ->
  project_root : Fpath.t ->
  includes : string list ->
  excludes : string list ->
  Fpath.t list
