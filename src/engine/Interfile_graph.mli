type interfile_graph = Call_graph.G.t

type resolved_asts = (string, AST_generic.program) Hashtbl.t

type skipped_tokens = (string, Tok.location list) Hashtbl.t

(* [includes] and [excludes] select the files of the project, as the
   project index's [--include] and [--exclude] do. *)
val load_interfile_graph :
  < Cap.fork > ->
  ncores:int ->
  targeting_conf:Find_targets.conf ->
  includes:string list ->
  excludes:string list ->
  Lang.t -> Fpath.t -> interfile_graph option

val load_interfile_build :
  < Cap.fork > ->
  ncores:int ->
  targeting_conf:Find_targets.conf ->
  includes:string list ->
  excludes:string list ->
  Lang.t -> Fpath.t ->
  (interfile_graph * resolved_asts * skipped_tokens * Core_error.t list)
  option
(** The third component is the skipped tokens of each partially parsed file.
    The fourth is the files the index failed to process, each with its error;
    their functions and edges are missing from the graph, so the caller
    reports them as scan errors. *)

val absolutify_fid :
  Fpath.t option -> Function_id.t -> Function_id.t

val files_of_graph :
  Call_graph.G.t -> Fpath.t list
(** Sorted, unique file paths of all vertices. *)

(* The call graph of [lang] under [project_root] with the structure of the
   project, for the export of the graph: the modules, the classes, the
   methods, the definitions directly inside each module, class and
   function, the direct parents and the superclass constraints of the
   classes, the imports, and the calls that the graph has no edge for; and
   the files the index failed to process, which are missing from both; and
   the files parsed in part, whose skipped code is missing from both. *)
val load_interfile_structure :
  < Cap.fork > ->
  ncores:int ->
  targeting_conf:Find_targets.conf ->
  includes:string list ->
  excludes:string list ->
  Lang.t ->
  Fpath.t ->
  interfile_graph * Graph_export.structure * Core_error.t list * Fpath.t list
