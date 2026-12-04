(* ([entries], [graph], [scanned], [skipped]); [graph] vertices are
   [Function_id.t], paths may be relative (see [Call_graph.make_paths_absolute]). *)
val collect :
  < Cap.fork > ->
  ?targeting_conf:Find_targets.conf ->
  lang:Lang.t ->
  project_root:Fpath.t ->
  ncores:int ->
  includes:string list ->
  excludes:string list ->
  unit ->
  Types.entry list * Call_graph.G.t * int * int

(* Resolved AST (cross-file [id_callee_definition]) of [target], or [None] if
   not discovered. *)
val resolve_ast_for_file :
  < Cap.fork > ->
  ?targeting_conf:Find_targets.conf ->
  lang:Lang.t ->
  project_root:Fpath.t ->
  ncores:int ->
  target:Fpath.t ->
  unit ->
  AST_generic.program option

(* The result is the call graph, the resolved AST map (abs path to AST with
   cross file [id_callee_definition]), the skipped tokens by file and the
   files the index failed to process, each with its error. A failed file's
   functions and edges are missing from the graph, so the caller reports the
   failures as scan errors. *)
val collect_resolved :
  < Cap.fork > ->
  ?targeting_conf:Find_targets.conf ->
  lang:Lang.t ->
  project_root:Fpath.t ->
  ncores:int ->
  includes:string list ->
  excludes:string list ->
  unit ->
  Call_graph.G.t * (string, AST_generic.program) Hashtbl.t
  * (string, Tok.location list) Hashtbl.t
  * Core_error.t list

(* The call graph with the definitions, the classes, the files (with their
   imports), the re-exports of single names of the project
   ([reexport_map]), the
   resolved direct parents of each class, [(class, parent, position)], the
   calls whose callee does not resolve, the range of the body of each
   function that is a vertex, and the files the index failed to process,
   from one run of the index; for the export of the graph. *)
type structure = {
  graph : Call_graph.G.t;
  entries : Types.entry list;
  classes : Types.class_info list;
  files : Types.file_info list;
  reexport_map : (Names.Module_qn.t, Names.Module_qn.t) Hashtbl.t;
  parents :
    (Function_id.t * Function_id.t * Index_lang_rules.parent_position) list;
  unresolved : Types.unresolved_call list;
  function_bodies : (Function_id.t * Range.t) list;
  failures : Core_error.t list;
}

val collect_structure :
  < Cap.fork > ->
  ?targeting_conf:Find_targets.conf ->
  lang:Lang.t ->
  project_root:Fpath.t ->
  ncores:int ->
  includes:string list ->
  excludes:string list ->
  unit ->
  structure

(* The absolute path of [project_root] that the paths of the index start
   with: against the current directory, with no symbolic link resolved. *)
val project_root_abs_of : Fpath.t -> Fpath.t
