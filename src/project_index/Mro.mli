open Types

val chase_reexport :
  reexport_map:(Names.Module_qn.t, Names.Module_qn.t) Hashtbl.t ->
  is_known:(Names.Module_qn.t -> bool) ->
  Names.Module_qn.t ->
  Names.Module_qn.t option

(* No simple-name fallback (unsound: floods false positives). *)
val resolve_parent_qn :
  imports:Types.import list ->
  reexport_map:(Names.Module_qn.t, Names.Module_qn.t) Hashtbl.t ->
  known_class_qns:(Names.Class_qn.t, unit) Hashtbl.t ->
  string list -> Names.Module_qn.t option

val resolve_parent_by_scope :
  by_qn:(Names.Class_qn.t, class_info) Hashtbl.t ->
  qns_by_bare_name:(Names.Class_name.t, Names.Class_qn.t list) Hashtbl.t ->
  admits:(Names.Class_qn.t -> bool) ->
  class_info -> string list -> Names.Module_qn.t option

(* C3 linearisation of every class hierarchy: extends the lattice with each
   class's inherited methods and also returns the per-class inherited lists
   (the source for the diagnostic inherited-method entry rows), plus the
   override pairs [(child_method, ancestor_decl)] where a child's own
   method shadows a BODY-LESS ancestor declaration (abstract method) of
   the same arity, the source for nominal override dispatch edges. *)
val inherit_into_type_state :
  lang:Lang.t ->
  cfg:Index_lang_rules.t ->
  reexport_map:(Names.Module_qn.t, Names.Module_qn.t) Hashtbl.t ->
  dunder_all:(string, unit) Hashtbl.t Common.SMap.t ->
  file_infos:file_info list ->
  class_infos:class_info list ->
  func_def_file:(Graph_from_AST.func_info -> string option) ->
  Type_state.t ->
  Type_state.t * class_fun_info list
  * (Graph_from_AST.func_info * Graph_from_AST.func_info) list
  * (Names.Class_qn.t * Names.Class_qn.t list) list

(* The resolved direct parents of each class of [class_infos], as
   [(class, parent, position)], resolved as [inherit_into_type_state]
   resolves them. *)
val direct_parents :
  cfg:Index_lang_rules.t ->
  reexport_map:(Names.Module_qn.t, Names.Module_qn.t) Hashtbl.t ->
  dunder_all:(string, unit) Hashtbl.t Common.SMap.t ->
  file_infos:file_info list ->
  class_infos:class_info list ->
  (Function_id.t * Function_id.t * Index_lang_rules.parent_position) list
