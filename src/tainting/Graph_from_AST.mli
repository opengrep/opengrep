(* Special case for go *)
val extract_go_receiver_type : AST_generic.function_definition -> string option

val uses_new_keyword : Lang.t -> bool

(* Anchored at the AST's first real token so [Function_id.key] embeds the
   file path; engine checker and projidx must produce identical ids. *)
val top_level_name_of_ast : file:Fpath.t -> AST_generic.program -> IL.name

val build_call_graph :
  lang : Lang.t ->
  file:Fpath.t ->
  AST_generic.program ->
  Call_graph.G.t

(* Scope path, outermost to innermost. *)
type fn_id = Func_info.fn_id

type func_info = Func_info.t = {
  fn_id : fn_id;
  entity : AST_generic.entity option;
  fdef : AST_generic.function_definition;
}

val fn_id_of_entity :
  lang : Lang.t ->
  AST_generic.entity option ->
  fn_id ->
  AST_generic.function_definition ->
  fn_id option

val fn_id_to_node : fn_id -> Function_id.t option

val resolved_name_of_fn_id :
  ?allow_located_fake:bool -> fn_id -> AST_generic.resolved_name option

(* A call whose callee does not resolve, at [site], the token the call graph
   would record for an edge of the call: the identifier of the method of
   [receiver.method(...)], or else the first token of the call. Inside a
   function, a Ruby or Crystal [ClassName.new] is at its first token, and
   outside every function at [new]. *)
type unresolved_call = { site : Tok.t; callee : AST_generic.expr }

type fdef_edges = {
  calls : (fn_id * Tok.t) list;
  callbacks : (fn_id * Tok.t * IL.name option) list;
  unresolved : unresolved_call list;
}

(* Whether a callee binds a class of the project, in the scope of a caller *)
type class_binding_test =
  func_lookup:Func_lookup.t -> caller_parent_path:IL.name option list ->
  AST_generic.expr -> bool

type toplevel_edges = {
  toplevel_calls : (fn_id * Tok.t) list;
  toplevel_unresolved : unresolved_call list;
}

(* With [record_unresolved] [Some binds_class], [unresolved] holds the calls
   whose callee resolves to no function, other than operators, syntax and the
   construction of a class of the project that [binds_class] finds; with
   [None] it is empty. *)
val extract_calls :
  lang : Lang.t ->
  identify_callee : Callee_resolution.call_site_resolver ->
  identify_callback : Callback_extraction.callback_site_resolver ->
  resolve_construction : Callee_resolution.construction_resolver ->
  resolve_invocation : Callee_resolution.invocation_resolver ->
  func_lookup : Func_lookup.t ->
  record_unresolved : class_binding_test option ->
  ?caller_parent_path : fn_id ->
  AST_generic.function_definition ->
  fdef_edges

val extract_decorator_calls :
  identify_callee : Callee_resolution.call_site_resolver ->
  func_lookup : Func_lookup.t ->
  ?caller_parent_path : fn_id ->
  AST_generic.attribute list ->
  (fn_id * Tok.t) list

(* [toplevel_unresolved] as [unresolved] of [extract_calls]. *)
val extract_toplevel_calls :
  lang:Lang.t ->
  identify_callee : Callee_resolution.call_site_resolver ->
  identify_callback : Callback_extraction.callback_site_resolver ->
  resolve_construction : Callee_resolution.construction_resolver ->
  resolve_invocation : Callee_resolution.invocation_resolver ->
  func_lookup : Func_lookup.t ->
  record_unresolved : class_binding_test option ->
  AST_generic.program ->
  toplevel_edges

val extract_toplevel_hof_callbacks :
  lang : Lang.t ->
  identify_callback : Callback_extraction.callback_site_resolver ->
  func_lookup : Func_lookup.t ->
  AST_generic.program ->
  (fn_id * Tok.t) list

val find_functions_containing_ranges :
  lang : Lang.t -> file:Fpath.t -> AST_generic.program -> Range.t list ->
  Function_id.t list
