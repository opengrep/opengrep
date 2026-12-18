(* Function identifier as a path from outermost to innermost scope.
 * See [Graph_from_AST] for the orchestration that consumes these. *)
type fn_id = Func_info.fn_id
[@@deriving show, eq, ord]

(* Function information including its AST node, used as the resolution scope. *)
type func_info = Func_info.t = {
  fn_id : fn_id;
  entity : AST_generic.entity option;
  fdef : AST_generic.function_definition;
}

(* Graph node type - reuse from Call_graph for consistency *)
type node = Call_graph.node

val get_fn_name : fn_id -> IL.name option

val fn_id_to_node : fn_id -> node option

val is_free_named : func_info -> string -> bool

val find_func_in_scope :
  func_info list -> IL.name option list -> string -> func_info option

val prefer_concrete : func_info list -> func_info list

val uses_new_keyword : Lang.t -> bool

val expr_of_type_name : AST_generic.type_ -> AST_generic.expr option

type construction_resolver =
  call_arity:int -> AST_generic.type_ -> fn_id option

type invocation_resolver =
  caller_parent_path:IL.name option list -> string -> fn_id option

val resolve_constructor_from_type :
  lang:Lang.t -> all_funcs:func_info list -> AST_generic.type_ -> fn_id option

type call_site_resolver =
  ?func_lookup:Func_lookup.t ->
  ?caller_parent_path:IL.name option list ->
  ?call_arity:int ->
  ?allow_constructor:bool ->
  AST_generic.expr ->
  fn_id option

val identify_callee :
  lang:Lang.t ->
  ?all_funcs:func_info list ->
  ?func_lookup:Func_lookup.t ->
  ?type_state:Type_state.t ->
  ?caller_parent_path:IL.name option list ->
  ?call_arity:int ->
  ?allow_constructor:bool ->
  AST_generic.expr ->
  fn_id option

val constructor_of_class :
  lang:Lang.t ->
  func_lookup:Func_lookup.t ->
  Names.Class_qn.t ->
  func_info list

(* Whether [callee], a name or a dotted chain of names, binds a class of the
   project in the scope of [caller_parent_path], or is the construction
   method of [lang] on a class of the project ([K.new] in Ruby). *)
val callee_binds_project_class :
  lang:Lang.t ->
  func_lookup:Func_lookup.t ->
  caller_parent_path:IL.name option list ->
  AST_generic.expr ->
  bool

val identify_callee_interfile :
  lang:Lang.t ->
  type_state:Type_state.t ->
  ?func_lookup:Func_lookup.t ->
  ?caller_parent_path:IL.name option list ->
  ?call_arity:int ->
  ?allow_constructor:bool ->
  AST_generic.expr ->
  fn_id option
