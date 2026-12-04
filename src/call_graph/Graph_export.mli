(** Exports of a call graph and the structure of a program in standard graph
    formats.

    Every format carries the same model, a directed multigraph:
    - nodes: a [function] or a [method] for each vertex of the call graph, a
      [class] (or [interface], [trait], [object]) for each class, a [module]
      for each file, an [external] module for an import of something outside
      the files, and an [unresolved] node for each callee text of a call that
      the call graph has no edge for; each with its [kind], its [name], and,
      for a definition, the [file], [line], [col] and [byte] offset of its
      identifier ([file] alone for a module);
    - edges: [call] from caller to callee, [dispatch] from a method to an
      implementation of it, [contains] from a module, a class or a function
      to each definition directly inside it, [inherits] from a class to a
      direct parent, [superclass_constraint] from a mixin to a class of its
      [on] clause, [imports] from a module to what it imports, and
      [unresolved_call] from a function to the callee text of a call without
      an edge; each with its [kind] and, when its site is a token of the
      source, the [file], [line], [col] and [byte] offset of the site.

    Node identifiers number the functions, the classes, the modules, the
    external modules and the unresolved callees, in this order, each in a
    fixed order. *)

type format =
  | Dot  (** Graphviz DOT *)
  | Graphml  (** GraphML (XML) *)
  | Networkx  (** NetworkX node-link JSON, as [networkx.node_link_data] *)
  | Csv  (** CSV, a table of nodes and a table of edges *)
[@@deriving show]

(** Each format with the argument of [--format] that selects it. *)
val formats : (string * format) list

(** What an export writes: one document, or, for [Csv], a table of nodes and
    a table of edges. *)
type output = Document of string | Tables of { nodes : string; edges : string }

type node_kind =
  | Function
  | Method
  | Class of AST_generic.class_kind
  | Module
  | External
  | Unresolved

type edge_kind =
  | Call
  | Dispatch
  | Contains
  | Inherits
  | Superclass_constraint
  | Imports
  | Unresolved_call

(** The [kind] attribute of a node and of an edge. *)
val string_of_node_kind : node_kind -> string

val string_of_edge_kind : edge_kind -> string

(** {1 The structure of a program} *)

(** A node of the structure: a function (a vertex of the call graph) or a
    class, by the identifier of its definition, a module by its file, or an
    external module by its qualified name. *)
type node_ref =
  | Function_node of Function_id.t
  | Class_node of Function_id.t
  | Module_node of Fpath.t
  | External_node of string

type class_def = {
  class_id : Function_id.t;
  class_name : string;  (** the qualified name *)
  class_kind : AST_generic.class_kind;
}

type module_def = { module_file : Fpath.t; module_name : string }

(** An import in the module of the file [importer], at [import_site] when
    its token is a token of the source. *)
type import_def = {
  importer : Fpath.t;
  target : node_ref;
  import_site : Pos.t option;
}

(** A call in [caller], at [call_site], that the call graph has no edge for,
    with the text of its callee. *)
type unresolved_call = {
  caller : Function_id.t;
  call_site : Pos.t;
  callee : string;
}

module Function_set : Set.S with type elt = Function_id.t

type structure = {
  modules : module_def list;
  classes : class_def list;
  methods : Function_set.t;  (** the vertices that are methods *)
  contains : (node_ref * node_ref) list;  (** (container, member) *)
  inherits : (Function_id.t * Function_id.t) list;  (** (class, parent) *)
  superclass_constraints : (Function_id.t * Function_id.t) list;
      (** (mixin, class of its [on] clause) *)
  imports : import_def list;
  unresolved : unresolved_call list;
}

(** The structure of a call graph alone. *)
val no_structure : structure

(** [export format ~path ~structure graph] exports [graph] and [structure];
    [path] gives a file as it is written in the export. An edge of
    [structure] to a node it does not define is left out. *)
val export :
  format ->
  path:(Fpath.t -> Fpath.t) ->
  structure:structure ->
  Call_graph.G.t ->
  output
