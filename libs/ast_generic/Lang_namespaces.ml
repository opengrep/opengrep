(* The namespaces of a language, for name resolution: a definition binds its
   name, with one identity, in some namespaces of its language, and a use of a
   name searches some of them. *)

(* Identifies a namespace of a language: distinct namespaces of one language
   have distinct hashes. *)
type namespace_hash = int

(* A definition other than a variable, as name resolution tells them apart. *)
type definition_kind =
  | Function (* outside a class *)
  | Method (* in a class body, or whose [fkind] is [Method], as a Go method *)
  | Constructor (* a function the front end marks with [KeywordAttr Ctor] *)
  | Class
  | Interface
  | Type_definition (* a type of its own: an enumeration, a record, a variant *)
  | Type_alias (* another name for a type, as a C typedef *)
  | Type_parameter
  | Module (* a module alias *)
  | Import
  | Static_import (* of static members, as Java's [import static] *)

type use_position =
  | Expression
  | Callee (* the function of a call *)
  | Type_position (* in a type *)
  | Elaborated_type (* in a type with its keyword, as [struct s] in C *)
  | Qualifier (* the first part of a qualified name *)
  | Base_class (* a parent of a class other than an interface *)
  | Name (* any other place: a constructor, an attribute *)

(* The scopes in which a class, a type definition or a type alias rebinds or
   shadows a name that an import binds. Elsewhere the import keeps the name,
   and the definition's name takes the import's resolution. *)
type import_rebinding =
  | Every_scope
  | Inner_scopes (* not the top level, where an import outranks the
                    declarations of the file *)
  | No_scope

module type NAMESPACES = sig
  type t

  val namespace_hash : t -> namespace_hash

  (* The namespace of variables, which also holds parameters and fields. *)
  val variables : t

  (* The namespaces a definition binds its name in; [[]]: it binds nothing. *)
  val of_definition : definition_kind -> t list

  (* The groups of namespaces a use searches, in order. A group is looked up
     in each scope from the innermost outward, and within a scope in the
     order of its namespaces. *)
  val searched_by : use_position -> t list list

  (* The scopes in which a class, a type definition or a type alias rebinds a
     name that an import binds. *)
  val class_rebinds_import : import_rebinding

  (* A class, a type definition or a type alias is in scope in its own
     definition; otherwise it binds once its definition is visited. *)
  val class_in_scope_in_its_definition : bool

  (* The namespaces that hold types only, with no value, and that the
     receiver of a method call [r.m(x)] may be found in: such a receiver
     refers to a type. *)
  val type_namespaces : t list

  (* Whether an import of a dotted module name binds a module, a namespace of
     the module's definitions: [import a.b] binds its first name [a] to the
     top-level module, and [import a.b as m] binds [m] to [a.b]. *)
  val imports_bind_modules : bool

  (* Whether a local binding in a function body is in scope in the whole
     body, before the binding: a Python name bound anywhere in a function is
     local to it and to the functions nested in it (Python Language Reference
     4.2.2), while a Java or C# local is in scope from its declaration only
     (JLS 6.3, C# 7.7.1). *)
  val locals_in_scope_before_binding : bool

  (* Whether the scope of a name bound in a class block is the class block
     only: a Python class attribute is not in scope in the methods and the
     nested classes of its class (Python Language Reference 4.2.2), while a
     Java or C# member is in scope in the whole body of its class, nested
     types included, and in the bodies of its subclasses (JLS 6.3, 8.2,
     C# 7.7.1). *)
  val class_bindings_limited_to_class_block : bool

  (* The builtin function through which an expression or a statement may bind
     any name of the module, as Python's [exec(s)], [globals()[k] = v],
     [del globals()[k]] and [setattr(sys.modules[__name__], k, v)]; it is
     that builtin only where the file does not bind its name.
     [at_module_level] is false inside a function or a class block, and
     [parent] is the expression that encloses the one given. *)
  val dynamic_binding_builtin :
    at_module_level:bool ->
    parent:AST_generic.expr option ->
    AST_generic.any ->
    string option

  (* Whether an attribute of a definition of the given kind (an annotation, a
     decorator, or a clause that the generic AST carries as an attribute) is
     in the scope of the type parameters of the definition. *)
  val attribute_in_type_parameter_scope :
    definition_kind -> AST_generic.attribute -> bool

  (* The generic arguments of the last segment of a name are not used to
     resolve it: the name resolves as it does without them. Otherwise a name
     with generic arguments is not resolved. *)
  val resolved_without_generic_arguments : bool

  (* A definition of a module hides a wildcard import of the same identifier
     wherever the two are written. Otherwise a wildcard import written after
     the definition hides it. *)
  val item_hides_wildcard_import : bool
end

(* A single namespace for every definition. *)
module Single : NAMESPACES = struct
  type t = Value

  let namespace_hash (Value : t) : namespace_hash = 0
  let variables = Value
  let of_definition (_ : definition_kind) : t list = [ Value ]
  let searched_by (_ : use_position) : t list list = [ [ Value ] ]
  let class_rebinds_import = Every_scope
  let class_in_scope_in_its_definition = true
  let type_namespaces : t list = []
  let imports_bind_modules = false
  let locals_in_scope_before_binding = false
  let class_bindings_limited_to_class_block = false
  let dynamic_binding_builtin ~at_module_level:(_ : bool)
      ~parent:(_ : AST_generic.expr option) (_ : AST_generic.any) :
      string option =
    None
  let attribute_in_type_parameter_scope (_ : definition_kind)
      (_ : AST_generic.attribute) : bool =
    true

  let resolved_without_generic_arguments = false
  let item_hides_wildcard_import = false
end

(* A single namespace, in which classes, types and type parameters bind
   nothing. *)
module Single_without_type_bindings : NAMESPACES = struct
  include Single

  let of_definition (kind : definition_kind) : t list =
    match kind with
    | Function
    | Method
    | Constructor
    | Module
    | Import
    | Static_import ->
        Single.of_definition kind
    | Class
    | Interface
    | Type_definition
    | Type_alias
    | Type_parameter ->
        []
end
