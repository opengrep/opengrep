(* Rust keeps types apart from values (Rust Reference, Namespaces). A module,
   a struct, an enumeration, a union, a trait, a type alias and a type
   parameter are types; a function and a variable are values. A tuple struct
   and a unit struct are also values, their constructors. A `use` declaration
   imports its path in every namespace where the path refers to an entity. *)
type t =
  | Type
  | Value

let namespace_hash : t -> Lang_namespaces.namespace_hash = function
  | Value -> 0
  | Type -> 1

let variables = Value

let of_definition : Lang_namespaces.definition_kind -> t list = function
  | Function -> [ Value ]
  (* an associated function is reached through its type or its trait *)
  | Method
  | Constructor ->
      []
  (* A struct or a trait. [definition_kind] does not distinguish a tuple
     struct or a unit struct, which is also a value, from a struct with named
     fields or a trait, which is not: each binds in both namespaces. *)
  | Class -> [ Type; Value ]
  | Interface
  | Type_definition
  | Type_alias
  | Type_parameter
  | Module ->
      [ Type ]
  | Import
  | Static_import ->
      [ Type; Value ]

let searched_by : Lang_namespaces.use_position -> t list list = function
  | Expression
  | Callee ->
      [ [ Value ] ]
  (* the first segment of a path of several segments is a module or a type *)
  | Qualifier
  | Type_position
  | Elaborated_type
  | Base_class ->
      [ [ Type ] ]
  (* A struct expression and a struct pattern refer to a type. A tuple struct
     pattern refers to a constructor, a value with the identifier of its
     type. *)
  | Name -> [ [ Type ]; [ Value ] ]

(* an item shadows an import of an enclosing scope; the two cannot share a
   scope *)
let class_rebinds_import = Lang_namespaces.Every_scope
let class_in_scope_in_its_definition = true
(* a type qualifies a path as [T::f], never the receiver of [r.m(x)], which an
   expression in the value namespace refers to *)
let type_namespaces : t list = []

(* `use a::b` binds the last name of its path, not the first (Rust Reference,
   Use declarations) *)
let imports_bind_modules = false

(* a `let` binding is in scope from the end of its statement (Rust Reference,
   Scopes) *)
let locals_in_scope_before_binding = false

(* an associated item is referred to through a path, as `Self::X`, and is not
   in scope by its identifier in the methods of its implementation (Rust
   Reference, Associated Items) *)
let class_bindings_limited_to_class_block = true
let dynamic_binding_builtin ~at_module_level:(_ : bool)
    ~parent:(_ : AST_generic.expr option) (_ : AST_generic.any) :
    string option =
  None

(* the path of an attribute is resolved outside the item it applies to *)
let attribute_in_type_parameter_scope (_ : Lang_namespaces.definition_kind)
    (_ : AST_generic.attribute) : bool =
  false

let resolved_without_generic_arguments = true

(* an item shadows a name that a glob import brings into its scope (Rust
   Reference, Use declarations) *)
let item_hides_wildcard_import = true
