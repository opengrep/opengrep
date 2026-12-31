(* C# keeps types apart from locals and the other members of a type. A type
   position refers to a type parameter, a type or a namespace (C# 7.8,
   namespace and type names). A simple name in an expression refers to a
   local or a parameter, then to a member of an enclosing type, nested types
   included, then to a type of an enclosing namespace (C# 12.8.4, simple
   names). *)
type t =
  | Variable
  | Type

let namespace_hash : t -> Lang_namespaces.namespace_hash = function
  | Variable -> 0
  | Type -> 1

let variables = Variable

let of_definition : Lang_namespaces.definition_kind -> t list = function
  | Function
  | Method
  | Module ->
      [ Variable ]
  (* no simple name refers to a constructor (C# 12.8.4): its name refers to
     its class *)
  | Constructor -> []
  (* a using alias refers to a namespace or a type *)
  | Class
  | Interface
  | Type_definition
  | Type_alias
  | Type_parameter
  | Import ->
      [ Type ]
  (* a static import imports the static members of a type *)
  | Static_import -> [ Variable ]

let searched_by : Lang_namespaces.use_position -> t list list = function
  | Expression
  | Callee ->
      [ [ Variable; Type ] ]
  | Type_position
  | Elaborated_type
  | Qualifier
  | Base_class ->
      [ [ Type ] ]
  (* an attribute refers to a type *)
  | Name -> [ [ Type ]; [ Variable ] ]

let class_rebinds_import = Lang_namespaces.Every_scope
let class_in_scope_in_its_definition = true
let type_namespaces : t list = [ Type ]
let imports_bind_modules = false
let locals_in_scope_before_binding = false
let class_bindings_limited_to_class_block = false
let dynamic_binding_builtin ~at_module_level:(_ : bool)
    ~parent:(_ : AST_generic.expr option) (_ : AST_generic.any) :
    string option =
  None

(* an attribute of a generic method can refer to its type parameters through
   [nameof] (C# 11), while the scope of the type parameters of a type is its
   base list, its constraints and its body, without its attributes *)
let attribute_in_type_parameter_scope
    (kind : Lang_namespaces.definition_kind) (_ : AST_generic.attribute) : bool
    =
  match kind with
  | Function
  | Method
  | Constructor ->
      true
  | Class
  | Interface
  | Type_definition
  | Type_alias
  | Type_parameter
  | Module
  | Import
  | Static_import ->
      false

let resolved_without_generic_arguments = false
let item_hides_wildcard_import = false
