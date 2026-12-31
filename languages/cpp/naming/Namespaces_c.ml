(* C keeps the tags of structures, unions and enumerations apart from ordinary
   identifiers: variables, functions, typedef names and enumeration constants
   (C11 6.2.3). A tag is referred to with its keyword, as in [struct s]; a
   name without a keyword is an ordinary identifier. *)
type t =
  | Ordinary
  | Tag

let namespace_hash : t -> Lang_namespaces.namespace_hash = function
  | Ordinary -> 0
  | Tag -> 1

let variables = Ordinary

let of_definition : Lang_namespaces.definition_kind -> t list = function
  | Class
  | Interface
  | Type_definition ->
      [ Tag ]
  | Function
  | Method
  | Constructor
  | Type_alias
  | Type_parameter
  | Module
  | Import
  | Static_import ->
      [ Ordinary ]

let searched_by : Lang_namespaces.use_position -> t list list = function
  | Elaborated_type -> [ [ Tag ] ]
  | Expression
  | Callee
  | Type_position
  | Qualifier
  | Name
  | Base_class ->
      [ [ Ordinary ] ]

let class_rebinds_import = Lang_namespaces.Every_scope

(* a tag is in scope just after its appearance in its declaration (C11
   6.2.1), as in [struct node { struct node *next; }] *)
let class_in_scope_in_its_definition = true
(* C has no method call *)
let type_namespaces : t list = []
let imports_bind_modules = false
let locals_in_scope_before_binding = false
let class_bindings_limited_to_class_block = false
let dynamic_binding_builtin ~at_module_level:(_ : bool)
    ~parent:(_ : AST_generic.expr option) (_ : AST_generic.any) :
    string option =
  None
let attribute_in_type_parameter_scope (_ : Lang_namespaces.definition_kind)
    (_ : AST_generic.attribute) : bool =
  true

let resolved_without_generic_arguments = false
let item_hides_wildcard_import = false
