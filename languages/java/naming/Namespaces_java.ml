(* Java keeps variables, methods and types apart: a field, a method and a
   class may have the same name. Where a name could refer to a variable or a
   type, the variable is chosen (JLS 6.4.2, obscuring), and a method
   invocation refers to a method. *)
type t =
  | Variable
  | Method
  | Type

let namespace_hash : t -> Lang_namespaces.namespace_hash = function
  | Variable -> 0
  | Method -> 1
  | Type -> 2

let variables = Variable

let of_definition : Lang_namespaces.definition_kind -> t list = function
  | Function
  | Method ->
      [ Method ]
  (* a constructor is not a member, and no invocation refers to it by name
     (JLS 8.8): its name refers to its class *)
  | Constructor -> []
  (* a single-type import imports a type *)
  | Class
  | Interface
  | Type_definition
  | Type_alias
  | Type_parameter
  | Import ->
      [ Type ]
  | Module -> [ Variable ]
  (* a single-static-import imports every static member of its name: fields,
     methods and member types (JLS 7.5.3) *)
  | Static_import -> [ Variable; Method; Type ]

let searched_by : Lang_namespaces.use_position -> t list list = function
  | Callee -> [ [ Method ] ]
  | Type_position
  | Elaborated_type
  | Base_class ->
      [ [ Type ] ]
  | Expression
  | Qualifier ->
      [ [ Variable ]; [ Type ] ]
  (* an annotation or a record pattern refers to a type *)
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

(* an annotation is a modifier, which the scope of the type parameters of its
   declaration excludes, while the scope of a method's type parameters covers
   its throws clause, which the generic AST carries as an attribute (JLS 6.3) *)
let attribute_in_type_parameter_scope (_ : Lang_namespaces.definition_kind)
    (attribute : AST_generic.attribute) : bool =
  match attribute with
  | AST_generic.NamedAttr _ -> false
  | AST_generic.KeywordAttr _
  | AST_generic.OtherAttribute _ ->
      true

let resolved_without_generic_arguments = false
let item_hides_wildcard_import = false
