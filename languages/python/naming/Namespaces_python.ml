(* Python has one namespace. A class binds once its definition is visited, so
   a base class of the same name refers to the earlier binding, as in
   [class Foo(Foo):]. A class does not rebind an imported name: rules rely on
   an import keeping its resolution, as an assignment does not rebind it
   either (see [lookup_for_implicit_assign_opt] in Naming_AST), e.g. for a
   fallback class in the [except ImportError] of [from lxml import etree]. *)
include Lang_namespaces.Single

let class_rebinds_import = Lang_namespaces.No_scope
let class_in_scope_in_its_definition = false

(* [import a.b.c] binds [a] to the top-level package, and [import a.b.c as m]
   binds [m] to the module [a.b.c] (Python Language Reference 7.11) *)
let imports_bind_modules = true
let locals_in_scope_before_binding = true

(* the scope of a name bound in a class block does not extend to the code
   blocks of its methods (Python Language Reference 4.2.2) *)
let class_bindings_limited_to_class_block = true

(* [exec] runs code in the module's namespace, [globals()] returns the
   module's namespace as a dictionary, and [sys.modules[__name__]] is the
   module object (Python Library Reference, Built-in Functions) *)
let dynamic_binding_builtin (e : AST_generic.expr) : string option =
  let is_globals_call (e : AST_generic.expr) : bool =
    match e.e with
    | Call ({ e = N (Id (("globals", _), _)); _ }, (_, [], _)) -> true
    | _ -> false
  in
  match e.e with
  | Call ({ e = N (Id (("exec", _), _)); _ }, _) -> Some "exec"
  | Assign ({ e = ArrayAccess (target, _); _ }, _, _)
  | AssignOp ({ e = ArrayAccess (target, _); _ }, _, _)
  | Call ({ e = DotAccess (target, _, _); _ }, _)
    when is_globals_call target ->
      Some "globals"
  | Call
      ( { e = N (Id (("setattr", _), _)); _ },
        ( _,
          Arg
            {
              e =
                ArrayAccess
                  ( {
                      e =
                        DotAccess
                          ( { e = N (Id (("sys", _), _)); _ },
                            _,
                            FN (Id (("modules", _), _)) );
                      _;
                    },
                    (_, { e = N (Id (("__name__", _), _)); _ }, _) );
              _;
            }
          :: _,
          _ ) ) ->
      Some "setattr"
  | _ -> None

(* decorators are evaluated outside the annotation scope that holds the type
   parameters (PEP 695) *)
let attribute_in_type_parameter_scope (_ : Lang_namespaces.definition_kind)
    (_ : AST_generic.attribute) : bool =
  false
