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

(* the methods of [dict] that modify the dictionary (Python Library
   Reference, Mapping Types) *)
let dictionary_modifying_methods : string list =
  [
    "update";
    "setdefault";
    "pop";
    "popitem";
    "clear";
    "__setitem__";
    "__delitem__";
    "__ior__";
  ]

(* [globals()], and [locals()] or [vars()] without an argument at module level,
   return the module's namespace (Python Library Reference, Built-in
   Functions) *)
let is_globals_call ~(at_module_level : bool) (e : AST_generic.expr) : bool =
  match e.e with
  | Call ({ e = N (Id (("globals", _), _)); _ }, (_, [], _)) -> true
  | Call ({ e = N (Id ((("locals" | "vars"), _), _)); _ }, (_, [], _)) ->
      at_module_level
  | _ -> false

let is_globals_item ~(at_module_level : bool) (e : AST_generic.expr) : bool =
  match e.e with
  | ArrayAccess (target, _) -> is_globals_call ~at_module_level target
  | _ -> false

(* a dictionary display or a call of [dict] creates a dictionary *)
let is_new_dictionary (e : AST_generic.expr) : bool =
  match e.e with
  | Container (Dict, _)
  | Comprehension (Dict, _)
  | Call ({ e = N (Id (("dict", _), _)); _ }, _) ->
      true
  | _ -> false

(* the [globals] argument of [exec(source, globals, locals)] *)
let exec_globals_argument (args : AST_generic.argument list) :
    AST_generic.expr option =
  match args with
  | _ :: Arg globals :: _ -> Some globals
  | _ ->
      List.find_map
        (fun (arg : AST_generic.argument) ->
          match arg with
          | ArgKwd (("globals", _), globals) -> Some globals
          | _ -> None)
        args

(* [exec] runs code in the module's namespace unless its [globals] argument
   is another dictionary, [globals()] returns the module's namespace as a
   dictionary, and [sys.modules[__name__]] is the module object (Python
   Library Reference, Built-in Functions). The module's namespace may be
   written through wherever its value is passed on, as the [globals] argument
   of [exec]: only an item of it, as [globals()[k]], or a method of it that
   does not modify the dictionary, as [globals().get(k)], does not pass it
   on. *)
let reads_module_namespace ~(at_module_level : bool)
    (parent : AST_generic.expr) : bool =
  match parent.e with
  | ArrayAccess (target, _) -> is_globals_call ~at_module_level target
  | DotAccess (target, _, FN (Id ((method_name, _), _))) ->
      is_globals_call ~at_module_level target
      && not
           (List.exists (String.equal method_name) dictionary_modifying_methods)
  | _ -> false

let dynamic_binding_builtin_of_expr ~(at_module_level : bool)
    ~(parent : AST_generic.expr option) (e : AST_generic.expr) : string option
    =
  match e.e with
  | Call ({ e = N (Id (("exec", _), _)); _ }, (_, args, _))
    when not (Option.exists is_new_dictionary (exec_globals_argument args)) ->
      Some "exec"
  | Assign (target, _, _)
  | AssignOp (target, _, _)
    when is_globals_item ~at_module_level target ->
      Some "globals"
  | Call _
    when is_globals_call ~at_module_level e
         && not (Option.exists (reads_module_namespace ~at_module_level) parent)
    ->
      Some "globals"
  | Call ({ e = DotAccess (target, _, FN (Id ((method_name, _), _))); _ }, _)
    when is_globals_call ~at_module_level target
         && List.exists (String.equal method_name) dictionary_modifying_methods
    ->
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

let dynamic_binding_builtin ~(at_module_level : bool)
    ~(parent : AST_generic.expr option) (any : AST_generic.any) : string option
    =
  match any with
  | E e -> dynamic_binding_builtin_of_expr ~at_module_level ~parent e
  | S { s = OtherStmt (OS_Delete, deleted); _ }
    when List.exists
           (fun (deleted : AST_generic.any) ->
             match deleted with
             | E e -> is_globals_item ~at_module_level e
             | _ -> false)
           deleted ->
      Some "globals"
  | _ -> None

(* decorators are evaluated outside the annotation scope that holds the type
   parameters (PEP 695) *)
let attribute_in_type_parameter_scope (_ : Lang_namespaces.definition_kind)
    (_ : AST_generic.attribute) : bool =
  false
