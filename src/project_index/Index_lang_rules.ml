module G = AST_generic

type wrapper = {
  w_simple_name : string;
  w_frozen_default : bool;
}

type project_discovery = {
  excludes : string list;
  module_paths : (string * string list) list;
}

(* A [Constraint] parent is a class that a mixin may be applied to: it is
   in the mixin's own resolution order, not in the order of a class that
   applies the mixin. *)
type parent_position = Prepended | Appended | Constraint

type class_parent = {
  cp_path : string list;
  cp_position : parent_position;
  (* The parent is in the superclass position of a class or an object. *)
  cp_is_superclass : bool;
}

type superclass_position =
  | Superclass_before_mixins
  | Superclass_after_mixins

type singleton_exposure =
  | No_singleton_exposure
  | Every_method_is_a_singleton
  | Named_singleton_methods of string list

type parent_resolution =
  | Parent_in_own_scope
  | Parent_by_lexical_scope
  | Parent_by_lexical_scope_then_simple_name

type relative_module =
  | Root_module
  | Own_module
  | Parent_module

type reexport_source =
  | Reexports_from_init_file
  | Reexports_from_public_directives

type unaliased_import_local =
  | First_segment_binds
  | Last_segment_binds
  (* The import binds every top-level name of the module (QL [import M]). *)
  | Every_name_binds

(* Which members of a class a bare name in one of its methods refers to. *)
type method_member_scope =
  | Members_not_in_method_scope
  (* Every member along the class's resolution order binds in the class's
     scope (Solidity). *)
  | Members_in_class_scope
  (* The class's own members bind in its scope; an inherited member binds
     only when no lexical binding exists, and neither a static member nor a
     member not exported from another file is inherited (Dart). *)
  | Inherited_members_after_lexical_scope

type binding_kind =
  | Wildcard_import
  | Single_import
  | Own_definition
  | Package_member

type specifier_kind =
  (* A file relative to the importing file. *)
  | Relative_specifier
  (* A module found through the module paths of the project. *)
  | Bare_specifier
  (* Never a file of the project: a module of the runtime (Node [node:fs],
     Dart [dart:io]). *)
  | External_specifier
  (* A file relative to the importing file when there is one, otherwise a
     module found through the module paths (Circom [include], Bash
     [source]). *)
  | Relative_then_bare_specifier
  (* A module found through the module paths first, otherwise a file path
     (TypeScript [/...] which may match a [tsconfig.json] alias such as
     ["/@/*"] before the file system root). *)
  | Bare_then_relative_specifier
  (* Matches explicit module path entries only, never a catch-all ["*"]
     entry (TypeScript non-built-in scheme specifiers such as [app:util] or
     [https://...]). *)
  | Explicit_bare_specifier

type t = {
  is_init_file : Fpath.t -> bool;
  is_stub_file : Fpath.t -> bool;
  project_scope_admits : G.entity option -> bool;
  rewrite_module_path : string -> string;
  module_path_from_ast : G.program -> string option;
  normalize_import_specifier : string -> string;
  specifiers_are_uris : bool;
  specifier_kind : string -> specifier_kind;
  (* The characters that separate the segments of a specifier, on every host
     (C [#include "dir\file.h"]). *)
  specifier_separators : char list;
  (* The specifiers of the files that an expression statement runs in the
     current scope (Bash [source f], [. f]); each binds every top-level name
     of its file. *)
  file_imports_of_expr : G.expr -> (string * Tok.t) list;
  (* The specifiers of the files that the [part] directives of a file add to
     its library (Dart [part 'x.dart';]). *)
  library_parts_of_ast : G.program -> string list;
  (* [extra_exts] are the extensions added for this language with --lang-ext;
     they are tried after the built-in ones so an import that omits the
     extension still resolves. *)
  specifier_candidates : extra_exts:string list -> Fpath.t -> string list;
  (* [import "path";] without an alias binds every top-level name of the
     file (Solidity). *)
  path_import_binds_all_names : bool;
  (* A wildcard import without an explicit export list ([__all__]) leaves out
     the names that begin with an underscore: Python, Elixir ([import M]),
     and Dart, where such names are private to their library. *)
  wildcard_import_omits_underscore_names : bool;
  (* An import binds its names from its statement onward and rebinds a name
     that an earlier import bound, so of the imports before a class that
     bind its parent, the last one binds it (Python). Elsewhere two imports
     that bind the name to different classes bind it through neither. *)
  imports_bind_in_statement_order : bool;
  (* The manifest of a crate whose [package] name heads the module path of
     its files (Rust's [Cargo.toml], Cairo's [Scarb.toml]). *)
  crate_manifest : string option;
  (* The stems of the files under [src] that are the root module of a crate
     (Rust's [lib.rs] and [main.rs], Scarb's [lib.cairo]). *)
  crate_root_stems : string list;
  class_dunders_from_decorators : G.attribute list -> string list;
  class_dunders_from_extends : G.class_definition -> string list;
  synth_call_dunders : G.expr -> string list option;
  inner_class_from_call : G.expr -> (string * string list) option;
  class_body_synth_methods : G.class_definition -> (string * Tok.t) list;
  class_body_extra_parents : G.class_definition -> class_parent list;
  superclass_position : superclass_position;
  (* Solidity: [is A, B] lists the most base-like contract first, so the
     linearisation reads the bases from the right. *)
  bases_listed_most_base_first : bool;
  (* The extends clause of a mixin ([G.Trait]) lists the classes it may be
     applied to (Dart [mixin M on B]), not superclasses. *)
  mixin_extends_lists_constraints : bool;
  (* The superclass position takes a class, never a mixin ([G.Trait]); a
     mixin is applied in the [with] position (Dart). *)
  superclass_is_never_a_mixin : bool;
  class_body_singleton_methods : G.class_definition -> singleton_exposure;
  extract_wrapper : G.entity -> wrapper option;
  wrapper_dunders : wrapper -> string list;
  walks_inheritance : bool;
  method_member_scope : method_member_scope;
  has_reexports : bool;
  reexport_source : reexport_source;
  include_anonymous_funcs : bool;
  (* Assigning a function value to an identifier ([f <- function(x) ..])
     defines the function under that identifier in the scope of the
     assignment, in the per-file and per-project scopes (R). *)
  assigned_function_defines_identifier : bool;
  unqualified_scope :
    [ `Per_file | `Per_directory | `Per_package | `Per_namespace
    | `Per_module | `Per_go_package | `Per_constant_path | `Per_crate
    | `Per_translation_unit | `Per_project ];
  precedence : binding_kind -> int;
  own_package_members_kind : binding_kind;
  namespaces_nest : bool;
  relative_module_names : (string * relative_module) list;
  import_head_may_be_own_module : bool;
  (* This language's [Package]/[PackageEnd] directives ([namespace] blocks in
     C++/PHP, [package] clauses in Java/Kotlin/Scala) are qn scopes: a class is
     qualified by the namespace scope open at its definition, so several or nested
     namespaces per file are attributed correctly.  False where a [package]
     directive names the file's module identity instead (Go, via go.mod). *)
  package_directive_is_namespace : bool;
  module_definition_is_namespace : bool;
  object_members_bind_in_namespace : bool;
  dict_literal_is_object_definition : bool;
  module_is_returned_value : bool;
  companion_object_has_own_name : bool;
  unaliased_import_binds : unaliased_import_local;
  hiding_alias : string option;
  (* A class's identity is its constant path, independent of the file it is
     (re)opened in (Ruby: [::Base], [Svc::Base]).  Drops the file-path prefix
     from class qns so a class reopened across files shares one qn and parent
     resolution scores on the lexical constant path, not the filename.  The
     file's [module_path] is still tracked (for require-relative / indexing) —
     only the class qn drops it. *)
  class_identity_is_constant_path : bool;
  discover_project : project_root:Fpath.t -> project_discovery;
  class_def_reshape :
    G.entity -> G.definition_kind -> (G.entity * G.definition_kind) option;
  strip_field_sigil : string -> string;
  class_constructor_synth_fields :
    G.function_definition -> (string * G.type_) list;
  (* PHP 8 ctor property promotion: typed ctor params are candidate fields. *)
  ctor_param_promotion : bool;
  interface_dispatch_uses_export_visibility : bool;
  parent_resolution : parent_resolution;
  package_clause_of_ast : G.program -> string option;
  method_owner_of_funcdef : G.function_definition -> string option;
  name_is_exported : string -> bool;
}

let equal_parent_position (left : parent_position) (right : parent_position)
    : bool =
  match (left, right) with
  | Prepended, Prepended
  | Appended, Appended
  | Constraint, Constraint -> true
  | (Prepended | Appended | Constraint), _ -> false

let decorator_simple_name (attr : G.attribute) : string option =
  match attr with
  | G.NamedAttr (_, name, _) -> Ty_bare_name.bare_name_of_name name
  | _ -> None

let entity_simple_name (ent : G.entity) : string option =
  Option.bind
    (AST_generic_helpers.name_of_entity_name ent.G.name)
    Ty_bare_name.bare_name_of_name

let name_to_path (name : G.name) : string list =
  match name with
  | G.Id ((str, _), _) -> [str]
  | G.IdQualified { G.name_last = ((last_str, _), _); name_middle; _ } ->
    let mids =
      match name_middle with
      | Some (G.QDots dots) -> List.map (fun ((mid_str, _), _) -> mid_str) dots
      | _ -> []
    in
    mids @ [last_str]

let callee_simple_name (callee : G.expr) : string option =
  match callee.G.e with
  | G.N name -> Ty_bare_name.bare_name_of_name name
  | G.DotAccess (_, _, G.FN name) -> Ty_bare_name.bare_name_of_name name
  | _ -> None

let first_arg_string (args : G.argument list) : string option =
  match args with
  | G.Arg { G.e = G.L (G.String (_, (str, _), _)); _ } :: _ -> Some str
  | _ -> None

let is_call_to (target : string) (e : G.expr) : bool =
  match e.G.e with
  | G.Call (callee, _) -> callee_simple_name callee = Some target
  | _ -> false

let call_first_string_arg (e : G.expr) : string option =
  match e.G.e with
  | G.Call (_, (_, args, _)) -> first_arg_string args
  | _ -> None

let extract_package_decl (ast : G.program) : string option =
  List.find_map (fun stmt ->
    match stmt.G.s with
    | G.DirectiveStmt { G.d = G.Package (_, parts); _ } ->
      let pkg = List.map fst parts |> String.concat "." in
      if String.length pkg > 0 then Some pkg else None
    | _ -> None
  ) ast

let extract_clojure_ns_decl (ast : G.program) : string option =
  let name_of_expr (expr : G.expr) : string option =
    match expr.G.e with
    | G.N name -> Option.map (String.concat ".") (Some (name_to_path name))
    | _ -> None
  in
  let path_of_expr expr =
    Option.bind (name_of_expr expr) (fun str ->
      if String.length str > 0 then Some str else None)
  in
  List.find_map (fun stmt ->
    match stmt.G.s with
    | G.DirectiveStmt
        { G.d = G.OtherDirective (("NsDirective", _), G.E ns_expr :: _); _ } ->
      path_of_expr ns_expr
    | _ -> None
  ) ast

let strip_c_header_ext (fname : string) : string =
  let exts = [".hpp"; ".hxx"; ".hh"; ".h"] in
  Import_string.without_extension ~extensions:exts fname

let python_is_init_file (file : Fpath.t) : bool =
  Filename.basename (Fpath.to_string file) = "__init__.py"

let python_is_stub_file (file : Fpath.t) : bool =
  match Fpath.get_ext file with
  | ".pyi" -> true
  | _ -> false

let rewrite_init_module_path ~(init_basename : string) (path : string)
    : string =
  if String.equal (Filename.basename path) init_basename
  then Filename.dirname path
  else path

let python_rewrite_module_path (path : string) : string =
  rewrite_init_module_path ~init_basename:"__init__" path

let is_dataclass_decorator (attr : G.attribute) : bool =
  match decorator_simple_name attr with Some "dataclass" -> true | _ -> false

let dataclass_kwarg_is (expected : bool) (attr : G.attribute) (kw : string) : bool =
  match attr with
  | G.NamedAttr (_, _, (_, args, _)) ->
    List.exists (function
      | G.ArgKwd ((key, _), { G.e = G.L (G.Bool (value, _)); _ }) ->
        let open Common in key = kw && Bool.equal value expected
      | _ -> false) args
  | _ -> false

let dataclass_transform_frozen_default (a : G.attribute) : bool option =
  match decorator_simple_name a, a with
  | Some "dataclass_transform", G.NamedAttr (_, _, (_, args, _)) ->
    let frozen = List.exists (function
      | G.ArgKwd (("frozen_default", _),
                  { G.e = G.L (G.Bool (true, _)); _ }) -> true
      | _ -> false) args in
    Some frozen
  | _ -> None

(* Dunders pyrefly synthesises onto a [@dataclass] class. *)
let python_dataclass_dunders (attrs : G.attribute list) : string list =
  match List.find_opt is_dataclass_decorator attrs with
  | None -> []
  | Some attr ->
    let init = not (dataclass_kwarg_is false attr "init") in
    let frozen = dataclass_kwarg_is true attr "frozen" in
    let acc = if init then ["__init__"] else [] in
    let acc = "__replace__" :: acc in
    if frozen then "__hash__" :: acc else acc

let python_namedtuple_dunders =
  ["__init__"; "__new__"; "__iter__"; "__hash__"; "__replace__"]

let is_namedtuple_subclass (cdef : G.class_definition) : bool =
  List.exists (fun (ty, _) ->
    match ty.G.t with
    | G.TyN name -> Ty_bare_name.bare_name_of_name name = Some "NamedTuple"
    | _ -> false
  ) cdef.G.cextends

let python_class_dunders_from_extends cdef =
  if is_namedtuple_subclass cdef then python_namedtuple_dunders else []

let newtype_call expr = is_call_to "NewType" expr
let namedtuple_call expr = is_call_to "namedtuple" expr
let enum_call expr = is_call_to "Enum" expr

let python_synth_call_dunders (expr : G.expr) : string list option =
  if namedtuple_call expr then Some python_namedtuple_dunders
  else if newtype_call expr || enum_call expr then Some []
  else None

let python_inner_class_from_call (expr : G.expr)
  : (string * string list) option =
  match call_first_string_arg expr with
  | None -> None
  | Some name ->
    if namedtuple_call expr then Some (name, python_namedtuple_dunders)
    else if newtype_call expr || enum_call expr then Some (name, [])
    else None

let python_extract_wrapper (ent : G.entity) : wrapper option =
  let frozens =
    List.filter_map dataclass_transform_frozen_default ent.G.attrs
  in
  match frozens, entity_simple_name ent with
  | [], _ | _, None -> None
  | _, Some name ->
    let frozen_default = List.exists (fun frozen -> frozen) frozens in
    Some { w_simple_name = name; w_frozen_default = frozen_default }

let python_wrapper_dunders (wrapper : wrapper) : string list =
  let dunders = ["__init__"; "__replace__"] in
  if wrapper.w_frozen_default then dunders @ ["__hash__"] else dunders

let leading_dot_specifier_kind (specifier : string) : specifier_kind =
  if String.starts_with ~prefix:"." specifier then Relative_specifier
  else Bare_specifier

(* A specifier without a leading dot refers to a file relative to the
   importing file before one on the library paths (Circom [include]). *)
let relative_first_specifier_kind (specifier : string) : specifier_kind =
  if String.starts_with ~prefix:"." specifier then Relative_specifier
  else Relative_then_bare_specifier

(* A URI without a scheme is relative to the importing file; [package:]
   resolves through the package map, and any other scheme such as [dart:]
   refers to no project file (Dart). *)
let uri_specifier_kind (specifier : string) : specifier_kind =
  if String.starts_with ~prefix:"." specifier then Relative_specifier
  else
    match Import_string.scheme_and_reference specifier with
    | Some ("package", _) -> Bare_specifier
    | Some (_, _) -> External_specifier
    | None -> Relative_specifier

let default : t = {
  is_init_file = (fun _ -> false);
  is_stub_file = (fun _ -> false);
  project_scope_admits = (fun _ -> true);
  rewrite_module_path = (fun s -> s);
  module_path_from_ast = (fun _ -> None);
  normalize_import_specifier = (fun s -> s);
  specifiers_are_uris = false;
  specifier_kind = leading_dot_specifier_kind;
  specifier_separators = Import_string.slash;
  file_imports_of_expr = (fun (_ : G.expr) -> []);
  library_parts_of_ast = (fun _ -> []);
  specifier_candidates =
    (fun ~extra_exts:(_ : string list) (base : Fpath.t) ->
      (* the specifier is the exact path of the file, with no extension added,
         not even a built-in one: 'source ./helper' in Bash does not run
         helper.sh, nor does an import in Dart or Solidity. Only JavaScript,
         TypeScript and Lua resolve an import that omits the extension, in
         their own specifier_candidates. *)
      [ Fpath.to_string base ]);
  path_import_binds_all_names = false;
  wildcard_import_omits_underscore_names = false;
  imports_bind_in_statement_order = false;
  crate_manifest = None;
  crate_root_stems = [];
  class_dunders_from_decorators = (fun _ -> []);
  class_dunders_from_extends = (fun _ -> []);
  synth_call_dunders = (fun _ -> None);
  inner_class_from_call = (fun _ -> None);
  extract_wrapper = (fun _ -> None);
  wrapper_dunders = (fun _ -> []);
  walks_inheritance = false;
  method_member_scope = Members_not_in_method_scope;
  has_reexports = false;
  reexport_source = Reexports_from_init_file;
  include_anonymous_funcs = true;
  assigned_function_defines_identifier = false;
  class_body_synth_methods = (fun _ -> []);
  class_body_extra_parents = (fun _ -> []);
  superclass_position = Superclass_before_mixins;
  bases_listed_most_base_first = false;
  mixin_extends_lists_constraints = false;
  superclass_is_never_a_mixin = false;
  class_body_singleton_methods = (fun _ -> No_singleton_exposure);
  unqualified_scope = `Per_file;
  precedence =
    (function
      | Wildcard_import -> 0
      | Single_import -> 1
      | Own_definition -> 2
      | Package_member -> 3);
  own_package_members_kind = Own_definition;
  namespaces_nest = false;
  package_directive_is_namespace = false;
  module_definition_is_namespace = false;
  object_members_bind_in_namespace = false;
  dict_literal_is_object_definition = false;
  module_is_returned_value = false;
  companion_object_has_own_name = false;
  unaliased_import_binds = First_segment_binds;
  hiding_alias = None;
  class_identity_is_constant_path = false;
  discover_project =
    (fun ~project_root:_ -> { excludes = []; module_paths = [] });
  class_def_reshape = (fun _ _ -> None);
  relative_module_names = [];
  import_head_may_be_own_module = false;
  strip_field_sigil = (fun s -> s);
  class_constructor_synth_fields = (fun _ -> []);
  ctor_param_promotion = false;
  interface_dispatch_uses_export_visibility = false;
  parent_resolution = Parent_by_lexical_scope_then_simple_name;
  package_clause_of_ast = (fun _ -> None);
  method_owner_of_funcdef = (fun _ -> None);
  name_is_exported = (fun _ -> true);
}

let python : t = { default with
  wildcard_import_omits_underscore_names = true;
  is_init_file = python_is_init_file;
  is_stub_file = python_is_stub_file;
  rewrite_module_path = python_rewrite_module_path;
  class_dunders_from_decorators = python_dataclass_dunders;
  class_dunders_from_extends = python_class_dunders_from_extends;
  synth_call_dunders = python_synth_call_dunders;
  inner_class_from_call = python_inner_class_from_call;
  extract_wrapper = python_extract_wrapper;
  wrapper_dunders = python_wrapper_dunders;
  walks_inheritance = true;
  imports_bind_in_statement_order = true;
  has_reexports = true;
  reexport_source = Reexports_from_init_file;
  include_anonymous_funcs = false;
}

(* Ruby class bodies wrap stmts in a single [Block]; walk one level to reach
   the macro calls. *)
let scan_class_body (of_call : G.expr -> 'a list)
    (cdef : G.class_definition) : 'a list =
  let rec scan_stmt (stmt : G.stmt) : 'a list =
    match stmt.G.s with
    | G.ExprStmt (e, _) -> of_call e
    | G.Block (_, stmts, _) -> List.concat_map scan_stmt stmts
    | _ -> []
  in
  let _, fields, _ = cdef.G.cbody in
  List.concat_map (fun (G.F stmt) -> scan_stmt stmt) fields

(* Token points at the symbol literal so each synthesised accessor gets its
   own def-site location. *)
let ruby_class_body_synth_methods (cdef : G.class_definition)
  : (string * Tok.t) list =
  let names_from_call (expr : G.expr) : (string * Tok.t) list =
    match expr.G.e with
    | G.Call ({ e = G.N (G.Id ((macro, _), _)); _ }, (_, args, _))
      when macro = "attr_reader"
           || macro = "attr_writer"
           || macro = "attr_accessor" ->
      List.concat_map (fun arg ->
        match arg with
        | G.Arg { e = G.L (G.Atom (_, (sym, sym_tok))); _ } ->
          let reader = if macro <> "attr_writer" then [(sym, sym_tok)] else [] in
          let writer = if macro <> "attr_reader" then [(sym ^ "=", sym_tok)] else [] in
          reader @ writer
        | _ -> []
      ) args
    | G.Call ({ e = G.N (G.Id (("delegate", _), _)); _ }, (_, args, _)) ->
      List.filter_map (fun arg ->
        match arg with
        | G.Arg { e = G.L (G.Atom (_, (sym, sym_tok))); _ } ->
          Some (sym, sym_tok)
        | _ -> None
      ) args
    | _ -> []
  in
  scan_class_body names_from_call cdef

let ruby_class_body_singleton_methods (cdef : G.class_definition)
    : singleton_exposure =
  let exposure_from_call (expr : G.expr) : singleton_exposure list =
    match expr.G.e with
    | G.Call ({ e = G.N (G.Id (("extend", _), _)); _ },
              (_, [ G.Arg { e = G.IdSpecial (G.Self, _); _ } ], _)) ->
      [ Every_method_is_a_singleton ]
    | G.Call ({ e = G.N (G.Id (("module_function", _), _)); _ }, (_, [], _)) ->
      [ Every_method_is_a_singleton ]
    | G.Call ({ e = G.N (G.Id (("module_function", _), _)); _ },
              (_, (_ :: _ as args), _)) ->
      [ Named_singleton_methods
          (List.filter_map (fun (arg : G.argument) ->
             match arg with
             | G.Arg { e = G.L (G.Atom (_, (name, _))); _ } -> Some name
             | _ -> None)
             args) ]
    | _ -> []
  in
  List.fold_left
    (fun (exposure : singleton_exposure) (found : singleton_exposure) ->
      match (exposure, found) with
      | Every_method_is_a_singleton, _
      | _, Every_method_is_a_singleton -> Every_method_is_a_singleton
      | No_singleton_exposure, _ -> found
      | _, No_singleton_exposure -> exposure
      | Named_singleton_methods (earlier : string list),
        Named_singleton_methods (later : string list) ->
        Named_singleton_methods (earlier @ later))
    No_singleton_exposure
    (scan_class_body exposure_from_call cdef)

let ruby_mixin_position (macro : string) : parent_position option =
  match macro with
  | "prepend" -> Some Prepended
  | "include"
  | "extend" -> Some Appended
  | _ -> None

let ruby_class_body_extra_parents (cdef : G.class_definition)
  : class_parent list =
  let arg_to_path (arg : G.argument) : string list option =
    match arg with
    | G.Arg { e = G.N name; _ } -> Some (name_to_path name)
    | _ -> None
  in
  let paths_from_call (expr : G.expr) : class_parent list =
    match expr.G.e with
    | G.Call ({ e = G.N (G.Id ((macro, _), _)); _ }, (_, args, _)) -> (
      match ruby_mixin_position macro with
      | None -> []
      | Some (position : parent_position) ->
        List.filter_map (fun arg ->
          match arg_to_path arg with
          | Some ((_ :: _) as path) ->
            Some { cp_path = path; cp_position = position;
                   cp_is_superclass = false }
          | Some []
          | None -> None
        ) args)
    | _ -> []
  in
  scan_class_body paths_from_call cdef

let ruby : t = { default with
  walks_inheritance = true;
  include_anonymous_funcs = false;
  class_body_synth_methods = ruby_class_body_synth_methods;
  class_body_extra_parents = ruby_class_body_extra_parents;
  class_body_singleton_methods = ruby_class_body_singleton_methods;
  (* A Ruby class IS its constant path; files are irrelevant (reopening). *)
  class_identity_is_constant_path = true;
  unqualified_scope = `Per_constant_path;
  parent_resolution = Parent_by_lexical_scope;
}

let go_class_of_fields (kind : G.class_kind) (fk : Tok.t)
    (fields : G.field list) : G.definition_kind =
  G.ClassDef {
    G.ckind = (kind, fk);
    cextends = []; cimplements = []; cmixins = [];
    cparams = (fk, [], fk);
    cbody = (fk, fields, fk);
  }

let go_class_def_reshape (ent : G.entity) (def_kind : G.definition_kind)
  : (G.entity * G.definition_kind) option =
  match def_kind with
  | G.TypeDef
      { G.tbody = G.NewType
          { G.t = G.TyRecordAnon ((kind, fk), (_, fields, _)); _ } }
    when (match kind with G.Class | G.Interface -> true | _ -> false) ->
    Some (ent, go_class_of_fields kind fk fields)
  | G.TypeDef { G.tbody = G.NewType (ty : G.type_) } ->
    let fk =
      match AST_generic_helpers.range_of_any_opt (G.T ty) with
      | Some ((start_tok : Tok.location), _) -> Tok.tok_of_loc start_tok
      | None -> Tok.unsafe_fake_tok "type"
    in
    Some (ent, go_class_of_fields G.Class fk [])
  | _ -> None

let go_class_body_extra_parents (cdef : G.class_definition) : class_parent list =
  Tok.unbracket cdef.G.cbody
  |> List.filter_map (fun (field : G.field) ->
    match field with
    | G.F { G.s = G.ExprStmt (
        { G.e = G.Call ({ G.e = G.IdSpecial (G.Spread, _); _ },
                        (_, [ G.Arg { G.e = G.N (name : G.name); _ } ], _)); _ },
        _); _ } -> (
      match name_to_path name with
      | [] -> None
      | (path : string list) ->
        Some { cp_path = path; cp_position = Appended;
               cp_is_superclass = false })
    | _ -> None)

let go_method_owner_of_funcdef (fdef : G.function_definition) : string option =
  match Tok.unbracket fdef.G.fparams with
  | G.ParamReceiver { G.ptype = Some (ty : G.type_); _ } :: _ ->
    Option.bind (Ty_bare_name.inner_class_name_of_ty ty)
      Ty_bare_name.bare_name_of_name
  | _ -> None

let is_ascii_lower (char : char) : bool =
  Char.equal char (Char.lowercase_ascii char)
  && not (Char.equal char (Char.uppercase_ascii char))

let go_name_is_exported (name : string) : bool =
  String.length name > 0
  &&
  let first = Uchar.utf_decode_uchar (String.get_utf_8_uchar name 0) in
  if Uchar.is_char first then
    let char = Uchar.to_char first in
    (not (is_ascii_lower char)) && not (Char.equal char '_')
  else true

let go : t = { default with
  include_anonymous_funcs = false;
  name_is_exported = go_name_is_exported;
  unqualified_scope = `Per_go_package;
  method_owner_of_funcdef = go_method_owner_of_funcdef;
  class_def_reshape = go_class_def_reshape;
  class_body_extra_parents = go_class_body_extra_parents;
  walks_inheritance = true;
  parent_resolution = Parent_in_own_scope;
  package_clause_of_ast = extract_package_decl;
  interface_dispatch_uses_export_visibility = true;
}

let typescript_class_constructor_synth_fields
    (fdef : G.function_definition) : (string * G.type_) list =
  let is_param_property_attr (attr : G.attribute) : bool =
    match attr with
    | G.KeywordAttr (kw, _) ->
      (match kw with
       | G.Private | G.Public | G.Protected | G.Mutable -> true
       | _ -> false)
    | _ -> false
  in
  Tok.unbracket fdef.G.fparams
  |> List.filter_map (function
    | G.Param { pname = Some (pn, _); ptype = Some pty; pattrs; _ }
      when List.exists is_param_property_attr pattrs -> Some (pn, pty)
    | _ -> None)

let js_ts_exts : string list = [ ".ts"; ".tsx"; ".js"; ".jsx" ]

(* The extensions a specifier leaves out: TypeScript extensions first,
   followed by ESM/CJS extensions that bundlers such as Vite and webpack
   resolve without an explicit extension. *)
let source_exts : string list =
  js_ts_exts @ [ ".mts"; ".cts"; ".mjs"; ".cjs" ]

let candidates_of_base ~(extra_exts : string list) (base_path : Fpath.t)
    : string list =
  let base = Fpath.to_string base_path in
  let index_under (ext : string) : string =
    Fpath.append base_path (Fpath.v ("index" ^ ext)) |> Fpath.to_string
  in
  (* Extensioned specifiers: mandatory under NodeNext resolution, where
     './utils.js' refers to utils.ts on disk (and plain CJS requires
     refer to the real file). A specifier that already ends with an
     extension added via --lang-ext refers to that file, including a
     multi-dot extension of which Fpath.get_ext returns only the last part. *)
  let extensioned =
    match
      (* an extension added via --lang-ext that is not already a built-in
         source extension: a redundant built-in one is left to the match below,
         so './util.mjs' still gets the NodeNext candidates *)
      List.find_opt
        (fun (ext : string) ->
          (not (List.mem ext source_exts))
          && String.ends_with ~suffix:ext base)
        extra_exts
    with
    | Some _ -> [ base ]
    | None ->
        let chop = Fpath.to_string (Fpath.rem_ext base_path) in
        List.map
          (fun (ext : string) -> chop ^ ext)
          (match Fpath.get_ext base_path with
           | (".ts" | ".tsx" | ".mts" | ".cts") as ext -> [ ext ]
           | ".js" -> js_ts_exts
           | ".jsx" -> [ ".tsx"; ".ts"; ".jsx"; ".js" ]
           | ".mjs" -> [ ".mts"; ".mjs" ]
           | ".cjs" -> [ ".cts"; ".cjs" ]
           | _ -> [])
  in
  (* the built-in source extensions and any added via --lang-ext, as one
     list, so a file with an added extension is preferred over an index file *)
  let exts = source_exts @ extra_exts in
  extensioned
  @ List.map (fun (ext : string) -> base ^ ext) exts
  @ List.map index_under exts

let typescript : t = { default with
  walks_inheritance = true;
  include_anonymous_funcs = false;
  specifier_kind =
    (fun (specifier : string) ->
      match Js_import_specifier.of_string specifier with
      | Js_import_specifier.Builtin { explicit_scheme = true; _ } ->
          External_specifier
      | Js_import_specifier.Url _ -> Explicit_bare_specifier
      | Js_import_specifier.Relative path
        when String.starts_with ~prefix:"/" path ->
          Bare_then_relative_specifier
      | Js_import_specifier.Relative _ -> Relative_specifier
      | Js_import_specifier.Builtin { explicit_scheme = false; _ }
      | Js_import_specifier.Package _ -> Bare_specifier);
  specifier_candidates = candidates_of_base;
  discover_project =
    (fun ~(project_root : Fpath.t) ->
      let excludes, module_paths = Ts_modules.discover ~project_root in
      { excludes; module_paths });
  class_constructor_synth_fields = typescript_class_constructor_synth_fields;
  unqualified_scope = `Per_module;
  package_directive_is_namespace = true;
}

let php_strip_field_sigil (field : string) : string =
  if String.length field > 0 && field.[0] = '$'
  then String.sub field 1 (String.length field - 1)
  else field

let namespace_decl_or_global (ast : G.program) : string option =
  Some (Option.value (extract_package_decl ast) ~default:"")

let php_class_body_extra_parents (cdef : G.class_definition)
  : class_parent list =
  List.filter_map
    (fun (ty : G.type_) ->
      match ty.G.t with
      | G.TyN (name : G.name) -> (
        match name_to_path name with
        | [] -> None
        | (path : string list) ->
          Some { cp_path = path; cp_position = Appended;
                 cp_is_superclass = false })
      | _ -> None)
    cdef.G.cmixins

(* [use A\B\C;] binds [C], in PHP and in Hack. *)
let php : t = { default with
  walks_inheritance = true;
  include_anonymous_funcs = false;
  strip_field_sigil = php_strip_field_sigil;
  ctor_param_promotion = true;
  (* PHP [namespace App\Svc;] parses to [Package]/[PackageEnd]. *)
  package_directive_is_namespace = true;
  unqualified_scope = `Per_namespace;
  module_path_from_ast = namespace_decl_or_global;
  class_body_extra_parents = php_class_body_extra_parents;
  unaliased_import_binds = Last_segment_binds;
}

(* Scala [package a.b] (and nested [package a { package b {..} }]) parse to
   [Package]/[PackageEnd].  [object] is a [ClassDef] (kind [Object]), not a
   [ModuleDef], so [walks_inheritance] only affects classes with [extends]
   or [with]; the mixins come before the superclass, in Scala's
   linearisation order. *)
let mixins_last_applied_first (cdef : G.class_definition)
  : class_parent list =
  List.rev (php_class_body_extra_parents cdef)

let scala : t = { default with
  package_directive_is_namespace = true;
  walks_inheritance = true;
  unqualified_scope = `Per_package;
  precedence =
    (function
      | Package_member -> 0
      | Wildcard_import -> 1
      | Single_import -> 2
      | Own_definition -> 3);
  own_package_members_kind = Package_member;
  module_path_from_ast = extract_package_decl;
  class_body_extra_parents = mixins_last_applied_first;
  superclass_position = Superclass_after_mixins;
  companion_object_has_own_name = true;
  hiding_alias = Some "_";
}

let rust_relative_module_names : (string * relative_module) list =
  [ ("crate", Root_module); ("self", Own_module); ("super", Parent_module) ]

let rust : t = { default with
  class_def_reshape = Visit_function_defs.class_scope_of_definition;
  unqualified_scope = `Per_crate;
  crate_manifest = Some "Cargo.toml";
  crate_root_stems = [ "lib"; "main" ];
  relative_module_names = rust_relative_module_names;
  import_head_may_be_own_module = true;
  has_reexports = true;
  reexport_source = Reexports_from_public_directives;
  walks_inheritance = true;
  parent_resolution = Parent_in_own_scope;
}

(* Cairo 1 has Rust's modules, [use] paths and [impl] blocks; a Scarb
   package is its crate. [use a::b::c;] binds [c]. *)
let cairo : t = { rust with
  crate_manifest = Some "Scarb.toml";
  crate_root_stems = [ "lib" ];
  unaliased_import_binds = Last_segment_binds;
}

(* Package-scoped languages: a type/class lives in a package, resolved by
   the package declaration rather than the file path. *)
let package_scoped : t = { default with
  walks_inheritance = true;
  include_anonymous_funcs = false;
  unqualified_scope = `Per_package;
  package_directive_is_namespace = true;
  module_path_from_ast = extract_package_decl;
}

let java : t = { package_scoped with
  precedence =
    (function
      | Wildcard_import -> 0
      | Own_definition -> 1
      | Single_import -> 2
      | Package_member -> 3);
}

let kotlin : t = package_scoped

let csharp : t = { package_scoped with
  namespaces_nest = true;
}
(* The compilers of Windows separate the segments of an include with '\' as
   well as '/'; an include separates at both on every host. *)
let c_include_separators : char list = '\\' :: Import_string.slash

let cpp : t = { package_scoped with
  unqualified_scope = `Per_translation_unit;
  module_path_from_ast = namespace_decl_or_global;
  normalize_import_specifier = strip_c_header_ext;
  specifier_separators = c_include_separators;
  parent_resolution = Parent_by_lexical_scope;
}

let c : t = { default with
  unqualified_scope = `Per_translation_unit;
  package_directive_is_namespace = true;
  module_path_from_ast = namespace_decl_or_global;
  normalize_import_specifier = strip_c_header_ext;
  specifier_separators = c_include_separators;
}

let clojure : t = { default with
  module_path_from_ast = extract_clojure_ns_decl;
}

let elixir : t = { default with
  wildcard_import_omits_underscore_names = true;
  unqualified_scope = `Per_namespace;
  module_definition_is_namespace = true;
  unaliased_import_binds = Last_segment_binds;
}

let apex : t = { default with
  unqualified_scope = `Per_project;
  walks_inheritance = true;
}

let swift : t = { default with
  unqualified_scope = `Per_project;
  walks_inheritance = true;
}

let lua_global_definition (ent : G.entity option) : bool =
  Option.is_some ent && not (Receiver.is_static ent)

let lua_specifier_candidates ~(extra_exts : string list) (base_path : Fpath.t)
    : string list =
  (* the built-in '.lua' and any extension added via --lang-ext; a file is
     preferred over a package directory's init file, as in candidates_of_base,
     so a sibling with an added extension is not shadowed by a built-in init.
     Module_paths has already split the specifier at its dots, so the path is
     used as it is: splitting the last segment again would turn a directory
     such as 'lib.v2' into 'lib/v2' and miss its init file. *)
  let exts : string list = ".lua" :: extra_exts in
  List.map (fun (ext : string) -> Fpath.to_string base_path ^ ext) exts
  @ List.map
      (fun (ext : string) ->
        Fpath.add_seg base_path ("init" ^ ext) |> Fpath.to_string)
      exts

let lua : t = { default with
  unqualified_scope = `Per_project;
  project_scope_admits = lua_global_definition;
  dict_literal_is_object_definition = true;
  module_is_returned_value = true;
  walks_inheritance = true;
  specifier_separators = '.' :: Import_string.slash;
  specifier_candidates = lua_specifier_candidates;
  rewrite_module_path = rewrite_init_module_path ~init_basename:"init";
  discover_project =
    (fun ~(project_root : Fpath.t) ->
      let target =
        Fpath.append project_root (Fpath.v "*")
        |> Fpath.normalize |> Fpath.rem_empty_seg |> Fpath.to_string
      in
      { excludes = []; module_paths = [ ("*", [ target ]) ] });
}

let dart_package_name ~(project_root : Fpath.t) : string option =
  let pubspec = Fpath.add_seg project_root "pubspec.yaml" in
  let unquoted (value : string) : string =
    let n = String.length value in
    if n >= 2
       && (String.equal (String.sub value 0 1) "\""
           || String.equal (String.sub value 0 1) "'")
       && String.equal (String.sub value 0 1) (String.sub value (n - 1) 1)
    then String.sub value 1 (n - 2)
    else value
  in
  let before_comment (value : string) : string =
    match String.index_opt value '#' with
    | Some (hash : int) -> String.sub value 0 hash
    | None -> value
  in
  if not (Sys.file_exists (Fpath.to_string pubspec)) then None
  else
    match
      Nonfatal.catch ~default:None (fun () -> Some (UFile.read_file pubspec))
    with
    | None -> None
    | Some (content : string) ->
      List.find_map
        (fun (line : string) ->
          if String.starts_with ~prefix:"name:" line then
            let name =
              unquoted
                (String.trim
                   (before_comment
                      (String.sub line 5 (String.length line - 5))))
            in
            if String.length name > 0 then Some name else None
          else None)
        (String.split_on_char '\n' content)

let dart_discover ~(project_root : Fpath.t) : project_discovery =
  let lib =
    Fpath.add_seg (Fpath.add_seg project_root "lib") "*"
    |> Fpath.normalize |> Fpath.to_string
  in
  { excludes = [];
    module_paths =
      (match dart_package_name ~project_root with
       | Some (name : string) -> [ ("package:" ^ name ^ "/*", [ lib ]) ]
       | None -> []) }

let julia : t = { default with
  unqualified_scope = `Per_project;
}

(* Move: a module ([module 0x1::m { .. }]) is a namespace whose functions
   call each other by bare name, and [use 0x1::m;] binds [m]. *)
let module_scoped : t = { elixir with
  wildcard_import_omits_underscore_names = false;
}

(* A compilation unit is a module whose identifier is its file's basename,
   capitalised, in scope in every other file of the project ([A.f] for
   [dir/a.ml]). *)
let ocaml : t = { default with
  rewrite_module_path =
    (fun (path : string) -> String.capitalize_ascii (Filename.basename path));
}

(* The files of an R package share one namespace; a function is a lambda
   assigned to a name. *)
let r : t = { default with
  unqualified_scope = `Per_project;
  assigned_function_defines_identifier = true;
}

(* [source f] and [. f] run [f] in the current shell, so its functions are
   defined there; a literal [f] is resolved from the script's directory. The
   operands of [&&] and [||] are commands too: [[ -f f ]] && . f]. [! . f]
   runs [. f] and inverts only its exit status. *)
let rec shell_source_imports (e : G.expr) : (string * Tok.t) list =
  match e.G.e with
  | G.Call
      ( { G.e = G.IdSpecial (G.Op (G.And | G.Or), _); _ },
        (_, [ G.Arg left; G.Arg right ], _) ) ->
      shell_source_imports left @ shell_source_imports right
  | G.Call
      ({ G.e = G.IdSpecial (G.Op G.Not, _); _ }, (_, [ G.Arg command ], _)) ->
      shell_source_imports command
  | G.Call (callee, (_, args, _)) -> (
      match AST_generic_helpers.call_of_shell_command callee args with
      | Some
          ( { G.e = G.N (G.Id ((("source" | "."), tok), _)); _ },
            [
              G.Arg
                {
                  G.e =
                    G.Container
                      ( G.List,
                        ( _,
                          [ { G.e = G.L (G.String (_, (spec, _), _)); _ } ],
                          _ ) );
                  _;
                };
            ] ) ->
          [ (spec, tok) ]
      | _ -> [])
  | _ -> []

let bash : t = { default with
  specifier_kind = relative_first_specifier_kind;
  file_imports_of_expr = shell_source_imports;
}

(* [include "path";] binds every template and function of the file. *)
let circom : t = { default with
  specifier_kind = relative_first_specifier_kind;
}

let solidity : t = { default with
  walks_inheritance = true;
  method_member_scope = Members_in_class_scope;
  bases_listed_most_base_first = true;
  path_import_binds_all_names = true;
}

(* [import M] without an alias brings every name that [M] declares into
   scope; [import M as N] binds [N] to [M]. *)
let ql : t = { default with
  unaliased_import_binds = Every_name_binds;
}

let crystal : t = { default with
  walks_inheritance = true;
  include_anonymous_funcs = false;
  class_identity_is_constant_path = true;
  unqualified_scope = `Per_constant_path;
  parent_resolution = Parent_by_lexical_scope;
}

let dart_library_parts (ast : G.program) : string list =
  List.filter_map
    (fun (stmt : G.stmt) ->
      match stmt.G.s with
      | G.DirectiveStmt
          { G.d =
              G.OtherDirective
                ( ("part", _),
                  [ G.Modn
                      ( G.DottedName [ ((specifier : string), _) ]
                      | G.FileName ((specifier : string), _) ) ] );
            _ } -> Some specifier
      | _ -> None)
    ast

let dart : t = { default with
  wildcard_import_omits_underscore_names = true;
  library_parts_of_ast = dart_library_parts;
  walks_inheritance = true;
  method_member_scope = Inherited_members_after_lexical_scope;
  mixin_extends_lists_constraints = true;
  superclass_is_never_a_mixin = true;
  name_is_exported =
    (fun (name : string) ->
      String.length name > 0 && not (String.starts_with ~prefix:"_" name));
  class_body_extra_parents = mixins_last_applied_first;
  superclass_position = Superclass_after_mixins;
  specifiers_are_uris = true;
  specifier_kind = uri_specifier_kind;
  discover_project = dart_discover;
}

let vb : t = { default with
  unqualified_scope = `Per_package;
  walks_inheritance = true;
  module_definition_is_namespace = true;
  object_members_bind_in_namespace = true;
  namespaces_nest = true;
}

let for_lang (lang : Lang.t) : t =
  match lang with
  | Lang.Python | Lang.Python2 | Lang.Python3 -> python
  | Lang.Ruby -> ruby
  | Lang.Go -> go
  | Lang.Ts | Lang.Js -> typescript
  | Lang.Php | Lang.Hack -> php
  | Lang.Rust -> rust
  | Lang.Java -> java
  | Lang.Kotlin -> kotlin
  | Lang.Csharp -> csharp
  | Lang.Cpp -> cpp
  | Lang.C -> c
  | Lang.Clojure -> clojure
  | Lang.Elixir -> elixir
  | Lang.Apex -> apex
  | Lang.Swift -> swift
  | Lang.Vb -> vb
  | Lang.Lua -> lua
  | Lang.Dart -> dart
  | Lang.Julia -> julia
  | Lang.Crystal -> crystal
  | Lang.Scala -> scala
  | Lang.Solidity -> solidity
  | Lang.Cairo -> cairo
  | Lang.Circom -> circom
  | Lang.Ocaml -> ocaml
  | Lang.R -> r
  | Lang.Bash -> bash
  | Lang.Ql -> ql
  | Lang.Move_on_aptos | Lang.Move_on_sui -> module_scoped
  | _ -> default

let top_level_scope_is_project (cfg : t) : bool =
  match cfg.unqualified_scope with
  | `Per_project -> true
  | _ -> false

let forms_overload_groups ~(lang : Lang.t) ~(cfg : t) : bool =
  Lang_config.overloads_by_type lang || top_level_scope_is_project cfg
