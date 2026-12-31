(* Yoann Padioleau, Iago Abal
 *
 * Copyright (C) 2020-2022 Semgrep Inc.
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Lesser General Public License
 * version 2.1 as published by the Free Software Foundation, with the
 * special exception on linking described in file LICENSE.
 *
 * This library is distributed in the hope that it will be useful, but
 * WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the file
 * LICENSE for more details.
 *)
open Common
open AST_generic
open Naming_utils
module H = AST_generic_helpers
module Log = Log_naming.Log

(* see error() below *)
let error_report = false

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* The goal of this module is to resolve names, a.k.a naming or
 * scope resolution, and to do it in a generic way on the generic AST.
 * update: this module is also (ab)used to propagate type information
 * used in semgrep for matching typed metavariables.
 *
 * In a compiler you often have those phases:
 *  - lexing
 *  - parsing
 *  - naming (the goal of this file)
 *  - typing
 *  - intermediate code generation
 *  - optimizing
 *  - ...
 *
 * The goal of the naming phase is to simplify following phases by having
 * each use of an entity clearly linked to its definition. For example,
 * when you see in the AST the use of the identifier 'a', this 'a'
 * could reference a local variable, or a parameter, or a global,
 * or a global defined in another module but imported in the current
 * namespace, or a variable defined in a nested block that "shadows" an
 * enclosing variable with the same name.
 * By resolving once and for all all uses of an entity to its definition,
 * for example by renaming some shadow variables (see AST_generic.gensym),
 * we simpify further phases, which don't have to maintain anymore a
 * complex environment to deal with scoping issues
 * (see the essence Of Python paper "Python: The Full Monty" where they
 * show that even complex IDEs still do not correctly handle Python
 * scoping rules and perform wrong renaming refactorings).
 *
 * Resolving names by tagging identifiers is also useful for
 * codemap/efuns to colorize identifiers (locals, params, globals, unknowns)
 * differently.
 *
 * alternatives:
 *  - CURRENT: generic naming and use of a 'ref resolved_name' to annotate
 *    the generic AST. Note that the use of a ref that can be shared with
 *    the lang-specific AST (e.g., ast_go.ml) allows tools like codemap/efuns
 *    to benefit from the generic naming analysis while still caring only
 *    about the lang-specific AST (even though we may want at some point
 *    to have a generic highlighter).
 *  - define a separate type for a named ast, e.g., nast.ml (as done in
 *    hack/skip) instead of modifying refs, with a unique identifier
 *    for each entity. However, this is tedious to
 *    write as both types are almost identical (maybe a functor could help,
 *    or a generic aast type as in recent hack code). Moreover, this is really
 *    useful for complex global analysis (or at least semi-global as in
 *    OCaml where you still need to open many .cmi when you locally type a .ml)
 *    such as typing where we want to resolve every use of a global.
 *    For semgrep, where we might for quite some time restrict ourselves to
 *    local analysis, maybe the ref implementation technique is good enough.
 *  - implement a resolve_xxx.ml for each language instead of doing it
 *    on the generic AST. That is what I was doing previously, which
 *    has some advantages (some language-specific constructs that introduce
 *    new variables, for example Python comprehensions, are hard to analyze
 *    once converted to the generic AST because they are under an
 *    Other_xxx category)
 *    update: actually comprehensions are now a regular AST element
 *    However, there's potentially lots of code
 *    duplication for each language and it's easy for a language to fall
 *    behind.
 *    A nice compromise might be to do most of the work in naming_ast.ml
 *    but still have lang-specific resolve_xxx.ml to tag special
 *    constructs that override what naming_ast.ml would do.
 *    See set_resolved()
 *
 * TODO:
 *  - generalize the original "resolvers":
 *    * resolve_go.ml
 *    * resolve_python.ml
 *    * ast_js_build.ml
 *    * check_variables_cpp.ml
 *    * check_variables_php.ml
 *  - introduce extra VarDef for languages that do not have them like
 *    Python/PHP where the first use is a def (which in turn requires
 *    special construct like 'global' or 'nonlocal' to disable this).
 *  - go:
 *    * handle DShortVars and Foreach local vars, DMethod receiver parameter,
 *      and TypeName for new types
 *    * in theory if/for/switch with their init declare new scope, as well
 *      as Block
 *    * should do first pass to get all toplevel decl as you can use
 *      forward ref in Go
 *  - get rid of the original "resolvers":
 *    * resolve_xxx.ml
 *    * ast_js_build.ml
 *    * check_variables_xxx.ml
 *  - get rid of or unify scope_code.ml, scope_php.ml, and
 *    ast_generic.resolved_name
 *  - resolve also types! in java if you import org.foo.Bar then later
 *    you can simply use Bar x; for a type, but we don't currently resolve
 *    those.
 *
 * history:
 *  - PHP deadcode detector with global analysis and global code database
 *  - local name resolution for PHP and C/C++ in check_variables_cpp.ml and
 *    check_variables_php.ml for codemap semantic highlighting of identifiers
 *    (mainly local vs params vs globals vs unknown) and for checkModule
 *    (scheck ancestor). Use of a ref for C/C++.
 *  - graph_code_xxx.ml global name resolution for PHP, then Java,
 *    then ML, then ML via cmt, then Clang ASTs, then C, then Javascript
 *  - separate named AST (nast.ml) and naming phase for Hack
 *  - local name resolution for code highlighting for Javascript, then Python
 *    to better colorize identifiers in codemap/efuns, but separate from
 *    a variable checker (resolve_xxx.ml instead of check_variables_xxx.ml)
 *  - AST generic and its resolved_name ref
 *  - simple resolve_python.ml with variable and import resolution
 *  - separate resolve_go.ml with import resolution
 *  - try to unify those resolvers in one file, naming_ast.ml
 *  - resolve names for OCaml constructs and factorize name resolution
 *    in better 'name' type and 'kname' hook.
 *)

(*****************************************************************************)
(* Scope *)
(*****************************************************************************)

type namespace_hash = Lang_namespaces.namespace_hash

(* this includes the "single unique id" (sid) *)
type resolved_name = AST_generic.resolved_name

type scope_info = {
  (* variable kind and sid *)
  entname : resolved_name;
  (* variable type, if known *)
  enttype : type_ option;
}

(* A scope binds names per namespace of the language, by the namespace's hash
   (see [Lang_namespaces]): a lookup reads only the namespaces it searches. *)
type scope = (namespace_hash * (string, scope_info) Assoc.t) list

type scopes = {
  global : scope ref;
  (* function, nested blocks, nested functions (lambdas) *)
  blocks : scope list ref;
  (* useful for python, kind of global scope but for entities *)
  imported : scope ref;
      (* todo?
       * - class? right now we abuse EnclosedVar in resolved_name_kind.
       * - function? for 'var' in JS
       *)
}

let default_scopes () = { global = ref []; blocks = ref []; imported = ref [] }

(* because we use a Visitor instead of a clean recursive
 * function passing down an environment, we need to emulate a scoped
 * environment by using save_excursion.
 *)

let with_new_function_scope params scopes f =
  Common.save_excursion_unsafe scopes.blocks (params :: !(scopes.blocks)) f

let with_new_block_scope scopes f =
  Common.save_excursion_unsafe scopes.blocks ([] :: !(scopes.blocks)) f

let rec add_to_scope (ns : namespace_hash) (s : string) (resolved : scope_info)
    (scope : scope) : scope =
  match scope with
  | [] -> [ (ns, [ (s, resolved) ]) ]
  | (entry_ns, entries) :: scope when Int.equal ns entry_ns ->
      (entry_ns, (s, resolved) :: entries) :: scope
  | namespace :: scope -> namespace :: add_to_scope ns s resolved scope

let rec entries_of (ns : namespace_hash) (scope : scope) :
    (string, scope_info) Assoc.t =
  match scope with
  | [] -> []
  | (entry_ns, entries) :: scope ->
      if Int.equal ns entry_ns then entries else entries_of ns scope

let add_current_scope (ns : namespace_hash) (id : ident) (resolved : scope_info)
    (scopes : scopes) : unit =
  let s = H.str_of_ident id in
  match !(scopes.blocks) with
  | [] -> scopes.global := add_to_scope ns s resolved !(scopes.global)
  | xs :: xxs -> scopes.blocks := add_to_scope ns s resolved xs :: xxs

(* for Python *)
let add_imported_scope (ns : namespace_hash) (id : ident)
    (resolved : scope_info) (scopes : scopes) : unit =
  scopes.imported :=
    add_to_scope ns (H.str_of_ident id) resolved !(scopes.imported)

let add_global_scope (ns : namespace_hash) (id : ident) (resolved : scope_info)
    (scopes : scopes) : unit =
  scopes.global := add_to_scope ns (H.str_of_ident id) resolved !(scopes.global)

(* for JS 'var' *)
let _add_ident_function_scope _id _resolved _scopes = raise Todo
let untyped_ent name = { entname = name; enttype = None }

let rec find_entry (s : string) (p : scope_info -> bool)
    (entries : (string, scope_info) Assoc.t) : scope_info option =
  match entries with
  | [] -> None
  | (entry_s, res) :: entries ->
      if String.equal s entry_s && p res then Some res
      else find_entry s p entries

let find_in_scope_where (ns : namespace_hash) (s : string)
    (p : scope_info -> bool) (xs : scope) : scope_info option =
  find_entry s p (entries_of ns xs)

(* The binding of [s] in the first namespace of [group] that has one in [xs],
   with that namespace. *)
let find_in_scope (group : namespace_hash list) (s : string) (xs : scope) :
    (namespace_hash * scope_info) option =
  let find (ns : namespace_hash) : (namespace_hash * scope_info) option =
    find_in_scope_where ns s (fun _ -> true) xs
    |> Option.map (fun (res : scope_info) -> (ns, res))
  in
  match group with
  | [ ns ] -> find ns
  | _ -> List.find_map find group

let rec lookup_group ~(class_attr : bool) (group : namespace_hash list)
    (s : string) (xxs : scope list) : (namespace_hash * scope_info) option =
  match xxs with
  | [] -> None
  | xs :: xxs -> (
      match find_in_scope group s xs with
      | None -> lookup_group ~class_attr group s xxs
      | Some ((_, res) as found) when class_attr -> (
          match res.entname with
          | EnclosedVar, _ -> Some found
          (* If we are looking for a class attribute, and we encounter something
           * else, e.g. a 'Parameter', then we should keep looking. This happens
           * e.g. in this situation:
           *
           *     class Test {
           *         private int x;
           *         public void test(int x) {
           *             foo(this.x);           // <--- this.x is not shadowed by
           *                                    //      the `x` parameter.
           *         }
           *     }
           *)
          | __else__ -> lookup_group ~class_attr group s xxs)
      | Some found -> Some found)

let lookup_groups ~(class_attr : bool) (groups : namespace_hash list list)
    (s : string) (xxs : scope list) : (namespace_hash * scope_info) option =
  List.find_map
    (fun (group : namespace_hash list) -> lookup_group ~class_attr group s xxs)
    groups

(* see also lookup_scope_opt below taking as a parameter the environment *)
let lookup (ns : namespace_hash) (s : string) (xxs : scope list) :
    scope_info option =
  lookup_group ~class_attr:false [ ns ] s xxs |> Option.map snd

(* for Python, PHP: the bindings of the file, whose imports and functions are
   in the imported scope *)
let lookup_global_scope (ns : namespace_hash) ((s, _) : ident)
    (scopes : scopes) : scope_info option =
  lookup ns s [ !(scopes.global); !(scopes.imported) ]

(* for Python, PHP *)
let lookup_nonlocal_scope (ns : namespace_hash) (id : ident) (scopes : scopes)
    : scope_info option =
  let s, tok = id in
  match !(scopes.blocks) with
  | _ :: xxs -> lookup ns s xxs
  | [] ->
      let _ = error tok "no outerscope" in
      None

(* for a PHP closure [use]: the variable of the scope enclosing the closure,
 * the file's variables when the closure is at the top level *)
let lookup_enclosing_scope (ns : namespace_hash) ((s, _) : ident)
    (scopes : scopes) : scope_info option =
  match !(scopes.blocks) with
  | _ :: xxs -> lookup ns s (xxs @ [ !(scopes.global) ])
  | [] -> None

let has_block_scope (lang : Lang.t) =
  match lang with
  (* These languages don't have block scope *)
  | Ruby
  | Python
  | Php ->
      false
  | _js_ when Lang.is_js lang -> false
  (* The rest do. *)
  | _else_ -> true

(*****************************************************************************)
(* Environment *)
(*****************************************************************************)
type context =
  | AtToplevel
  | InClass
  (* separate InMethod? InLambda? just look for InFunction::InClass::_ *)
  | InFunction

module SIdSet = Set.Make (SId)

(* The namespaces of the file's language (see [Lang_namespaces]), by their
   hashes. *)
type namespaces = {
  variables : namespace_hash;
  of_definition : Lang_namespaces.definition_kind -> namespace_hash list;
  searched_by : Lang_namespaces.use_position -> namespace_hash list list;
  class_rebinds_import : Lang_namespaces.import_rebinding;
  class_in_scope_in_its_definition : bool;
  attribute_in_type_parameter_scope :
    Lang_namespaces.definition_kind -> attribute -> bool;
  resolved_without_generic_arguments : bool;
  type_namespaces : namespace_hash list;
  imports_bind_modules : bool;
  locals_in_scope_before_binding : bool;
  class_bindings_limited_to_class_block : bool;
  dynamic_binding_builtin :
    at_module_level:bool -> parent:expr option -> any -> string option;
  (* whether an expression can refer to a name in a type namespace *)
  expressions_refer_to_types : bool;
  (* whether a class, and an import, binds its name as a value, in the
     namespace of variables *)
  classes_bind_values : bool;
  imports_bind_values : bool;
}

(* The names that the bindings of one scope (the file, a class block or a
   function) bind, read before resolution: a name that a scope reaching a use
   binds as a value is not marked there as a type or a module, as the value
   may be in scope at the use. *)
type scope_bindings = {
  (* the names bound as values: variables, fields, properties, constants,
     parameters, functions and, where a class binds a value, classes *)
  value_names : Common.SSet.t;
  (* for each name that imports bind, whether each of these imports binds a
     module *)
  import_names : bool list Common.SMap.t;
  (* whether the scope may bind values whose names are not known here: a
     wildcard import that may bind values, a static one, as Java's
     [import static p.C.*], or one of a language whose imports bind values;
     or a builtin that binds names of the module at run time; or the other
     parts of a partial class *)
  binds_unknown_values : bool;
  class_block : bool;
}

type env = {
  ctx : context list ref;
  (* handle locals/params/globals, block vas, enclosed vars (closures).
   * handle also basic typing information now for Java/Go.
   *)
  names : scopes;
  namespaces : namespaces;
  (* functions bind in a namespace apart from variables *)
  function_namespace : bool;
  (* Inside a PHP function body, the number of enclosing block scopes it
   * hides: it sees no enclosing local and no file variable, only what a
   * [global] directive or a closure [use] plants in it. None outside any
   * function body, where the file scope is visible. *)
  hidden_blocks : int option ref;
  in_lvalue : bool ref;
  in_type : bool ref;
  lang : Lang.t;
  (* The real file being resolved.  A resolved name's sid carries its
     definition token's place within this file (see [AST_generic.SId]);
     naming processes a single file, so the token's file and this one
     coincide. *)
  file : string;
  (* The next binding number of this file; bindings are counted in
     traversal order, so two parses of the same bytes agree. *)
  next_binding : int ref;
  (* Rust: the constants and unit structs declared so far, to which an
     identifier pattern refers instead of binding a new variable. *)
  path_pattern_items : SIdSet.t ref;
  (* Rust: the unit variants of each enum of the file, by enum. *)
  enum_unit_variants : (string, ident list) Hashtbl.t;
  (* whether a use that refers to a type or a module is marked *)
  marks_types_and_modules : bool;
  (* the bindings on which a mark of a type or a module depends, of the
     scopes that enclose the visit, innermost first; empty where no use is
     marked *)
  scope_bindings : scope_bindings list ref;
}

let fresh_binding (env : env) : int =
  let binding = !(env.next_binding) in
  env.next_binding := binding + 1;
  binding

(* The groups of each use position are computed once, not at each lookup. *)
let mem_namespace (ns : namespace_hash) (namespaces : namespace_hash list) :
    bool =
  List.exists (Int.equal ns) namespaces

(* Whether a directive is a static import, as Java's [import static p.C.m]. *)
let is_static_directive (d : directive) : bool =
  H.has_keyword_attr Static d.d_attrs

let namespaces_of ((module N) : (module Lang_namespaces.NAMESPACES)) :
    namespaces =
  let groups (position : Lang_namespaces.use_position) :
      namespace_hash list list =
    List_.map (List_.map N.namespace_hash) (N.searched_by position)
  in
  let expression = groups Expression
  and callee = groups Callee
  and type_position = groups Type_position
  and elaborated_type = groups Elaborated_type
  and qualifier = groups Qualifier
  and name = groups Name
  and base_class = groups Base_class in
  let variables = N.namespace_hash N.variables in
  let type_namespaces = List_.map N.namespace_hash N.type_namespaces in
  {
    variables;
    of_definition =
      (fun (kind : Lang_namespaces.definition_kind) ->
        List_.map N.namespace_hash (N.of_definition kind));
    searched_by =
      (function
      | Expression -> expression
      | Callee -> callee
      | Type_position -> type_position
      | Elaborated_type -> elaborated_type
      | Qualifier -> qualifier
      | Name -> name
      | Base_class -> base_class);
    class_rebinds_import = N.class_rebinds_import;
    class_in_scope_in_its_definition = N.class_in_scope_in_its_definition;
    attribute_in_type_parameter_scope = N.attribute_in_type_parameter_scope;
    resolved_without_generic_arguments = N.resolved_without_generic_arguments;
    type_namespaces;
    imports_bind_modules = N.imports_bind_modules;
    locals_in_scope_before_binding = N.locals_in_scope_before_binding;
    class_bindings_limited_to_class_block =
      N.class_bindings_limited_to_class_block;
    dynamic_binding_builtin = N.dynamic_binding_builtin;
    expressions_refer_to_types =
      List.exists
        (List.exists (fun (ns : namespace_hash) -> mem_namespace ns type_namespaces))
        expression;
    classes_bind_values =
      mem_namespace variables (List_.map N.namespace_hash (N.of_definition Class));
    imports_bind_values =
      mem_namespace variables
        (List_.map N.namespace_hash (N.of_definition Import));
  }

let default_env (namespaces : namespaces) (lang : Lang.t) (file : string)
    (file_bindings : scope_bindings option) : env =
  {
    ctx = ref [ AtToplevel ];
    names = default_scopes ();
    namespaces;
    function_namespace =
      (match namespaces.of_definition Function with
      | [] -> false
      | function_namespaces ->
          not (List.exists (Int.equal namespaces.variables) function_namespaces));
    hidden_blocks = ref None;
    in_lvalue = ref false;
    in_type = ref false;
    lang;
    file;
    next_binding = ref 1;
    path_pattern_items = ref SIdSet.empty;
    enum_unit_variants = Hashtbl.create 8;
    marks_types_and_modules = Option.is_some file_bindings;
    scope_bindings = ref (Option.to_list file_bindings);
  }

(*****************************************************************************)
(* Environment Helpers *)
(*****************************************************************************)

let with_new_context ctx env f =
  Common.save_excursion_unsafe env.ctx (ctx :: !(env.ctx)) f

let top_context env =
  match !(env.ctx) with
  | [] -> raise Impossible
  | x :: _xs -> x

let set_resolved env id_info x =
  (* TODO? maybe do it only if we have something better than what the
   * lang-specific resolved found?
   *)
  id_info.id_resolved := Some x.entname;
  (* This is defensive programming against the possibility of introducing
   * cycles in the AST.
   * Indeed, when we are inside a type, especially in  (OtherType (OT_Expr)),
   * we don't want set_resolved to set the type on some Id because
   * this could lead to cycle in the AST because of id_type
   * that will reference a type, that could containi an OT_Expr, containing
   * an Id, that could contain the same id_type, and so on.
   * See tests/naming/python/shadow_name_type.py for a pathological example
   * See also tests/rust/parsing/misc_recursion.rs for another example.
   *)
  if not !(env.in_type) then id_info.id_type := x.enttype

(* the block scopes a lookup may see, innermost first *)
let visible_blocks env =
  let blocks = !(env.names.blocks) in
  match !(env.hidden_blocks) with
  | None -> blocks
  | Some hidden ->
      let visible = List.length blocks - hidden in
      List.filteri (fun (i : int) (_ : scope) -> i < visible) blocks

let variables (env : env) : namespace_hash = env.namespaces.variables

let namespace_of (env : env) (kind : Lang_namespaces.definition_kind) :
    namespace_hash list =
  env.namespaces.of_definition kind

let bind (env : env) (kind : Lang_namespaces.definition_kind)
    (add : namespace_hash -> ident -> scope_info -> scopes -> unit)
    (id : ident) (resolved : scope_info) : unit =
  List.iter
    (fun (ns : namespace_hash) -> add ns id resolved env.names)
    (namespace_of env kind)

(* accessors *)
(* The binding of a use at [position], with the namespace it is found in. *)
let lookup_position_in_namespace_opt ~(class_attr : bool)
    (position : Lang_namespaces.use_position) ((s, _) : ident) (env : env) :
    (namespace_hash * scope_info) option =
  let scopes = env.names in

  let actual_scopes =
    match !(scopes.blocks) with
    | [] -> [ !(scopes.global); !(scopes.imported) ]
    | xs :: xxs -> (
        match env.lang with
        | Lang.Python ->
            if
              !(env.in_lvalue)
              (* just look current scope! no access to nested scopes or global *)
            then [ xs; !(scopes.imported) ]
            else [ xs ] @ xxs @ [ !(scopes.global); !(scopes.imported) ]
        | Lang.Php ->
            (* just look current scope! no access to nested scopes or global:
             * a function body sees its own locals, what a [global] directive
             * or a closure [use] planted in it, the file's functions and
             * constants (no [$] sigil), not the file's variables; an arrow
             * function sees the scopes enclosing it, the file's variables
             * included when no function body is in between *)
            let file_scope =
              if
                Option.is_none !(env.hidden_blocks)
                || not (String.starts_with ~prefix:"$" s)
              then [ !(scopes.global) ]
              else []
            in
            visible_blocks env @ file_scope @ [ !(scopes.imported) ]
        | _ -> [ xs ] @ xxs @ [ !(scopes.global); !(scopes.imported) ])
  in
  lookup_groups ~class_attr (env.namespaces.searched_by position) s
    actual_scopes

let lookup_position_opt ~(class_attr : bool)
    (position : Lang_namespaces.use_position) (id : ident) (env : env) :
    scope_info option =
  lookup_position_in_namespace_opt ~class_attr position id env
  |> Option.map snd

(* The bindings of the scopes whose bindings may be in scope at the visit:
   the innermost scope, and each enclosing scope but a class block whose
   bindings are limited to it. *)
let reaching_scope_bindings (env : env) : scope_bindings list =
  match !(env.scope_bindings) with
  | [] -> []
  | innermost :: enclosing ->
      innermost
      :: List.filter
           (fun (bindings : scope_bindings) ->
             not
               (bindings.class_block
               && env.namespaces.class_bindings_limited_to_class_block))
           enclosing

(* Whether the bindings of a scope may bind [s] as a value. *)
let may_bind_value (s : string) (bindings : scope_bindings) : bool =
  bindings.binds_unknown_values || Common.SSet.mem s bindings.value_names

(* Whether a use of [s] found in [ns] refers to a type: [ns] holds types
   only, and neither a value [s] nor a wildcard import that may bind values,
   of a scope that reaches the use, may hide the type, as a field that a
   class inherits or a static import brings in does (JLS 6.4.2, C# 12.8.4). *)
let refers_to_type (env : env) (ns : namespace_hash) (s : string) : bool =
  env.marks_types_and_modules
  && mem_namespace ns env.namespaces.type_namespaces
  && not (List.exists (may_bind_value s) (reaching_scope_bindings env))

(* Whether a use of [s], unresolved or resolved to a module, refers to the
   module that an import binds: every binding of [s] in the scopes that reach
   the use is an import of a module, as in [try: import simplejson as json]
   followed by [except ImportError: import json], and no wildcard import may
   bind [s]. *)
let refers_to_module (env : env) (s : string) : bool =
  env.marks_types_and_modules && env.namespaces.imports_bind_modules
  &&
  let reaching = reaching_scope_bindings env in
  (not (List.exists (may_bind_value s) reaching))
  &&
  match
    List.concat_map
      (fun (bindings : scope_bindings) ->
        Option.value (Common.SMap.find_opt s bindings.import_names) ~default:[])
      reaching
  with
  | [] -> false
  | imports -> List.for_all Fun.id imports

let set_type_or_module (id_info : id_info) : unit =
  id_info.id_flags := IdFlags.set_type_or_module !(id_info.id_flags)

(* Whether [e] is the dotted name whose names, last first, are [rev_names],
   and whose first name is not resolved: [p.q] for [[q; p]]. *)
let rec is_unresolved_dotted_name (e : expr) (rev_names : string list) : bool
    =
  match (e.e, rev_names) with
  | N (Id ((s, _), id_info)), [ name ] ->
      String.equal s name && Option.is_none !(id_info.id_resolved)
  | DotAccess (e1, _, FN (Id ((s, _), _))), name :: rev_names ->
      String.equal s name && is_unresolved_dotted_name e1 rev_names
  | _ -> false

let lookup_scope_opt ?(class_attr = false) (id : ident) (env : env) :
    scope_info option =
  lookup_position_opt ~class_attr Expression id env

(* The bare name of a field or method identifies a member of the receiver,
 * never a binding in scope, so it takes no identity from a same-named binding. It
 * still takes its type: a struct field declaration is recorded in the file
 * scope as a typed global, a constructor parameter 'http: Ty' types the
 * field 'this.http' (see tests/rules/js_constructor_naming), and a typed
 * metavariable reads the type off the bare name. *)
let type_field_of_binding env (resolved : scope_info option) id_info =
  match resolved with
  | Some { enttype = Some { t = TyFun _; _ }; _ }
  | Some { enttype = None; _ }
  | None ->
      ()
  | Some { enttype = Some ty; _ } ->
      if Option.is_none !(id_info.id_type) && not !(env.in_type) then
        id_info.id_type := Some ty

let type_field_from_scope env id id_info =
  type_field_of_binding env (lookup_scope_opt id env) id_info

(* Decides whether an implicit assignment [x = e] rebinds an existing
 * variable (Some _) or declares a new one (None).
 *
 * Python: assignment makes a name function-local unless a [global] /
 * [nonlocal] directive binds it — and directives plant their resolution
 * in the current block scope (see the UseOuterDecl case) — so only the
 * current block scope (parameters, prior locals, directive entries)
 * suppresses the implicit declaration. A name that merely resolves in an
 * enclosing / global / imported scope is shadowed by the assignment
 * (e.g. a function-local [query = ...] under a module-level [def query]).
 * Exception: the rules ecosystem relies on flow-insensitive naming for
 * imports ([import pdb as db] then [db = "a string"] with later [db.Pdb]
 * uses still expected to match, cf. python/lang/correctness/pdb.yaml in
 * semgrep-rules), so an Imported* resolution anywhere on the chain still
 * suppresses the declaration.
 *
 * PHP: a function body sees nothing from enclosing scopes except what a
 * [global $x;] directive binds (planted in the current block scope by
 * the UseOuterDecl case) or a closure [use] captures, so only the
 * current block scope suppresses the declaration. Variables carry their
 * [$] sigil so they can never collide with function/import names; no
 * import exception is needed.
 *
 * Ruby / Crystal: blocks and procs close over enclosing locals, so an
 * assignment anywhere on the block chain rebinds them; top-level locals
 * live in the global scope and stay visible (script-style code). What
 * assignment does shadow is a same-named top-level [def]: defs live in
 * the imported scope, which is excluded here.
 *
 * Other implicit-declaration languages keep the full-chain lookup: a JS
 * bare assignment genuinely mutates the outer binding.
 *)
let lookup_for_implicit_assign_opt (id : ident) (env : env) :
    scope_info option =
  let s, _ = id in
  let lookup = lookup (variables env) in
  match (env.lang, !(env.names.blocks)) with
  | Lang.Python, current_block :: _ -> (
      match lookup s [ current_block ] with
      | Some _ as resolved -> resolved
      | None -> (
          match lookup_scope_opt id env with
          | Some { entname = (ImportedEntity _ | ImportedModule _), _; _ } as
            resolved ->
              resolved
          | Some _
          | None ->
              None))
  | Lang.Php, current_block :: _ -> lookup s [ current_block ]
  | (Lang.Ruby | Lang.Crystal), blocks ->
      (* Blocks close over enclosing locals, and top-level locals stay
         visible; [blocks] is empty at the top level, where the chain is
         just the global scope.  The imported scope — where top-level
         [def]s live — is excluded either way: that is what assignment
         shadows (locals and methods are separate namespaces). *)
      lookup s (blocks @ [ !(env.names.global) ])
  | _ -> lookup_scope_opt id env

(*****************************************************************************)
(* Error management *)
(*****************************************************************************)

let error tok s =
  if error_report then raise (Parsing_error.Other_error (s, tok))
  else Log.err (fun m -> m "%s at %s" s (Tok.stringpos_of_tok tok))

(*****************************************************************************)
(* Typing Helpers *)
(*****************************************************************************)

(* should use TyBuiltin instead? *)
let make_type type_string tok =
  Some (TyN (Id ((type_string, tok), empty_id_info ())) |> AST_generic.t)

(* This is only one part of the code to handle typed metavariables. Here
 * the goal is to help is setting the id_info.id_type for a few
 * identifiers in VarDef or Assign. Then, Generic_vs_generic.m_compatible_type
 * can leverage the info.
 *)
let rec get_resolved_type lang (vinit, vtype) =
  match vtype with
  | None
  | Some { t = TyAny _; _ } -> (
      (* Currently these vary between languages *)
      (* Alternative is to define a TyInt, TyBool, etc. in the generic AST *)
      (* so this would be more portable across languages *)
      match vinit with
      | Some { e = L (Bool (_, tok)); _ } -> make_type "bool" tok
      | Some { e = L (Int (_, tok)); _ } -> make_type "int" tok
      | Some { e = L (Float (_, tok)); _ } -> make_type "float" tok
      | Some { e = L (Char ((_, tok), _)); _ } -> make_type "char" tok
      | Some { e = L (String (_, (_, tok), _)); _ } ->
          let string_str =
            match lang with
            | Lang.Go -> "str"
            | Lang.Js
            | Lang.Ts ->
                "string"
            | _ -> "string"
          in
          make_type string_str tok
      | Some { e = L (Regexp ((_, (_, tok), _), _)); _ } ->
          make_type "regexp" tok
      | Some { e = RegexpTemplate ((l, _fragments, _r), _); _ } ->
          (* TODO: need proper location instead of just the opening '/'? *)
          make_type "regexp" l
      | Some { e = L (Unit tok); _ } -> make_type "unit" tok
      | Some { e = L (Null tok); _ } -> make_type "null" tok
      | Some { e = L (Imag (_, tok)); _ } -> make_type "imag" tok
      (* alt: lookup id in env to get its type, which would be cleaner *)
      | Some { e = N (Id (_, { id_type; _ })); _ } -> !id_type
      | Some { e = New (_, tp, _, (_, _, _)); _ } -> Some tp
      (* Scala companion-object apply: [Map(...)],
       * [mutable.Map[K, V]()], [HashMap[K, V]()]. The head of
       * the callee gives the type; when the call is
       * parameterised, we preserve the type arguments as
       * [TyApply]. Scala-gated so other languages' inference
       * paths are untouched; non-Map capitalised heads (e.g.
       * [List(...)]) are harmless — the library-call
       * recognisers gate against the Map family list. *)
      | Some { e = Call (callee, _); _ } when lang =*= Lang.Scala ->
          let name_of_simple_expr (e : expr) =
            match e.e with
            | N (Id (id, _)) -> Some id
            | N (IdQualified { name_last = id, _; _ }) -> Some id
            | DotAccess (_, _, FN (Id (id, _))) -> Some id
            | DotAccess
                (_, _, FN (IdQualified { name_last = id, _; _ })) ->
                Some id
            | _ -> None
          in
          let head_name_and_targs (e : expr) =
            match e.e with
            | OtherExpr (("InstanciatedExpr", _), E inner :: rest) ->
                let targs =
                  List.filter_map
                    (function T t -> Some t | _ -> None)
                    rest
                in
                Option.map
                  (fun id -> (id, targs))
                  (name_of_simple_expr inner)
            | _ ->
                Option.map (fun id -> (id, [])) (name_of_simple_expr e)
          in
          (match head_name_and_targs callee with
           | Some ((s, tok), []) when String_.is_capitalized s ->
               make_type s tok
           | Some ((s, tok), targs) when String_.is_capitalized s ->
               let head_ty =
                 TyN (Id ((s, tok), empty_id_info ())) |> AST_generic.t
               in
               let args =
                 Tok.unsafe_fake_bracket (List.map (fun t -> TA t) targs)
               in
               Some (TyApply (head_ty, args) |> AST_generic.t)
           | _ -> None)
      | Some { e = Ref (tok, exp); _ } ->
          Option.bind
            (get_resolved_type lang (Some exp, None))
            (fun x -> Some (t @@ TyPointer (tok, x)))
      | _ -> None)
  | Some _ -> vtype

(*****************************************************************************)
(* Other Helpers *)
(*****************************************************************************)

let is_resolvable_name_ctx env lang =
  match top_context env with
  | AtToplevel
  | InFunction ->
      true
  | InClass -> (
      match lang with
      (* true for Java so that we can type class fields *)
      | Lang.Java
      | Lang.Kotlin
      | Lang.Apex
      | Lang.Csharp
      | Lang.Vb
      (* true for JS/TS so that we can resolve class methods *)
      | Lang.Js
      | Lang.Ts
      | Lang.Php
      | Lang.Scala
      | Lang.C
      | Lang.Cpp ->
          true
      | _ -> false)

let resolved_name_kind env lang =
  match top_context env with
  | AtToplevel -> Global
  | InFunction -> LocalVar
  | InClass -> (
      match lang with
      (* true for Java so that we can type class fields.
       * alt: use a different scope.class?
       *)
      | Lang.Java
      | Lang.Kotlin
      | Lang.Apex
      | Lang.Csharp
      | Lang.Vb
      (* true for JS/TS to resolve class methods. *)
      | Lang.Js
      | Lang.Ts
      | Lang.Php
      | Lang.Scala
      | Lang.C (* can happen for macros inside structs *)
      | Lang.Cpp ->
          EnclosedVar
      | _ -> raise Impossible)

(* !also set the id_info of the parameter as a side effect! *)
let params_of_parameters (env : env) (params : parameters) :
    (string, scope_info) Assoc.t =
  params |> Tok.unbracket
  |> List_.filter_map (function
       | Param { pname = Some id; pinfo = id_info; ptype = typ; _ }
       | ParamReceiver { pname = Some id; pinfo = id_info; ptype = typ; _ } ->
           let sid = SId.of_tok ~binding:(fresh_binding env) ~file:env.file (snd id) in
           let resolved = { entname = (Parameter, sid); enttype = typ } in
           set_resolved env id_info resolved;
           Some (H.str_of_ident id, resolved)
       (* Destructuring parameter: the synthetic [parameter_classic]
        * carries a [!!_implicit_param!] binder that needs to be resolved
        * as a regular Parameter, so AST_to_IL can generate a
        * [pattern_assign_statements] prelude referencing it. The inner
        * pattern's leaves are declared as LocalVars when
        * [visit_function_definition] iterates [x.fparams] inside the
        * function scope and visits each pattern. *)
       | ParamPattern (_pat, { pname = Some id; pinfo = id_info; ptype = typ; _ }) ->
           let sid = SId.of_tok ~binding:(fresh_binding env) ~file:env.file (snd id) in
           let resolved = { entname = (Parameter, sid); enttype = typ } in
           set_resolved env id_info resolved;
           Some (H.str_of_ident id, resolved)
       (* Ruby [&callback] block parameter and PHP [&$var] by-reference
        * parameter are both produced as
        * [OtherParam("Ref", [Pa(Param(...))])] by their respective AST
        * converters. Treat the inner [Param] as a regular parameter so
        * references to it in the body resolve correctly. Scoped to these
        * two languages to avoid accidentally shadowing any other future
        * use of the [("Ref", _)] tag. *)
       | OtherParam
           ( ("Ref", _),
             [ Pa (Param { pname = Some id; pinfo = id_info; ptype = typ; _ })
             ] )
         when (match env.lang with
               | Lang.Ruby | Lang.Php -> true
               | _ -> false) ->
           let sid = SId.of_tok ~binding:(fresh_binding env) ~file:env.file (snd id) in
           let resolved = { entname = (Parameter, sid); enttype = typ } in
           set_resolved env id_info resolved;
           Some (H.str_of_ident id, resolved)
       | _ -> None)

(* the scope of a function's parameters *)
let parameter_scope (env : env) (params : (string, scope_info) Assoc.t) : scope
    =
  [ (variables env, params) ]

let js_get_angular_constructor_args env attrs defs =
  let is_injectable =
    List.exists
      (function
        | NamedAttr (_, Id ((s, _), _), _) when is_js_angular_decorator s ->
            true
        | _ -> false)
      attrs
  in
  defs
  |> List_.filter_map (function
       | {
           s =
             DefStmt
               ( { name = EN (Id (("constructor", _), _)); _ },
                 FuncDef { fparams; _ } );
           _;
         }
         when is_injectable ->
           Some (params_of_parameters env fparams)
       | _ -> None)
  |> List_.flatten

let current_scope_entry (env : env) (ns : namespace_hash) (id : ident) :
    scope_info option =
  match (top_context env, !(env.names.blocks)) with
  | InClass, current :: _ ->
      let site = SId.of_site ~file:env.file (snd id) in
      find_in_scope_where ns (H.str_of_ident id)
        (fun ({ entname = _, sid; _ } : scope_info) -> SId.same_site sid site)
        current
  | _ -> None

let declare_var (env : env) (lang : Lang.t) (id : ident) (id_info : id_info)
    ?(force_global : bool = false) ?(is_macro : bool = false)
    ~(explicit : bool) (vinit : expr option) (vtype : type_ option) : unit =
  let sid =
    match current_scope_entry env (variables env) id with
    | Some { entname = _, sid; _ } -> sid
    | None -> SId.of_tok ~binding:(fresh_binding env) ~file:env.file (snd id)
  in
  (* for the type, we use the (optional) type in vtype, or, if we can infer
   * the type of the expression vinit (literal or id), we use that as a type
   * useful when the type is not given, e.g. in Go: `var x = 2` *)
  let resolved_type = get_resolved_type lang (vinit, vtype) in
  let name_kind, add_ident_to_its_scope =
    (* In JS/TS an assignment to a variable that has not been
     * previously declared will implicitly create a property on
     * the *global* object. *)
    if Lang.is_js lang && not explicit ||
       Lang.is_c_cpp lang && is_macro || (* TODO: Clojure macro? *)
       force_global
    then
      (Global, add_global_scope (variables env))
    else
      (resolved_name_kind env lang, add_current_scope (variables env))
  in
  let resolved = { entname = (name_kind, sid); enttype = resolved_type } in
  add_ident_to_its_scope id resolved env.names;
  set_resolved env id_info resolved

(* Rust: "Path patterns take precedence over identifier patterns" (Rust
 * Reference, Identifier patterns): an identifier pattern that matches the
 * identifier of a constant or a unit struct in scope refers to it rather
 * than binding. These record the declarations such a pattern can refer to,
 * and look one up. *)
let declare_path_pattern_item (env : env) (id_info : id_info) : unit =
  match !(id_info.id_resolved) with
  | Some (_, sid) ->
      env.path_pattern_items := SIdSet.add sid !(env.path_pattern_items)
  | None -> ()

(* A Rust unit struct (`struct U;`, which the front end marks "UnitStruct")
 * is also a value, written `U`. *)
let declare_unit_struct (env : env) (lang : Lang.t) (entity : entity) : unit =
  let is_unit_struct = function
    | OtherAttribute (("UnitStruct", _), _) -> true
    | _ -> false
  in
  match entity.name with
  | EN (Id (id, id_info))
    when List.exists is_unit_struct entity.attrs
         && is_resolvable_name_ctx env lang ->
      declare_var env lang id id_info ~explicit:true None None;
      declare_path_pattern_item env id_info
  | _ -> ()

let path_pattern_item_opt (env : env) (id : ident) : scope_info option =
  match lookup_scope_opt id env with
  | Some ({ entname = _, sid; _ } as resolved)
    when SIdSet.mem sid !(env.path_pattern_items) ->
      Some resolved
  | _ -> None

(* Rust: the unit variants of the enum of the file that a `use` path
 * refers to, `E`, `self::E` or `crate::E`. *)
let rust_enum_unit_variants (env : env) (path : dotted_ident) :
    ident list option =
  match path with
  | [ (enum, _) ]
  | [ (("self" | "crate"), _); (enum, _) ] ->
      Hashtbl.find_opt env.enum_unit_variants enum
  | _ -> None

let declare_func (env : env) (lang : Lang.t)
    (kind : Lang_namespaces.definition_kind) (id : ident) (id_info : id_info)
    (frettype : type_ option) : unit =
  match namespace_of env kind with
  | [] -> ()
  | namespaces ->
      let entries =
        List_.map
          (fun (ns : namespace_hash) -> (ns, current_scope_entry env ns id))
          namespaces
      in
      let resolved =
        match List.find_map snd entries with
        | Some resolved -> resolved
        | None ->
            let entname =
              ( resolved_name_kind env lang,
                SId.of_tok ~binding:(fresh_binding env) ~file:env.file (snd id)
              )
            in
            { entname; enttype = frettype }
      in
      entries
      |> List.iter (fun ((ns : namespace_hash), (entry : scope_info option)) ->
             if Option.is_none entry then
               add_current_scope ns id resolved env.names);
      set_resolved env id_info resolved

(* Binds [id] in [namespaces] of [scope], with [add], with one identity. A
   definition of a name that the scope already binds rebinds it: the same
   identity, the one of the first of [namespaces] that binds the name, at its
   own site. [keep_type] keeps the type the scope had for the name. *)
let declare_in_scope (env : env) (lang : Lang.t)
    (namespaces : namespace_hash list) (scope : scope)
    (add : namespace_hash -> ident -> scope_info -> scopes -> unit)
    ~(keep_type : bool) (id : ident) (id_info : id_info) : unit =
  let binding, enttype =
    match
      List.find_map
        (fun (ns : namespace_hash) -> lookup ns (fst id) [ scope ])
        namespaces
    with
    | Some { entname = _, bound; enttype } ->
        (SId.to_int bound, if keep_type then enttype else None)
    | None -> (fresh_binding env, None)
  in
  let sid = SId.of_tok ~binding ~file:env.file (snd id) in
  let resolved = { entname = (resolved_name_kind env lang, sid); enttype } in
  List.iter (fun (ns : namespace_hash) -> add ns id resolved env.names) namespaces;
  set_resolved env id_info resolved

(* A class, a type definition or a type alias binds its name in the scope
   enclosing its definition, with no type. At the top level it binds in the
   imported scope, as a function does. Where it does not rebind an import, its
   name takes the import's resolution. *)
let declare_class_or_type (env : env) (lang : Lang.t) (entity : entity)
    (kind : Lang_namespaces.definition_kind) : unit =
  match (entity.name, namespace_of env kind) with
  | EN (Id (id, id_info)), (_ :: _ as namespaces)
    when is_resolvable_name_ctx env lang -> (
      let top_level, scope, add =
        match !(env.names.blocks) with
        | [] -> (true, !(env.names.imported), add_imported_scope)
        | current :: _ -> (false, current, add_current_scope)
      in
      let rebinds_import =
        match env.namespaces.class_rebinds_import with
        | Every_scope -> true
        | Inner_scopes -> not top_level
        | No_scope -> false
      in
      let import =
        if rebinds_import then None
        else
          match lookup_scope_opt id env with
          | Some { entname = (ImportedEntity _ | ImportedModule _), _; _ } as
            import ->
              import
          | Some _
          | None ->
              None
      in
      match import with
      | Some import -> set_resolved env id_info import
      | None ->
          declare_in_scope env lang namespaces scope add ~keep_type:false id
            id_info)
  | _ -> ()

(* Visits a class or type definition with [visit], binding its name before
   the visit where it is in scope in its own definition, after it otherwise. *)
let with_class_or_type_binding (env : env) (lang : Lang.t) (entity : entity)
    (kind : Lang_namespaces.definition_kind) (visit : unit -> unit) : unit =
  let before = env.namespaces.class_in_scope_in_its_definition in
  if before then declare_class_or_type env lang entity kind;
  visit ();
  if not before then declare_class_or_type env lang entity kind

let is_constructor (entity : entity) : bool =
  List.exists
    (function
      | KeywordAttr (Ctor, _) -> true
      | _ -> false)
    entity.attrs

(* A constructor is not a member of its class: its name refers to the class
   (JLS 8.8). It takes the class's binding at its own site, which is what
   identifies the constructor as a function. *)
let resolve_constructors (env : env) (entity : entity)
    (c : class_definition) : unit =
  match entity.name with
  | EN (Id (_, class_info)) -> (
      match !(class_info.id_resolved) with
      | None -> ()
      | Some (class_kind, class_sid) ->
          let binding = SId.to_int class_sid in
          let _, fields, _ = c.cbody in
          fields
          |> List.iter (fun (F stmt : field) ->
                 match stmt.s with
                 | DefStmt
                     (({ name = EN (Id (ctor_id, ctor_info)); _ } as ctor), FuncDef _)
                   when is_constructor ctor ->
                     ctor_info.id_resolved :=
                       Some
                         ( class_kind,
                           SId.of_tok ~binding ~file:env.file (snd ctor_id) )
                 | _ -> ()))
  | _ -> ()

(* The declaration of a type parameter that binds its identifier. *)
let binding_type_parameter (tparam : type_parameter) :
    type_parameter_classic option =
  match tparam with
  | TP classic
  | TPVariadic (_, classic)
  | TPParamSpec (_, classic) ->
      Some classic
  | TParamEllipsis _
  | OtherTypeParam _ ->
      None

(* Type parameters bind in the current scope, which the caller opens: a use
   in their scope refers to them, not to a type of the same name outside. *)
let declare_type_parameters (env : env) (tparams : type_parameters option) :
    unit =
  match (tparams, namespace_of env Type_parameter) with
  | Some (_, tparams, _), (_ :: _ as namespaces) ->
      tparams
      |> List.iter (fun (tparam : type_parameter) ->
             match binding_type_parameter tparam with
             | Some { tp_id; tp_info; _ } ->
                 let sid =
                   SId.of_tok ~binding:(fresh_binding env) ~file:env.file
                     (snd tp_id)
                 in
                 let resolved = { entname = (Parameter, sid); enttype = None } in
                 set_resolved env tp_info resolved;
                 namespaces
                 |> List.iter (fun (ns : namespace_hash) ->
                        add_current_scope ns tp_id resolved env.names)
             | None -> ())
  | _ -> ()

(* Runs [f] in a block scope that holds the type parameters of a definition,
   when it has some that bind. *)
let with_type_parameters (env : env) (tparams : type_parameters option)
    (f : unit -> unit) : unit =
  match (tparams, namespace_of env Type_parameter) with
  | Some (_, tparam_list, _), _ :: _
    when List.exists
           (fun (tparam : type_parameter) ->
             Option.is_some (binding_type_parameter tparam))
           tparam_list ->
      with_new_block_scope env.names (fun () ->
          declare_type_parameters env tparams;
          f ())
  | _ -> f ()

(* The kind of a function definition in a scope of kind [context]. *)
let function_definition_kind (context : context) (entity : entity)
    (def : function_definition) : Lang_namespaces.definition_kind =
  if is_constructor entity then Constructor
  else
    match (context, fst def.fkind) with
    | InClass, _
    | _, Method ->
        Method
    | (AtToplevel | InFunction), (Function | LambdaKind | Arrow | BlockCases) ->
        Function

let class_definition_kind (def : class_definition) :
    Lang_namespaces.definition_kind =
  match def.ckind with
  | Interface, _ -> Interface
  | (Class | Trait | Object), _ -> Class

let type_definition_kind (def : type_definition) :
    Lang_namespaces.definition_kind =
  match def.tbody with
  | AliasType _ -> Type_alias
  | OrType _
  | AndType _
  | NewType _
  | AbstractType _
  | Exception _
  | OtherTypeKind _ ->
      Type_definition

(* Binds the name of a function definition of the given kind. *)
let declare_function (env : env) (lang : Lang.t)
    (kind : Lang_namespaces.definition_kind) (id : ident) (id_info : id_info)
    (frettype : type_ option) : unit =
  if env.function_namespace then declare_func env lang kind id id_info frettype
  else
    match namespace_of env kind with
    | [] -> ()
    | namespaces ->
        (* The scope a definition binds its name in: the file's
           imported scope at the top level (see [visit_definition]), else
           the enclosing block, a function's for a nested function, a
           class's for a method. *)
        let scope, add =
          match !(env.names.blocks) with
          | [] -> (!(env.names.imported), add_imported_scope)
          | current :: _ -> (current, add_current_scope)
        in
        (* A rebinding keeps the type the scope had for the name: a
           Java field and its same-named accessor are one entry here,
           and the field's type is what a use of the name carries. *)
        declare_in_scope env lang namespaces scope add ~keep_type:true id
          id_info

(* Rust: an item is in scope in its whole module or block, before its
 * declaration too ("Items", Rust Reference). The functions, types, constants,
 * unit structs and enum unit variants among [stmts] are recorded before
 * [stmts] are visited. *)
let declare_rust_items (env : env) (lang : Lang.t) (stmts : stmt list) : unit
    =
  let is_const = function
    | KeywordAttr (Const, _) -> true
    | _ -> false
  in
  stmts
  |> List.iter (fun (st : stmt) ->
         match st.s with
         | DefStmt ({ name = EN (Id (id, id_info)); attrs; _ }, VarDef _)
           when List.exists is_const attrs && is_resolvable_name_ctx env lang ->
             declare_var env lang id id_info ~explicit:true None None;
             declare_path_pattern_item env id_info
         | DefStmt (({ name = EN (Id (id, id_info)); _ } as entity), FuncDef def)
           when is_resolvable_name_ctx env lang ->
             declare_function env lang
               (function_definition_kind (top_context env) entity def)
               id id_info def.frettype
         | DefStmt (entity, ClassDef def) ->
             declare_unit_struct env lang entity;
             declare_class_or_type env lang entity (class_definition_kind def)
         | DefStmt (entity, TypeDef def) ->
             (match (entity.name, def.tbody) with
             | EN (Id ((enum, _), _)), OrType variants ->
                 variants
                 |> List.filter_map (function
                      | OrEnum (variant, _) -> Some variant
                      | _ -> None)
                 |> Hashtbl.replace env.enum_unit_variants enum
             | _ -> ());
             declare_class_or_type env lang entity (type_definition_kind def)
         | _ -> ())

let declare_class_members env lang (c : class_definition) : unit =
  if is_resolvable_name_ctx env lang then
    let _, fields, _ = c.cbody in
    fields
    |> List.iter (fun (F stmt) ->
           match stmt.s with
           | DefStmt
               ( { name = EN (Id (id, id_info)); _ },
                 VarDef { vinit; vtype; vtok = _ } ) ->
               declare_var env lang id id_info ~explicit:true vinit vtype
           | DefStmt
               ( ({ name = EN (Id (id, id_info)); _ } as entity),
                 FuncDef ({ frettype; _ } as def) )
             when env.function_namespace ->
               declare_func env lang
                 (function_definition_kind (top_context env) entity def)
                 id id_info frettype
           | DefStmt (entity, ClassDef def) ->
               declare_class_or_type env lang entity (class_definition_kind def)
           | DefStmt (entity, TypeDef def) ->
               declare_class_or_type env lang entity (type_definition_kind def)
           | _ -> ())

let set_resolved_global_if_not_already_resolved env ?vinit id id_info =
  (* Used for all clojure non-auto-resolved atoms which we consider globals. *)
  if
    Option.is_none !(id_info.id_resolved)
  then
    match lookup_scope_opt id env with
    | Some resolved ->
      (* Name resolution. *)
      set_resolved env id_info resolved
    | _ ->
      (* Declare it once globally. *)
      declare_var env env.lang id id_info
        ~force_global:true
        ~explicit:false
        vinit None

(* Where the language resolves a name without the generic arguments of its
   last segment: the name without them, which shares its [name_info], and
   the arguments. A qualified path is not such a name: its last identifier
   is an associated item of its self type. *)
let without_generic_arguments (env : env) (name : name) :
    (name * type_arguments) option =
  let is_self_type = function
    | OtherTypeArg ((tag, _), _) -> String.equal tag qualified_path_type_tag
    | TA _
    | TAWildcard _
    | TAExpr _ ->
        false
  in
  match name with
  | IdQualified
      ({ name_last = id, Some ((_, arguments, _) as type_arguments); _ } as
       path)
    when env.namespaces.resolved_without_generic_arguments
         && not (List.exists is_self_type arguments) ->
      Some
        ( (match (path.name_middle, path.name_top) with
          | None, None -> Id (id, path.name_info)
          | _ -> IdQualified { path with name_last = (id, None) }),
          type_arguments )
  | Id _
  | IdQualified _ ->
      None

let assign_implicitly_declares lang =
  lang =*= Lang.Php
  || lang =*= Lang.Python
  || lang =*= Lang.Ruby
  || lang =*= Lang.Crystal
  || Lang.is_js lang

(* The names an assignment to [e] binds: [x], and the names of [x, y]. *)
let rec assigned_names (e : expr) : string list =
  match e.e with
  | N (Id ((s, _), _)) -> [ s ]
  | Container (_, (_, elements, _)) -> List.concat_map assigned_names elements
  | Call ({ e = IdSpecial (Spread, _); _ }, (_, [ Arg target ], _)) ->
      assigned_names target
  | _ -> []

(* The names in an expression that stands for a pattern, as a Python [case]
   pattern does: each of them may be a capture. A dotted name is a value
   pattern and the class of a class pattern is a reference (PEP 634), so
   neither binds a name. *)
let pattern_expr_names (e : expr) : string list =
  let names = ref [] in
  let visitor =
    object
      inherit [_] AST_generic.iter_no_id_info as super

      method! visit_expr () (e : expr) =
        match e.e with
        | N (Id ((s, _), _)) -> names := s :: !names
        | DotAccess _ -> ()
        | Call (_, args) -> super#visit_arguments () args
        | _ -> super#visit_expr () e
    end
  in
  visitor#visit_expr () e;
  !names

type module_bindings_position = {
  block : scope_bindings Lazy.t option;
  parent : expr option;
}

(* The bindings of the module that a function or any scope may make, read
   from the whole file: the names that a [global] declaration refers to and
   that the function or class block declaring it binds, which binds them in
   the module; and the builtins called that may bind any name of the module
   (see [Lang_namespaces.dynamic_binding_builtin]). A [nonlocal] declaration
   refers to a binding of an enclosing function, never to one of the module
   (Python Language Reference 7.13). The visitor carries the bindings of the
   innermost function or class block, computed at its first [global]
   declaration, and the expression that encloses the one visited. *)
let module_bindings_of_scopes (namespaces : namespaces)
    ~(function_bindings : function_definition -> scope_bindings)
    ~(class_bindings : class_definition -> scope_bindings) (prog : program) :
    Common.SSet.t * Common.SSet.t =
  let outer_names = ref Common.SSet.empty
  and builtins = ref Common.SSet.empty in
  let add_builtin (position : module_bindings_position) (any : any) : unit =
    Option.iter
      (fun (builtin : string) -> builtins := Common.SSet.add builtin !builtins)
      (namespaces.dynamic_binding_builtin
         ~at_module_level:(Option.is_none position.block)
         ~parent:position.parent any)
  in
  let visitor =
    object (self)
      inherit [_] AST_generic.iter_no_id_info as super

      method! visit_expr (position : module_bindings_position) (e : expr) =
        add_builtin position (E e);
        super#visit_expr { position with parent = Some e } e

      method! visit_stmt (position : module_bindings_position) (s : stmt) =
        add_builtin position (S s);
        super#visit_stmt { position with parent = None } s

      (* The default values of the parameters and the return type are
         evaluated where the function is defined, and the bases of a class
         where the class is defined (Python Language Reference 8.7, 8.8). *)
      method! visit_function_definition (position : module_bindings_position)
          (def : function_definition) =
        self#visit_parameters position def.fparams;
        Option.iter (self#visit_type_ position) def.frettype;
        self#visit_list self#visit_attribute position def.fattrs;
        self#visit_function_body
          { position with block = Some (lazy (function_bindings def)) }
          def.fbody

      method! visit_class_definition (position : module_bindings_position)
          (def : class_definition) =
        self#visit_list self#visit_class_parent position def.cextends;
        self#visit_list self#visit_type_ position def.cimplements;
        self#visit_list self#visit_type_ position def.cmixins;
        self#visit_parameters position def.cparams;
        self#visit_bracket
          (self#visit_list self#visit_field)
          { position with block = Some (lazy (class_bindings def)) }
          def.cbody

      method! visit_definition (position : module_bindings_position)
          ((entity, def) as x : definition) =
        (match (entity.name, def, position.block) with
        | EN (Id ((s, _), _)), UseOuterDecl tok, Some bindings
          when String.equal (Tok.content_of_tok tok) "global" ->
            let bindings = Lazy.force bindings in
            if
              Common.SSet.mem s bindings.value_names
              || Common.SMap.mem s bindings.import_names
            then outer_names := Common.SSet.add s !outer_names
        | _ -> ());
        super#visit_definition position x
    end
  in
  visitor#visit_program { block = None; parent = None } prog;
  (!outer_names, !builtins)

(* The fields of [scope_bindings], accumulated while a scope is visited. *)
type scope_bindings_accumulator = {
  values : Common.SSet.t ref;
  imports : bool list Common.SMap.t ref;
  wildcard : bool ref;
  (* the kind of the scope: in the body of a function, resolution sees the
     parameters at each of their uses, and the locals too where a local is
     in scope from its binding only *)
  context : context;
  (* whether the bindings visited belong to the scope collected *)
  records : bool;
  (* whether the members of the classes nested in the scope are collected
     with the scope *)
  with_class_members : bool;
}

(* Collects the bindings of one scope. A nested function or class is a scope
   of its own, collected when resolution enters it. Where the members of a
   class are in scope beyond its class block, in its subclasses, which may be
   anywhere in the file, the file collects the members of every class. *)
class ['self] scope_bindings_visitor (namespaces : namespaces) =
  object (self : 'self)
    inherit [_] AST_generic.iter_no_id_info as super

    (* a binding that resolution may not see at a use of its name *)
    method private add_value (bindings : scope_bindings_accumulator)
        (s : string) =
      match bindings.context with
      | InFunction when not namespaces.locals_in_scope_before_binding -> ()
      | AtToplevel
      | InClass
      | InFunction ->
          self#add_unresolved bindings s

    (* a binding that resolution does not record, wherever it is *)
    method private add_unresolved (bindings : scope_bindings_accumulator)
        (s : string) =
      if bindings.records then
        bindings.values := Common.SSet.add s !(bindings.values)

    method! visit_function_definition (bindings : scope_bindings_accumulator)
        (def : function_definition) =
      if bindings.with_class_members then
        super#visit_function_definition
          { bindings with context = InFunction; records = false }
          def

    method! visit_class_definition (bindings : scope_bindings_accumulator)
        (def : class_definition) =
      if bindings.with_class_members then
        super#visit_class_definition
          { bindings with context = InClass; records = true }
          def

    method private add_import (bindings : scope_bindings_accumulator)
        (s : string) (binds_module : bool) =
      if bindings.records then
        bindings.imports :=
          Common.SMap.update s
            (fun (imports : bool list option) ->
              Some (binds_module :: Option.value imports ~default:[]))
            !(bindings.imports)

    (* A function binds its name in the namespaces of its kind, which
       expression lookup may not search, as Java's method namespace. *)
    method! visit_definition (bindings : scope_bindings_accumulator)
        ((entity, def) as x : definition) =
      (match (entity.name, def) with
      | EN (Id ((s, _), _)), (ClassDef _ | TypeDef _) ->
          if namespaces.classes_bind_values then self#add_value bindings s
      | EN (Id ((s, _), _)), FuncDef func ->
          let searched = namespaces.searched_by Expression in
          if
            List.exists
              (fun (ns : namespace_hash) ->
                List.exists (mem_namespace ns) searched)
              (namespaces.of_definition
                 (function_definition_kind bindings.context entity func))
          then self#add_value bindings s
      (* a [global] or [nonlocal] declaration refers to a binding of another
         scope *)
      | _, UseOuterDecl _ -> ()
      | EN (Id ((s, _), _)), _ -> self#add_value bindings s
      | _ -> ());
      super#visit_definition bindings x

    method! visit_for_var_or_expr (bindings : scope_bindings_accumulator)
        (init : for_var_or_expr) =
      (match init with
      | ForInitVar ({ name = EN (Id ((s, _), _)); _ }, _) ->
          self#add_unresolved bindings s
      | ForInitVar _
      | ForInitExpr _ ->
          ());
      super#visit_for_var_or_expr bindings init

    (* the parameter of a function is in scope in its whole body; one of a
       class, as a C# primary constructor's, is in scope in the members *)
    (* resolution binds no rest parameter, as Python's [*args] and
       [**kwargs] *)
    method! visit_parameter (bindings : scope_bindings_accumulator)
        (param : parameter) =
      (match param with
      | ParamRest (_, { pname = Some (s, _); _ })
      | ParamHashSplat (_, { pname = Some (s, _); _ }) ->
          self#add_unresolved bindings s
      | _ -> ());
      super#visit_parameter bindings param

    method! visit_parameter_classic (bindings : scope_bindings_accumulator)
        (param : parameter_classic) =
      (match bindings.context with
      | InFunction -> ()
      | AtToplevel
      | InClass ->
          Option.iter
            (fun ((s, _) : ident) -> self#add_value bindings s)
            param.pname);
      super#visit_parameter_classic bindings param

    (* the variable of an exception handler is a local of the scope *)
    method! visit_catch_exn (bindings : scope_bindings_accumulator)
        (exn : catch_exn) =
      (match exn with
      | CatchParam { pname = Some (s, _); _ } -> self#add_value bindings s
      | CatchParam _
      | CatchPattern _
      | OtherCatch _ ->
          ());
      super#visit_catch_exn bindings exn

    method! visit_pattern (bindings : scope_bindings_accumulator)
        (pat : pattern) =
      (match pat with
      | PatId ((s, _), _)
      | PatAs (_, ((s, _), _)) ->
          self#add_value bindings s
      | OtherPat (("ExprToPattern", _), [ E e ]) ->
          List.iter (self#add_value bindings) (pattern_expr_names e)
      | _ -> ());
      super#visit_pattern bindings pat

    method! visit_expr (bindings : scope_bindings_accumulator) (e : expr) =
      (match e.e with
      | Assign (lhs, _, _)
      | AssignOp (lhs, _, _) ->
          List.iter (self#add_value bindings) (assigned_names lhs)
      | _ -> ());
      super#visit_expr bindings e

    method! visit_directive (bindings : scope_bindings_accumulator)
        (d : directive) =
      (match d.d with
      | ImportAs (_, DottedName ((s, _) :: _), None)
      | ImportAs (_, DottedName _, Some ((s, _), _)) ->
          self#add_import bindings s true
      | ImportAs (_, FileName _, Some ((s, _), _)) ->
          self#add_import bindings s false
      | ImportFrom (_, _, imported_names) ->
          List.iter
            (fun (((name, _) : ident), (alias : alias option)) ->
              let s =
                match alias with
                | Some ((alias_name, _), _) -> alias_name
                | None -> name
              in
              self#add_import bindings s false)
            imported_names
      | ImportAll _ when namespaces.imports_bind_values || is_static_directive d
        ->
          if bindings.records then bindings.wildcard := true
      | _ -> ());
      super#visit_directive bindings d

    method private bindings_of (context : context)
        ~(with_class_members : bool)
        (visit : scope_bindings_accumulator -> unit) : scope_bindings =
      let bindings =
        {
          values = ref Common.SSet.empty;
          imports = ref Common.SMap.empty;
          wildcard = ref false;
          context;
          records = true;
          with_class_members;
        }
      in
      visit bindings;
      {
        value_names = !(bindings.values);
        import_names = !(bindings.imports);
        binds_unknown_values = !(bindings.wildcard);
        class_block =
          (match context with
          | InClass -> true
          | AtToplevel
          | InFunction ->
              false);
      }

    (* A builtin that binds names of the module at run time is the builtin
       only where the module does not bind its name. *)
    method program_bindings (prog : program) : scope_bindings =
      let outer_names, builtins =
        module_bindings_of_scopes namespaces
          ~function_bindings:self#function_bindings
          ~class_bindings:self#class_bindings prog
      in
      let file =
        self#bindings_of AtToplevel
          ~with_class_members:
            (not namespaces.class_bindings_limited_to_class_block)
          (fun (bindings : scope_bindings_accumulator) ->
            self#visit_program bindings prog;
            Common.SSet.iter (self#add_unresolved bindings) outer_names)
      in
      let dynamic_binding =
        Common.SSet.exists
          (fun (builtin : string) ->
            not
              (Common.SSet.mem builtin file.value_names
              || Common.SMap.mem builtin file.import_names))
          builtins
      in
      { file with
        binds_unknown_values = file.binds_unknown_values || dynamic_binding }

    method function_bindings (def : function_definition) : scope_bindings =
      self#bindings_of InFunction ~with_class_members:false
        (fun (bindings : scope_bindings_accumulator) ->
          super#visit_function_definition bindings def)

    method class_bindings (def : class_definition) : scope_bindings =
      self#bindings_of InClass ~with_class_members:false
        (fun (bindings : scope_bindings_accumulator) ->
          super#visit_class_definition bindings def)
  end

(* The bindings of the file, read only where a name may be marked as a type
   or a module. *)
let file_bindings_of_program ~(mark_types_and_modules : bool)
    (namespaces : namespaces) (prog : program) : scope_bindings option =
  if
    mark_types_and_modules
    && (namespaces.expressions_refer_to_types || namespaces.imports_bind_modules)
  then Some ((new scope_bindings_visitor namespaces)#program_bindings prog)
  else None

(* Runs [visit] in a nested scope, with the bindings of the scope where a use
   may be marked. *)
let with_scope_bindings (env : env) (bindings : unit -> scope_bindings)
    (visit : unit -> unit) : unit =
  if env.marks_types_and_modules then
    Common.save_excursion_unsafe env.scope_bindings
      (bindings () :: !(env.scope_bindings))
      visit
  else visit ()

(* Runs [visit] in a class with the attributes [attrs]. The other parts of a
   partial class may be declared in other files (C# 15.2.7), so their
   members, unknown here, are bindings of the class. *)
let with_partial_class_bindings (env : env) (attrs : attribute list)
    (visit : unit -> unit) : unit =
  if H.has_keyword_attr PartialDeclaration attrs then
    with_scope_bindings env
      (fun () ->
        {
          value_names = Common.SSet.empty;
          import_names = Common.SMap.empty;
          binds_unknown_values = true;
          class_block = true;
        })
      visit
  else visit ()

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)

class ['self] resolve_visitor (env : env) (lang : Lang.t) =
  object (self : 'self)
    inherit [_] AST_generic.iter_no_id_info as super

    val env = env
    val lang = lang

    (* ---------- *)
    (* !the defs! *)
    (* ---------- *)

    method private visit_attributes_and_type_parameters (venv : unit)
        (attrs : attribute list) (tparams : type_parameters option) =
      List.iter (self#visit_attribute venv) attrs;
      Option.iter (self#visit_type_parameters venv) tparams

    (* A plain name in a class or type definition, or in a function definition
       that binds nothing, is a defining occurrence: a lookup would find
       whatever variable or field of that name is in scope. *)
    method private visit_defining_entity (venv : unit) (entity : entity) =
      match entity with
      | { name = EN (Id _); attrs; tparams } ->
          self#visit_attributes_and_type_parameters venv attrs tparams
      | _ -> self#visit_entity venv entity

    (* Visits the attributes of [entity] that are outside the scope of its type
       parameters, and returns it with the others, to be visited once that
       scope is open. *)
    method private visit_attributes_outside_type_parameters (venv : unit)
        (kind : Lang_namespaces.definition_kind) (entity : entity) : entity =
      let inside, outside =
        List.partition
          (env.namespaces.attribute_in_type_parameter_scope kind)
          entity.attrs
      in
      List.iter (self#visit_attribute venv) outside;
      { entity with attrs = inside }

    method private visit_in_type_parameter_scope (venv : unit)
        (kind : Lang_namespaces.definition_kind) (entity : entity)
        (visit : entity -> unit) =
      let entity =
        self#visit_attributes_outside_type_parameters venv kind entity
      in
      with_type_parameters env entity.tparams (fun () -> visit entity)

    method! visit_function_definition venv x =
      (* todo: add the function as a Global. In fact we should do a first
       * pass for some languages to add all of them first, because
       * Go for example allow the use of forward function reference
       * (no need to declarare prototype and forward decls as in C).
       *)
      let new_params = params_of_parameters env x.fparams in
      (* A PHP function or closure body sees no enclosing local; a method
         body sees its class's scope, for the class constants; an arrow
         function sees everything. *)
      let hidden_blocks =
        let enclosing = List.length !(env.names.blocks) in
        match (lang, fst x.fkind) with
        | Lang.Php, (Function | LambdaKind | BlockCases) -> Some enclosing
        | Lang.Php, Method -> Some (max 0 (enclosing - 1))
        | Lang.Php, Arrow
        | _ ->
            !(env.hidden_blocks)
      in
      Common.save_excursion_unsafe env.hidden_blocks hidden_blocks (fun () ->
      with_scope_bindings env
        (fun () ->
          (new scope_bindings_visitor env.namespaces)#function_bindings x)
        (fun () ->
      with_new_context InFunction env (fun () ->
          with_new_function_scope (parameter_scope env new_params) env.names
            (fun () ->
              (* Each [ParamPattern]'s synthetic implicit binder was just
               * registered as a Parameter in [new_params]. The inner
               * pattern's leaves still need to be declared in the
               * function scope so references in the body resolve: visit
               * each pattern in source order so the visitor's [PatId]
               * case calls [declare_var] for each leaf as a LocalVar.
               * AST_to_IL will later emit a [pattern_assign_statements]
               * prelude that binds these leaves to projections of the
               * implicit binder. *)
              (Tok.unbracket x.fparams)
              |> List.iter (function
                | ParamPattern (pat, _) -> super#visit_pattern venv pat
                | _ -> ());
              (* todo: actually we should first go inside x.fparams.ptype
               * without the new_params (this would also prevent cycle if
               * a parameter name is the same than type name used in ptype
               * (see tests/naming/python/shadow_name_type.py) *)
              super#visit_function_definition venv x))))

    method! visit_definition venv x =
      match x with
     | { attrs; _ } as entity, ClassDef c ->
          declare_unit_struct env lang entity;
          with_class_or_type_binding env lang entity (class_definition_kind c)
            (fun () ->
              let class_params = params_of_parameters env c.cparams in
              with_new_context InClass env (fun () ->
                  let special_class_params =
                    if Lang.is_js lang then
                      let _, fields, _ = c.cbody in
                      js_get_angular_constructor_args env attrs
                        (List_.map (fun (F x) -> x) fields)
                    else []
                  in
                  (* TODO? Maybe we need a `with_new_class_scope`. For now, abusing `with_new_function_scope`. *)
                  with_new_function_scope
                    (parameter_scope env (special_class_params @ class_params))
                    env.names (fun () ->
                      declare_class_members env lang c;
                      let entity =
                        self#visit_attributes_outside_type_parameters venv
                          (class_definition_kind c) entity
                      in
                      declare_type_parameters env entity.tparams;
                      self#visit_defining_entity venv entity;
                      with_partial_class_bindings env attrs (fun () ->
                          self#visit_class_definition venv c))));
          resolve_constructors env entity c
      (* `const x = require('y');` (or var, or let)
       *
       * JS: This is a CommonJS import, popularized before ES6 standardized
       * imports/exports. *)
      | ( { name = EN (Id (id, id_info)); _ },
          VarDef
            {
              vinit =
                Some
                  {
                    e =
                      Call
                        ( { e = IdSpecial (Require, _); _ },
                          (_, [ Arg { e = L (String (_, file, _)); _ } ], _)
                        );
                    _;
                  };
              _;
            } )
        when Lang.is_js lang ->
          let sid = SId.of_tok ~binding:(fresh_binding env) ~file:env.file (snd id) in
          let canonical =
            dotted_to_canonical (module_of_require_string file)
          in
          let resolved = untyped_ent (ImportedModule canonical, sid) in
          set_resolved env id_info resolved;
          bind env Import add_current_scope id resolved
      (* `const {x, y} = require('z');` (or var, or let)
       *
       * JS: This is a CommonJS import, popularized before ES6 standardized
       * imports/exports. *)
      | ( { name = EN (Id ((id_str, _), _)); _ },
          VarDef
            {
              vinit =
                Some
                  {
                    e =
                      Assign
                        ( { e = Record (_, fields, _); _ },
                          _,
                          {
                            e =
                              Call
                                ( { e = IdSpecial (Require, _); _ },
                                  ( _,
                                    [ Arg { e = L (String (_, file, _)); _ } ],
                                    _ ) );
                            _;
                          } );
                    _;
                  };
              _;
            } )
        when id_str = special_multivardef_pattern && Lang.is_js lang ->
          List.iter
            (function
              | F
                  {
                    s =
                      DefStmt
                        ( {
                            name = EN (Id (imported_id, _imported_id_info));
                            attrs = [];
                            tparams = None;
                          },
                          FieldDefColon
                            {
                              vinit =
                                Some
                                  { e = N (Id (local_id, local_id_info)); _ };
                              _;
                            } );
                    _;
                  } ->
                  let sid = SId.of_tok ~binding:(fresh_binding env) ~file:env.file (snd local_id) in
                  let canonical =
                    dotted_to_canonical
                      (module_of_require_string file @ [ imported_id ])
                  in
                  let resolved =
                    untyped_ent (ImportedEntity canonical, sid)
                  in
                  set_resolved env local_id_info resolved;
                  bind env Import add_current_scope local_id resolved
                  (* TODO handle nested destructuring? *)
                  (* TODO: Use the patterns mechanism to do this proper. *)
              | _ -> ())
            fields
      (* In Rust, the left-hand side (lhs) of the let variable definition is
       * parsed as a pattern.
       * TODO handle more cases than just the simple identifier pattern. *)
      | ( { name = EPattern (PatId (id, id_info)); attrs; tparams },
          VarDef { vinit; vtype; vtok = _ } )
      | { name = EN (Id (id, id_info)); attrs; tparams },
        VarDef { vinit; vtype; vtok = _ }
      (* note that some languages such as Python do not have VarDef
       * construct
       * todo? should add those somewhere instead of in_lvalue detection? *)
        when is_resolvable_name_ctx env lang ->
          (* The RHS resolves to existing bindings before declaring the
           * new variable. This is needed for variable shadowing like
           * `let x = x;` in Rust - the RHS x must refer to the outer
           * binding, not the newly declared one.
           * We cannot use super#visit_definition here because it would
           * visit the entity name (EPattern/EN), triggering visit_pattern
           * which declares the variable before vinit is visited.
           * See also the handling of LetPattern in visit_expr.
           *)
          Option.iter (self#visit_expr venv) vinit;
          (* Visit attrs and tparams before vtype, matching the original order
           * in the generic visitor. This matters for C++ template variables
           * where vtype may reference type parameters from tparams. *)
          self#visit_attributes_and_type_parameters venv attrs tparams;
          Option.iter (self#visit_type_ venv) vtype;
          declare_var env lang id id_info ~explicit:true vinit vtype;
          if
            Lang.equal lang Lang.Rust
            && List.exists
                 (function
                   | KeywordAttr (Const, _) -> true
                   | _ -> false)
                 attrs
          then declare_path_pattern_item env id_info
      (* Left the case above because we have the type information `vtype` which
       * would be lost here. *)
      | ( { name = EPattern (pat); _ }, VarDef { vinit = _; vtype = _; vtok = _ } )
        when is_resolvable_name_ctx env lang ->
          super#visit_definition venv x;
          self#visit_pattern venv pat
      | ( ({ name = EN (Id (id, id_info)); _ } as entity),
          FuncDef ({ frettype; _ } as def) )
        when is_resolvable_name_ctx env lang ->
          (* A function definition resolves to a sid that carries the def's
           * site, [(name, file, line, col)], the key [Function_id] uses, so
           * a call resolving to this name reaches the def's signature
           * (interprocedural analysis).
           *
           * Scope: every function, method and nested function definition
           * resolves, in every language (the interprocedural feature JS/TS
           * users requested first, see
           *
           *     https://github.com/semgrep/semgrep/issues/2787).
           *
           * Resolving class methods once regressed interprocedural taint —
           * a helper method sanitizing its argument stopped being recognized
           * (the Java XXE rules, which have a duplicated [setFeatures]
           * helper); those rules guard this now.
           * Top-level functions are what name-based rules need, e.g.
           *
           *     semgrep-rules/python/flask/correctness/same-handler-name.yaml
           *
           * This rule tries to match two different functions using the same
           * meta-variable. This works when the function names are not
           * resolved, and breaks when each function gets a unique sid; two
           * definitions of one name in one scope share their binding.
           *
           * We add the name to the "imported" scope (not current scope):
           * current scope shadowed imported function names even when the
           * import came later, breaking
           *   semgrep-rules/python/django/security/audit/raw-query.py.
           * But do we need a special scope for imported functions? *)
          let kind = function_definition_kind (top_context env) entity def in
          declare_function env lang kind id id_info frettype;
          self#visit_in_type_parameter_scope venv kind entity (fun entity ->
              match namespace_of env kind with
              | [] ->
                  self#visit_defining_entity venv entity;
                  self#visit_definition_kind venv (snd x)
              | _ :: _ -> super#visit_definition venv (entity, snd x))
      (* A plain name is visited outside the scope of the function's type
         parameters, a qualified name such as C++ [A<T>::f] inside it. *)
      | ({ name = EN (Id _) as name; _ } as entity), (FuncDef def as definition)
        ->
          self#visit_entity_name venv name;
          self#visit_in_type_parameter_scope venv
            (function_definition_kind (top_context env) entity def)
            entity
            (fun entity ->
              self#visit_attributes_and_type_parameters venv entity.attrs
                entity.tparams;
              self#visit_definition_kind venv definition)
      | entity, (FuncDef def as definition) ->
          self#visit_in_type_parameter_scope venv
            (function_definition_kind (top_context env) entity def)
            entity
            (fun entity -> super#visit_definition venv (entity, definition))
      | { name = EN (Id (id, id_info)); _ }, UseOuterDecl tok ->
          (* PHP keywords are case-insensitive *)
          let s = String.lowercase_ascii (Tok.content_of_tok tok) in
          let variables = variables env in
          let flookup =
            match s with
            | "global" -> lookup_global_scope variables
            | "nonlocal" -> lookup_nonlocal_scope variables
            (* a PHP closure [use ($x)] *)
            | "use" -> lookup_enclosing_scope variables
            | _ ->
                error tok (spf "unrecognized UseOuterDecl directive: %s" s);
                lookup_global_scope variables
          in
          (match flookup id env.names with
          | Some resolved ->
              set_resolved env id_info resolved;
              add_current_scope variables id resolved env.names
          | None when String.equal s "global" ->
              (* the directive creates the global when the file has not
                 assigned it yet, as the language does *)
              declare_var env lang id id_info ~force_global:true
                ~explicit:false None None;
              lookup_global_scope variables id env.names
              |> Option.iter (fun (resolved : scope_info) ->
                     add_current_scope variables id resolved env.names)
          | None ->
              error tok
                (spf "could not find '%s' for directive %s"
                   (H.str_of_ident id) s));
          super#visit_definition venv x
      (* module L = List, in OCaml *)
      | ( { name = EN (Id (id, id_info)); _ },
          ModuleDef { mbody = ModuleAlias xs } ) ->
          (* similar to the ImportAs case *)
          let sid = SId.of_tok ~binding:(fresh_binding env) ~file:env.file (snd id) in
          let canonical = dotted_to_canonical xs in
          let resolved = untyped_ent (ImportedModule canonical, sid) in
          set_resolved env id_info resolved;
          (* difference with ImportAs, we add in local scope in OCaml *)
          bind env Module add_current_scope id resolved;
          super#visit_definition venv x
      | ( { name = EN (Id (id, id_info)); _ },
          MacroDef
            { macroparams = []; macrobody = [ E ({ e = L _; _ } as e) ] } ) ->
          declare_var env lang id id_info ~is_macro:true ~explicit:true (Some e) None;
          super#visit_definition venv x
      | entity, (TypeDef def as kind) ->
          with_class_or_type_binding env lang entity (type_definition_kind def)
            (fun () ->
              self#visit_in_type_parameter_scope venv (type_definition_kind def)
                entity
                (fun entity ->
                  self#visit_defining_entity venv entity;
                  self#visit_definition_kind venv kind))
      (* Rust: the type parameters of an `impl` block are in scope in its
         types and in its items. Its items are associated items, which their
         identifier alone does not refer to, as those of a trait. *)
      | entity, (OtherDef (("Impl", _), _) as definition) ->
          self#visit_in_type_parameter_scope venv Class entity (fun entity ->
              with_new_context InClass env (fun () ->
                  super#visit_definition venv (entity, definition)))
      (* Rust: the items of a module are in scope in the module. Those of the
         modules that enclose it stay in scope in it, as with `use super::*`. *)
      | entity, ModuleDef { mbody = ModuleStruct (_, items) }
        when Lang.equal lang Lang.Rust ->
          self#visit_defining_entity venv entity;
          with_new_block_scope env.names (fun () ->
              self#visit_rust_items venv items)
      (* general case, just recurse *)
      | _ -> super#visit_definition venv x

    (* sgrep: the import aliases *)
    method! visit_directive venv x =
      let import : Lang_namespaces.definition_kind =
        if is_static_directive x then Static_import else Import
      in
      (* Rust: a `use` declaration in a block is in scope in that block. *)
      let add =
        match !(env.names.blocks) with
        | _ :: _ when Lang.equal lang Lang.Rust -> add_current_scope
        | _ -> add_imported_scope
      in
      (* Rust: `use a::b::{self}` imports `a::b`, as `use a::b` does. *)
      let d =
        match x.d with
        | ImportFrom (tok, DottedName path, [ (("self", _), alias) ])
          when Lang.equal lang Lang.Rust -> (
            match List.rev path with
            | last :: rev_path ->
                ImportFrom (tok, DottedName (List.rev rev_path), [ (last, alias) ])
            | [] -> x.d)
        | d -> d
      in
      (match d with
      | ImportFrom (_, DottedName xs, imported_names) ->
          List.iter
            (function
              | id, Some (alias, id_info) ->
                  (* for python *)
                  let sid = SId.of_tok ~binding:(fresh_binding env) ~file:env.file (snd alias) in
                  let canonical = dotted_to_canonical (xs @ [ id ]) in
                  let resolved =
                    untyped_ent (ImportedEntity canonical, sid)
                  in
                  set_resolved env id_info resolved;
                  bind env import add alias resolved
              | id, None ->
                  (* for python *)
                  let sid = SId.of_tok ~binding:(fresh_binding env) ~file:env.file (snd id) in
                  let canonical = dotted_to_canonical (xs @ [ id ]) in
                  let resolved =
                    untyped_ent (ImportedEntity canonical, sid)
                  in
                  bind env import add id resolved)
            imported_names
      (* JS: [export { x } from 'a'] and [export * as ns from 'a'] re-export
         bindings without binding any identifier in the module. *)
      | (ImportFrom (_, FileName _, _) | ImportAs (_, FileName _, _))
        when List.exists
               (function
                 | KeywordAttr (Reexport, _) -> true
                 | _ -> false)
               x.d_attrs ->
          ()
      | ImportFrom (_, FileName (s, tok), imported_names) ->
          List.iter
            (function
              | id, None
                when Lang.is_js lang && fst id <> Ast_js.default_entity ->
                  (* for JS we consider import { x } from 'a/b/foo' as foo.x.
                   * Note that we guard this code with is_js lang, because Python
                   * uses also Filename in 'from ...conf import x'.
                   *)
                  let sid = SId.of_tok ~binding:(fresh_binding env) ~file:env.file (snd id) in
                  let canonical =
                    dotted_to_canonical
                      (module_of_import_string ~drop_extension:true lang
                         (s, tok)
                      @ [ id ])
                  in
                  let resolved =
                    untyped_ent (ImportedEntity canonical, sid)
                  in
                  bind env import add id resolved
              | id, Some (alias, id_info)
                when Lang.is_js lang && fst id <> Ast_js.default_entity ->
                  (* for JS *)
                  let sid = SId.of_tok ~binding:(fresh_binding env) ~file:env.file (snd alias) in
                  let canonical =
                    dotted_to_canonical
                      (module_of_import_string ~drop_extension:true lang
                         (s, tok)
                      @ [ id ])
                  in
                  let resolved =
                    untyped_ent (ImportedEntity canonical, sid)
                  in
                  set_resolved env id_info resolved;
                  bind env import add alias resolved
              (* JS: [import cp from 'node:child_process'] and
                 [import cp from 'child_process'] bind the built-in module
                 itself, whose default export is its [module.exports]. Other
                 default imports stay unresolved so distinct files sharing a
                 basename do not share one canonical name. *)
              | _, Some (alias, id_info)
                when Lang.is_js lang
                     && Js_import_specifier.default_import_binds_module
                          (Js_import_specifier.of_string s) ->
                  let sid = SId.of_tok ~binding:(fresh_binding env) ~file:env.file (snd alias) in
                  let canonical =
                    dotted_to_canonical
                      (module_of_import_string ~drop_extension:true lang
                         (s, tok))
                  in
                  let resolved =
                    untyped_ent (ImportedModule canonical, sid)
                  in
                  set_resolved env id_info resolved;
                  bind env import add alias resolved
              | _ -> ())
            imported_names
      | ImportAs (_, DottedName xs, Some (alias, id_info)) ->
          (* for python *)
          let sid = SId.of_tok ~binding:(fresh_binding env) ~file:env.file (snd alias) in
          let canonical = dotted_to_canonical xs in
          let resolved = untyped_ent (ImportedModule canonical, sid) in
          set_resolved env id_info resolved;
          bind env import add alias resolved
      | ImportAs (_, FileName (s, tok), Some (alias, id_info)) ->
          (* for JS/TS, Go, Solidity *)
          let sid = SId.of_tok ~binding:(fresh_binding env) ~file:env.file (snd alias) in
          let canonical =
            dotted_to_canonical
              (module_of_import_string ~drop_extension:false lang (s, tok))
          in
          let resolved = untyped_ent (ImportedModule canonical, sid) in
          set_resolved env id_info resolved;
          bind env import add alias resolved
      | _ -> ());
      (* Rust: `use E::A`, `use E::{A, B}` and `use E::*` bring unit variants
         of an enum of the file into scope, to which an identifier pattern
         then refers. *)
      (if Lang.equal lang Lang.Rust then
         match x.d with
         | ImportFrom (_, DottedName path, imported_names) -> (
             match rust_enum_unit_variants env path with
             | Some variants ->
                 imported_names
                 |> List.iter (fun ((id, alias) : ident * alias option) ->
                        let is_variant ((v, _) : ident) = String.equal v (fst id) in
                        let local = Option.fold ~none:id ~some:fst alias in
                        match lookup_scope_opt local env with
                        | Some { entname = _, sid; _ }
                          when List.exists is_variant variants ->
                            env.path_pattern_items :=
                              SIdSet.add sid !(env.path_pattern_items)
                        | _ -> ())
             | None -> ())
         | ImportAll (_, DottedName path, _) -> (
             match rust_enum_unit_variants env path with
             | Some variants ->
                 variants
                 |> List.iter (fun (v : ident) ->
                        let sid =
                          SId.of_tok ~binding:(fresh_binding env) ~file:env.file
                            (snd v)
                        in
                        let canonical = dotted_to_canonical (path @ [ v ]) in
                        let resolved =
                          untyped_ent (ImportedEntity canonical, sid)
                        in
                        bind env import add v resolved;
                        env.path_pattern_items :=
                          SIdSet.add sid !(env.path_pattern_items))
             | None -> ())
         | _ -> ());
      super#visit_directive venv x

    method! visit_catch venv x =
      let _t, exn, _st = x in
      (match exn with
      (* TODO: we should create a new block scope *)
      | CatchParam { pname = Some id; pinfo = id_info; _ }
        when is_resolvable_name_ctx env lang ->
          declare_var env lang id id_info ~explicit:true None None
      | _ -> ());
      super#visit_catch venv x

    method! visit_pattern venv x =
      let declare_and_visit id id_info =
        declare_var env lang id id_info ~explicit:true None None;
        (* TODO: Should we visit before declaring? Better, if we
         * want `[x, y] as x` to have `as x` shadowing the other `x`. *)
        super#visit_pattern venv x
      in
      match x with
      (* Rust: an identifier pattern that refers to a constant or a unit
       * struct in scope is a use of it, not a new variable. *)
      | PatId (id, id_info)
        when Lang.equal lang Lang.Rust && is_resolvable_name_ctx env lang -> (
          match path_pattern_item_opt env id with
          | Some resolved ->
              set_resolved env id_info resolved;
              id_info.id_flags := IdFlags.set_path_pattern !(id_info.id_flags)
          | None -> declare_and_visit id id_info)
      | (PatId (id, id_info) | PatAs (_, (id, id_info)))
        when is_resolvable_name_ctx env lang ->
          (* todo: in Python it does not necessarily introduce
           * a newvar if the ID was already declared before.
           * Also inside a PatAs(PatId x,b), the 'x' is actually
           * the name of a class, not a newly introduced local.
           * NOTE (dimitris): I could not find any example where
           * such 'x' is not a new variable... why should it be
           * a class name?
           *)
          declare_and_visit id id_info
      | PatTyped (PatId (id, id_info), ty)
        when is_resolvable_name_ctx env lang ->
          declare_var env lang id id_info ~explicit:true None (Some ty)
      | PatTyped (PatAs (pat', (id, id_info)), ty)
        (* TODO: Check if we need to visit `ty` also, first. *)
        when is_resolvable_name_ctx env lang ->
          super#visit_pattern venv pat';
          declare_var env lang id id_info ~explicit:true None (Some ty)
      (* do not recurse here, we don't want the PatId case above
       * to overwrite the job done here
       *)
      | PatTyped (pattern, ty) (* when Lang.is_js lang *) ->
        Common.save_excursion_unsafe env.in_lvalue true (fun () ->
            super#visit_type_ venv ty);
        super#visit_pattern venv pattern
      | OtherPat ((":", _),
                  [Name ((IdQualified {name_last = (id, _);
                                       name_middle = Some (QDots [_]);
                                       name_top = Some (Tok.FakeTok (":", _));
                                       name_info = id_info; _})
                         as name)]) 
        when lang =*= Lang.Clojure ->
        let vinit = (N name |> e |> Option.some) in 
        set_resolved_global_if_not_already_resolved env ?vinit id id_info
      (* This is used for Ts in the case of typed patterns with records.
       * For example in a fuction like: 
       *  function ({foo} :{foo:foo_type}){}
       * we need to make sure we do it safely for types otherwise they will
       * be put in the stack. see the test rules/ts_type
       *)
      | OtherPat _
      (* This interacts badly with implicit JS/TS declarations. It causes
       * `foo` in `function f({ foo }) { ... }` to be resolved as a global
       * variable, which in turn affects semgrep-rule _react-props-in-state_.
       * This when-clause achieves the previous behavior of leaving `foo`
       * unresolved. *)
      (* TODO: We should fix the AST of JS/TS so those `f({foo})` patterns do
       * not show as regular variables. *)
      (* TODO: Fix Js encoding to use proper patterns...
       * For example in:
       * `function f({ foo }) { sink(foo) }`
       * we should have a pattern PatKeyVal where key is PatId(foo) and value
       * is e_param.foo where e_param is the function parameter. *)
        when not (Lang.is_js lang) ->
          Common.save_excursion_unsafe env.in_lvalue true (fun () ->
              super#visit_pattern venv x)
      | _ -> super#visit_pattern venv x

    (* ---------- *)
    (* !the uses! *)
    (* ---------- *)
    (* kname will resolve names for Constructor/PatConstructor/NamedAttr/TyN
     * and maybe more. For expressions, we do something special for N (Id)
     * in kexpr do deal with languages where the first occurence of an
     * Id could be a declaration.
     *)
    method! visit_name venv x =
      match x with
      | Id (id, id_info) -> (
          if
            (* Avoid overwriting 'id_resolved'.
             * THINK: Maybe log something if we were going to overwrite ? *)
            Option.is_none !(id_info.id_resolved)
          then
            let position : Lang_namespaces.use_position =
              if !(env.in_type) then Type_position else Name
            in
            match lookup_position_opt ~class_attr:false position id env with
            | Some resolved ->
                (* name resolution *)
                set_resolved env id_info resolved
            | _ -> ())
      | IdQualified
          {
            name_last = id, None;
            name_middle;
            name_info = id_info;
            name_top = None;
          } ->
          (match name_middle with
          | Some (QDots ((m, None) :: rest_of_middle)) -> (
              match lookup_position_opt ~class_attr:false Qualifier m env with
              (* Resolve modules for OCaml *)
              | Some { entname = ImportedModule xs, _sidm; _ }
              (* Resolve classes for use in typed metavars (Java) *)
              (* Note that we only need to resolve the first name
                 because that is the only one that could be
                 imported *)
              | Some { entname = ImportedEntity xs, _sidm; _ } ->
                  (* Fully qualified — identity is the canonical name, not the
                     sid: every use of the name shares binding 0, which is
                     never minted, so a metavariable unifies over them; the
                     sid is still anchored at the name's real place. *)
                  let sid = SId.of_tok ~binding:0 ~file:env.file (snd id) in
                  let rest_of_middle = List_.map fst rest_of_middle in
                  let canonical =
                    xs @ dotted_to_canonical (rest_of_middle @ [ id ])
                  in
                  let resolved =
                    untyped_ent (ImportedEntity canonical, sid)
                  in
                  set_resolved env id_info resolved
              | _ -> ())
          | _ -> ());
          super#visit_name venv x
      | IdQualified { name_last = _, type_arguments; _ } -> (
          match without_generic_arguments env x with
          | Some (name, type_arguments) ->
              self#visit_name venv name;
              self#visit_type_arguments venv type_arguments
          (* the self type of a qualified path *)
          | None when env.namespaces.resolved_without_generic_arguments ->
              Option.iter (self#visit_type_arguments venv) type_arguments
          | None -> ())

    method! visit_expr venv x =
      (* ugly: hack. If we use a classic recursive-with-env visitor,
       * we would not need this *)
      (* TODO now that we do use a classic recursive-with-env visitor,
       * refactor so this isn't needed. *)
      let recurse = ref true in
      (match x.e with
      (* Go: This is `x := E`, a single-variable short variable declaration.
       * When this declaration is legal, and that is when the same variable
       * has not yet been declared in the same scope, it *always* introduces
       * a new variable. (Quoting Go' spec, "redeclaration can only appear
       * in a multi-variable short declaration".)
       * See: https://golang.org/ref/spec#Short_variable_declarations *)
      | AssignOp ({ e = N (Id (id, id_info)); _ }, (Eq, tok), e2)
        when lang =*= Lang.Go
             && Tok.content_of_tok tok = ":="
             && is_resolvable_name_ctx env lang ->
          (* Need to visit the RHS first so that type is populated *)
          (* If we do var a = 3, then var b = a, we want to propagate the type of a *)
          super#visit_expr venv x;
          declare_var env lang id id_info ~explicit:true (Some e2) None;
          recurse := false
      | Assign ({ e = N (Id (id, id_info)); _ }, _, e2)
        when Option.is_none (lookup_for_implicit_assign_opt id env)
             && assign_implicitly_declares lang
             && is_resolvable_name_ctx env lang ->
          (* Need to visit the RHS first so that type is populated *)
          self#visit_expr venv e2;
          declare_var env lang id id_info ~explicit:false (Some e2) None;
          recurse := false
      (* todo: see lrvalue.ml
       * alternative? extra id_info tag?
       *)
      | Assign (e1, _, e2)
      | AssignOp (e1, _, e2) ->
          Common.save_excursion_unsafe env.in_lvalue true (fun () ->
              self#visit_expr venv e1);
          self#visit_expr venv e2;
          recurse := false
      | ArrayAccess (e1, (_, e2, _)) ->
          (* The base of a subscript is read even when the whole subscript
           * expression is the LHS of an assignment ([target[i] = v] reads
           * [target] to find the object to mutate). For languages with
           * implicit-declaration-on-assign (Python, Ruby, PHP, JS), this
           * matters: visiting [e1] with [in_lvalue := true] would treat
           * the base name as a write target and declare it locally,
           * shadowing the enclosing-scope binding. *)
          Common.save_excursion_unsafe env.in_lvalue false (fun () ->
              self#visit_expr venv e1;
              self#visit_expr venv e2);
          recurse := false
      | Call ({ e = N (Id (id, id_info)); _ }, args)
        when env.function_namespace -> (
          match lookup_position_opt ~class_attr:false Callee id env with
          | Some resolved ->
              set_resolved env id_info resolved;
              self#visit_arguments venv args;
              recurse := false
          | None -> ())
      | N (IdQualified _ as name) -> (
          match without_generic_arguments env name with
          | Some (name, type_arguments) ->
              self#visit_expr venv { x with e = N name };
              self#visit_type_arguments venv type_arguments;
              recurse := false
          | None -> ())
      (* specialized kname case when in expr context *)
      | N (Id (id, id_info)) ->
          (* A write target uses the same shadow-aware lookup as the
             single-name [Assign] case above: destructuring targets,
             augmented-assignment targets and (Ruby) top-level assignments
             all reach the name through here, and must declare a local
             rather than bind a same-named definition from an outer scope. *)
          let implicit_declaration =
            !(env.in_lvalue)
            && assign_implicitly_declares lang
            && is_resolvable_name_ctx env lang
          in
          let resolved =
            if implicit_declaration then
              lookup_for_implicit_assign_opt id env
              |> Option.map (fun (res : scope_info) -> (variables env, res))
            else
              lookup_position_in_namespace_opt ~class_attr:false Expression id
                env
          in
          (match resolved with
          | Some (ns, resolved) ->
              (* name resolution *)
              set_resolved env id_info resolved;
              let s, _ = id in
              if
                (not !(env.in_lvalue))
                && (refers_to_type env ns s
                   ||
                   match resolved.entname with
                   | ImportedModule _, _ -> refers_to_module env s
                   | _ -> false)
              then set_type_or_module id_info
          | None ->
              if implicit_declaration then
                (* first use of a variable can be a VarDef in some languages *)
                declare_var env lang id id_info ~explicit:false None None
              else
                (* hopefully the lang-specific resolved may have resolved that *)
                (* TODO: this can happen because of in_lvalue bug detection, or
                 * for certain entities like functions or classes which are
                 * currently tagged
                 *)
                let s, tok = id in
                if refers_to_module env s then set_type_or_module id_info
                else if is_implicit_param s then ()
                else
                  error tok (spf "could not find '%s' in environment" s));
          recurse := false
      | DotAccess
          ({ e = IdSpecial ((This | Self), _); _ }, _, FN (Id (id, id_info)))
        -> (
          match lookup_scope_opt ~class_attr:true id env with
          (* TODO: this is a v0 for doing naming and typing of fields.
           * we should really use a different lookup_scope_class, that
           * would handle shadowing of fields from locals, etc. but it's
           * a start.
           *)
          | Some ({ entname = EnclosedVar, _sid; _ } as resolved) ->
              set_resolved env id_info resolved;
              recurse := false
          | _ ->
              let s, tok = id in
              error tok (spf "could not find '%s' field in environment" s);
              type_field_from_scope env id id_info;
              recurse := false)
      | DotAccess (e1, _, fname) ->
          (* The receiver of a dot-access is read even when the whole
           * expression is the LHS of an assignment ([obj.field = v]
           * reads [obj] to find the object to mutate). Same reasoning
           * as ArrayAccess above. *)
          Common.save_excursion_unsafe env.in_lvalue false (fun () ->
              self#visit_expr venv e1);
          (* A member that shares the name of a function in scope is not a
           * reference to that function, so this code sets no [id_resolved]
           * on the bare name; the project index resolves a method bare name
           * by receiver type. *)
          let rec visit_member (fname : field_name) : unit =
            match fname with
            | FN (Id (id, id_info)) -> (
                let found =
                  lookup_position_in_namespace_opt ~class_attr:false Expression
                    id env
                in
                type_field_of_binding env (Option.map snd found) id_info;
                (* A qualified name [p.q.C] whose first name is not in scope
                   and that equals the canonical name of an imported type
                   [C] refers to that type. [C] is looked up as an expression,
                   so that a static import of a member [C], which binds a
                   variable first, is not taken for a type. *)
                match found with
                | Some (ns, { entname = ImportedEntity canonical, _; _ })
                  when env.namespaces.expressions_refer_to_types
                       && refers_to_type env ns (fst id) -> (
                    match List.rev canonical with
                    | last :: rev_qualifier
                      when String.equal last (fst id)
                           && is_unresolved_dotted_name e1 rev_qualifier ->
                        set_type_or_module id_info
                    | _ -> ())
                | _ -> ())
            | FN (IdQualified _ as name) -> (
                match without_generic_arguments env name with
                | Some (name, type_arguments) ->
                    visit_member (FN name);
                    self#visit_type_arguments venv type_arguments
                | None -> self#visit_field_name venv fname)
            | FDynamic _ -> self#visit_field_name venv fname
          in
          visit_member fname;
          recurse := false
      | Comprehension (_op, (_l, (e, xs), _r)) ->
          (* Actually in Python2, no new scope was created, so iterator vars
           * could leak in the outer scope. This was fixed in Python3. *)
          with_new_block_scope env.names (fun () ->
              (* first visit xs, then e *)
              xs |> List.iter (fun x -> self#visit_for_or_if_comp venv x);
              self#visit_expr venv e);
          recurse := false
      (* Because we want new names to be declared after e is visited, for
       * correct rebinding of the same variable in nested let. Therefore,
       * if x appears in e, it must be from the outer scope and won't be
       * the one declared by visiting pat first. *)
      | LetPattern (pat, e) ->
        self#visit_expr venv e;
        self#visit_pattern venv pat;
        recurse := false
      (* These expressions define scopes. *)
      (* TODO: Create module in clojure's directory, make this more
       * configurable (ask if construct is block etc.) *)
      | OtherExpr ((("ExprBlock" | "as->"), _block_tk),
                  expr_anys)
        when lang =*= Lang.Clojure ->
        (* Even if we parse a top level block, it does not
         * define global names. *)
        with_new_context InFunction env (fun () ->
          with_new_block_scope env.names (fun () ->
              List.iter (self#visit_any venv) expr_anys));
        recurse := false
      (* Clojure ShortLambda:
       * OtherExpr("ShortLambda", [Params [...]; E body])
       * Create a new scope with the params and visit the body. *)
      | OtherExpr (("ShortLambda", _),
                   [Params [(ParamPattern (pat, classic))]; E body])
        when lang =*= Lang.Clojure ->
        let new_params =
          params_of_parameters env
            (Tok.unsafe_fake_bracket [ ParamPattern (pat, classic) ])
        in
        with_new_context InFunction env (fun () ->
            with_new_function_scope (parameter_scope env new_params) env.names (fun () ->
                self#visit_pattern venv pat;
                self#visit_expr venv body));
          recurse := false
      (* TODO: Without a condition on middle names, this identifies
       * :domain/a and :a. Needs more careful handling. *)
      | OtherExpr (("Atom", _atom_tk),
                   [Name ((IdQualified {name_last = (id, _);
                                        name_middle = Some (QDots [_]);
                                        name_top = Some (Tok.FakeTok (":", _));
                                        name_info = id_info; _})
                          as name)])
        when lang =*= Lang.Clojure ->
        let vinit = (N name |> e |> Option.some) in 
        set_resolved_global_if_not_already_resolved env ?vinit id id_info;
        recurse := false
      (* Elixir ShortLambda: OtherExpr("ShortLambda", [Params [...]; S body])
       * Create a new scope with the params and visit the body. *)
      | OtherExpr (("ShortLambda", _), [ Params params; S body ]) ->
          let new_params =
            params_of_parameters env (Tok.unsafe_fake_bracket params)
          in
          with_new_function_scope (parameter_scope env new_params) env.names (fun () ->
              self#visit_stmt venv body);
          recurse := false
      | _ -> ());
      if !recurse then super#visit_expr venv x

    method! visit_type_ venv x =
      match x.t with
      (* The C and C++ front end represents a type written with its keyword
         as an [OtherType] that carries the keyword, as in [struct s],
         [union u] and [class c], or "EnumName", for [enum e]. *)
      | OtherType
          ( (("struct" | "union" | "class" | "EnumName"), _),
            [ T { t = TyN (Id (id, id_info)); t_attrs = [] } ] )
        when Lang.is_c_cpp lang ->
          List.iter (self#visit_attribute venv) x.t_attrs;
          if Option.is_none !(id_info.id_resolved) then
            Common.save_excursion_unsafe env.in_type true (fun () ->
                lookup_position_opt ~class_attr:false Elaborated_type id env
                |> Option.iter (set_resolved env id_info))
      | _ when !(env.in_type) -> super#visit_type_ venv x
      | _ ->
          Common.save_excursion_unsafe env.in_type true (fun () ->
              super#visit_type_ venv x)

    method! visit_class_definition venv x =
      let visit_body (def : class_definition) =
        with_scope_bindings env
          (fun () ->
            (new scope_bindings_visitor env.namespaces)#class_bindings def)
          (fun () -> super#visit_class_definition venv def)
      in
      match x.ckind with
      | Interface, _ -> visit_body x
      | (Class | Trait | Object), _ ->
          x.cextends
          |> List.iter (fun ((parent, args) : class_parent) ->
                 match parent.t with
                 | TyN (Id (id, id_info)) ->
                     Common.save_excursion_unsafe env.in_type true (fun () ->
                         List.iter (self#visit_attribute venv) parent.t_attrs;
                         if Option.is_none !(id_info.id_resolved) then
                           lookup_position_opt ~class_attr:false Base_class id
                             env
                           |> Option.iter (set_resolved env id_info));
                     Option.iter (self#visit_arguments venv) args
                 | _ -> self#visit_class_parent venv (parent, args));
          visit_body { x with cextends = [] }

    (* Rust: visits the statements of a module or of a block: its items and
       its `use` declarations are in scope in all of it. *)
    method private visit_rust_items (venv : unit) (stmts : stmt list) =
      let uses, others =
        List.partition
          (fun (st : stmt) ->
            match st.s with
            | DirectiveStmt _ -> true
            | _ -> false)
          stmts
      in
      declare_rust_items env lang others;
      List.iter (self#visit_stmt venv) uses;
      List.iter (self#visit_stmt venv) others

    method! visit_program venv prog =
      if Lang.equal lang Lang.Rust then self#visit_rust_items venv prog
      else super#visit_program venv prog

    (* Rust: the bindings of the pattern of a `match` arm are in scope in the
       arm. *)
    method! visit_case_and_body venv x =
      if Lang.equal lang Lang.Rust then
        with_new_block_scope env.names (fun () ->
            super#visit_case_and_body venv x)
      else super#visit_case_and_body venv x

    (* TODO: support other types of statements that create block scopes. *)
    method! visit_stmt venv x =
      match x.s with
      | If (tok, Cond e, s1, s2_opt) when has_block_scope lang ->
          self#visit_tok venv tok;
          self#visit_expr venv e;
          with_new_block_scope env.names (fun () -> self#visit_stmt venv s1);
          Option.iter
            (fun s2 ->
              with_new_block_scope env.names (fun () ->
                  self#visit_stmt venv s2))
            s2_opt
      | If (tok, OtherCond (("LetCond", cond_tk), [P pat; E e]), s1, s2_opt)
        when has_block_scope lang ->
          self#visit_tok venv tok;
          self#visit_tok venv cond_tk;
          self#visit_expr venv e;
          with_new_block_scope env.names (fun () ->
              (* Identifiers introduced by the pattern are only local
               * to the if_branch. *)
              self#visit_pattern venv pat;
              self#visit_stmt venv s1);
          Option.iter
            (fun s2 ->
              with_new_block_scope env.names (fun () ->
                  self#visit_stmt venv s2))
            s2_opt
      (* Rust: the bindings of a loop pattern are in scope in the loop body. *)
      | ( For (_, ForEach (pat, _, e), body)
        | While (_, OtherCond (("LetCond", _), [ P pat; E e ]), body) )
        when Lang.equal lang Lang.Rust ->
          self#visit_expr venv e;
          with_new_block_scope env.names (fun () ->
              self#visit_pattern venv pat;
              self#visit_stmt venv body)
      | Block (_, stmts, _) when Lang.equal lang Lang.Rust ->
          with_new_block_scope env.names (fun () ->
              self#visit_rust_items venv stmts)
      (* But is there any point in doing that? Probably yes. *)
      (* Commented out: docker constant propagation test fails... *)
      (* | Block (_, stmts, _) when has_block_scope lang ->
             with_new_block_scope env.names (fun () ->
                 List.iter (fun stmt -> self#visit_stmt venv stmt) stmts) *)
      | _else_ -> super#visit_stmt venv x
  end

(* What the traversal of a shell finds, in the order of the source, with
   whether it is in the body of a function *)
type shell_event =
  | Function_definition of string * id_info
  | Shell_command of string * id_info * bool
  | Subshell of stmt * bool
  | Shell_program of stmt * bool
  | Exported_functions of string list

(* The functions that the arguments of a command export: 'export -f' and
   'declare -fx' or 'typeset -fx' *)
let exported_functions (args : argument list) : string list =
  let words = H.shell_arguments_of_call args in
  let options () : string list =
    List.filter_map
      (fun (w : expr) ->
        match H.shell_literal w with
        | Some opt when String.starts_with ~prefix:"-" opt -> Some opt
        | Some _
        | None ->
            None)
      words
  in
  let has (options : string list) (c : char) : bool =
    List.exists (fun (opt : string) -> String.contains opt c) options
  in
  let names () : string list =
    List.filter_map
      (fun (w : expr) ->
        match w.e with
        | N (Id ((name, _), _)) -> Some name
        | _ -> None)
      words
  in
  (* 'export -fn f' removes the export attribute *)
  match List_.map H.shell_literal (List.take 1 words) with
  | [ Some "export" ] ->
      let options = options () in
      if has options 'f' && not (has options 'n') then names () else []
  | [ Some ("declare" | "typeset") ] ->
      let options = options () in
      if has options 'f' && has options 'x' then names () else []
  | _ -> []

(* A shell: a function definition binds its name, when it runs, in the one
   namespace of functions of the shell, wherever the definition is, and the
   shell looks the first word of a command up among the functions before
   the builtins and the programs, when the command runs, unless the word
   contains a slash. A command in the body of a function refers to a
   function that a definition anywhere in the shell binds, as the function
   may run after the definition. The other statements run in the order of
   the source, a zsh anonymous function at once, so a command outside the
   bodies of functions refers to a function whose definition precedes it in
   the source; a loop that runs a definition before a command of an earlier
   iteration is not followed. Such a command takes, on its hidden callee, a
   global name with the identity of the first definition of the name in its
   shell. A subshell starts with the functions of the shell that runs it,
   those [inherited] by that shell and those it binds at that point, and
   its own definitions do not reach that shell. A shell program run by a
   shell of its own, as the program of a Dockerfile instruction or the
   script of 'sh <<EOF', starts with the functions that the shell that runs
   it exports, 'export -f f' anywhere in that shell or in the shells that
   run it ([inherited_exports]), and defines at that point. *)
let rec resolve_shell_functions (inherited : resolved_name SMap.t)
    (inherited_exports : SSet.t) (shell_program : any) : unit =
  let events : shell_event list ref = ref [] in
  let visitor =
    object (self)
      (* the environment: whether the node is in the body of a function *)
      inherit [_] AST_generic.iter_no_id_info as super

      method! visit_definition (in_function : bool) (definition : definition) =
        (match definition with
        | { name = EN (Id ((name, _), id_info)); _ }, FuncDef _ ->
            events := Function_definition (name, id_info) :: !events
        | _ -> ());
        super#visit_definition in_function definition

      method! visit_function_definition (_in_function : bool)
          (fdef : function_definition) =
        super#visit_function_definition true fdef

      method! visit_stmt (in_function : bool) (x : stmt) =
        match x.s with
        | OtherStmtWithStmt (OSWS_Shell_program _, _, program) ->
            events := Shell_program (program, in_function) :: !events
        | OtherStmtWithStmt (OSWS_Subshell, _, subshell) ->
            events := Subshell (subshell, in_function) :: !events
        | _ -> super#visit_stmt in_function x

      method! visit_expr (in_function : bool) (x : expr) =
        match x.e with
        | Call ({ e = Lambda fdef; _ }, args) ->
            super#visit_function_definition in_function fdef;
            self#visit_arguments in_function args
        | Call (callee, (_, args, _)) ->
            (match H.call_of_shell_command callee args with
            | Some ({ e = N (Id ((name, _), marker_info)); _ }, _)
              when not (String.contains name '/') ->
                events :=
                  Exported_functions (exported_functions args)
                  :: Shell_command (name, marker_info, in_function)
                  :: !events
            | Some _
            | None ->
                ());
            super#visit_expr in_function x
        | _ -> super#visit_expr in_function x
    end
  in
  visitor#visit_any false shell_program;
  let events = List.rev !events in
  (* the first definition of each function whose identifier has a
     resolution *)
  let functions : resolved_name SMap.t =
    List.fold_left
      (fun (functions : resolved_name SMap.t) (event : shell_event) ->
        match event with
        | Function_definition (name, id_info) -> (
            match !(id_info.id_resolved) with
            | Some (_, sid) when not (SMap.mem name functions) ->
                SMap.add name (Global, sid) functions
            | Some _
            | None ->
                functions)
        | Shell_command _
        | Subshell _
        | Shell_program _
        | Exported_functions _ ->
            functions)
      SMap.empty events
  in
  let exported : SSet.t =
    List.fold_left
      (fun (exported : SSet.t) (event : shell_event) ->
        match event with
        | Exported_functions names ->
            List.fold_left (Fun.flip SSet.add) exported names
        | Function_definition _
        | Shell_command _
        | Subshell _
        | Shell_program _ ->
            exported)
      inherited_exports events
  in
  (* the functions that a definition of the shell can bind when the node
     runs: all of them in the body of a function, else those whose
     definitions precede it *)
  let visible (defined : SSet.t) (in_function : bool) (name : string) : bool =
    in_function || SSet.mem name defined
  in
  let resolve (defined : SSet.t) (event : shell_event) : SSet.t =
    match event with
    | Function_definition (name, _) -> SSet.add name defined
    | Shell_command (name, marker_info, in_function) ->
        let resolved =
          match SMap.find_opt name functions with
          | Some resolved when visible defined in_function name ->
              Some resolved
          | Some _
          | None ->
              SMap.find_opt name inherited
        in
        Option.iter
          (fun (resolved : resolved_name) ->
            marker_info.id_resolved := Some resolved)
          resolved;
        defined
    | Subshell (subshell, in_function) ->
        let functions =
          SMap.union
            (fun (_ : string) (own : resolved_name) (_ : resolved_name) ->
              Some own)
            (SMap.filter
               (fun (name : string) (_ : resolved_name) ->
                 visible defined in_function name)
               functions)
            inherited
        in
        resolve_shell_functions functions exported (S subshell);
        defined
    | Shell_program (program, in_function) ->
        let functions =
          SMap.union
            (fun (_ : string) (own : resolved_name) (_ : resolved_name) ->
              Some own)
            (SMap.filter
               (fun (name : string) (_ : resolved_name) ->
                 SSet.mem name exported && visible defined in_function name)
               functions)
            (SMap.filter
               (fun (name : string) (_ : resolved_name) ->
                 SSet.mem name exported)
               inherited)
        in
        resolve_shell_functions functions exported (S program);
        defined
    | Exported_functions _ -> defined
  in
  ignore (List.fold_left resolve SSet.empty events : SSet.t)

let namespaces_of_lang (lang : Lang.t) : (module Lang_namespaces.NAMESPACES) =
  match lang with
  | Lang.Java -> (module Namespaces_java)
  | Lang.Kotlin -> (module Namespaces_kotlin)
  | Lang.C -> (module Namespaces_c)
  | Lang.Cpp -> (module Namespaces_cpp)
  | Lang.Csharp -> (module Namespaces_csharp)
  | Lang.Ts -> (module Namespaces_typescript)
  | Lang.Go -> (module Namespaces_go)
  | Lang.Python
  | Lang.Python2
  | Lang.Python3 ->
      (module Namespaces_python)
  | Lang.Rust -> (module Namespaces_rust)
  | _ -> (module Lang_namespaces.Single_without_type_bindings)

let resolve ~(mark_types_and_modules : bool) (lang : Lang.t) (prog : program) :
    unit =
  (* The real file of the program, read off its first real token; used to
     stamp every resolved-name sid with its genuine source path. *)
  let file =
    match AST_generic_helpers.range_of_any_opt (Pr prog) with
    | Some (loc, _) -> Fpath.to_string (Fpath.normalize loc.Tok.pos.file)
    | None -> ""
  in
  let namespaces = namespaces_of (namespaces_of_lang lang) in
  let env =
    default_env namespaces lang file
      (file_bindings_of_program ~mark_types_and_modules namespaces prog)
  in

  (* coupling: we do similar things in Constant_propagation.ml so if you
   * add a feature here, you might want to add a similar thing over there too.
   *)
  let visitor = new resolve_visitor env lang
  in
  visitor#visit_program () prog;
  match lang with
  | Lang.Bash
  | Lang.Dockerfile ->
      resolve_shell_functions SMap.empty SSet.empty (Pr prog)
  | _ -> ()
[@@profiling]
