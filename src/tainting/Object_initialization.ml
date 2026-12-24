(* Object Initialization Detection for All Languages
 *
 * This module provides comprehensive object initialization detection
 * for all languages supported by Semgrep, enabling sophisticated
 * taint analysis across object constructors and method calls.
 *)

module G = AST_generic

(*****************************************************************************)
(* Types *)
(*****************************************************************************)

(* Object mapping: variable -> class *)
type object_mapping = G.name * G.name

module String_set = Set.Make (String)

type class_names = String_set.t

let no_class_names : class_names = String_set.empty

let add_class_names (names : G.name list) (acc : class_names) : class_names =
  List.fold_left
    (fun (acc : class_names) (name : G.name) ->
      match name with
      | G.Id ((str, _), _) -> String_set.add str acc
      | _ -> acc)
    acc names

let count_class_names (class_names : class_names) : int =
  String_set.cardinal class_names

(* Matcher type: extracts class name from constructor expression *)
type matcher = G.expr -> class_names -> G.name option

(*****************************************************************************)
(* Common Matchers *)
(*****************************************************************************)

(* The match is on the bare name, so a qualified reference matches a class by
   its simple name. *)
let is_known_class (name : G.name) (class_names : class_names) : bool =
  match Ty_bare_name.bare_name_of_name name with
  | None -> false
  | Some str -> String_set.mem str class_names

(* Check if string starts with uppercase *)
let is_uppercase_start str =
  String.length str > 0 && Char.uppercase_ascii str.[0] = str.[0]

(* Matcher: new ClassName(args) - basic form *)
let match_new_basic rval_expr class_names =
  match rval_expr.G.e with
  | G.New (_, class_type, _, _) -> (
      match class_type.G.t with
      | G.TyN name when is_known_class name class_names -> Some name
      | _ -> None)
  | _ -> None

(* Matcher: new ClassName(args) - with TyExpr fallback *)
let match_new_with_tyexpr rval_expr class_names =
  match rval_expr.G.e with
  | G.New (_, class_type, _, _) -> (
      match class_type.G.t with
      | G.TyN name when is_known_class name class_names -> Some name
      | G.TyExpr expr -> (
          match expr.G.e with
          | G.N (G.Id ((_, _), _) as name) when is_known_class name class_names ->
              Some name
          | _ -> None)
      | _ -> None)
  | _ -> None

(* Matcher: ClassName(args) - call with uppercase class name *)
let match_call_uppercase rval_expr class_names =
  match rval_expr.G.e with
  | G.Call (class_expr, _) -> (
      match class_expr.G.e with
      | G.N (G.Id ((str, _), _) as name)
        when is_uppercase_start str && is_known_class name class_names ->
          Some name
      | _ -> None)
  | _ -> None

(* Matcher: ClassName.new(args) - Ruby/Rust style *)
let match_dot_new rval_expr class_names =
  match rval_expr.G.e with
  | G.Call (dot_access, _) -> (
      match dot_access.G.e with
      | G.DotAccess (class_expr, _, G.FN (G.Id (("new", _), _))) -> (
          match class_expr.G.e with
          | G.N name when is_known_class name class_names -> Some name
          | _ -> None)
      | _ -> None)
  | _ -> None

let rec match_rust_struct rval_expr class_names =
  match rval_expr.G.e with
  | G.Constructor (name, _) when is_known_class name class_names -> Some name
  | G.Ref (_, inner) -> match_rust_struct inner class_names
  | _ -> None

(* Matcher: Zig Struct{}, Struct.init(args) and lib.Struct.init(args), the
   constructor of the std containers. [try], [catch] and [orelse] unwrap the
   result of a constructor that can fail. *)
let rec match_zig (rval_expr : G.expr) (class_names : class_names) :
    G.name option =
  match rval_expr.G.e with
  | G.Constructor (name, _)
  | G.Call
      ({ G.e = G.DotAccess ({ G.e = G.N name; _ }, _,
                            G.FN (G.Id (("init", _), _))); _ }, _)
    when is_known_class name class_names -> Some name
  | G.Call
      ({ G.e = G.DotAccess (({ G.e = G.DotAccess _; _ } as container), _,
                            G.FN (G.Id (("init", _), _))); _ }, _) -> (
      match
        Ty_bare_name.dotted_class_name_of_ty (G.t (G.TyExpr container))
      with
      | Some name when is_known_class name class_names -> Some name
      | Some _
      | None -> None)
  | G.OtherExpr (("Try", _), [ G.E inner ])
  | G.OtherExpr (("Catch", _), G.E inner :: _)
  | G.Call
      ({ G.e = G.IdSpecial (G.Op G.Elvis, _); _ }, (_, G.Arg inner :: _, _)) ->
      match_zig inner class_names
  | _ -> None

(* Matcher: Go &Struct{} or Struct{} *)
let match_go_struct rval_expr class_names =
  match rval_expr.G.e with
  | G.Ref (_, struct_expr) -> (
      match struct_expr.G.e with
      | G.New (_, struct_type, _, _) -> (
          match struct_type.G.t with
          | G.TyN name when is_known_class name class_names -> Some name
          | _ -> None)
      | _ -> None)
  | G.New (_, struct_type, _, _) -> (
      match struct_type.G.t with
      | G.TyN name when is_known_class name class_names -> Some name
      | _ -> None)
  | _ -> None

(* Combine multiple matchers - try each until one succeeds *)
let combine matchers rval_expr class_names =
  List.find_map (fun m -> m rval_expr class_names) matchers

(* Apex: doesn't validate against class_names *)
let match_apex rval_expr _class_names =
  match rval_expr.G.e with
  | G.New (_, class_type, _, _) -> (
      match class_type.G.t with
      | G.TyN name -> Some name
      | _ -> None)
  | _ -> None

(*****************************************************************************)
(* Language Matcher Lookup *)
(*****************************************************************************)

let get_matcher (lang : Lang.t) : matcher option =
  match lang with
  | Lang.Java | Lang.Csharp | Lang.Vb -> Some match_new_basic
  | Lang.Php -> Some match_new_with_tyexpr
  | Lang.Python | Lang.Python2 | Lang.Python3 | Lang.Swift -> Some match_call_uppercase
  | Lang.Crystal | Lang.Ruby -> Some match_dot_new
  | Lang.Rust -> Some (combine [match_dot_new; match_rust_struct])
  | Lang.Go -> Some match_go_struct
  | Lang.Apex -> Some match_apex
  | Lang.Zig -> Some match_zig
  | Lang.Kotlin | Lang.Cpp -> Some (combine [match_new_basic; match_call_uppercase])
  | Lang.Scala | Lang.Js | Lang.Ts | Lang.Dart -> Some (combine [match_new_with_tyexpr; match_call_uppercase])
  | _ -> None

(*****************************************************************************)
(* Class Detection *)
(*****************************************************************************)

(* Collect all class names from the AST *)
let collect_class_names (ast : G.program) : G.name list =
  let class_names = ref [] in
  let visitor =
    object
      inherit [_] G.iter as super

      method! visit_definition () def =
        (match def with
        | entity, G.ClassDef _ -> (
            match entity.G.name with
            | G.EN name -> class_names := name :: !class_names
            | _ -> ())
        (* Handle Go struct definitions - TypeDef with TyRecordAnon *)
        | entity, G.TypeDef type_def -> (
            match (entity.G.name, type_def.G.tbody) with
            | G.EN name, G.NewType { G.t = G.TyRecordAnon ((G.Class, _), _); _ }
              ->
                class_names := name :: !class_names
            | _ -> ())
        | _ -> ());
        super#visit_definition () def
    end
  in

  List.iter
    (fun item ->
      match item.G.s with
      | G.DefStmt def -> visitor#visit_definition () def
      | _ -> ())
    ast;
  !class_names

(*****************************************************************************)
(* Object Initialization Detection *)
(*****************************************************************************)

(* Extract class name from constructor call expression *)
let extract_class_name_from_constructor (rval_expr : G.expr) (lang : Lang.t)
    (class_names : class_names) : G.name option =
  match get_matcher lang with
  | Some matcher -> matcher rval_expr class_names
  | None -> None

(* The front end gives a Zig function a receiver when its first parameter has
   the type of the container, which the code can write as an alias of
   [@This()]. *)
let zig_receivers (container : G.name) (cdef : G.class_definition) :
    object_mapping list =
  let _, (fields : G.field list), _ = cdef.G.cbody in
  List.filter_map
    (fun (field : G.field) ->
      match field with
      | G.F
          { G.s =
              G.DefStmt
                ( _,
                  G.FuncDef
                    { G.fparams =
                        ( _,
                          G.ParamReceiver { G.pname = Some id; pinfo; _ } :: _,
                          _ );
                      _ } );
            _ } ->
          Some (G.Id (id, pinfo), container)
      | _ -> None)
    fields

(* [extra_class_names] supplies project-wide/interfile classes, deduped. *)
let detect_object_initialization
    ?(extra_class_names : class_names = no_class_names)
    (ast : G.program) (lang : Lang.t) :
    object_mapping list =
  let class_names : class_names =
    add_class_names (collect_class_names ast) extra_class_names
  in
  let object_mappings = ref [] in

  let visitor =
    object
      inherit [_] G.iter as super

      method! visit_stmt () stmt =
        (match stmt.G.s with
        | G.DefStmt (entity, def_kind) -> (
            match def_kind with
            | G.VarDef var_def -> (
                (* Rust [let s = ...] gives [EPattern], not [EN]; get the leaf id. *)
                let normalized_name =
                  match entity.G.name with
                  | G.EN _ -> entity.G.name
                  | G.EPattern p ->
                      let rec leaf = function
                        | G.PatId (id, info) -> Some (G.Id (id, info))
                        | G.PatTyped (inner, _) -> leaf inner
                        | _ -> None
                      in
                      (match leaf p with
                       | Some n -> G.EN n
                       | None -> entity.G.name)
                  | _ -> entity.G.name
                in
                match (normalized_name, var_def.G.vinit) with
                | G.EN var_name, Some init_expr -> (
                    let class_name =
                      extract_class_name_from_constructor init_expr lang
                        class_names
                    in
                    let class_name =
                      match (class_name, lang) with
                      | Some cls, _ -> Some cls
                      | None, Lang.Cpp -> (
                          match var_def.G.vtype with
                          | Some var_type -> (
                              match var_type.G.t with
                              | G.TyN name when is_known_class name class_names
                                ->
                                  Some name
                              | _ -> None)
                          | None -> None)
                      | None, _ -> None
                    in
                    match class_name with
                    | Some cls ->
                        object_mappings := (var_name, cls) :: !object_mappings
                    | _ -> ())
                | G.EN var_name, None
                  when Lang.equal lang Lang.Cpp
                       || Lang.equal lang Lang.Rust -> (
                    match var_def.G.vtype with
                    | Some var_type -> (
                        match Ty_bare_name.inner_class_name_of_ty
                                ~through_funty:true var_type with
                        | Some name when is_known_class name class_names ->
                          object_mappings := (var_name, name) :: !object_mappings
                        | _ -> ())
                    | None -> ())
                | _ -> ())
            | _ -> ())
        | G.ExprStmt (expr, _) -> (
            match expr.G.e with
            | G.Assign (lval_expr, _, rval_expr) -> (
                let var_name =
                  match lval_expr.G.e with
                  | G.N name -> Some name
                  | G.DotAccess (obj_expr, _, G.FN _)
                    when Lang.equal lang Lang.Go -> (
                      match obj_expr.G.e with
                      | G.N obj_name -> (
                          let existing_mapping =
                            List.find_opt
                              (fun (var, _) ->
                                match (var, obj_name) with
                                | G.Id ((str1, _), _), G.Id ((str2, _), _) ->
                                    str1 = str2
                                | _ -> false)
                              !object_mappings
                          in
                          match existing_mapping with
                          | Some (_, _) -> None
                          | None -> Some obj_name)
                      | _ -> None)
                  | _ -> None
                in
                let class_name =
                  extract_class_name_from_constructor rval_expr lang class_names
                in
                match (var_name, class_name) with
                | Some var, Some cls ->
                    object_mappings := (var, cls) :: !object_mappings
                | _ -> ())
            | G.AssignOp (lval_expr, _, rval_expr) -> (
                let var_name =
                  match lval_expr.G.e with
                  | G.N name -> Some name
                  | _ -> None
                in
                let class_name =
                  extract_class_name_from_constructor rval_expr lang class_names
                in
                match (var_name, class_name) with
                | Some var, Some cls ->
                    object_mappings := (var, cls) :: !object_mappings
                | _ -> ())
            | _ -> ())
        | _ -> ());
        super#visit_stmt () stmt

      method! visit_definition () def =
        (match def with
        | entity, G.VarDef var_def -> (
            match (entity.G.name, var_def.G.vinit) with
            | G.EN var_name, Some init_expr -> (
                let class_name =
                  extract_class_name_from_constructor init_expr lang class_names
                in
                match class_name with
                | Some cls ->
                    object_mappings := (var_name, cls) :: !object_mappings
                | _ -> ())
            | _ -> ())
        | { G.name = G.EN container; _ }, G.ClassDef cdef
          when Lang.equal lang Lang.Zig ->
            object_mappings := zig_receivers container cdef @ !object_mappings
        | _ -> ());
        super#visit_definition () def
    end
  in

  visitor#visit_program () ast;
  !object_mappings

(* Stamp each mapping's class onto every occurrence's [id_instance_type] so
   consumers read it off the AST; naming's [id_type] keeps the declared type.
   A fallback mapping stamps only an occurrence with no instance type whose
   declared type is absent or a [TyFun] (C++'s most vexing parse). An
   occurrence takes the nearest mapping of its variable that precedes it: a
   receiver rebound to another class is that class from the rebinding on. An
   occurrence no mapping precedes takes the first. *)
let stamp_id_types (mappings : object_mapping list) (ast : G.program) : unit =
  let sid_of_name (n : G.name) : G.SId.t option =
    match n with
    | G.Id (_, info) -> (
        match !(info.G.id_resolved) with Some (_, sid) -> Some sid | None -> None)
    | _ -> None
  in
  (* [-1] for a name with no place: it precedes everything. *)
  let pos_of_name (n : G.name) : int =
    match n with
    | G.Id ((_, tok), _) -> (
        match Tok.loc_of_tok tok with
        | Ok loc -> loc.Tok.pos.Pos.bytepos
        | Error _ -> -1)
    | _ -> -1
  in
  (* sid equality required only when both sides have resolved sids; else
     name-only — which can stamp a same-named var from an unrelated scope
     when sids are unresolved (Go/C++ often lack one). *)
  let by_bare_name : (string, (G.SId.t option * int * G.name) list) Hashtbl.t =
    Hashtbl.create (max 16 (2 * List.length mappings))
  in
  List.iter
    (fun (lhs, ty) ->
      match Ty_bare_name.bare_name_of_name lhs with
      | Some s ->
        let prev = Option.value (Hashtbl.find_opt by_bare_name s) ~default:[] in
        Hashtbl.replace by_bare_name s ((sid_of_name lhs, pos_of_name lhs, ty) :: prev)
      | None -> ())
    mappings;
  (* in source order *)
  Hashtbl.filter_map_inplace
    (fun _ l ->
      Some (List.stable_sort (fun (_, p, _) (_, q, _) -> Int.compare p q) l))
    by_bare_name;
  let class_of_occurrence (n : G.name)
      : (G.name * [ `Preceded | `Fallback ]) option =
    let sid_o = sid_of_name n in
    let pos_o = pos_of_name n in
    match Ty_bare_name.bare_name_of_name n with
    | None -> None
    | Some s -> (
        match Hashtbl.find_opt by_bare_name s with
        | None -> None
        | Some cands ->
          let same_var (sid_m, _, _) =
            match (sid_o, sid_m) with
            | Some a, Some b -> G.SId.equal a b
            | _ -> true
          in
          let cands = List.filter same_var cands in
          let preceding =
            List.fold_left
              (fun acc (_, p, ty) -> if p <= pos_o then Some ty else acc)
              None cands
          in
          match (preceding, cands) with
          | Some ty, _ -> Some (ty, `Preceded)
          | None, (_, _, ty) :: _ -> Some (ty, `Fallback)
          | None, [] -> None)
  in
  (* A stamped [id_type] carries the class name — strings and location
     tokens — but NOT live [id_info]s: a name stamped with its AST
     [id_info] embeds that node's own (possibly later-stamped) refs,
     growing payloads into cross-file webs (cyclic ones on
     self-referential classes) that every structural traversal then
     crawls or overflows on. *)
  let detacher =
    object
      inherit [_] G.map
      method! visit_id_info _env _ii = G.empty_id_info ()
    end
  in
  let stamper =
    object
      inherit [_] G.iter_no_id_info as super

      method! visit_expr () e =
        (match e.G.e with
        | G.N (G.Id (_, info) as n) -> (
            (* A mapping that precedes the occurrence is the construction
               the name last took, more precise than the declaration's
               type naming gave it; the fallback only fills a missing one. *)
            let untyped =
              Option.is_none !(info.G.id_instance_type)
              &&
              match !(info.G.id_type) with
              | None | Some { G.t = G.TyFun _; _ } -> true
              | Some _ -> false
            in
            let stamp (ty : G.name) : unit =
              info.G.id_instance_type :=
                Some { G.t = G.TyN (detacher#visit_name () ty); G.t_attrs = [] }
            in
            match class_of_occurrence n with
            | Some (ty, `Preceded) -> stamp ty
            | Some (ty, `Fallback) when untyped -> stamp ty
            | _ -> ())
        | _ -> ());
        super#visit_expr () e
    end
  in
  stamper#visit_program () ast

(*****************************************************************************)
(* Constructor Detection Utilities *)
(*****************************************************************************)

(* Check if a function is a constructor for the given language *)
let is_constructor (lang : Lang.t) (func_name : string)
    (class_name_opt : string option) : bool =
  let config = Lang_config.get lang in
  List.exists (String.equal func_name) config.constructor_names
  || Lang_config.constructor_has_class_name lang
     && Option.fold ~none:false ~some:(String.equal func_name) class_name_opt

(* Get all constructor method names for a language *)
let get_constructor_names (lang : Lang.t) : string list =
  (Lang_config.get lang).constructor_names

let constructor_names_of_class ~(lang : Lang.t) ~(class_name : string)
    : string list =
  let configured = get_constructor_names lang in
  if
    Lang_config.constructor_has_class_name lang
    && not (List.exists (String.equal class_name) configured)
  then class_name :: configured
  else configured

(* Check if language uses 'new' keyword *)
let uses_new_keyword (lang : Lang.t) : bool =
  Lang_config.uses_new_keyword lang

(*****************************************************************************)
(* Unified Constructor Execution *)
(*****************************************************************************)

let execute_unified_constructor constructor_exp args args_taints
    check_function_call_fn env =
  check_function_call_fn env constructor_exp args args_taints

let execute_constructor_call lang constructor_name class_name args =
  if is_constructor lang constructor_name class_name then
    Some (constructor_name, class_name, args)
  else None

(*****************************************************************************)
(* C++ Constructor Statement Detection *)
(*****************************************************************************)

let detect_cpp_constructor_defstmt (stmt : G.stmt) (class_names : class_names) =
  match stmt.G.s with
  | G.DefStmt (ent, G.VarDef { G.vinit = None; vtype = Some ty; vtok = _ }) -> (
      match (ent.name, ty.G.t) with
      | G.EN (G.Id ((var_name, _), _)), G.TyFun (params, return_type) -> (
          match return_type.G.t with
          | G.TyN (G.Id ((class_name, _), _) as name)
            when is_known_class name class_names ->
              Some (var_name, class_name, params)
          | _ -> None)
      | _ -> None)
  | _ -> None

(*****************************************************************************)
(* Debugging and Display *)
(*****************************************************************************)

let show_object_mapping (var_name, class_name) =
  let var_str =
    match var_name with
    | G.Id ((str, _), _) -> str
    | _ -> "???"
  in
  let class_str =
    match class_name with
    | G.Id ((str, _), _) -> str
    | _ -> "???"
  in
  Printf.sprintf "%s -> %s" var_str class_str

let show_object_mappings (mappings : object_mapping list) =
  mappings
  |> List.map show_object_mapping
  |> String.concat "; " |> Printf.sprintf "[%s]"
