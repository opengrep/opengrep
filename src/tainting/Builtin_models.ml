(* Built-in models for standard library functions *)

open Shape_and_sig

(** Helper to create a callback variable *)
let make_callback_var () =
  {
    IL.ident = ("callback", Tok.unsafe_fake_tok "callback");
    sid = AST_generic.SId.unsafe_default;
    id_info = AST_generic.empty_id_info ();
  }

(** Synthetic [params_il] for builtin signatures. Builtins have no
    real IL body, but [Signature.t] requires [length params_il =
    length params]. Each slot is [ParamFixme], whose [pname_of_param]
    is [None], so guard substitution never finds an anchor here. *)
let synthetic_params_il (params : Signature.params) : IL.param list =
  List_.map (fun _ -> IL.ParamFixme) params

(** Helper to create args_taints list with taint at specified index *)
let make_args_taints taint_set taint_arg_index =
  List.init (taint_arg_index + 1) (fun idx ->
      if idx = taint_arg_index then IL.Unnamed (taint_set, Shape.Bot)
      else IL.Unnamed (Taint.Taint_set.empty, Shape.Bot))

(** Helper function to add HOF signatures that return a function. This is for
    languages like Ruby where arr.map() returns a function that takes a
    callback.

    @param db The builtin signature database to add to
    @param method_names List of method names to add signatures for
    @param taint_arg_index
      Which callback argument receives the taint (default 0). *)
let add_hof_returning_function_signatures db method_names ?(taint_arg_index = 0)
    () =
  let callback_var = make_callback_var () in

  (* Create a taint from BThis to pass to the callback *)
  let this_taint =
    Taint.{ orig = Var { base = BThis; offset = [] }; tokens = Taint_trace.Nil }
  in
  let this_taint_set = Taint.Taint_set.singleton this_taint in
  let args_taints = make_args_taints this_taint_set taint_arg_index in

  (* The effect when the returned function is called with a callback *)
  let hof_effect =
    Effect.ToSinkInCall
      {
        callee =
          {
            IL.e = IL.Fetch { base = IL.Var callback_var; rev_offset = [] };
            eorig = NoOrig;
          };
        arg = { Taint.name = "callback"; index = 0 };
        arg_offset = [];
        args_taints;
        guards = Effect_guard.top;
      }
  in

  (* The signature of the function that will be returned *)
  let params = [ Signature.P "callback" ] in
  let returned_fun_sig =
    {
      Signature.params;
      params_il = synthetic_params_il params;
      effects = Effects.singleton hof_effect;
    }
  in

  (* The signature for the method itself (arity 0) returns a Fun shape with the array's taints *)
  let return_effect =
    Effect.ToReturn
      {
        data_taints = this_taint_set;
        data_shape = Shape.Fun returned_fun_sig;
        control_taints = Taint.Taint_set.empty;
        return_tok = Tok.unsafe_fake_tok "builtin_hof";
        guards = Effect_guard.top;
      }
  in
  let method_sig =
    {
      Signature.params = [];
      params_il = synthetic_params_il [];
      effects = Effects.singleton return_effect;
    }
  in

  (* Add signatures for all methods using simple string keys *)
  List.fold_left
    (fun acc_db method_name ->
      add_builtin_signature acc_db Builtin_other method_name { sig_ = method_sig; arity = Arity_exact 0 })
    db method_names

(** Helper function to add HOF signatures for standalone functions (not
    methods). This creates a signature that models: "Call the callback parameter
    with another parameter's value"

    For example, map(callback, iterable) passes iterable elements to the
    callback.

    @param db The builtin signature database to add to
    @param function_names List of function names to add signatures for
    @param arity The number of parameters the function takes
    @param callback_index Which parameter is the callback (default 0)
    @param data_index
      Which parameter provides the data to pass to callback (default 1)
    @param params The parameter signature
    @param taint_arg_index
      Which callback argument receives the taint (default 0) *)
let add_function_hof_signatures db function_names arity ?(callback_index = 0)
    ?(data_index = 1) ?(params = [ Signature.P "callback"; Signature.Other ])
    ?(taint_arg_index = 0) () =
  let callback_arg = { Taint.name = "callback"; index = callback_index } in
  let callback_var = make_callback_var () in

  (* Create a taint from the data parameter to pass to the callback *)
  let data_arg = { Taint.name = "data"; index = data_index } in
  let data_param_taint =
    Taint.{ orig = Var { base = BArg data_arg; offset = [] }; tokens = Taint_trace.Nil }
  in
  let data_taint_set = Taint.Taint_set.singleton data_param_taint in
  let args_taints = make_args_taints data_taint_set taint_arg_index in

  let hof_effect =
    Effect.ToSinkInCall
      {
        callee =
          {
            IL.e = IL.Fetch { base = IL.Var callback_var; rev_offset = [] };
            eorig = NoOrig;
          };
        arg = callback_arg;
        arg_offset = [];
        args_taints;
        guards = Effect_guard.top;
      }
  in

  (* Also add a ToReturn effect to propagate data taint to the return value.
     This is essential for chained HOFs like map(f, filter(g, data)). *)
  let return_effect =
    Effect.ToReturn
      {
        data_taints = data_taint_set;
        data_shape = Shape.Bot;
        control_taints = Taint.Taint_set.empty;
        return_tok = Tok.unsafe_fake_tok "builtin_hof";
        guards = Effect_guard.top;
      }
  in

  let hof_sig =
    {
      Signature.params;
      params_il = synthetic_params_il params;
      effects = Effects.of_list [ hof_effect; return_effect ];
    }
  in

  (* Add signatures for all functions using simple string keys *)
  List.fold_left
    (fun acc_db function_name ->
      add_builtin_signature acc_db Builtin_other function_name { sig_ = hof_sig; arity = Arity_exact arity })
    db function_names

(** Helper function to add HOF signatures for a list of methods. This creates a
    signature that models: "Call the callback parameter with the receiver (this)
    as the first argument"

    For example, arr.map(callback) passes array elements to the callback.

    @param db The builtin signature database to add to
    @param method_names List of method names to add signatures for
    @param arity The number of parameters the function takes
    @param callback_index
      Which parameter is the callback (default 0). Use -1 for implicit blocks
      (Ruby/Scala/Kotlin).
    @param params The parameter signature (default [P "callback"])
    @param method_name_transform
      Optional transformation for method names (e.g., prefix "Enum.")
    @param taint_arg_index
      Which callback argument receives the taint (default 0). For reduce, use 1.
*)
let add_hof_signatures db method_names arity ?(callback_index = 0)
    ?(params = [ Signature.P "callback" ]) ?(method_name_transform = fun x -> x)
    ?(taint_arg_index = 0) () =
  let callback_arg = { Taint.name = "callback"; index = callback_index } in
  let callback_var = make_callback_var () in

  (* Create a taint from BThis to pass to the callback *)
  let this_taint =
    Taint.{ orig = Var { base = BThis; offset = [] }; tokens = Taint_trace.Nil }
  in
  let this_taint_set = Taint.Taint_set.singleton this_taint in
  let args_taints = make_args_taints this_taint_set taint_arg_index in

  let hof_effect =
    Effect.ToSinkInCall
      {
        callee =
          {
            IL.e = IL.Fetch { base = IL.Var callback_var; rev_offset = [] };
            eorig = NoOrig;
          };
        arg = callback_arg;
        arg_offset = [];
        args_taints;
        guards = Effect_guard.top;
      }
  in

  (* Also add a ToReturn effect to propagate this taint to the return value.
     This is essential for chained HOFs like arr.map(...).filter(...) where
     the result of map needs to carry taint for filter to propagate. *)
  let return_effect =
    Effect.ToReturn
      {
        data_taints = this_taint_set;
        data_shape = Shape.Bot;
        control_taints = Taint.Taint_set.empty;
        return_tok = Tok.unsafe_fake_tok "builtin_hof";
        guards = Effect_guard.top;
      }
  in

  let hof_sig =
    {
      Signature.params;
      params_il = synthetic_params_il params;
      effects = Effects.of_list [ hof_effect; return_effect ];
    }
  in

  (* Add signatures for all methods using simple string keys *)
  List.fold_left
    (fun acc_db method_name ->
      let transformed_name = method_name_transform method_name in
      add_builtin_signature acc_db Builtin_other transformed_name { sig_ = hof_sig; arity = Arity_exact arity })
    db method_names

(** Create params list from arity and callback_index *)
let make_params arity callback_index =
  List.init arity (fun i ->
    if i = callback_index then Signature.P "callback"
    else Signature.Other)

(** Build the effects contributed by a single FunctionHOF overload in the
    packed-CList form Clojure uses. Each effect is guarded by
    [length(impl) == arity] so that multiple overloads for the same
    function name (e.g. [reduce/2] and [reduce/3]) can share one
    IL-arity-1 signature and get disambiguated by the caller's CList
    length at instantiation time.

    The callback invocation is itself packed in Clojure — [(cb x y)] lowers
    to [cb(CList[x, y])] — so we emit a single-element [args_taints] whose
    sole shape is an [Obj] with the per-position taints indexed. *)
let clojure_hof_effects ~arity ~callback_index ~data_index ~taint_arg_index =
  let impl_arg = { Taint.name = "impl"; index = 0 } in
  let callback_var = make_callback_var () in
  let data_param_taint =
    Taint.
      {
        orig = Var { base = BArg impl_arg; offset = [ Oint data_index ] };
        tokens = Taint_trace.Nil;
      }
  in
  let data_taint_set = Taint.Taint_set.singleton data_param_taint in
  (* Packed callback args: a single Obj-shaped CList whose [taint_arg_index]
   * slot carries the data taint. *)
  let callback_obj =
    let tainted_cell = Shape.Cell (`Tainted data_taint_set, Shape.Bot) in
    Shape.Obj (Fields.singleton (Taint.Oint taint_arg_index) tainted_cell)
  in
  let args_taints =
    [ IL.Unnamed (Taint.Taint_set.empty, callback_obj) ]
  in
  (* Build the guard [length(impl) == arity] as an IL.exp. [impl_il_name]
   * is the synthetic [IL.name] used in the cond's [Fetch] base and in
   * [param_refs]; the evaluator matches them back via [IL.equal_name]. *)
  let guards =
    let fake_tok = Tok.unsafe_fake_tok "builtin_hof" in
    let impl_il_name : IL.name =
      {
        ident = ("impl", fake_tok);
        sid = AST_generic.SId.unsafe_default;
        id_info = AST_generic.empty_id_info ();
      }
    in
    let impl_fetch : IL.exp =
      {
        IL.e = IL.Fetch { base = IL.Var impl_il_name; rev_offset = [] };
        eorig = IL.NoOrig;
      }
    in
    let length_exp : IL.exp =
      {
        IL.e =
          IL.Operator
            ((AST_generic.Length, fake_tok), [ IL.Unnamed impl_fetch ]);
        eorig = IL.NoOrig;
      }
    in
    let arity_exp : IL.exp =
      {
        IL.e = IL.Literal (AST_generic.Int (Parsed_int.of_int arity));
        eorig = IL.NoOrig;
      }
    in
    let cond : IL.exp =
      {
        IL.e =
          IL.Operator
            ( (AST_generic.Eq, fake_tok),
              [ IL.Unnamed length_exp; IL.Unnamed arity_exp ] );
        eorig = IL.NoOrig;
      }
    in
    { Effect_guard.cond = Effect_guard.of_exp cond;
      param_refs = [ (impl_il_name, 0) ] }
  in
  let hof_effect =
    Effect.ToSinkInCall
      {
        callee =
          {
            IL.e = IL.Fetch { base = IL.Var callback_var; rev_offset = [] };
            eorig = NoOrig;
          };
        arg = impl_arg;
        arg_offset = [ Oint callback_index ];
        args_taints;
        guards;
      }
  in
  let return_effect =
    Effect.ToReturn
      {
        data_taints = data_taint_set;
        data_shape = Shape.Bot;
        control_taints = Taint.Taint_set.empty;
        return_tok = Tok.unsafe_fake_tok "builtin_hof";
        guards;
      }
  in
  [ hof_effect; return_effect ]

(** Group [FunctionHOF] configs by function name. A single Clojure
    function name (e.g. [reduce]) can appear in several [FunctionHOF]
    configs, one per arity; we collect them so
    [add_function_hof_signatures_clojure] can emit one IL-arity-1
    signature per name whose effects carry per-overload guards. *)
let group_function_hofs_by_name (hof_configs : Lang_config.hof_kind list) :
    (string * Lang_config.hof_kind list) list =
  let rec add_overload fn hof = function
    | [] -> [ (fn, [ hof ]) ]
    | (n, xs) :: rest when String.equal n fn -> (n, hof :: xs) :: rest
    | entry :: rest -> entry :: add_overload fn hof rest
  in
  List.fold_left
    (fun acc -> function
      | Lang_config.FunctionHOF { functions; _ } as hof ->
          List.fold_left (fun acc fn -> add_overload fn hof acc) acc functions
      | _ -> acc)
    [] hof_configs

(** Register Clojure FunctionHOF overloads grouped by name, one packed-form
    signature per name. Each overload contributes effects guarded by its
    language-level arity. *)
let add_function_hof_signatures_clojure db (grouped : (string * Lang_config.hof_kind list) list) =
  List.fold_left
    (fun acc_db (function_name, overloads) ->
      let effects =
        overloads
        |> List.concat_map (function
             | Lang_config.FunctionHOF
                 { arity; callback_index; data_index; taint_arg_index; _ } ->
                 clojure_hof_effects ~arity ~callback_index ~data_index
                   ~taint_arg_index
             | _ -> [])
      in
      let params = [ Signature.P "impl" ] in
      let hof_sig =
        {
          Signature.params;
          params_il = synthetic_params_il params;
          effects = Effects.of_list effects;
        }
      in
      add_builtin_signature acc_db Builtin_other function_name
        { sig_ = hof_sig; arity = Arity_exact 1 })
    db grouped

(** Create a builtin signature database with built-in models for standard library HOFs *)
let create_builtin_models (lang : Lang.t) : builtin_signature_database =
  let db = empty_builtin_signature_database () in
  let config = Lang_config.get lang in
  let is_clojure = Lang.equal lang Lang.Clojure in
  (* Clojure: every FunctionHOF overload shares the same IL-arity (1, from
   * packed-CList lowering), so we group overloads by name and emit one
   * signature per name with per-overload guards to disambiguate. *)
  let db =
    if is_clojure then
      add_function_hof_signatures_clojure db
        (group_function_hofs_by_name config.hof_configs)
    else db
  in
  (* Convert configs to signatures *)
  List.fold_left
    (fun acc_db hof_config ->
      match hof_config with
      | Lang_config.MethodHOF { methods; arity; taint_arg_index } ->
          add_hof_signatures acc_db methods arity ~taint_arg_index ()
      | Lang_config.FunctionHOF
          { functions; arity; callback_index; data_index; taint_arg_index } ->
          if is_clojure then acc_db
          else
            let params = make_params arity callback_index in
            add_function_hof_signatures acc_db functions arity ~callback_index
              ~data_index ~params ~taint_arg_index ()
      | Lang_config.ReturningFunctionHOF { methods } ->
          add_hof_returning_function_signatures acc_db methods ())
    db config.hof_configs

(* ========================================================================== *)
(* Primitive helpers for building taint sets and effects *)
(* ========================================================================== *)

let this_taint_set () =
  let taint = Taint.{ orig = Var { base = BThis; offset = [] }; tokens = Taint_trace.Nil } in
  Taint.Taint_set.singleton taint

let arg_taint_set index =
  let arg = { Taint.name = "value"; index } in
  let taint = Taint.{ orig = Var { base = BArg arg; offset = [] }; tokens = Taint_trace.Nil } in
  Taint.Taint_set.singleton taint

let return_effect taint_set =
  Effect.ToReturn
    {
      data_taints = taint_set;
      data_shape = Shape.Bot;
      control_taints = Taint.Taint_set.empty;
      return_tok = Tok.unsafe_fake_tok "builtin";
      guards = Effect_guard.top;
    }

let to_lval_this taint_set =
  Effect.ToLval
    {
      taints = taint_set;
      lval = { Taint.base = BThis; offset = [] };
      guards = Effect_guard.top;
    }

let add_method_signatures (db : builtin_signature_database)
    (kind : builtin_kind) (method_names : string list) (arity : int)
    (effects : Effects.t) : builtin_signature_database =
  let params = List.init arity (fun _ -> Signature.Other) in
  let sig_ =
    { Signature.params; params_il = synthetic_params_il params; effects }
  in
  List.fold_left
    (fun acc_db name ->
      add_builtin_signature acc_db kind name
        { sig_; arity = Arity_exact arity })
    db method_names

(* Collection model signature builders *)

let this_and_arg_taint_set (index : int) : Taint.taints =
  Taint.Taint_set.union (this_taint_set ()) (arg_taint_set index)

(** Add signatures where an argument taints 'this' (e.g., put, add, append) *)
let add_arg_taints_this_signatures (db : builtin_signature_database)
    (method_names : string list) (arity : int) ~(taint_arg_index : int)
    ?(returns_this : bool = false) () : builtin_signature_database =
  let to_lval = to_lval_this (arg_taint_set taint_arg_index) in
  let effects =
    if returns_this then
      (* The return value is 'this' after being tainted by the arg. We include
       * both 'this' (for any pre-existing taint) and the arg (for the new taint)
       * because both effects are instantiated from the pre-call env, before
       * ToLval has a chance to update 'this'. *)
      let ret_taints = this_and_arg_taint_set taint_arg_index in
      Effects.of_list [ to_lval; return_effect ret_taints ]
    else Effects.singleton to_lval
  in
  add_method_signatures db Builtin_other method_names arity effects

(** Add signatures where 'this' taints the return value (e.g., get, toString) *)
let add_this_taints_return_signatures (db : builtin_signature_database)
    (method_names : string list) (arity : int) : builtin_signature_database =
  let effects = Effects.singleton (return_effect (this_taint_set ())) in
  add_method_signatures db Builtin_receiver_read method_names arity effects

(** Add signatures where 'this' and an argument taint the return value
    (e.g., a read with a default value) *)
let add_this_and_arg_taint_return_signatures (db : builtin_signature_database)
    (method_names : string list) (arity : int) ~(taint_arg_index : int) :
    builtin_signature_database =
  let effects =
    Effects.singleton (return_effect (this_and_arg_taint_set taint_arg_index))
  in
  add_method_signatures db Builtin_receiver_read_with_default method_names
    arity effects

(** Add collection models to a builtin signature database *)
let add_collection_models (db : builtin_signature_database) (lang : Lang.t) :
    builtin_signature_database =
  let config = Lang_config.get lang in
  List.fold_left
    (fun acc_db coll_config ->
      match coll_config with
      | Lang_config.ArgTaintsThis { methods; arity; taint_arg_index; returns_this } ->
          add_arg_taints_this_signatures acc_db methods arity ~taint_arg_index
            ~returns_this ()
      | Lang_config.ThisTaintsReturn { methods; arity } ->
          add_this_taints_return_signatures acc_db methods arity
      | Lang_config.ThisAndArgTaintReturn { methods; arity; taint_arg_index } ->
          add_this_and_arg_taint_return_signatures acc_db methods arity
            ~taint_arg_index)
    db config.collection_configs

(** Create a builtin signature database with all built-in models (HOFs + collections) *)
let create_all_builtin_models (lang : Lang.t) : builtin_signature_database =
  let db = create_builtin_models lang in
  add_collection_models db lang

(** Initialize the signature database. Now that builtin signatures are separate,
    this function just returns the user DB as-is (or empty if None). *)
let init_signature_database (user_db : signature_database option) :
    signature_database =
  match user_db with
  | Some db -> db
  | None -> empty_signature_database ()
