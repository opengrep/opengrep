(* Zig: from the tree-sitter CST to the generic AST.
 *
 * Constructs with no generic counterpart are [OtherExpr] or
 * [OtherStmtWithStmt] nodes tagged with their Zig keyword or operator.
 * AST_to_IL reads some of those tags to lower them for dataflow:
 * "Catch", "Capture", "CaseValue", "ElseCapture", "LabeledBlock",
 * "BreakValue", "ContinueValue", "WhileContinue", "LoopElse", "inline",
 * "errdefer" and the wrapping and saturating assignments, such as "+%=".
 *)
open Fpath_.Operators
module CST = Tree_sitter_zig.CST
module G = AST_generic
module H = Parse_tree_sitter_helpers
module GH = AST_generic_helpers

type env = unit H.env

type container =
  [ `Struct_decl of
    CST.anon_choice_extern_23a5153 option
    * Tree_sitter_run.Token.t
    * (Tree_sitter_run.Token.t * CST.expression * Tree_sitter_run.Token.t) option
    * Tree_sitter_run.Token.t
    * CST.container_members option
    * Tree_sitter_run.Token.t
  | `Enum_decl of
    CST.anon_choice_extern_23a5153 option
    * Tree_sitter_run.Token.t
    * (Tree_sitter_run.Token.t * CST.expression * Tree_sitter_run.Token.t) option
    * Tree_sitter_run.Token.t
    * CST.container_members option
    * Tree_sitter_run.Token.t
  | `Opaque_decl of
    CST.anon_choice_extern_23a5153 option
    * Tree_sitter_run.Token.t
    * Tree_sitter_run.Token.t
    * CST.container_members option
    * Tree_sitter_run.Token.t
  | `Union_decl of
    CST.anon_choice_extern_23a5153 option
    * Tree_sitter_run.Token.t
    * (Tree_sitter_run.Token.t
      * [ `Enum_opt_LPAR_exp_RPAR of
          Tree_sitter_run.Token.t
          * (Tree_sitter_run.Token.t
            * CST.expression
            * Tree_sitter_run.Token.t)
            option
        | `Exp of CST.expression ]
      * Tree_sitter_run.Token.t)
      option
    * Tree_sitter_run.Token.t
    * CST.container_members option
    * Tree_sitter_run.Token.t ]

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

let token = H.token
let str = H.str
let fb = Tok.unsafe_fake_bracket

let id_expr (id : G.ident) : G.expr =
  G.N (G.Id (id, G.empty_id_info ())) |> G.e

let pat_of_id (id : G.ident) : G.pattern = G.PatId (id, G.empty_id_info ())

let other (tag : string) (tok : Tok.t) (args : G.any list) : G.expr =
  G.OtherExpr ((tag, tok), args) |> G.e

let other_stmt (tag : string) (tok : Tok.t) (args : G.any list)
    (body : G.stmt) : G.stmt =
  G.OtherStmtWithStmt (G.OSWS_Block (tag, tok), args, body) |> G.s

(* A type written where a value is expected, e.g. [alloc([]u8, n)]. *)
let type_value (tok : Tok.t) (ty : G.type_) : G.expr =
  other "Type" tok [ G.T ty ]

(* A Zig keyword with no generic attribute, e.g. [comptime] or [packed]. *)
let zig_attr (keyword : G.ident) : G.attribute = G.OtherAttribute (keyword, [])

(* Some tokens have no place in the generic AST, such as parentheses. They are
 * still part of the range of the expression, which autofix replaces. *)
let with_tokens (toks : Tok.t list) (e : G.expr) : G.expr =
  GH.set_e_range_with_anys
    (G.E e :: List_.map (fun (t : Tok.t) -> G.Tk t) toks)
    e;
  e

let ending_at (last : Tok.t) (st : G.stmt) : G.stmt =
  match (GH.range_of_any_opt (G.S st), Tok.loc_of_tok last) with
  | Some (first, _), Ok last -> { st with G.s_range = Some (first, last) }
  | _ -> st

let pub_attrs (env : env) (pub : Tree_sitter_run.Token.t option) :
    G.attribute list =
  match pub with
  | Some t -> [ G.attr G.Public (token env t) ]
  | None -> []

let container_of_expression (x : CST.expression) : container option =
  match x with
  | `Type_exp
      (`Prim_type_exp
         ((`Struct_decl _ | `Enum_decl _ | `Opaque_decl _ | `Union_decl _) as c))
    ->
      Some c
  | _ -> None

(* tree-sitter-zig reads [.name = value] between braces as an assignment to
 * the enum literal [.name], not as a field. *)
let field_of_expression (x : CST.expression) :
    (CST.identifier * CST.expression) option =
  match x with
  | `Assign_exp
      (`Type_exp (`Prim_type_exp (`Field_exp (None, _, id))), `EQ _, value) ->
      Some (id, value)
  | _ -> None

(*****************************************************************************)
(* Tokens and literals *)
(*****************************************************************************)

let map_string (env : env) ((lquote, parts, rquote) : CST.string_) :
    string G.wrap G.bracket =
  let parts =
    List_.map
      (function
        | `Imm_tok_prec_p1_pat_c7f65b4 t
        | `Esc_seq t ->
            str env t)
      parts
  in
  G.string_ (token env lquote, parts, token env rquote)

(* Each line starts with two backslashes, which are not part of the string. *)
let map_multiline_string (env : env) (lines : CST.multiline_string) :
    string G.wrap G.bracket =
  let lines = List_.map (str env) lines in
  let contents =
    lines
    |> List_.map (fun ((s, _) : G.ident) -> String.sub s 2 (String.length s - 2))
    |> String.concat "\n"
  in
  match (lines, List.rev lines) with
  | (_, first) :: _, (_, last) :: _ -> (first, (contents, first), last)
  | _ -> fb (contents, G.fake "")

(* [@"name"] and [name] are the same identifier. *)
let map_identifier (env : env) (x : CST.identifier) : G.ident =
  match x with
  | `Id_ t -> str env t
  | `AT_str (at, s) ->
      let at = token env at in
      let lquote, (name, tok), rquote = map_string env s in
      (name, Tok.combine_toks at [ lquote; tok; rquote ])

let map_builtin_type (env : env) (x : CST.builtin_type) : G.ident =
  match x with
  | `Bool t
  | `F16 t
  | `F32 t
  | `F64 t
  | `F128 t
  | `Void t
  | `Type t
  | `Anye t
  | `Anyo t
  | `Anyt t
  | `Nore t
  | `Isize t
  | `Usize t
  | `Comp_int t
  | `Comp_float t
  | `C_short t
  | `C_ushort t
  | `C_int t
  | `C_uint t
  | `C_long_a439f38 t
  | `C_ulong t
  | `C_long_1331b45 t
  | `C_ulon t
  | `C_long_2a4950f t
  | `Pat_b93fa8b t ->
      str env t

let map_reserved (env : env) (x : CST.reserved_identifier) : G.ident =
  match x with
  | `Unde t
  | `Null t
  | `True t
  | `False t ->
      str env t

(* The names of a [|a, *b|] capture, with the [*] of a capture by reference. *)
let map_payload (env : env) ((_, star, first, rest, _, _) : CST.payload) :
    (Tok.t option * G.ident) list =
  List_.map
    (fun (star, id) -> (Option.map (token env) star, map_identifier env id))
    ((star, first) :: List_.map (fun (_, star, id) -> (star, id)) rest)

let capture_pattern ((star, id) : Tok.t option * G.ident) : G.pattern =
  match star with
  | None -> pat_of_id id
  | Some star -> G.OtherPat (("*", star), [ G.P (pat_of_id id) ])

let map_label (env : env) ((name, _) : CST.block_label) : G.ident =
  match name with
  | `Id id -> map_identifier env id
  | `Buil_type t -> map_builtin_type env t

(* [if (opt) |x|] and [while (next()) |x|] bind [x] to the value of the
 * condition. *)
let capture_condition (env : env) (cond : G.expr)
    (capture : CST.payload option) : G.condition =
  match Option.map (map_payload env) capture with
  | Some (((_, (_, tok)) as captured) :: _) ->
      G.OtherCond (("Capture", tok), [ G.E cond; G.P (capture_pattern captured) ])
  | Some []
  | None ->
      G.Cond cond

let capture_patterns (env : env) (capture : CST.payload option) : G.any list =
  match capture with
  | None -> []
  | Some payload ->
      List_.map
        (fun captured -> G.P (capture_pattern captured))
        (map_payload env payload)

(* The [else] of a condition, a loop or a [switch], with its capture. *)
let else_with_capture (env : env) (capture : CST.payload option) (st : G.stmt) :
    G.stmt =
  match capture with
  | None -> st
  | Some (bar, _, _, _, _, _) ->
      other_stmt "ElseCapture" (token env bar) (capture_patterns env capture) st

(* A loop's [else] runs when the loop ends without [break]. *)
let with_else (tok : Tok.t) (else_ : G.stmt option) (loop : G.stmt) : G.stmt =
  match else_ with
  | None -> loop
  | Some else_ -> other_stmt "LoopElse" tok [ G.S loop ] else_

(* [inline for] and [inline while] *)
let with_inline (env : env) (inline : Tree_sitter_run.Token.t option)
    (st : G.stmt) : G.stmt =
  match inline with
  | None -> st
  | Some t -> other_stmt "inline" (token env t) [] st

(*****************************************************************************)
(* Receivers *)
(*****************************************************************************)

(* A function whose first parameter has the type of its container, or of a
 * pointer to it, is a method: [x.f(y)] passes [x] as that parameter. The
 * container is referred to by the constant it is bound to, by [@This()], or by
 * a member bound to [@This()]. *)
let with_receivers (container : G.ident option) (members : G.stmt list) :
    G.stmt list =
  let is_this (e : G.expr) : bool =
    match e.e with
    | G.Call ({ e = G.N (G.Id (("@This", _), _)); _ }, (_, [], _)) -> true
    | _ -> false
  in
  let alias (member : G.stmt) : string option =
    match member.s with
    | G.DefStmt
        ( { name = G.EN (G.Id ((id, _), _)); _ },
          G.VarDef { vinit = Some init; _ } )
      when is_this init ->
        Some id
    | _ -> None
  in
  let aliases =
    Option.to_list (Option.map fst container) @ List_.filter_map alias members
  in
  let is_container (ty : G.type_) : bool =
    match ty.t with
    | G.TyN (G.Id ((id, _), _)) -> List.exists (String.equal id) aliases
    | G.TyExpr e -> is_this e
    | _ -> false
  in
  let is_receiver (ty : G.type_) : bool =
    match ty.t with
    | G.TyPointer (_, pointee) -> is_container pointee
    | _ -> is_container ty
  in
  members
  |> List_.map (fun (member : G.stmt) ->
         match member.s with
         | G.DefStmt
             ( ent,
               G.FuncDef
                 ({
                    fparams =
                      l, G.Param ({ ptype = Some ty; _ } as param) :: rest, r;
                    _;
                  } as def) )
           when is_receiver ty ->
             let fparams = (l, G.ParamReceiver param :: rest, r) in
             { member with s = G.DefStmt (ent, G.FuncDef { def with fparams }) }
         | _ -> member)

(* The grammar reads the [$X] of the pattern [fn f($X) void] as the type of an
   unnamed parameter. The parameters of a function declaration have an
   identifier, so [$X] stands for the whole parameter. *)
let metavar_parameter (param : G.parameter) : G.parameter =
  match param with
  | G.Param
      { pname = None; ptype = Some { t = G.TyN (G.Id (id, _)); _ }; pattrs; _ }
    when G.is_metavar_name (fst id) || G.is_metavar_ellipsis (fst id) ->
      G.Param (G.param_of_id ~pattrs id)
  | _ -> param

(* In Zig a suffix binds tighter than the prefix of a type: [*a.B] is a pointer
   to [a.B], and a member of a pointer type needs parentheses, as in
   [( *a).B]. tree-sitter-zig parses both in the second way. *)
let rec suffix_before_prefix (x : CST.primary_type_expression) :
    CST.primary_type_expression =
  match x with
  | `Field_exp (Some obj, dot, name) ->
      apply_suffix obj (fun (obj : CST.expression) ->
          `Field_exp (Some obj, dot, name))
  | `Index_exp (obj, l, index, sentinel, r) ->
      apply_suffix obj (fun (obj : CST.expression) ->
          `Index_exp (obj, l, index, sentinel, r))
  | `Dere_exp (obj, t) ->
      apply_suffix obj (fun (obj : CST.expression) -> `Dere_exp (obj, t))
  | `Null_coer_exp (obj, t) ->
      apply_suffix obj (fun (obj : CST.expression) -> `Null_coer_exp (obj, t))
  | `Call_exp (obj, args) ->
      apply_suffix obj (fun (obj : CST.expression) -> `Call_exp (obj, args))
  | _ -> x

and apply_suffix (obj : CST.expression)
    (suffix : CST.expression -> CST.primary_type_expression) :
    CST.primary_type_expression =
  match obj with
  | `Type_exp (`Prim_type_exp primary) ->
      apply_suffix_to_primary (suffix_before_prefix primary) suffix
  | _ -> suffix obj

and apply_suffix_to_primary (primary : CST.primary_type_expression)
    (suffix : CST.expression -> CST.primary_type_expression) :
    CST.primary_type_expression =
  let in_type (ty : CST.type_expression) : CST.type_expression =
    match ty with
    | `Prim_type_exp primary ->
        `Prim_type_exp (apply_suffix_to_primary primary suffix)
    | _ -> `Prim_type_exp (suffix (`Type_exp ty))
  in
  match primary with
  | `Null_type (q, `Type_exp ty) -> `Null_type (q, `Type_exp (in_type ty))
  | `Anyf_type (anyframe, arrow, ty) -> `Anyf_type (anyframe, arrow, in_type ty)
  | `Slice_type (l, sentinel, r, qualifiers, `Type_exp ty) ->
      `Slice_type (l, sentinel, r, qualifiers, `Type_exp (in_type ty))
  | `Poin_type (star, qualifiers, `Type_exp ty) ->
      `Poin_type (star, qualifiers, `Type_exp (in_type ty))
  | `Array_type (l, size, sentinel, r, `Type_exp ty) ->
      `Array_type (l, size, sentinel, r, `Type_exp (in_type ty))
  | `Error_union_type (error, bang, ty) ->
      `Error_union_type (error, bang, in_type ty)
  | `Func_prot (fn, name, params, align, space, section, callconv, `Type_exp ty)
    ->
      `Func_prot
        (fn, name, params, align, space, section, callconv, `Type_exp (in_type ty))
  | _ -> suffix (`Type_exp (`Prim_type_exp primary))

(*****************************************************************************)
(* Expressions *)
(*****************************************************************************)

let rec map_expression (env : env) (x : CST.expression) : G.expr =
  match x with
  | `Asm_exp (asm, volatile, _, template, output, r) ->
      let volatile =
        match volatile with
        | None -> []
        | Some t -> [ G.At (G.attr G.Volatile (token env t)) ]
      in
      let operands =
        match output with
        | None -> []
        | Some output ->
            List_.map (fun e -> G.E e) (map_asm_output env output)
      in
      other "Asm" (token env asm)
        (volatile @ (G.E (map_expression env template) :: operands))
      |> with_tokens [ token env r ]
  | `If_exp (prefix, then_, else_) -> map_if_expression env prefix then_ else_
  | `For_exp loop -> G.e (G.StmtExpr (map_for_expression env loop))
  | `While_exp loop -> G.e (G.StmtExpr (map_while_expression env loop))
  | `Assign_exp (lhs, op, rhs) ->
      map_assign env (map_expression env lhs) op (map_expression env rhs)
  | `Un_exp (op, e) -> (
      let e = map_expression env e in
      match op with
      | `BANG t -> G.opcall (G.Not, token env t) [ e ]
      | `TILDE t -> G.opcall (G.BitNot, token env t) [ e ]
      | `DASH t -> G.opcall (G.Minus, token env t) [ e ]
      | `DASHPERC t -> other "-%" (token env t) [ G.E e ]
      | `AMP t -> G.Ref (token env t, e) |> G.e)
  | `Bin_exp b -> map_binary env b
  | `Comp_exp (t, e) ->
      other "Comptime" (token env t) [ G.E (map_expression env e) ]
  | `Nosu_exp (t, e) ->
      other "Nosuspend" (token env t) [ G.E (map_expression env e) ]
  | `Resume_exp (t, e) ->
      other "Resume" (token env t) [ G.E (map_expression env e) ]
  | `Cont_exp _
  | `Ret_exp _
  | `Brk_exp _ ->
      G.e (G.StmtExpr (map_expression_stmt env x))
  | `Try_exp (t, e) ->
      other "Try" (token env t) [ G.E (map_expression env e) ]
  | `Catch_exp (e, t, capture, handler) ->
      let e = map_expression env e in
      let capture = capture_patterns env capture in
      let handler = map_expression env handler in
      other "Catch" (token env t) ((G.E e :: capture) @ [ G.E handler ])
  | `Type_exp t -> map_type_expression env t
  | `Blk block -> G.e (G.StmtExpr (map_block env block))
  | `Ellips t -> G.Ellipsis (token env t) |> G.e
  | `Deep_ellips (l, e, r) ->
      G.DeepEllipsis (token env l, map_expression env e, token env r) |> G.e
  | `Member_access_ellips_exp (e, _, dots) ->
      G.DotAccessEllipsis (map_expression env e, token env dots) |> G.e

and map_expression_list (env : env)
    (x : CST.anon_exp_rep_COMMA_exp_opt_COMMA_8dad85b option) : G.expr list =
  match x with
  | None -> []
  | Some (first, rest, _) ->
      map_expression env first
      :: List_.map (fun (_, e) -> map_expression env e) rest

and map_arguments (env : env) ((l, args, r) : CST.arguments) : G.arguments =
  (token env l, List_.map G.arg (map_expression_list env args), token env r)

and map_binary (env : env) (x : CST.binary_expression) : G.expr =
  let op (o : G.operator) (l, t, r) =
    let l = map_expression env l in
    G.opcall (o, token env t) [ l; map_expression env r ]
  in
  (* Operators whose meaning differs from every generic one. *)
  let zig_op (l, t, r) =
    let l = map_expression env l in
    let name, tok = str env t in
    other name tok [ G.E l; G.E (map_expression env r) ]
  in
  match x with
  | `Exp_or_exp x -> op G.Or x
  | `Exp_and_exp x -> op G.And x
  | `Exp_EQEQ_exp x -> op G.Eq x
  | `Exp_BANGEQ_exp x -> op G.NotEq x
  | `Exp_GT_exp x -> op G.Gt x
  | `Exp_GTEQ_exp x -> op G.GtE x
  | `Exp_LTEQ_exp x -> op G.LtE x
  | `Exp_LT_exp x -> op G.Lt x
  | `Exp_AMP_exp x -> op G.BitAnd x
  | `Exp_HAT_exp x -> op G.BitXor x
  | `Exp_BAR_exp x -> op G.BitOr x
  | `Exp_orelse_exp x -> op G.Elvis x
  | `Exp_LTLT_exp x -> op G.LSL x
  | `Exp_GTGT_exp x -> op G.ASR x
  | `Exp_PLUS_exp x -> op G.Plus x
  | `Exp_DASH_exp x -> op G.Minus x
  | `Exp_PLUSPLUS_exp x -> op G.Concat x
  | `Exp_STAR_exp x -> op G.Mult x
  | `Exp_SLASH_exp x -> op G.Div x
  | `Exp_PERC_exp x -> op G.Mod x
  | `Exp_LTLTBAR_exp x
  | `Exp_PLUSPERC_exp x
  | `Exp_DASHPERC_exp x
  | `Exp_PLUSBAR_exp x
  | `Exp_DASHBAR_exp x
  | `Exp_STARSTAR_exp x
  | `Exp_STARPERC_exp x
  | `Exp_STARBAR_exp x
  | `Exp_BARBAR_exp x ->
      zig_op x

and map_assign (env : env) (lhs : G.expr) (op : CST.anon_choice_EQ_025515d)
    (rhs : G.expr) : G.expr =
  let augmented (o : G.operator) t =
    G.AssignOp (lhs, (o, token env t), rhs) |> G.e
  in
  let zig_op t =
    let name, tok = str env t in
    other name tok [ G.E lhs; G.E rhs ]
  in
  match op with
  | `EQ t -> G.Assign (lhs, token env t, rhs) |> G.e
  | `STAREQ t -> augmented G.Mult t
  | `SLASHEQ t -> augmented G.Div t
  | `PERCEQ t -> augmented G.Mod t
  | `PLUSEQ t -> augmented G.Plus t
  | `DASHEQ t -> augmented G.Minus t
  | `LTLTEQ t -> augmented G.LSL t
  | `GTGTEQ t -> augmented G.ASR t
  | `AMPEQ t -> augmented G.BitAnd t
  | `HATEQ t -> augmented G.BitXor t
  | `BAREQ t -> augmented G.BitOr t
  | `STARPERCEQ t
  | `STARBAREQ t
  | `PLUSPERCEQ t
  | `PLUSBAREQ t
  | `DASHPERCEQ t
  | `DASHBAREQ t
  | `LTLTBAREQ t ->
      zig_op t

and map_if_expression (env : env)
    (((if_, _, cond, _, capture) as prefix) : CST.if_prefix)
    (then_ : CST.expression) (else_ : CST.anon_opt_else_opt_payl_exp_6416fab) :
    G.expr =
  match (capture, else_) with
  | None, Some (_, None, else_) ->
      let cond = map_expression env cond in
      let then_ = map_expression env then_ in
      G.Conditional (cond, then_, map_expression env else_)
      |> G.e
      |> with_tokens [ token env if_ ]
  | _ -> G.e (G.StmtExpr (map_if_expression_stmt env prefix then_ else_))

and map_if_expression_stmt (env : env)
    ((if_, _, cond, _, capture) : CST.if_prefix) (then_ : CST.expression)
    (else_ : CST.anon_opt_else_opt_payl_exp_6416fab) : G.stmt =
  let tok = token env if_ in
  let cond = map_expression env cond in
  let cond = capture_condition env cond capture in
  let then_ = map_expression_stmt env then_ in
  let else_ =
    Option.map
      (fun (_, capture, e) ->
        map_expression_stmt env e
        |> else_with_capture env capture)
      else_
  in
  G.If (tok, cond, then_, else_) |> G.s

and map_for_expression (env : env)
    ((label, inline, ((for_, _, _, _, _) as prefix), body, else_) :
      CST.for_expression) : G.stmt =
  let else_ = Option.map (fun (_, e) -> map_expression_stmt env e) else_ in
  map_for env prefix (map_expression_stmt env body)
  |> with_else (token env for_) else_
  |> labeled_loop env label |> with_inline env inline

and map_while_expression (env : env)
    ((label, inline, ((while_, _, _, _, _, _) as prefix), body, else_) :
      CST.while_expression) : G.stmt =
  let else_ =
    Option.map
      (fun (_, capture, e) ->
        map_expression_stmt env e
        |> else_with_capture env capture)
      else_
  in
  map_while env prefix (map_expression_stmt env body)
  |> with_else (token env while_) else_
  |> labeled_loop env label |> with_inline env inline

and map_asm_output (env : env) ((_, items, input) : CST.asm_output) :
    G.expr list =
  (* [[name] "constraint" (operand)] *)
  let item (l : Tree_sitter_run.Token.t) (name : CST.identifier)
      (constraint_ : CST.anon_choice_str_2438752) (operand : G.any)
      (r : Tree_sitter_run.Token.t) : G.expr =
    let constraint_ =
      match constraint_ with
      | `Str s -> map_string env s
      | `Mult_str lines -> map_multiline_string env lines
    in
    other "AsmOperand" (token env l)
      [
        G.I (map_identifier env name);
        G.E (G.L (G.String constraint_) |> G.e);
        operand;
      ]
    |> with_tokens [ token env r ]
  in
  let output_item ((l, name, _, constraint_, _, target, r) : CST.asm_output_item)
      =
    let target =
      match target with
      | `DASHGT_type_exp (_, ty) -> G.T (map_type env ty)
      | `Id id -> G.E (id_expr (map_identifier env id))
    in
    item l name constraint_ target r
  in
  let input_item ((l, name, _, constraint_, _, e, r) : CST.asm_input_item) =
    item l name constraint_ (G.E (map_expression env e)) r
  in
  let outputs =
    match items with
    | None -> []
    | Some (first, rest, _) ->
        List_.map output_item (first :: List_.map snd rest)
  in
  let inputs =
    match input with
    | None -> []
    | Some (_, items, clobbers) ->
        let inputs =
          match items with
          | None -> []
          | Some (first, rest, _) ->
              List_.map input_item (first :: List_.map snd rest)
        in
        let clobbers =
          match clobbers with
          | None -> []
          | Some (_, es) -> map_expression_list env es
        in
        inputs @ clobbers
  in
  outputs @ inputs

and map_type_expression (env : env) (x : CST.type_expression) : G.expr =
  match x with
  | `Anon_struct_init (dot, init) ->
      map_initializer_list env init |> with_tokens [ token env dot ]
  | `Struct_init (ty, init) -> map_struct_init env ty init
  | `Labe_type_exp (label, block) ->
      G.e (G.StmtExpr (labeled_block env label (map_block env block)))
  | `Paren_exp (l, inner, r) -> (
      match inner with
      | `Exp e -> map_expression env e |> with_tokens [ token env l; token env r ]
      | `Semg_typed_meta (id, colon, ty) ->
          G.TypedMetavar
            (map_identifier env id, token env colon, map_type env ty)
          |> G.e)
  | `Prim_type_exp p -> map_primary env p

and map_primary (env : env) (x : CST.primary_type_expression) : G.expr =
  let x = suffix_before_prefix x in
  match x with
  (* [!T] is a type only as the return type of a function *)
  | `Error_union_type (None, t, e) ->
      G.opcall (G.Not, token env t) [ map_type_expression env e ]
  | `Null_type (t, _)
  | `Anyf_type (t, _, _)
  | `Slice_type (t, _, _, _, _)
  | `Array_type (t, _, _, _, _)
  | `Error_union_type (_, t, _)
  | `Poin_type ((`STAR t | `LBRACK_STAR_opt_choice_c_RBRACK (t, _, _, _)), _, _)
  | `Func_prot (t, _, _, _, _, _, _, _) ->
      type_value (token env t) (map_primary_as_type env x)
  | `Buil_func (name, args) ->
      let name, tok = str env name in
      let callee =
        match name with
        | "@import" -> G.IdSpecial (G.Require, tok) |> G.e
        | _ -> id_expr (name, tok)
      in
      G.Call (callee, map_arguments env args) |> G.e
  | `Char (l, c, r) ->
      let c =
        match c with
        | `Pat_cc82ffb t
        | `Esc_seq t ->
            str env t
      in
      let s, tok = c in
      let tok = Tok.combine_toks (token env l) [ tok; token env r ] in
      G.L (G.Char ((s, tok), None)) |> G.e
  | `Field_exp (obj, dot, name) -> (
      let dot = token env dot in
      match obj with
      | Some obj ->
          let obj = map_expression env obj in
          let id = map_identifier env name in
          G.DotAccess (obj, dot, G.FN (G.Id (id, G.empty_id_info ()))) |> G.e
      (* an enum literal, [.name] *)
      | None -> G.L (G.Atom (dot, map_identifier env name)) |> G.e)
  | `Index_exp (obj, l, index, sentinel, r) -> (
      let obj = map_expression env obj in
      let l = token env l in
      let r = token env r in
      let sentinel =
        Option.map (fun (_, e) -> map_expression env e) sentinel
      in
      match index with
      | `Type_exp (`Prim_type_exp (`Range_exp (lo, _, hi))) ->
          let lo = Some (map_expression env lo) in
          let hi = Option.map (map_expression env) hi in
          G.SliceAccess (obj, (l, (lo, hi, sentinel), r)) |> G.e
      | _ -> G.ArrayAccess (obj, (l, map_expression env index, r)) |> G.e)
  | `Dere_exp (e, star) ->
      G.DeRef (token env star, map_expression env e) |> G.e
  | `Null_coer_exp (e, t) ->
      let e = map_expression env e in
      other "Unwrap" (token env t) [ G.E e ]
  | `Range_exp (lo, dots, hi) ->
      let lo = map_expression env lo in
      let hi = Option.map (map_expression env) hi in
      G.opcall (G.Range, token env dots) (lo :: Option.to_list hi)
  | `Call_exp (f, args) ->
      let f = map_expression env f in
      G.Call (f, map_arguments env args) |> G.e
  | `Id id -> id_expr (map_identifier env id)
  | `Float t ->
      let s, tok = str env t in
      G.L (G.Float (float_of_string_opt s, tok)) |> G.e
  | `Int t -> G.L (G.Int (Parsed_int.parse (str env t))) |> G.e
  | `Bool (`True t) -> G.L (G.Bool (true, token env t)) |> G.e
  | `Bool (`False t) -> G.L (G.Bool (false, token env t)) |> G.e
  | `Error_type (error, dot, name) ->
      let error = id_expr (str env error) in
      let id = map_identifier env name in
      G.DotAccess (error, token env dot, G.FN (G.Id (id, G.empty_id_info ())))
      |> G.e
  | `Anyf t
  | `Unre t ->
      id_expr (str env t)
  | `Unde t -> G.L (G.Undefined (token env t)) |> G.e
  | `Null t -> G.L (G.Null (token env t)) |> G.e
  | `Str s -> G.L (G.String (map_string env s)) |> G.e
  | `Mult_str lines ->
      G.L (G.String (map_multiline_string env lines)) |> G.e
  | `Buil_type t -> id_expr (map_builtin_type env t)
  | (`Struct_decl _ | `Opaque_decl _ | `Enum_decl _ | `Union_decl _) as c ->
      let attrs, def = map_container env None c in
      other "Container"
        (snd def.G.ckind)
        (List_.map (fun (attr : G.attribute) -> G.At attr) attrs
        @ [ G.E (G.AnonClass def |> G.e) ])
  | `Switch_exp switch -> G.e (G.StmtExpr (map_switch env switch))
  | `Error_set_decl (error, l, names, r) ->
      let names =
        match names with
        | None -> []
        | Some (first, rest, _) -> first :: List_.map snd rest
      in
      let name = function
        | `Id id -> id_expr (map_identifier env id)
        | `Ellips t -> G.Ellipsis (token env t) |> G.e
      in
      let names = (token env l, List_.map name names, token env r) in
      other "ErrorSet" (token env error)
        [ G.E (G.Container (G.Set, names) |> G.e) ]

(* [.{ ... }], and the braces of [T{ ... }] *)
and map_initializer_list (env : env) ((l, body, r) : CST.initializer_list) :
    G.expr =
  let l = token env l in
  let r = token env r in
  let values es = G.Container (G.Tuple, (l, es, r)) |> G.e in
  match body with
  | `Opt_field_init_rep_COMMA_field_init_opt_COMMA None -> values []
  (* [.{ ... }] in a pattern stands for a struct or a tuple, see
   * Generic_vs_generic. *)
  | `Opt_field_init_rep_COMMA_field_init_opt_COMMA (Some (`Ellips t, [], _)) ->
      values [ G.Ellipsis (token env t) |> G.e ]
  | `Opt_field_init_rep_COMMA_field_init_opt_COMMA (Some (first, rest, _)) ->
      let fields = first :: List_.map snd rest in
      G.Record (l, List_.map (map_field_initializer env) fields, r) |> G.e
  | `Opt_exp_rep_COMMA_exp_opt_COMMA None -> values []
  | `Opt_exp_rep_COMMA_exp_opt_COMMA (Some (first, rest, _)) ->
      let items = first :: List_.map snd rest in
      let is_field x = Option.is_some (field_of_expression x) in
      let is_field_or_ellipsis x =
        match x with
        | `Ellips _ -> true
        | _ -> is_field x
      in
      if List.exists is_field items && List.for_all is_field_or_ellipsis items
      then G.Record (l, List_.map (map_expression_field env) items, r) |> G.e
      else values (List_.map (map_expression env) items)

and map_expression_field (env : env) (x : CST.expression) : G.field =
  match (field_of_expression x, x) with
  | Some (id, value), _ ->
      let id = map_identifier env id in
      G.basic_field id (Some (map_expression env value)) None
  | None, `Ellips t -> G.field_ellipsis (token env t)
  | None, _ -> G.F (G.exprstmt (map_expression env x))

and map_field_initializer (env : env) (x : CST.field_initializer) : G.field =
  match x with
  | `DOT_id_EQ_exp (_, id, _, e) ->
      let id = map_identifier env id in
      G.basic_field id (Some (map_expression env e)) None
  | `Ellips t -> G.field_ellipsis (token env t)

and map_struct_init (env : env) (ty : CST.primary_type_expression)
    (((l, _, r) as init) : CST.initializer_list) : G.expr =
  let body = map_initializer_list env init in
  match dotted_path env ty with
  | Some path ->
      G.Constructor (GH.name_of_ids path, (token env l, [ body ], token env r))
      |> G.e
  | None ->
      other "TypedInit" (token env l)
        [ G.T (map_primary_as_type env ty); G.E body ]

and dotted_path (env : env) (x : CST.primary_type_expression) :
    G.ident list option =
  match x with
  | `Id id -> Some [ map_identifier env id ]
  | `Field_exp (Some (`Type_exp (`Prim_type_exp obj)), _, id) ->
      Option.map
        (fun path -> path @ [ map_identifier env id ])
        (dotted_path env obj)
  | _ -> None

(*****************************************************************************)
(* Types *)
(*****************************************************************************)

and map_type (env : env) (x : CST.type_expression) : G.type_ =
  match x with
  | `Prim_type_exp p -> map_primary_as_type env p
  | `Paren_exp (_, `Exp (`Type_exp t), _) -> map_type env t
  | _ -> G.TyExpr (map_type_expression env x) |> G.t

and map_type_choice (env : env) (x : CST.anon_choice_type_exp_6cc32d5) :
    G.type_ =
  match x with
  | `Type_exp t -> map_type env t
  | `If_type_exp t -> map_if_type env t
  | `Comp_type_exp t -> map_comptime_type env t

(* The element type of a slice, pointer or array *)
and map_element_type (env : env) (x : CST.anon_choice_type_exp_045aadf) :
    G.type_ =
  match x with
  | `Type_exp t -> map_type env t
  | `If_type_exp t -> map_if_type env t

and map_field_type (env : env) x : G.type_ =
  match x with
  | `Prim_type_exp p -> map_primary_as_type env p
  | `Paren_exp _ as e -> map_type env e
  | `If_type_exp t -> map_if_type env t
  | `Comp_type_exp t -> map_comptime_type env t

and map_if_type (env : env)
    ((((if_, _, cond, _, capture) : CST.if_prefix), then_, else_) :
      CST.if_type_expression) : G.type_ =
  let cond = map_expression env cond in
  let then_ = capture_patterns env capture @ [ G.T (map_type env then_) ] in
  let else_ =
    match else_ with
    | None -> []
    | Some (_, capture, ty) ->
        capture_patterns env capture @ [ G.T (map_type env ty) ]
  in
  G.OtherType (("IfType", token env if_), (G.E cond :: then_) @ else_) |> G.t

and map_comptime_type (env : env)
    ((comptime, ty) : CST.comptime_type_expression) : G.type_ =
  G.OtherType (("Comptime", token env comptime), [ G.T (map_type env ty) ])
  |> G.t

(* [align(e)], [addrspace(e)], [linksection(e)] and [callconv(e)] *)
and map_qualifier (env : env) ((keyword, _, e, r) : CST.byte_alignment) :
    G.attribute =
  G.OtherAttribute
    (str env keyword, [ G.E (map_expression env e); G.Tk (token env r) ])

and map_sentinel (env : env)
    (sentinel : (Tree_sitter_run.Token.t * CST.expression) option) :
    G.attribute list =
  match sentinel with
  | None -> []
  | Some (colon, e) ->
      [
        G.OtherAttribute
          (("sentinel", token env colon), [ G.E (map_expression env e) ]);
      ]

and map_primary_as_type (env : env) (x : CST.primary_type_expression) : G.type_
    =
  match suffix_before_prefix x with
  | `Id id ->
      G.TyN (G.Id (map_identifier env id, G.empty_id_info ())) |> G.t
  | `Buil_type t -> G.ty_builtin (map_builtin_type env t)
  | `Null_type (q, ty) ->
      let q = token env q in
      G.TyQuestion (map_type_choice env ty, q) |> G.t
  | `Anyf_type (anyframe, _, ty) ->
      G.OtherType (("anyframe", token env anyframe), [ G.T (map_type env ty) ])
      |> G.t
  | `Poin_type (star, qualifiers, ty) ->
      let attrs =
        List_.map
          (function
            | `Const t -> G.attr G.Const (token env t)
            | `Vola t -> G.attr G.Volatile (token env t)
            | `Allo t -> zig_attr (str env t)
            | `Addr_sp x -> map_qualifier env x
            | `Align_LPAR_exp_opt_COLON_exp_COLON_exp_RPAR
                (align, l, e, None, r) ->
                map_qualifier env (align, l, e, r)
            | `Align_LPAR_exp_opt_COLON_exp_COLON_exp_RPAR
                (align, _, e, Some (_, bit_offset, _, host_size), r) ->
                let es = [ e; bit_offset; host_size ] in
                G.OtherAttribute
                  ( str env align,
                    List_.map (fun e -> G.E (map_expression env e)) es
                    @ [ G.Tk (token env r) ] ))
          qualifiers
      in
      let ty = map_element_type env ty in
      let pointer, sentinel =
        match star with
        | `STAR t -> (G.TyPointer (token env t, ty), [])
        (* a pointer to an unknown number of elements *)
        | `LBRACK_STAR_opt_choice_c_RBRACK (l, _, kind, _) -> (
            let l = token env l in
            match kind with
            | Some (`C _) -> (G.OtherType (("[*c]", l), [ G.T ty ]), [])
            | Some (`COLON_exp sentinel) ->
                ( G.OtherType (("[*]", l), [ G.T ty ]),
                  map_sentinel env (Some sentinel) )
            | None -> (G.OtherType (("[*]", l), [ G.T ty ]), []))
      in
      { (G.t pointer) with G.t_attrs = sentinel @ attrs }
  | `Slice_type (l, sentinel, r, qualifiers, ty) ->
      let attrs =
        List_.map
          (function
            | `Const t -> G.attr G.Const (token env t)
            | `Vola t -> G.attr G.Volatile (token env t)
            | `Allo t -> zig_attr (str env t)
            | `Addr_sp x
            | `Byte_alig x ->
                map_qualifier env x)
          qualifiers
      in
      let l = token env l in
      let r = token env r in
      let slice = G.TyArray ((l, None, r), map_element_type env ty) |> G.t in
      { slice with G.t_attrs = map_sentinel env sentinel @ attrs }
  | `Array_type (l, size, sentinel, r, ty) ->
      let l = token env l in
      let size = map_expression env size in
      let r = token env r in
      let array = G.TyArray ((l, Some size, r), map_element_type env ty) in
      { (G.t array) with G.t_attrs = map_sentinel env sentinel }
  | `Error_union_type (error, bang, ty) ->
      let error =
        match error with
        | None -> []
        | Some error -> [ G.T (map_type env error) ]
      in
      let bang = token env bang in
      G.OtherType (("!", bang), error @ [ G.T (map_type env ty) ]) |> G.t
  | `Func_prot proto ->
      let _, _, params, ret, attrs = map_prototype env proto in
      { (G.t (G.TyFun (Tok.unbracket params, ret))) with G.t_attrs = attrs }
  | _ -> G.TyExpr (map_primary env x) |> G.t

(*****************************************************************************)
(* Statements *)
(*****************************************************************************)

(* An expression in statement position *)
and map_expression_stmt ?(sc = G.sc) (env : env) (x : CST.expression) : G.stmt
    =
  match x with
  | `Ret_exp (t, e) ->
      let t = token env t in
      G.Return (t, Option.map (map_expression env) e, sc) |> G.s
  | `Cont_exp (t, label, value) -> (
      let t = token env t in
      let label_ident =
        match label with
        | None -> G.LNone
        | Some (_, id) -> G.LId (map_identifier env id)
      in
      let jump = G.Continue (t, label_ident, sc) |> G.s in
      match value with
      | None -> jump
      | Some e ->
          other_stmt "ContinueValue" t [ G.E (map_expression env e) ] jump)
  | `Brk_exp (t, label, value) -> (
      let t = token env t in
      let label = Option.map (fun (_, id) -> map_identifier env id) label in
      match (label, Option.map (map_expression env) value) with
      | None, None -> G.Break (t, G.LNone, sc) |> G.s
      | Some label, None -> G.Break (t, G.LId label, sc) |> G.s
      | None, Some v -> G.Break (t, G.LDynamic v, sc) |> G.s
      | Some label, Some v ->
          other_stmt "BreakValue" t
            [ G.I label; G.E v ]
            (G.Break (t, G.LId label, sc) |> G.s))
  | `If_exp (prefix, then_, else_) ->
      map_if_expression_stmt env prefix then_ else_
  | `For_exp loop -> map_for_expression env loop
  | `While_exp loop -> map_while_expression env loop
  | `Blk block -> map_block env block
  | `Type_exp (`Prim_type_exp (`Switch_exp switch)) -> map_switch env switch
  | `Type_exp (`Labe_type_exp (label, block)) ->
      labeled_block env label (map_block env block)
  | _ -> G.ExprStmt (map_expression env x, sc) |> G.s

and map_block (env : env) ((l, stmts, r) : CST.block) : G.stmt =
  let l = token env l in
  let stmts = List_.map (map_statement env) stmts in
  G.Block (l, stmts, token env r) |> G.s

and labeled_block (env : env) (label : CST.block_label) (block : G.stmt) :
    G.stmt =
  let id = map_label env label in
  other_stmt "LabeledBlock" (snd id) [ G.I id ] block

and labeled_loop (env : env) (label : CST.block_label option) (loop : G.stmt) :
    G.stmt =
  match label with
  | None -> loop
  | Some label -> G.Label (map_label env label, loop) |> G.s

and map_block_expression (env : env)
    ((label, block) : CST.block_expression) : G.stmt =
  let block = map_block env block in
  match label with
  | None -> block
  | Some label -> labeled_block env label block

and map_block_expr_statement (env : env) (x : CST.block_expr_statement) :
    G.stmt =
  match x with
  | `Opt_blk_label_blk block -> map_block_expression env block
  | `Exp_stmt (e, semi) -> map_expression_stmt ~sc:(token env semi) env e

and map_statement (env : env) (x : CST.statement) : G.stmt =
  match x with
  | `Comp_stmt (t, inner) -> (
      let t = token env t in
      match inner with
      | `Blk_expr_stmt b ->
          other_stmt "comptime" t [] (map_block_expr_statement env b)
      | `Var_decl_exp_stmt v -> (
          let st = map_variable_statement env v in
          match st.G.s with
          | G.DefStmt (ent, def) ->
              let attrs = zig_attr ("comptime", t) :: ent.G.attrs in
              G.DefStmt ({ ent with G.attrs }, def) |> G.s
          | _ -> other_stmt "comptime" t [] st))
  | `Nosu_stmt (t, b) ->
      let t = token env t in
      other_stmt "nosuspend" t [] (map_block_expr_statement env b)
  | `Susp_stmt (t, b) ->
      let t = token env t in
      other_stmt "suspend" t [] (map_block_expr_statement env b)
  | `Defer_stmt (t, b) ->
      let t = token env t in
      let deferred = G.S (map_block_expr_statement env b) in
      G.OtherStmt (G.OS_Defer, [ G.Tk t; deferred ]) |> G.s
  | `Errd_stmt (t, capture, b) ->
      let t = token env t in
      let capture = capture_patterns env capture in
      other_stmt "errdefer" t capture (map_block_expr_statement env b)
  | `Exp_stmt (e, semi) -> map_expression_stmt ~sc:(token env semi) env e
  | `Var_decl_exp_stmt v -> map_variable_statement env v
  | `If_stmt (((if_, _, cond, _, capture) : CST.if_prefix), body) ->
      let if_ = token env if_ in
      let cond = map_expression env cond in
      let cond = capture_condition env cond capture in
      let then_, else_ = map_conditional_body env body in
      G.If (if_, cond, then_, else_) |> G.s
  | `For_stmt loop -> map_for_statement env loop
  | `While_stmt loop -> map_while_statement env loop
  | `Labe_stmt (label, body) -> (
      match body with
      | `Blk block -> map_block_expression env (label, block)
      | `For_stmt loop -> map_for_statement ?label env loop
      | `While_stmt loop -> map_while_statement ?label env loop)
  | `Switch_exp switch -> map_switch env switch
  | `Ellips t -> G.exprstmt (G.Ellipsis (token env t) |> G.e)

(* The body of an [if], [for] or [while] statement, and its [else] *)
and map_conditional_body (env : env) (x : CST.conditional_body) :
    G.stmt * G.stmt option =
  match x with
  | `Blk_exp_opt_else_clause (block, else_) ->
      let block = map_block_expression env block in
      (block, Option.map (map_else env) else_)
  | `Exp_choice_SEMI (e, tail) -> (
      match tail with
      | `SEMI semi -> (map_expression_stmt ~sc:(token env semi) env e, None)
      | `Else_clause else_ ->
          let body = map_expression_stmt env e in
          (body, Some (map_else env else_)))

and map_else (env : env) ((_, capture, st) : CST.else_clause) : G.stmt =
  map_statement env st |> else_with_capture env capture

and map_for (env : env) ((for_, _, inputs, _, capture) : CST.for_prefix)
    (body : G.stmt) : G.stmt =
  let tok = token env for_ in
  let input e upto =
    let e = map_expression env e in
    match upto with
    | None -> e
    | Some (dots, hi) ->
        G.opcall (G.Range, token env dots) [ e; map_expression env hi ]
  in
  let inputs =
    match inputs with
    | None -> []
    | Some (first, upto, rest, _) ->
        input first upto :: List_.map (fun (_, e, upto) -> input e upto) rest
  in
  let rec pair (captures : (Tok.t option * G.ident) list)
      (inputs : G.expr list) =
    match (captures, inputs) with
    | ((_, (_, tok)) as captured) :: captures, input :: inputs ->
        G.FE (capture_pattern captured, tok, input) :: pair captures inputs
    | _ -> []
  in
  let header =
    match (map_payload env capture, inputs) with
    | [ ((_, (_, tok)) as captured) ], [ input ] ->
        G.ForEach (capture_pattern captured, tok, input)
    | captures, inputs -> G.MultiForEach (pair captures inputs)
  in
  G.For (tok, header, body) |> G.s

and map_for_statement ?label (env : env)
    ((inline, ((for_, _, _, _, _) as prefix), body) : CST.for_statement) :
    G.stmt =
  let body, else_ = map_conditional_body env body in
  map_for env prefix body
  |> with_else (token env for_) else_
  |> labeled_loop env label |> with_inline env inline

and map_while (env : env)
    ((while_, _, cond, _, capture, continue) : CST.while_prefix)
    (body : G.stmt) : G.stmt =
  let tok = token env while_ in
  let cond = map_expression env cond in
  let cond = capture_condition env cond capture in
  let body =
    match continue with
    | None -> body
    | Some (colon, _, e, _) ->
        let colon = token env colon in
        other_stmt "WhileContinue" colon [ G.E (map_expression env e) ] body
  in
  G.While (tok, cond, body) |> G.s

and map_while_statement ?label (env : env)
    ((inline, ((while_, _, _, _, _, _) as prefix), body) :
      CST.while_statement) : G.stmt =
  let body, else_ = map_conditional_body env body in
  map_while env prefix body
  |> with_else (token env while_) else_
  |> labeled_loop env label |> with_inline env inline

and map_switch (env : env)
    ((label, switch, _, scrutinee, _, _, cases, r) : CST.switch_expression) :
    G.stmt =
  let switch = token env switch in
  let scrutinee = map_expression env scrutinee in
  let cases =
    match cases with
    | None -> []
    | Some (first, rest, _) ->
        List.concat_map (map_switch_case env) (first :: List_.map snd rest)
  in
  G.Switch (switch, Some (G.Cond scrutinee), cases)
  |> G.s
  |> ending_at (token env r)
  |> labeled_loop env label

and map_switch_case (env : env) (x : CST.switch_case) : G.case_and_body list
    =
  match x with
  | `Ellips t -> [ G.CaseEllipsis (token env t) ]
  | `Switch_case_exp_EQGT_opt_payl_choice_exp
      ((inline, values), arrow, capture, `Exp body) ->
      let arrow = token env arrow in
      let case (value : G.expr) : G.case =
        match Option.map (map_payload env) capture with
        (* The second name of a capture is the tag of the value. *)
        | Some ((star, id) :: tag) ->
            let star =
              match star with
              | None -> []
              | Some star -> [ G.At (zig_attr ("*", star)) ]
            in
            let tag =
              List_.map (fun captured -> G.P (capture_pattern captured)) tag
            in
            let value =
              G.OtherPat (("CaseValue", arrow), (G.E value :: star) @ tag)
            in
            G.Case (arrow, G.PatAs (value, (id, G.empty_id_info ())))
        | Some []
        | None ->
            G.CaseEqualExpr (arrow, value)
      in
      let value e upto =
        let e = map_expression env e in
        match upto with
        | None -> case e
        | Some (dots, hi) ->
            let hi = map_expression env hi in
            case (G.opcall (G.RangeInclusive, token env dots) [ e; hi ])
      in
      let body = map_expression_stmt env body in
      (* [inline] is written before the values of the arm, outside the range of
       * its body. *)
      let body =
        match inline with
        | None -> body
        | Some _ -> other_stmt "inline" (G.fake "inline") [] body
      in
      let else_arm (tok : Tok.t) : G.case_and_body =
        G.CasesAndBody
          ([ G.Default tok ], else_with_capture env capture body)
      in
      match values with
      | `Else t -> [ else_arm (token env t) ]
      | `Exp_opt_DOTDOTDOT_exp_rep_COMMA_exp_opt_DOTDOTDOT_exp_opt_COMMA
          (first, upto, rest, _) -> (
          let cases =
            value first upto
            :: List_.map (fun (_, e, upto) -> value e upto) rest
          in
          (* In a pattern, the grammar reads `..., else => e` as one arm
           * whose values are `...` and `else`. It means any arms, followed
           * by the `else` arm. *)
          let is_else (x : CST.expression) : Tok.t option =
            match x with
            | `Type_exp (`Prim_type_exp (`Id (`Id_ t))) -> (
                match str env t with
                | "else", tok -> Some tok
                | _ -> None)
            | _ -> None
          in
          let values = first :: List_.map (fun (_, e, _) -> e) rest in
          match List.find_map is_else values with
          | None -> [ G.CasesAndBody (cases, body) ]
          | Some tok ->
              let dots =
                List_.filter_map
                  (fun (x : CST.expression) ->
                    match x with
                    | `Ellips t -> Some (G.CaseEllipsis (token env t))
                    | _ -> None)
                  values
              in
              dots @ [ else_arm tok ])

(*****************************************************************************)
(* Declarations *)
(*****************************************************************************)

and map_variable_header (env : env)
    ((keyword, name, ty, align, address_space, section) :
      CST.variable_declaration_header) : G.entity * G.type_ option =
  let keyword =
    match keyword with
    | `Const t -> G.attr G.Const (token env t)
    | `Var t -> G.attr G.Mutable (token env t)
  in
  let name = map_identifier env name in
  let ty = Option.map (fun (_, ty) -> map_type_choice env ty) ty in
  let attrs = keyword :: map_qualifiers env [ align; address_space; section ] in
  (G.basic_entity ~attrs name, ty)

and map_qualifiers (env : env) (qualifiers : CST.byte_alignment option list) :
    G.attribute list =
  qualifiers |> List_.filter_map (Option.map (map_qualifier env))

(* [extern] and [extern "c"] *)
and map_extern (env : env) (extern : Tree_sitter_run.Token.t)
    (library : CST.string_ option) : G.attribute list =
  let library =
    match library with
    | None -> []
    | Some s ->
        let ((l, _, _) as s) = map_string env s in
        [
          G.OtherAttribute
            (("extern library", l), [ G.E (G.L (G.String s) |> G.e) ]);
        ]
  in
  G.attr G.Extern (token env extern) :: library

(* [const Name = struct { ... };] declares a class. *)
and map_definition (env : env) (ent : G.entity) (vtype : G.type_ option)
    (init : CST.expression option) (sc : G.sc) : G.stmt =
  match Option.bind init container_of_expression with
  | Some container ->
      let id =
        match ent.G.name with
        | G.EN (G.Id (id, _)) -> Some id
        | _ -> None
      in
      let attrs, def = map_container env id container in
      let attrs = ent.G.attrs @ attrs in
      G.DefStmt ({ ent with G.attrs }, G.ClassDef def) |> G.s |> ending_at sc
  | None ->
      let vinit = Option.map (map_expression env) init in
      G.DefStmt (ent, G.VarDef { G.vinit; vtype; vtok = Some sc }) |> G.s

and map_variable_declaration (env : env)
    ((pub, linkage, threadlocal, header, init, semi) :
      CST.variable_declaration) : G.stmt =
  let pub = pub_attrs env pub in
  let linkage =
    match linkage with
    | None -> []
    | Some (`Export t) -> [ zig_attr (str env t) ]
    | Some (`Extern_opt_str (t, library)) -> map_extern env t library
  in
  let threadlocal =
    match threadlocal with
    | None -> []
    | Some t -> [ zig_attr (str env t) ]
  in
  let ent, vtype = map_variable_header env header in
  let attrs = pub @ linkage @ threadlocal @ ent.G.attrs in
  map_definition env { ent with G.attrs } vtype (Option.map snd init)
    (token env semi)

(* Variable declarations and assignments, including destructuring ones *)
and map_variable_statement (env : env)
    (x : CST.variable_declaration_expression_statement) : G.stmt =
  match x with
  | `Var_decl_header_rep_COMMA_choice_var_decl_header_EQ_exp_SEMI
      (header, rest, eq, rhs, semi) -> (
      let semi = token env semi in
      match rest with
      | [] ->
          let ent, vtype = map_variable_header env header in
          map_definition env ent vtype (Some rhs) semi
      | _ ->
          let targets = `Var_decl_header header :: List_.map snd rest in
          map_destructuring env targets (token env eq) rhs semi)
  | `Exp_choice_choice_EQ_exp_SEMI (lhs, tail, semi) -> (
      let semi = token env semi in
      match tail with
      | `Choice_EQ_exp (op, rhs) ->
          let lhs = map_expression env lhs in
          let assign = map_assign env lhs op (map_expression env rhs) in
          G.ExprStmt (assign, semi) |> G.s
      | `Rep1_COMMA_choice_var_decl_header_EQ_exp (rest, eq, rhs) ->
          let targets = `Exp lhs :: List_.map snd rest in
          map_destructuring env targets (token env eq) rhs semi)

and map_destructuring (env : env)
    (targets : CST.anon_choice_var_decl_header_e93a2e4 list) (eq : Tok.t)
    (rhs : CST.expression) (semi : G.sc) : G.stmt =
  let pattern (target : CST.anon_choice_var_decl_header_e93a2e4) :
      G.pattern * G.attribute list =
    match target with
    | `Var_decl_header header ->
        let ent, ty = map_variable_header env header in
        let pat =
          match ent.G.name with
          | G.EN (G.Id (id, info)) -> G.PatId (id, info)
          | _ -> G.PatWildcard eq
        in
        let pat =
          match ty with
          | None -> pat
          | Some ty -> G.PatTyped (pat, ty)
        in
        (pat, ent.G.attrs)
    | `Exp e ->
        ( G.OtherPat (("ExprToPattern", eq), [ G.E (map_expression env e) ]),
          [] )
  in
  let declares =
    List.exists
      (function
        | `Var_decl_header _ -> true
        | `Exp _ -> false)
      targets
  in
  if declares then
    let pats, attrs = List_.split (List_.map pattern targets) in
    let name = G.EPattern (G.PatTuple (fb pats)) in
    let ent = { G.name; attrs = List.concat attrs; tparams = None } in
    let vinit = Some (map_expression env rhs) in
    G.DefStmt (ent, G.VarDef { G.vinit; vtype = None; vtok = Some semi })
    |> G.s
  else
    let lhs =
      List.concat_map
        (function
          | `Exp e -> [ map_expression env e ]
          | `Var_decl_header _ -> [])
        targets
    in
    let lhs = G.Container (G.Tuple, fb lhs) |> G.e in
    let assign = G.Assign (lhs, eq, map_expression env rhs) |> G.e in
    G.ExprStmt (assign, semi) |> G.s

and map_prototype (env : env)
    ((fn, name, parameters, align, address_space, section, callconv, ret) :
      CST.function_prototype) :
    Tok.t * G.ident option * G.parameters * G.type_ * G.attribute list =
  let fn = token env fn in
  let name = Option.map (map_identifier env) name in
  let parameters = map_parameters env parameters in
  let attrs = map_qualifiers env [ align; address_space; section; callconv ] in
  (fn, name, parameters, map_type_choice env ret, attrs)

and map_parameters (env : env) ((l, parameters, r) : CST.parameters) :
    G.parameters =
  let parameters =
    match parameters with
    | None -> []
    | Some (first, rest, _) -> first :: List_.map snd rest
  in
  let l = token env l in
  let parameters = List_.map (map_parameter env) parameters in
  (l, parameters, token env r)

and map_parameter (env : env) (x : CST.parameter) : G.parameter =
  match x with
  | `DOTDOTDOT t -> G.ParamEllipsis (token env t)
  | `Opt_choice_noalias_opt_choice_id_COLON_choice_type_exp (modifier, name, ty)
    -> (
      let pattrs =
        match modifier with
        | None -> []
        | Some (`Noalias t)
        | Some (`Comp t) ->
            [ zig_attr (str env t) ]
      in
      let name = Option.map (map_label env) name in
      let ptype = map_type_choice env ty in
      match name with
      | Some id -> G.Param (G.param_of_id ~pattrs ~ptype id)
      | None -> G.Param (G.param_of_type ~pattrs ptype))

and map_function (env : env)
    ((pub, modifier, prototype, body) : CST.function_declaration) : G.stmt =
  let pub = pub_attrs env pub in
  let modifier =
    match modifier with
    | None -> []
    | Some (`Export t) -> [ zig_attr (str env t) ]
    | Some (`Extern_opt_str (t, library)) -> map_extern env t library
    | Some (`Inline t) -> [ G.attr G.Inline (token env t) ]
    | Some (`Noin t) -> [ zig_attr (str env t) ]
  in
  let fn, name, (l, parameters, r), frettype, qualifiers =
    map_prototype env prototype
  in
  let fparams = (l, List_.map metavar_parameter parameters, r) in
  let fbody =
    match body with
    | `SEMI t -> G.FBDecl (token env t)
    | `Blk block -> G.FBStmt (map_block env block)
  in
  let def =
    {
      G.fkind = (G.Function, fn);
      fparams;
      frettype = Some frettype;
      fbody;
      fattrs = [];
    }
  in
  match name with
  | Some name ->
      let ent = G.basic_entity ~attrs:(pub @ modifier @ qualifiers) name in
      G.DefStmt (ent, G.FuncDef def) |> G.s
  | None -> G.exprstmt (G.Lambda def |> G.e)

and map_test (env : env) ((_pub, test, name, block) : CST.test_declaration) :
    G.stmt =
  let test = token env test in
  let name =
    match name with
    | None -> []
    | Some (`Str s) -> [ G.E (G.L (G.String (map_string env s)) |> G.e) ]
    | Some (`Id id) -> [ G.E (id_expr (map_identifier env id)) ]
  in
  other_stmt "test" test name (map_block env block)

(* [variants]: the container is an enum or a union, where a bare name is a
 * variant rather than a type. *)
and map_container_field (env : env) ~(variants : bool)
    ((comptime, decl, align, default) : CST.container_field) : G.stmt =
  let comptime =
    match comptime with
    | None -> []
    | Some t -> [ zig_attr (str env t) ]
  in
  let attrs = comptime @ map_qualifiers env [ align ] in
  let default = Option.map (fun (_, e) -> map_expression env e) default in
  let variant (x : CST.primary_type_expression) : G.ident option =
    match x with
    | `Id id -> Some (map_identifier env id)
    | `Buil_type t -> Some (map_builtin_type env t)
    | (`Null _ | `Unde _) as x -> Some (map_reserved env x)
    | `Bool ((`True _ | `False _) as x) -> Some (map_reserved env x)
    | _ -> None
  in
  match decl with
  | `Choice_id_COLON_choice_prim_type_exp (name, _, ty) ->
      let name =
        match name with
        | `Id id -> map_identifier env id
        | `Buil_type t -> map_builtin_type env t
        | `Choice_unde r -> map_reserved env r
      in
      let vtype = Some (map_field_type env ty) in
      let def = { G.vinit = default; vtype; vtok = None } in
      G.DefStmt (G.basic_entity ~attrs name, G.FieldDefColon def) |> G.s
  | `Choice_prim_type_exp
      ((`Prim_type_exp _ | `If_type_exp _ | `Comp_type_exp _) as ty) -> (
      let name =
        match ty with
        | `Prim_type_exp x when variants -> variant x
        | _ -> None
      in
      match name with
      | Some name ->
          let ee_args = Option.map (fun v -> fb [ G.arg v ]) default in
          let def = G.EnumEntryDef { G.ee_args; ee_body = None } in
          G.DefStmt (G.basic_entity ~attrs name, def) |> G.s
      (* a tuple field, which has no name *)
      | None ->
          let default =
            Option.to_list default |> List_.map (fun (e : G.expr) -> G.E e)
          in
          other "TupleField" (G.fake "field")
            ((G.T (map_field_type env ty)
             :: List_.map (fun (attr : G.attribute) -> G.At attr) attrs)
            @ default)
          |> G.exprstmt)

and map_container_member (env : env) ~(variants : bool) member : G.stmt =
  match member with
  | `Test_decl x -> map_test env x
  | `Comp_decl (_pub, comptime, block) ->
      let comptime = token env comptime in
      other_stmt "comptime" comptime [] (map_block env block)
  | `Var_decl x -> map_variable_declaration env x
  | `Func_decl x -> map_function env x
  | `Using_name_decl (pub, usingnamespace, e, semi) ->
      let d_attrs = pub_attrs env pub in
      let usingnamespace = str env usingnamespace in
      let d =
        G.OtherDirective (usingnamespace, [ G.E (map_expression env e) ])
      in
      G.DirectiveStmt { G.d; d_attrs } |> G.s |> ending_at (token env semi)
  | `Cont_field_COMMA (field, _) -> map_container_field env ~variants field
  | `Ellips_opt_COMMA (t, _) ->
      G.exprstmt (G.Ellipsis (token env t) |> G.e)

and map_container_members (env : env) ~(variants : bool)
    (x : CST.container_members) : G.stmt list =
  match x with
  | `Cont_field field -> [ map_container_field env ~variants field ]
  | `Rep1_choice_test_decl_opt_cont_field (members, last) ->
      let members = List_.map (map_container_member env ~variants) members in
      let last =
        List_.map
          (map_container_field env ~variants)
          (Option.to_list last)
      in
      members @ last

and map_container (env : env) (id : G.ident option) (x : container) :
    G.attribute list * G.class_definition =
  let parenthesized = Option.map (fun (_, e, _) -> e) in
  let modifier, keyword, tagged, tag, l, members, r =
    match x with
    | `Struct_decl (m, keyword, tag, l, members, r)
    | `Enum_decl (m, keyword, tag, l, members, r) ->
        (m, keyword, [], parenthesized tag, l, members, r)
    | `Opaque_decl (m, keyword, l, members, r) ->
        (m, keyword, [], None, l, members, r)
    | `Union_decl (m, keyword, tag, l, members, r) ->
        let tagged, tag =
          match tag with
          | None -> ([], None)
          | Some (_, `Exp e, _) -> ([], Some e)
          (* [union(enum)] and [union(enum(T))] *)
          | Some (_, `Enum_opt_LPAR_exp_RPAR (enum, tag), _) ->
              ([ zig_attr (str env enum) ], parenthesized tag)
        in
        (m, keyword, tagged, tag, l, members, r)
  in
  let modifier =
    match modifier with
    | None -> []
    | Some (`Extern t)
    | Some (`Packed t) ->
        [ zig_attr (str env t) ]
  in
  let ((_, keyword_tok) as keyword) = str env keyword in
  let variants, kind_attrs =
    match x with
    | `Enum_decl _ -> (true, [ G.attr G.EnumClass keyword_tok ])
    | `Union_decl _ -> (true, [])
    | `Struct_decl _
    | `Opaque_decl _ ->
        (false, [])
  in
  let cextends =
    match tag with
    | None -> []
    | Some tag ->
        [ (G.TyExpr (map_expression env tag) |> G.t, None) ]
  in
  let l = token env l in
  let fields =
    (match members with
    | None -> []
    | Some members -> map_container_members env ~variants members)
    |> with_receivers id
    |> List_.map (fun st -> G.F st)
  in
  let def =
    {
      G.ckind = (G.Class, keyword_tok);
      cextends;
      cimplements = [];
      cmixins = [];
      cparams = fb [];
      cbody = (l, fields, token env r);
    }
  in
  (kind_attrs @ (zig_attr keyword :: tagged) @ modifier, def)

(*****************************************************************************)
(* Entry points *)
(*****************************************************************************)

let map_top_level (env : env) (x : CST.container_members option) : G.stmt list =
  match x with
  | None -> []
  | Some members ->
      map_container_members env ~variants:false members |> with_receivers None

let map_pattern (env : env) (x : CST.source_file) : G.any =
  let any_of_stmts = function
    | [ st ] -> G.S st
    | stmts -> G.Ss stmts
  in
  match x with
  | `Semg_exp (_, e) -> (
      let e = map_expression env e in
      match e.G.e with
      | G.StmtExpr st -> G.S st
      | _ -> G.E e)
  | `Semg_stmt (_, stmts) ->
      any_of_stmts (List_.map (map_statement env) stmts)
  | `Opt_cont_members members -> any_of_stmts (map_top_level env members)

(* Code such as [foo($X)] also parses as a whole file, as a field of the
 * struct that a file is. So a pattern is read as a file only when all of it
 * is declarations. *)
let is_declarations (x : CST.source_file) : bool =
  match x with
  | `Opt_cont_members
      (Some (`Rep1_choice_test_decl_opt_cont_field (members, None))) ->
      let is_declaration = function
        | `Test_decl _
        | `Comp_decl _
        | `Var_decl _
        | `Func_decl _
        | `Using_name_decl _ ->
            true
        | `Cont_field_COMMA _
        | `Ellips_opt_COMMA _ ->
            false
      in
      let is_ellipsis = function
        | `Ellips_opt_COMMA _ -> true
        | _ -> false
      in
      List.exists is_declaration members
      && List.for_all (fun m -> is_declaration m || is_ellipsis m) members
  | _ -> false

(* Declarations first, then statements, then an expression. *)
let parse_pattern_cst (str : string) =
  let parses (res : _ Tree_sitter_run.Parsing_result.t) =
    List_.null res.errors && Option.is_some res.program
  in
  let file = Tree_sitter_zig.Parse.string str in
  if parses file && Option.fold ~none:false ~some:is_declarations file.program
  then file
  else
    let stmts = Tree_sitter_zig.Parse.string ("__SEMGREP_STATEMENT " ^ str) in
    if parses stmts then stmts
    else
      let expr =
        Tree_sitter_zig.Parse.string ("__SEMGREP_EXPRESSION " ^ str)
      in
      if parses expr then expr else file

let parse file =
  H.wrap_parser
    (fun () -> Tree_sitter_zig.Parse.file !!file)
    (fun cst _extras ->
      let env = { H.file; conv = H.line_col_to_pos file; extra = () } in
      match cst with
      | `Opt_cont_members members -> map_top_level env members
      (* only in patterns *)
      | `Semg_exp _
      | `Semg_stmt _ ->
          [])

let parse_pattern str =
  H.wrap_parser
    (fun () -> parse_pattern_cst str)
    (fun cst _extras ->
      let env =
        {
          H.file = Fpath.v "<pattern>";
          conv = H.line_col_to_pos_pattern str;
          extra = ();
        }
      in
      map_pattern env cst)
