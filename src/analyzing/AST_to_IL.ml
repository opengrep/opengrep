(* Yoann Padioleau
 *
 * Copyright (C) 2020 Semgrep Inc, 2025 Opengrep.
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
open IL
module Log = Log_analyzing.Log
module G = AST_generic
module H = AST_generic_helpers
module Shell = Shell_commands
module CLJ_ME1 = Macro_expand_clojure

[@@@warning "-40-42"]

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* AST generic to IL translation.
 *
 * todo:
 *  - a lot ...
 *)
let locate ?tok s : string =
  let opt_loc =
    try Option.map Tok.stringpos_of_tok tok with
    | Tok.NoTokenLocation _ -> None
  in
  match opt_loc with
  | Some loc -> spf "%s: %s" loc s
  | None -> s

(*****************************************************************************)
(* Types *)
(*****************************************************************************)
type stmts = stmt list

type rec_point_lvals =
  | Loop_rec_point of lval list (* loop binding lvals *)
  | Fn_rec_point of lval (* one parameter, destructured in body. *)

module SIdSet = Set.Make (G.SId)

(* The sids of the labels that start and end the statements of subshells *)
type subshell_bounds = { enters : SIdSet.t; leaves : SIdSet.t }

(* The names of the labels of a subshell, for the dumps of the IL *)
let subshell_enter_label : string = "__subshell_enter"
let subshell_leave_label : string = "__subshell_leave"
let subshell_exit_label : string = "__subshell_exit"

type shell_env = {
  (* the label at the end of the subshell being lowered, which `return` and
     `exit` jump to, so that the assignments of the subshell are restored *)
  subshell_exit : label option;
  (* the labels that start and end the statements of the subshells lowered
     so far, which [subshell_copies] of an enclosing subshell skips; one per
     lowering, shared by its environments *)
  subshell_bounds : subshell_bounds ref;
  (* the standard input of the commands being lowered, with the token of the
     operator that connects it: the output of the previous stage of a
     pipeline, or the value of a here-string or of a here-document. None
     when it is unknown, as outside a pipeline or for a file. *)
  stdin : (Tok.t * exp) option;
  (* the variable that collects the standard output of the commands being
     lowered, the output of a stage of a pipeline or of a command
     substitution; None when nothing reads it *)
  stdout : lval option;
}

type env = {
  lang : Lang.t;
  (* The real file of the program being lowered.  Every synthetic-temp sid is
     stamped with this file (via [G.SId.of_index]) so temps stay scoped to
     this file and never carry an empty/fake path. *)
  file : string;
  (* Per-file counter for synthetic IL temporaries.  Distinct temps draw
     distinct indices, so they get distinct sids even when they have no
     real source position to identify them.  Atomic (one per lowering
     invocation), not a global counter and not a plain ref. *)
  idx_counter : int Atomic.t;
  (* When entering a loop, we create two labels, one to jump to if a Continue stmt is found
     and another to jump to if a Break stmt is found. Since PHP supports breaking an arbitrary
     number of loops up, we keep a stack of break labels instead of just one
  *)
  break_labels : label list;
  (* The continue labels of the enclosing loops, innermost first, for
     `continue n` *)
  cont_labels : label list;
  (* The state of the lowering of Bash and Dockerfile, in one field so that
     the copies of [env] in other languages stay small *)
  shell : shell_env;
  rec_point_label : label option;
  rec_point_lvals : rec_point_lvals option;
  inside_function : bool;
  (* Whether the pattern currently being lowered by [pattern] is a
   * destructuring *assignment target* (`(a, b.f) = e`) rather than a
   * pattern being matched against a value (e.g. a `case` label).
   *
   * It only affects [OtherPat("ExprToPattern", …)] leaves, which is
   * where an assignment target that is not a plain name shows up: with
   * the flag set they bind to the real lval, otherwise the expression is
   * merely evaluated into a throwaway tmp. Binding unconditionally would
   * be wrong for `switch (x) { case Colors.RED: }`, whose case label also
   * reaches [pattern] as an [ExprToPattern] and would then be *assigned*
   * the scrutinee.
   *
   * Only [assign] on a container LHS and the [VarDef]-with-[EPattern]
   * case of [stmt_aux] set it. The other entry points that reach
   * [pattern] ([LetPattern], `for`-loop headers, `match`/`case` and
   * `with … as` patterns) leave it unset, so a member/index target in
   * those binding contexts (e.g. Python's `for o.a, o.b in xs` or
   * `with f() as o.d`) evaluates into a throwaway tmp instead of
   * binding. That is a known gap, not a guarantee. Cleared on every
   * statement boundary by [stmt] so it cannot leak into a nested
   * function body. *)
  pattern_binds_lvals : bool;
  (* The block parameter that a 'yield' in the method being lowered calls, see
   * [function_definition]. Set for Ruby and Crystal only: there 'yield' calls
   * the block the caller passes, and its value is what the block returns. In
   * Python and JavaScript 'yield' suspends a generator, and its value is what
   * the consumer sends in, which no argument of the method says anything
   * about. *)
  yield_block : name option;
  (* The variable that collects the output of the function being lowered,
   * which the function returns, when its result is that output (see
   * [AST_generic_helpers.command_output_attribute]) *)
  command_output : lval option;
  (* The value that the Crystal implicit-object receiver ([.foo] in
   * [when .foo] or [&.foo]) refers to: the case value, or the element of a
   * tuple case value, while a [when] label is lowered, or the parameter of
   * the block that [&.foo] stands for. *)
  implicit_object : exp option;
}

let empty_env (lang : Lang.t) (file : string) : env =
  { break_labels = [];
    cont_labels = [];
    shell =
      {
        subshell_exit = None;
        subshell_bounds = ref { enters = SIdSet.empty; leaves = SIdSet.empty };
        stdin = None;
        stdout = None;
      };
    rec_point_label = None;
    rec_point_lvals = None;
    inside_function = false;
    pattern_binds_lvals = false;
    yield_block = None;
    command_output = None;
    implicit_object = None;
    file;
    idx_counter = Atomic.make 1;
    lang }

(* The environment of the body of a function or lambda: the jumps of the
   enclosing scope do not reach it. *)
let function_body_env (env : env) : env =
  {
    env with
    cont_labels = [];
    break_labels = [];
    shell =
      { env.shell with subshell_exit = None; stdin = None; stdout = None };
    rec_point_label = None;
    rec_point_lvals = None;
  }

(* Enter a destructuring-assignment context; see [pattern_binds_lvals]. *)
let assign_pattern_env (env : env) : env =
  { env with pattern_binds_lvals = true }

(*****************************************************************************)
(* Language predicates *)
(*****************************************************************************)
(* The control flow facts of the languages that the lowering follows *)

(* The key of the named argument that passes the standard input to a Bash
 * command, which is not the name of a shell variable *)
let stdin_argument : string = "<stdin>"

(* Languages whose pipelines and background commands run in subshells *)
let commands_run_in_subshells : Lang.t -> bool = function
  | Bash
  | Dockerfile ->
      true
  | _ -> false

(* Languages in which `&&` and `||` evaluate their right operand only when
 * the left one does not decide the result, also when their value is
 * discarded: in Ruby and Crystal they are control flow, and in Bash and
 * Dockerfile they are lists of commands. *)
let and_or_statements_are_lazy : Lang.t -> bool = function
  | Ruby
  | Crystal
  | Bash
  | Dockerfile ->
      true
  | _ -> false

(* Languages in which `break n` and `continue n` with an n greater than the
 * number of enclosing loops act on the outermost loop: Bash. In PHP such
 * a jump is a compile-time error. *)
let jump_level_beyond_loops_is_outermost : Lang.t -> bool = function
  | Bash
  | Dockerfile ->
      true
  | _ -> false

(* Languages whose switch runs only the body of the case that matches *)
let no_switch_fallthrough : Lang.t -> bool = function
  | Bash
  | Dockerfile
  | Go
  | Ruby
  | Crystal
  | Rust
  | Move_on_sui
  | Move_on_aptos
  | Clojure
  | Elixir
  | Kotlin
  | Python
  | Python2
  | Python3
  | Scala
  | Vb ->
      true
  | _ -> false

(* Languages in which a bare `break` inside a switch exits the enclosing
 * loop: the switch (Kotlin `when`; Rust, Move and Python `match`; Ruby,
 * Crystal and Bash `case`) is not a target of `break`. *)
let break_skips_switch : Lang.t -> bool = function
  | Bash
  | Dockerfile
  | Kotlin
  | Rust
  | Move_on_sui
  | Move_on_aptos
  | Ruby
  | Crystal
  | Python
  | Python2
  | Python3 ->
      true
  | _ -> false

(* Languages in which a `break` or `next` with no enclosing loop returns from
 * the enclosing function, which the front end produces for a block or a
 * lambda literal: Ruby and Crystal. *)
let jumps_outside_loops_return : Lang.t -> bool = function
  | Ruby
  | Crystal ->
      true
  | _ -> false

(*****************************************************************************)
(* Error management *)
(*****************************************************************************)

exception Fixme of fixme_kind * G.any

let sgrep_construct any_generic : 'a =
  raise (Fixme (Sgrep_construct, any_generic))

let todo any_generic : 'a = raise (Fixme (ToDo, any_generic))

let impossible any_generic : 'a =
  raise (Fixme (Impossible, any_generic))

let log_fixme kind gany : unit =
  let tok () = Common2.hd_opt (AST_generic_helpers.ii_of_any gany) in
  match kind with
  | ToDo ->
      Log.warn (fun m ->
          m "%s"
            (locate ?tok:(tok ())
               "Unsupported construct(s) may affect the accuracy of dataflow analyses"))
  | Sgrep_construct ->
      Log.err (fun m ->
          m "%s"
            (locate ?tok:(tok ()) "Cannot translate Opengrep construct(s) into IL"))
  | Impossible ->
      Log.err (fun m ->
          m "%s"
            (locate ?tok:(tok ()) "Impossible happened during AST-to-IL translation"))

let fixme_exp ?partial kind gany eorig : exp =
  log_fixme kind (any_of_orig eorig);
  { e = FixmeExp (kind, gany, partial); eorig }

let fixme_instr kind gany eorig : instr =
  log_fixme kind (any_of_orig eorig);
  { i = FixmeInstr (kind, gany); iorig = eorig }

let fixme_stmt kind gany : stmts =
  log_fixme kind gany;
  [ { s = FixmeStmt (kind, gany) } ]

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

let fresh_var ?(str = "_tmp") env tok : name =
  let tok =
    (* We don't want "fake" auxiliary variables to have non-fake tokens, otherwise
       we confuse ourselves! E.g. during taint-tracking we don't want to add these
       variables to the taint trace. *)
    if Tok.is_fake tok then tok else Tok.fake_tok tok str
  in
  (* The sid is a per-file-unique synthetic index, NOT derived from the
     token's position: distinct temps can share a (fake) source position,
     so position cannot identify them. *)
  let i = G.SId.temp ~file:env.file (Atomic.fetch_and_add env.idx_counter 1) in
  { ident = (str, tok); sid = i; id_info = G.empty_id_info () }

let fresh_label ?(label = "_label") env tok : label =
  let i = G.SId.temp ~file:env.file (Atomic.fetch_and_add env.idx_counter 1) in
  ((label, tok), i)

let fresh_lval ?str env tok : lval =
  let var = fresh_var ?str env tok in
  { base = Var var; rev_offset = [] }

let var_of_id_info id id_info : name =
  let sid =
    match !(id_info.G.id_resolved) with
    | Some (_resolved, sid) -> sid
    | None ->
        let id_str, id_tok = id in
        Log.debug (fun m ->
            m "%s"
              (locate ~tok:id_tok (spf "the ident '%s' is not resolved" id_str)));
        G.SId.unsafe_default
  in
  { ident = id; sid; id_info }

let var_of_name name : name =
  match name with
  | G.Id (id, id_info) -> var_of_id_info id id_info
  | G.IdQualified { G.name_last = id, _typeargsTODO; name_info = id_info; _ } ->
      var_of_id_info id id_info

let lval_of_id_info id id_info : lval =
  let var = var_of_id_info id id_info in
  { base = Var var; rev_offset = [] }

(* TODO: use also qualifiers? *)
let lval_of_id_qualified
    { G.name_last = id, _typeargsTODO; name_info = id_info; _ } : lval =
  lval_of_id_info id id_info

let lval_of_base base : lval = { base; rev_offset = [] }

(* TODO: should do first pass on body to get all labels and assign
 * a gensym to each.
 *)
let label_of_label lbl : label = (lbl, G.SId.unsafe_default)
let lookup_label lbl : label = (lbl, G.SId.unsafe_default)
let mk_e e eorig : exp = { e; eorig }
let mk_i i iorig : instr = { i; iorig }
let mk_s s : stmt = { s }

let mk_unit tok eorig : exp =
  let unit = G.Unit tok in
  mk_e (Literal unit) eorig

(* Create an auxiliary variable for an expression.
 *
 * If 'force' is 'false' and the expression itself is already a variable then
 * it will not create an auxiliary variable but just return that. *)
let aux_var ?(force = false) ?str env tok exp : stmts * name * lval =
  match exp.e with
  | Fetch ({ base = Var var; rev_offset = []; _ } as lval) when not force ->
      ([], var, lval)
  | __else__ ->
      let var = fresh_var ?str env tok in
      let lval = lval_of_base (Var var) in
      ([mk_s (Instr (mk_i (Assign (lval, exp)) NoOrig))], var, lval)

let int_literal_exp (n : int) : exp =
  mk_e (Literal (G.Int (Parsed_int.of_int n))) NoOrig

let call_instr env tok eorig ~void mk_call : stmts * exp =
  if void then
    ([mk_s (Instr (mk_i (mk_call None) eorig))], mk_unit tok NoOrig)
  else
    let lval = fresh_lval env tok in
    ([mk_s (Instr (mk_i (mk_call (Some lval)) eorig))], mk_e (Fetch lval) NoOrig)

let ident_of_entity_opt ent : (G.ident * G.id_info) option =
  match ent.G.name with
  (* TODO: use name_middle? name_top? *)
  | G.EN _
  | G.EDynamic _ ->
      Option.map H.id_of_name (H.name_of_entity_name ent.G.name)
  (* Simple-binding pattern, e.g. Rust's `let foo = expr` parses as a
     [VarDef] entity with [name = EPattern (PatId ...)]. Unwrap when the
     pattern is a single named binding. *)
  | G.EPattern (G.PatId (i, pinfo)) -> Some (i, pinfo)
  (* TODO *)
  | G.EPattern _
  | G.OtherEntity _ ->
      None

let name_of_entity ent : name option =
  match ident_of_entity_opt ent with
  | Some (i, pinfo) ->
      let name = var_of_id_info i pinfo in
      Some name
  | _else_ -> None

let mk_unnamed_args (exps : IL.exp list) : exp argument list = List_.map (fun x -> Unnamed x) exps

let is_hcl lang : bool =
  match lang with
  | Lang.Terraform -> true
  | _ -> false

(* Extract the class name from a G.New type to build the constructor
   reference in the IL New instruction. Only called from class_construction,
   which only runs for G.New nodes (always constructor calls).

   The TyExpr case exists because the JS parser produces TyExpr where
   it should produce TyN.

   Previously this had a guard `when Option.is_some !(cons_id_info.id_resolved)`
   which meant it only worked when the pro engine's naming pass had run.
   In OSS mode id_resolved is never set, so the IL New always got
   constructor=None, falling through to all_args_taints (accidental leak).
   The guard was removed because G.New is always a constructor call and
   the fallback behavior is unchanged when no signature is found. *)
let mk_class_constructor_name (ty : G.type_) cons_id_info : G.name option =
  match ty with
  | { t = TyN (G.Id (id, _)); _ }
  | { t = TyExpr { e = G.N (G.Id (id, _)); _ }; _ } ->
      Some (G.Id (id, cons_id_info))
  | __else__ -> None


let def_expr_evaluates_to_value (lang : Lang.t) : bool =
  match lang with
  | Elixir (* | Clojure *) -> true
  | _else_ -> false

let is_constructor env ret_ty id_info : bool =
  match id_info.G.id_resolved.contents with
  | Some (G.GlobalName (ls, _), _) -> (
      (env.lang =*= Lang.Python || env.lang =*= Lang.Ruby)
      && List.length ls >= 3 (* Module + Class + __init__/initialize *)
      && (match env.lang, List_.last_opt ls with
         | Lang.Python, Some "__init__" -> true
         | Lang.Ruby, Some "initialize" -> true
         | _ -> false)
      &&
      match ret_ty with
      (* It would be nice if we can check that this type actually
         corresponds to a class, but I am uncertain if this is
         possible. Instead we just check if it is a nominal typed.
         TODO could we somehow guarentee this type is a class? *)
      | { G.t = G.TyN _; _ } -> true
      | _ -> false)
  | _ -> false

(*****************************************************************************)
(* Implicit-return helper *)
(*****************************************************************************)

(* Clojure wraps function bodies and macro-expanded forms such as [->>] in
 * [OtherExpr("ExprBlock", ...)] / [OtherExpr("->>", ...)] wrappers whose last
 * sub-expression carries the value. [mark_first_instr_ancestor] sets
 * [is_implicit_return] on the inner value-producing G.expr (e.g. the Call), but
 * the lowering sites check the flag on the outer ExprStmt's eorig, which is
 * the wrapper, not the inner expression. This helper treats a wrapper as
 * implicitly-returned when its last sub-expression is.
 *
 * Likewise for a conditional expression, 'c ? e1 : e2': the flag is set on
 * the two branches, which are what the last instructions compute. *)
let rec effective_implicit_return env (eorig : G.expr) : bool =
  if eorig.is_implicit_return then true
  else
    match eorig.e with
    | G.Conditional (_, e1, e2) ->
        effective_implicit_return env e1 && effective_implicit_return env e2
    | G.OtherExpr ((kind, _), exprs)
      when env.lang =*= Lang.Clojure
           && CLJ_ME1.expands_as_block kind -> (
        match List.rev exprs with
        | G.E { is_implicit_return = true; _ } :: _ -> true
        | _ -> false)
    | _ -> false

(*****************************************************************************)
(* Pattern helpers *)
(*****************************************************************************)

(* A compound pattern binding one or more variables out of a value, as in a
 * destructuring declaration: Solidity's `(uint256 a, uint256 b) = f()`,
 * Rust's `let (a, b) = f()` / `let P { x, y } = f()` / `let Some(x) = f()`,
 * Scala's `val (a, b) = f()`, Kotlin's `val (a, b) = f()`, or a C++
 * structured binding `auto [a, b] = f()`.
 *
 * coupling: the C++ structured binding arrives wrapped in a [PatTyped],
 * see cpp_to_generic.ml and its [EPattern] entity.
 *
 * [lval_of_ent] can only turn a bare [PatId] into an lval, so these have to
 * be lowered via [pattern_assign_statements] instead. A plain [PatId] is a
 * single binding and keeps its existing lowering. (A top-level
 * [PatTyped (PatId …)] entity would fall through to [lval_of_ent]'s
 * throwaway tmp, but no frontend emits one: single typed bindings arrive
 * as [EN] entities, and the frontends that use [EPattern] always wrap a
 * tuple.)
 *
 * coupling: every constructor listed here must be handled by [pattern],
 * which is what [pattern_assign_statements] dispatches to. *)
let rec is_destructuring_pattern (p : G.pattern) : bool =
  match p with
  | G.PatTuple _
  | G.PatList _
  | G.PatRecord _
  (* [pattern] rewrites a constructor pattern into a tuple (or a map
   * destructure for an Elixir struct pattern), so `let Some(x) = f()`
   * binds `x` just like `let (x) = f()` would. *)
  | G.PatConstructor _ ->
      true
  | G.PatTyped (p1, _) -> is_destructuring_pattern p1
  (* `let x @ p = f()`: [pattern] binds both the alias and the inner
   * pattern's variables, whatever shape [p] has: even a plain
   * `let a @ b` binds two variables, which [lval_of_ent] cannot do. *)
  | G.PatAs _ -> true
  | _ -> false

(* The operator that tests a case against the scrutinee. A Ruby or
 * Crystal `case` tests with case equality, `value === scrutinee`, which
 * their front ends write as [PhysEq] and whose result depends on the class
 * of the value (a Regexp matches, a Range includes, a class tests
 * membership); other languages test value equality. *)
let case_test_operator (lang : Lang.t) : G.operator =
  match lang with
  | Lang.Ruby
  | Lang.Crystal ->
      G.PhysEq
  | _ -> G.Eq

(* The index of an element access. The Ruby front end gives the arguments of
 * `a[i]` as an array, since `[]` takes several (`a[start, length]`); with one
 * argument the index is that argument. *)
let index_of_element_access (lang : Lang.t) (index : G.expr) : G.expr =
  match (lang, index.G.e) with
  | Lang.Ruby, G.Container (G.Array, (_, [ argument ], _)) -> argument
  | _ -> index

(* The test of a case value against the scrutinee; the value is the receiver
 * of Ruby's and Crystal's `===`. *)
let case_value_test (lang : Lang.t) (tok : Tok.t) ~(eorig : orig)
    (scrutinee : exp) (value : exp) : exp =
  let op = case_test_operator lang in
  let args =
    match op with
    | G.PhysEq -> [ value; scrutinee ]
    | _ -> [ scrutinee; value ]
  in
  mk_e (Operator ((op, tok), mk_unnamed_args args)) eorig

(* The comparison of a test pattern whose scrutinee is implicit: a C#
 * relational pattern (`< 5`) or a Kotlin range test (`in r`). The front end
 * records the operator as the tag of an [OtherPat] holding the rhs. *)
let relational_pattern_operator (tag : string) : G.operator option =
  match tag with
  | "<" -> Some G.Lt
  | "<=" -> Some G.LtE
  | ">" -> Some G.Gt
  | ">=" -> Some G.GtE
  | "in" -> Some G.In
  | "!in" -> Some G.NotIn
  | _ -> None

(* Whether [pat] binds a variable. An argument of an [OtherPat] other than an
 * expression or a pattern is taken to bind one. *)
let rec pattern_binds (pat : G.pattern) : bool =
  match pat with
  | G.PatId (_, id_info) -> not (IdFlags.is_path_pattern !(id_info.G.id_flags))
  | G.PatAs _ -> true
  | G.PatLiteral _
  | G.PatWildcard _
  | G.PatType _
  | G.PatEllipsis _ ->
      false
  | G.PatConstructor (_, pats)
  | G.PatTuple (_, pats, _)
  | G.PatList (_, pats, _) ->
      List.exists pattern_binds pats
  | G.PatRecord (_, fields, _) ->
      List.exists (fun ((_ : G.dotted_ident), (p : G.pattern)) -> pattern_binds p) fields
  | G.PatKeyVal (p1, p2)
  | G.PatDisj (p1, p2)
  | G.DisjPat (p1, p2) ->
      pattern_binds p1 || pattern_binds p2
  | G.PatTyped (p, _)
  | G.PatWhen (p, _) ->
      pattern_binds p
  | G.OtherPat (_, anys) ->
      List.exists
        (function
          | G.P p -> pattern_binds p
          | G.E _ -> false
          | _ -> true)
        anys

(* Whether a record is a list of fields that each set a value: none is an
 * assertion or a Jsonnet [f+: v], which adds to the field of the record it
 * extends. *)
let record_sets_fields_only (e : G.expr) : bool =
  match e.G.e with
  | G.Record (_, fields, _) ->
      List.for_all
        (fun (field : G.field) ->
          match field with
          | G.F { G.s = G.DefStmt (({ G.attrs; _ } : G.entity), _); _ } ->
              not
                (List.exists
                   (fun (attr : G.attribute) ->
                     match attr with
                     | G.OtherAttribute ((tag, _), _) ->
                         String.equal tag G.plus_field_tag
                     | G.KeywordAttr _
                     | G.NamedAttr _ ->
                         false)
                   attrs)
          | G.F _ -> false)
        fields
  | _ -> false

(* A field offset, as an IL name with empty id_info and the default sid:
 * the shape of a caller-side field access on an unresolved id_info and of a
 * record-literal field key. *)
let dot_offset (ident : G.ident) : offset =
  {
    o = Dot { ident; sid = G.SId.unsafe_default; id_info = G.empty_id_info () };
    oorig = NoOrig;
  }

(* The offset of a record field: its last segment, the qualifier dropped
 * (e.g. [M.field] in OCaml). *)
let record_field_offset (tok : Tok.t) (dot_ident : G.dotted_ident) : offset =
  match List.rev dot_ident with
  | last :: _ -> dot_offset last
  | [] -> dot_offset ("", tok)

(* Build a field [Dot] offset from a map-pair key pattern. Returns [None]
 * for opaque keys: callers fall back to binding the value without a key
 * projection, losing field-sensitivity for that leaf.
 *
 * The [OtherPat((":"|"::"), …)] branches below recognise the Clojure
 * parser's encoding of atom keys; no other parser emits that tag.
 * Clojure distinguishes [:body] (plain keyword) from [::body]
 * (auto-resolved namespaced keyword): they denote different runtime
 * atoms and must produce different offsets. [G.Atom] cannot currently
 * carry that distinction, so we reconstruct the surface form
 * [":body"] / [":body"] from the tag prefix. If [G.Atom] is later
 * extended with a "kind" field, this handling can collapse into the
 * [PatLiteral (G.Atom …)] branch, option (3) in the design
 * discussion. *)
let key_offset_of_pattern (key_pat : G.pattern) : offset option =
  let stripped (s, tok) = (String_.strip_wrapping_char ':' s, tok) in
  match key_pat with
  | G.PatId (id, _) -> Some (dot_offset (stripped id))
  | G.PatLiteral (G.String (_, id, _)) -> Some (dot_offset (stripped id))
  | G.PatLiteral (G.Atom (_, id)) -> Some (dot_offset (stripped id))
  | G.OtherPat ((((":" | "::") as prefix), _), [ G.Name (G.Id (id, _)) ]) ->
      let s, tok = id in
      Some (dot_offset (prefix ^ String_.strip_wrapping_char ':' s, tok))
  | G.OtherPat
      ( (((":" | "::") as prefix), _),
        [ G.Name (G.IdQualified { name_last = (id, _); _ }) ] ) ->
      let s, tok = id in
      Some (dot_offset (prefix ^ String_.strip_wrapping_char ':' s, tok))
  | _ -> None

(* The key of a map-pattern entry as an expression, when it is a value. *)
let key_expr_of_pattern (key_pat : G.pattern) : G.expr option =
  match key_pat with
  | G.PatLiteral lit -> Some (G.L lit |> G.e)
  | G.OtherPat (("ExprToPattern", _), [ G.E e ]) -> Some e
  | _ -> None

(* The operand of a type test ([Is], [NotIs]) whose type is a name: the last
   segment of the name, as a string literal. *)
let type_name_lit (tok : Tok.t) (name : G.name) : exp =
  let s =
    match name with
    | G.Id ((s, _), _) -> s
    | G.IdQualified { name_last = (s, _), _; _ } -> s
  in
  mk_e (Literal (G.String (tok, (s, tok), tok))) NoOrig

(*****************************************************************************)
(* lvalue *)
(*****************************************************************************)

(* Hack keeps the member [m] of [e->m] as an expression, as it keeps a member
   held in a variable ([e->$m]); a Hack variable begins with [$], so an
   identifier that does not is the member itself. *)
let member_of_dynamic_field (lang : Lang.t) (member : G.expr) :
    (G.ident * G.id_info) option =
  match (lang, member.G.e) with
  | Lang.Hack, G.N (G.Id (((name : string), _) as id, id_info))
    when not (String.starts_with ~prefix:"$" name) ->
      Some (id, id_info)
  | _ -> None

let rec lval env eorig : stmts * lval =
  match eorig.G.e with
  | G.N n -> ([], name env n)
  | G.IdSpecial (G.This, tok) -> ([], lval_of_base (VarSpecial (This, tok)))
  | G.DotAccess (e1orig, tok, field) ->
      let ss_off, offset' =
        match field with
        | G.FN (G.Id (id, idinfo)) -> ([], Dot (var_of_id_info id idinfo))
        | G.FN name ->
            let ss, attr = expr env (G.N name |> G.e) in
            (ss, Index attr)
        | G.FDynamic e2orig -> (
            match member_of_dynamic_field env.lang e2orig with
            | Some (id, idinfo) -> ([], Dot (var_of_id_info id idinfo))
            | None ->
                let ss, attr = expr env e2orig in
                (ss, Index attr))
      in
      let offset' = { o = offset'; oorig = SameAs eorig } in
      let ss_lv, lv1 = nested_lval env tok e1orig in
      (ss_lv @ ss_off, { lv1 with rev_offset = offset' :: lv1.rev_offset })
  | G.ArrayAccess (e1orig, (_, e2orig, _)) ->
      let tok = G.fake "[]" in
      let ss_lv, lv1 = nested_lval env tok e1orig in
      let ss_e2, e2 = expr env (index_of_element_access env.lang e2orig) in
      let offset' = { o = Index e2; oorig = SameAs eorig } in
      (ss_lv @ ss_e2, { lv1 with rev_offset = offset' :: lv1.rev_offset })
  (* PHP's array-append shorthand '$x[] = e', treated as an assignment to the
   * element after the last of $x so that dataflow reaches $x itself. *)
  | G.OtherExpr (("ArrayAppend", tok), [ G.E e1orig ])
    when env.lang =*= Lang.Php ->
      let ss_lv, lv1 = nested_lval env tok e1orig in
      let offset' = { o = Append; oorig = SameAs eorig } in
      (ss_lv, { lv1 with rev_offset = offset' :: lv1.rev_offset })
  | G.DeRef (_, e1orig) ->
      let ss, e1 = expr env e1orig in
      (ss, lval_of_base (Mem e1))
  | _ -> ([], todo (G.E eorig))

and nested_lval env tok e_gen : stmts * lval =
  match expr env e_gen with
  | ss, { e = Fetch lval; _ } -> (ss, lval)
  | ss, rhs ->
      let fresh = fresh_lval env tok in
      let instr = mk_s (Instr (mk_i (Assign (fresh, rhs)) (related_exp e_gen))) in
      (ss @ [instr], fresh)

and name env : G.name -> lval = function
  | G.Id (("_", tok), _) ->
      (* wildcard *)
      fresh_lval env tok
  | G.Id (id, id_info) ->
      let lval = lval_of_id_info id id_info in
      lval
  | G.IdQualified qualified_info ->
      let lval = lval_of_id_qualified qualified_info in
      lval

(*****************************************************************************)
(* Pattern *)
(*****************************************************************************)

(* TODO: This code is very similar to that of `assign`. Actually, we should not
 * be dealing with patterns in the LHS of `Assign`, those are supposed to be
 * `LetPattern`s. *)
(* TODO: PatDisj, but it's abused in a lot of places so it's not clear.
 * Normally, assuming that both patterns have the same identifiers, one
 * could just recurse on one of them and ignore the other. *)
and pattern env pat : stmts * lval * stmts =
  match pat with
  | G.PatWildcard tok
  | G.OtherPat (("PatternHole", tok), []) ->
      let lval = fresh_lval env tok in
      ([], lval, [])
  | G.PatLiteral _ ->
      let lval = fresh_lval env (Tok.unsafe_fake_tok "_patlit") in
      ([], lval, [])
  (* Tests that bind nothing: a type test, a negated pattern, a relational
   * or range test, a Rust constant or unit struct ([IdFlags.is_path_pattern]).
   * Their operands are evaluated by the test itself ([pattern_match_cond]),
   * not again here. *)
  | G.PatType _ ->
      let lval = fresh_lval env (Tok.unsafe_fake_tok "_pattype") in
      ([], lval, [])
  (* A Scala `given T` pattern binds an anonymous given instance, which no
   * code refers to by name. *)
  | G.OtherPat (("given", tok), [ G.T _ ]) ->
      let lval = fresh_lval env tok in
      ([], lval, [])
  | G.OtherPat (("NotPattern", tok), [ G.P _ ]) ->
      let lval = fresh_lval env tok in
      ([], lval, [])
  | G.OtherPat ((tag, tok), [ G.E _ ])
    when Option.is_some (relational_pattern_operator tag) ->
      let lval = fresh_lval env tok in
      ([], lval, [])
  | G.PatId ((_, tok), id_info) when IdFlags.is_path_pattern !(id_info.G.id_flags)
    ->
      let lval = fresh_lval env tok in
      ([], lval, [])
  | G.PatId (id, id_info) ->
      let lval = lval_of_id_info id id_info in
      ([], lval, [])
  | G.PatAs (pat_inner, (id, id_info)) ->
    let tok = snd id in
    (* Create tmp to hold the whole matched value *)
    let tmp = fresh_var env tok in
    let tmp_lval = lval_of_base (Var tmp) in
    (* Alias lval for 'id' *)
    let alias_lval = lval_of_id_info id id_info in
    let tmp_fetch_e = mk_e (Fetch tmp_lval) (Related (G.P pat_inner)) in
    let alias_assign_stmt =
      mk_s (Instr (mk_i (Assign (alias_lval, tmp_fetch_e)) (related_tok tok)))
    in
    let inner_ss =
      pattern_assign_statements
        env ~eorig:(Related (G.P pat_inner)) tmp_fetch_e pat_inner
    in
    (* NOTE: Order of statements determines scope in cases like: `[x; y] as x`
     * here we will see the whole value as `x`. Not important. *)
    ([], tmp_lval, inner_ss @ [ alias_assign_stmt ])
  | G.PatList (_tok1, pats, tok2)
  | G.PatTuple (_tok1, pats, tok2) ->
      let tmp = fresh_var env tok2 in
      let tmp_lval = lval_of_base (Var tmp) in
      let ss =
        if H.is_map_pair_list pats then
          (* Map/dict destructure: every element is a [PatKeyVal] (possibly
           * tagged). Each binding fetches [tmp.key], not [tmp[i]]. *)
          List.concat_map (map_pair_assign_stmts env tmp) pats
        else
          (* Positional list/tuple destructure with optional trailing
           * rest. Each non-rest slot lowers as [pat_i = tmp[i]]. A
           * trailing [PatConstructor("&", [rest_pat])] (Clojure
           * variadic rest binding) lowers as [rest_pat = tmp[Slice k]],
           * a view of [tmp] from index [k] onwards. The slice offset
           * carries through to the engine's shape inference: a sink on
           * [rest_pat] reads positions [k..] only, leaving [tmp[0..k-1]]
           * (the head bindings) outside its scope. *)
          let lower_slot pat_i i =
            let eorig = Related (G.P pat_i) in
            let index_i = Literal (G.Int (Parsed_int.of_int i)) in
            let offset_i =
              { o = Index { e = index_i; eorig }; oorig = NoOrig }
            in
            let lval_i = { base = Var tmp; rev_offset = [ offset_i ] } in
            pattern_assign_statements env
              (mk_e (Fetch lval_i) eorig)
              ~eorig pat_i
          in
          let lower_rest rest_pat lo =
            let eorig = Related (G.P rest_pat) in
            let offset = { o = Slice lo; oorig = NoOrig } in
            let lval = { base = Var tmp; rev_offset = [ offset ] } in
            pattern_assign_statements env
              (mk_e (Fetch lval) eorig)
              ~eorig rest_pat
          in
          let rec split_trailing_rest acc i = function
            | [] -> (List.rev acc, None, [])
            (* Clojure variadic rest: [a b & r] →
             *   PatList [a; b; PatConstructor("&", [r])]
             * The "&" wrapper has a single argument (the rest binding);
             * the rest covers positions [i..] of the scrutinee. Only
             * Clojure assigns this meaning to "&" inside a PatList. *)
            | [ G.PatConstructor (G.Id (("&", _), _), [ rest_pat ]) ]
              when env.lang =*= Lang.Clojure ->
                (List.rev acc, Some (rest_pat, i), [])
            (* Elixir cons pattern: [a, b | t] →
             *   PatList [a; PatConstructor("|", [b; t])]
             *  and [h | t] →
             *   PatList [PatConstructor("|", [h; t])]
             * The trailing "|" wrapper carries one final fixed slot
             * ([last_fixed] at position [i]) plus the tail ([tail_pat]
             * covering positions [i+1..]). Only Elixir uses "|" as the
             * cons-pattern marker inside a PatList. *)
            | [
             G.PatConstructor
               (G.Id (("|", _), _), [ last_fixed; tail_pat ]);
            ]
              when env.lang =*= Lang.Elixir ->
                (List.rev ((last_fixed, i) :: acc), Some (tail_pat, i + 1), [])
            (* JS/TS rest binding: [a, b, ...rest] → trailing
             * PatConstructor("...", [rest_pat]); rest covers [i..]. Every
             * front end emits this form for a rest only: a spread in a
             * destructure ([H.expr_to_pattern]), a Dart rest element, the
             * positional parameters of a Bash function after a shift
             * ([Bash_to_generic]). *)
            | [ G.PatConstructor (G.Id (("...", _), _), [ rest_pat ]) ] ->
                (List.rev acc, Some (rest_pat, i), [])
            (* Scala sequence wildcard: [rest*] and [rest @ _*] as the
             * last argument pattern -> trailing
             * PatAs(OtherPat("PatUnderscoreStar", ...), rest); rest covers
             * [i..]. A bare sequence wildcard binds nothing. *)
            | [
             G.PatAs
               (G.OtherPat (("PatUnderscoreStar", _), _), (id, id_info));
            ] ->
                (List.rev acc, Some (G.PatId (id, id_info), i), [])
            | [ G.OtherPat (("PatUnderscoreStar", _), _) ] ->
                (List.rev acc, None, [])
            (* Rust rest marker: [a, .., z] / (a, .., z) / P(m, ..). It
             * skips any number of elements and binds nothing itself.
             * Slots before it are exact. Slots after it are end-relative,
             * which this front-indexed lowering cannot express: each is
             * returned with the tail's start index and bound as a view of
             * [tmp[i..]] below: a may-over-approximation (the union of
             * every slot the element could be), not a wrong slot and not
             * a silent drop. *)
            | G.OtherPat (("..", _), []) :: tail_pats
              when env.lang =*= Lang.Rust ->
                (List.rev acc, None, List_.map (fun p -> (p, i)) tail_pats)
            (* Dart rest element, anywhere in the list: [a, ...r, z] →
             * PatConstructor("...", [r]), [a, ..., z] → PatConstructor
             * ("...", []). [r] covers [i..]; elements after the rest are
             * end-relative and, as for Rust above, bound to that view. *)
            | G.PatConstructor (G.Id (("...", _), _), rest) :: tail_pats
              when Lang.equal env.lang Lang.Dart ->
                let opt_rest =
                  match rest with
                  | [ rest_pat ] -> Some (rest_pat, i)
                  | _ -> None
                in
                (List.rev acc, opt_rest, List_.map (fun p -> (p, i)) tail_pats)
            | p :: rest -> split_trailing_rest ((p, i) :: acc) (i + 1) rest
          in
          let fixed, opt_rest, unbindable = split_trailing_rest [] 0 pats in
          let fixed_ss =
            List.concat_map (fun (p, i) -> lower_slot p i) fixed
          in
          let rest_ss =
            match opt_rest with
            | None -> []
            | Some (rest_pat, lo) -> lower_rest rest_pat lo
          in
          let unbindable_ss =
            (* An element after a mid-pattern rest marker sits at some
             * index >= lo; bind it to the [Slice lo] view of the
             * scrutinee, whose taint read is the union of those slots.
             * Exact binding ("k-th from the end") would need an
             * end-relative offset kind in [IL.offset]/[Taint.offset],
             * plus arity tracking in [Obj] shapes to resolve it soundly:
             * a sparse shape built by writes does not record its length.
             * For Rust, when the scrutinee is a syntactic literal the
             * marker never reaches here: [expand_rest_marker_by_arity] has
             * already rewritten it into exact wildcard slots. *)
            List.concat_map (fun (p, lo) -> lower_rest p lo) unbindable
          in
          fixed_ss @ rest_ss @ unbindable_ss
      in
      ([], tmp_lval, ss)
  | G.PatTyped (pat1, ty) ->
      let pre_ss, _ = type_ env ty in
      let inner_pre_ss, lval, post_ss = pattern env pat1 in
      (pre_ss @ inner_pre_ss, lval, post_ss)
  | G.PatConstructor (name, pats) when H.is_map_pair_list pats ->
      (* Elixir struct pattern [%S{a: x}]: the constructor wraps the
       * key-value pairs over the incoming map, so it is lowered as a map
       * pattern, not as a tuple. *)
      let (_s, tok), _id_info = H.id_of_name name in
      pattern env (G.PatList (G.fake "[", pats, tok))
  (* A Python class pattern [C(p, k=q)] (PEP 634): [q] is bound to the
   * attribute [k] of the value, and [p] to the attribute that
   * `__match_args__` gives for its position. That attribute is not known
   * here: it is read as a field that no code writes, which has the taint of
   * the value as a whole. *)
  | G.PatConstructor (name, pats) when Lang.is_python env.lang ->
      let (_s, tok), _id_info = H.id_of_name name in
      let tmp = fresh_var env tok in
      let positional_stmts (position : int) (pat : G.pattern) : stmt list =
        let eorig = Related (G.P pat) in
        let attribute =
          dot_offset (Printf.sprintf "__match_args__[%d]" position, tok)
        in
        let lval = { base = Var tmp; rev_offset = [ attribute ] } in
        pattern_assign_statements env (mk_e (Fetch lval) eorig) ~eorig pat
      in
      let _positions, ss =
        List.fold_left
          (fun ((position : int), (ss : stmt list)) (pat : G.pattern) ->
            if H.is_map_pair_pattern pat then
              (position, ss @ map_pair_assign_stmts env tmp pat)
            else (position + 1, ss @ positional_stmts position pat))
          (0, []) pats
      in
      ([], lval_of_base (Var tmp), ss)
  (* The constructor may be qualified or have generic arguments, as
   * [Message::Text(t)] and [Wrapper::<String>(w)] in Rust. *)
  | G.PatConstructor (name, pats) ->
      let (_s, tok), _id_info = H.id_of_name name in
      pattern env (G.PatTuple (G.fake "(", pats, tok))
  | G.PatKeyVal (key_pat, val_pat) ->
      (* Standalone [PatKeyVal] outside a [PatList]/[PatConstructor]
       * container. Rare; lower by projecting a fresh [tmp] by the key.
       * The common case (multiple pairs inside a [PatList]) takes the
       * map-pair branch of the [PatList] handler above. *)
      let tok =
        match key_offset_of_pattern key_pat with
        | Some { o = Dot { ident = _, t; _ }; _ } -> t
        | _ -> Tok.unsafe_fake_tok "_patkv"
      in
      let tmp = fresh_var env tok in
      let tmp_lval = lval_of_base (Var tmp) in
      let eorig = Related (G.P val_pat) in
      let ss =
        match key_offset_of_pattern key_pat with
        | Some offset_i ->
            let lval_i = { base = Var tmp; rev_offset = [ offset_i ] } in
            pattern_assign_statements env
              (mk_e (Fetch lval_i) eorig)
              ~eorig val_pat
        | None ->
            pattern_assign_statements env
              (mk_e (Fetch tmp_lval) eorig)
              ~eorig val_pat
      in
      ([], tmp_lval, ss)
  | G.PatRecord (_tok1, fields, tok2) ->
    (* Each field is (dotted_ident, pattern). The dotted_ident carries only
     * the field label (string * tok) with no id_info; we synthesise an
     * IL.name with empty id_info and the default sid. That matches the
     * shape of caller-side field access (via [var_of_id_info] on an
     * unresolved id_info) and of record-literal field keys, which also
     * land with the default sid. The inner pattern [pat_i] comes from the
     * source AST and has already been processed by Naming_AST, so its
     * bound variable's id_info (if any) is already resolved.
     *
     * For qualified field names (e.g. [M.field] in OCaml), we use the last
     * segment as the field label; the qualifier is dropped. *)
    let tmp = fresh_var env tok2 in
    let tmp_lval = lval_of_base (Var tmp) in
    let ss =
      List.concat_map
        (fun (dot_ident, pat_i) ->
          match pat_i with
          (* Rest-field marker, e.g. Rust `Q { f, .. }`: skips the
           * remaining fields and binds nothing. *)
          | G.OtherPat (("..", _), []) -> []
          | _ ->
              let eorig = Related (G.P pat_i) in
              let offset_i = record_field_offset tok2 dot_ident in
              let lval_i = { base = Var tmp; rev_offset = [ offset_i ] } in
              pattern_assign_statements env
                (mk_e (Fetch lval_i) eorig)
                ~eorig pat_i)
        fields
    in
    ([], tmp_lval, ss)
  (* A subpattern `a: p` of a C# positional pattern binds what `p` binds; the
   * identifier binds nothing. *)
  | G.OtherPat (("Subpattern", _), [ G.I _; G.P inner ]) -> pattern env inner
  (* A pattern built by [H.map_pattern] binds what its key-value entries
   * bind, and its rest entry binds the map without the keys of those
   * entries: a copy of the map in which each of them that is a constant is
   * cleared. *)
  | G.OtherPat ((("MapPattern" | "ClosedMapPattern"), _), _) -> (
      match H.map_pattern_entries pat with
      | Some (l, entries, r) ->
          let entries =
            if env.lang =*= Lang.Clojure then
              CLJ_ME1.map_binding_entries entries
            else entries
          in
          let pairs = List.filter H.is_map_pair_pattern entries in
          let pre_ss, lval, ss = pattern env (G.PatList (l, pairs, r)) in
          let rest_ss =
            entries
            |> List.concat_map (fun (entry : G.pattern) ->
                   match H.map_pattern_rest_of entry with
                   | Some rest ->
                       let eorig = Related (G.P rest) in
                       let rest_map = fresh_var env r in
                       let assign (lval : lval) (e : exp) : stmt =
                         mk_s (Instr (mk_i (Assign (lval, e)) eorig))
                       in
                       let copy =
                         assign (lval_of_base (Var rest_map))
                           (mk_e (Fetch lval) eorig)
                       in
                       let clears =
                         pairs
                         |> List.concat_map (fun (pair : G.pattern) ->
                                match map_pair_key_lval env rest_map pair with
                                (* Only a key that is a constant is cleared:
                                 * which key another expression gives is not
                                 * known here. *)
                                | Some
                                    ( key_ss,
                                      ({ rev_offset = [ key ]; _ } as key_lval),
                                      _value )
                                  when IL_helpers.offset_is_resolvable key ->
                                    key_ss
                                    @ [
                                        assign key_lval
                                          (mk_e (Literal (G.Null r)) NoOrig);
                                      ]
                                | Some _
                                | None ->
                                    [])
                       in
                       (copy :: clears)
                       @ pattern_assign_statements env ~eorig
                           (mk_e (Fetch (lval_of_base (Var rest_map))) eorig)
                           rest
                   | None -> [])
          in
          (pre_ss, lval, ss @ rest_ss)
      | None -> todo (G.P pat))
  | G.PatWhen (pat_inner, when_expr) ->
      let pre_ss, lval, pat_stmts = pattern env pat_inner in
      let guard_stmts, _e_guard = expr env when_expr in
      (* Here the guard is evaluated but not tested. The guard of a case of a
       * switch is tested in [case_tests]. *)
      (pre_ss, lval, pat_stmts @ guard_stmts)
  | G.DisjPat (pat1, _pat2) ->
    (* XXX: Assume same bound variables on lhs and rhs, as is imposed on most
     * languages. Hence we only recurse on one side. Seems good enough for now. *)
    pattern env pat1
  | G.OtherPat ((("MapPairArrow" | "MapPairKeyword"), _), [ G.P inner ])
    when env.lang =*= Lang.Elixir ->
    pattern env inner
  (* Ruby's value pattern (`expr`) and a pinned variable (`^x` in Ruby and
   * Elixir) match by value and bind nothing, even as an assignment target:
   * evaluate the expression, as for a value below, and bind a fresh tmp. *)
  | G.OtherPat ((("expr" | "PatPin"), tok), [ G.E e ]) ->
      let pre_ss, _e = expr env e in
      (pre_ss, fresh_lval env tok, [])
  | G.OtherPat (("ExprToPattern", tok), [ G.E e ]) -> (
    (* expr_to_pattern fallback: the expression couldn't be statically
     * converted to a known pattern. This is how an assignment target that
     * is not a plain name reaches here, e.g. the `arr[0]` in Solidity's
     * `(arr[0], arr[1]) = f()` or Python's `o.a, o.b = f()`.
     *
     * In a destructuring-assignment context ([env.pattern_binds_lvals])
     * and when the expression is a valid assignment target, bind to that
     * lval so the destructured value actually reaches it. Otherwise (in
     * particular for a `case` label such as `case Colors.RED:`, which is a
     * value to compare against and not a binding target) evaluate the
     * expression so side-effects and taint flow are still captured, and
     * bind a fresh tmp.
     *
     * The forms listed below are those of [lval] that can be a destructuring
     * target, which is not quite all of [lval]:
     *   - [IdSpecial (This, _)] is omitted deliberately: no language lets
     *     you assign to a bare `this`.
     *   - PHP's [OtherExpr("ArrayAppend", …)] (`$a[]`) cannot reach here at
     *     all: [H.expr_to_pattern] maps [OtherExpr (tag, [E e])] to
     *     [OtherPat (tag, …)], so `$a[]` arrives tagged "ArrayAppend", not
     *     "ExprToPattern". [pattern] has no "ArrayAppend" case either, so
     *     `list($a[], $b) = f()` lands in the catch-all [todo] arm and the
     *     `$a[]` binding is dropped as a [fixme_stmt]. *)
    let eval_into_tmp () =
      let pre_ss, _e' = expr env e in
      let tmp = fresh_lval env tok in
      (pre_ss, tmp, [])
    in
    match e.G.e with
    | (G.N _ | G.DotAccess _ | G.ArrayAccess _ | G.DeRef _)
      when env.pattern_binds_lvals -> (
        try
          let ss_lv, lval = lval env e in
          (ss_lv, lval, [])
        with
        (* [lval] could not translate the target; keep the gap visible in
         * the logs the way [assign] does, then degrade to a tmp. *)
        | Fixme (kind, any_generic) ->
            log_fixme kind any_generic;
            eval_into_tmp ())
    | _ -> eval_into_tmp ())
  | G.PatEllipsis _ -> sgrep_construct (G.P pat)
  | _ -> todo (G.P pat)

(* Lower one map-pair element of a [PatList]/[PatConstructor] destructure.
 * Unwraps the [OtherPat("MapPair*", …)] tag if present and emits
 * [binding = tmp.key]. If the key form is opaque (no literal name we
 * can turn into a [Dot] offset) or the element is not a [PatKeyVal]
 * after unwrapping, emit a [fixme_stmt] so the gap is visible in the IL
 * rather than silently dropping the binding. *)
and map_pair_assign_stmts env tmp (pat : G.pattern) : stmt list =
  match map_pair_key_lval env tmp pat with
  | Some (key_ss, lval_i, val_pat) ->
      let eorig = Related (G.P pat) in
      key_ss
      @ pattern_assign_statements env (mk_e (Fetch lval_i) eorig) ~eorig val_pat
  | None -> fixme_stmt ToDo (G.P pat)

(* The l-value of the key of a map pair in [tmp], after the statements that
 * evaluate the key, and the pattern of the value of the pair. *)
and map_pair_key_lval env (tmp : name) (pat : G.pattern) :
    (stmt list * lval * G.pattern) option =
  match H.unwrap_map_pair_pattern pat with
  | G.PatKeyVal (key_pat, val_pat) -> (
      match key_offset_of_pattern key_pat with
      | Some offset_i ->
          Some ([], { base = Var tmp; rev_offset = [ offset_i ] }, val_pat)
      | None -> (
          (* a key that is a value with no static offset (Python `1`,
             `Color.RED`): the value is [tmp[key]] *)
          match key_expr_of_pattern key_pat with
          | Some key_e ->
              let key_ss, key = expr env key_e in
              let offset_i = { o = Index key; oorig = NoOrig } in
              Some
                (key_ss, { base = Var tmp; rev_offset = [ offset_i ] }, val_pat)
          | None -> None))
  | _ -> None

and _catch_exn env exn : stmts * lval * stmts =
  match exn with
  | G.CatchPattern pat -> pattern env pat
  | G.CatchParam { pname = Some id; pinfo = id_info; _ } ->
      let lval = lval_of_id_info id id_info in
      ([], lval, [])
  | _ -> todo (G.Ce exn)

(* Rust `let [a, .., z] = <literal>`: when the scrutinee is a literal
 * container its arity is known here, so the rest marker expands into the
 * exact number of wildcard slots and every binding after it gets its true
 * index. With an RHS of unknown arity (a call, a variable) the marker
 * keeps the [Slice] tail-view lowering in [pattern], whose taint read
 * over-approximates to the union of the slots the element could be. *)
and expand_rest_marker_by_arity env (exp : exp) (pat : G.pattern) : G.pattern =
  let is_rest_marker = function
    | G.OtherPat (("..", _), []) -> true
    | _ -> false
  in
  let expand mk pats tok_l tok_r =
    match (List.partition is_rest_marker pats, exp.e) with
    | ([ G.OtherPat ((_, marker_tok), _) ], _), Composite (_, (_, es, _)) ->
        let fixed = List.length pats - 1 in
        let arity = List.length es in
        if arity >= fixed then
          let pats =
            pats
            |> List.concat_map (fun p ->
                   if is_rest_marker p then
                     List.init (arity - fixed) (fun _ ->
                         G.PatWildcard marker_tok |> G.p)
                   else [ p ])
          in
          mk (tok_l, pats, tok_r) |> G.p
        else pat
    | __else__ -> pat
  in
  if not (env.lang =*= Lang.Rust) then pat
  else
    match pat with
    | G.PatTuple (l, pats, r) -> expand (fun x -> G.PatTuple x) pats l r
    | G.PatList (l, pats, r) -> expand (fun x -> G.PatList x) pats l r
    | __else__ -> pat

(* The elements of a sequence literal, each with the sub-pattern that
 * destructures it, when the pattern has one sub-pattern per element and no
 * rest ([pm_split_rest]); with the closing token of the pattern. *)
and destructured_elements (env : env) (exp : exp) (pat : G.pattern) :
    (Tok.t * (exp * G.pattern) list) option =
  match (exp.e, pat) with
  | ( Composite ((CTuple | CArray | CList), (_, elements, _)),
      (G.PatTuple (_, pats, tok) | G.PatList (_, pats, tok)) )
    when not (H.is_map_pair_list pats) -> (
      match pm_split_rest env pats with
      | fixed, None when Int.equal (List.compare_lengths fixed elements) 0 ->
          Some (tok, List.combine elements pats)
      | _ -> None)
  | _ -> None

and pattern_assign_statements env ?(eorig = NoOrig) exp pat : stmt list =
  try
    let pat = expand_rest_marker_by_arity env exp pat in
    match destructured_elements env exp pat with
    (* Each sub-pattern is bound to its element, as [pm_slot_of] reads it for
     * the test, and the sequence is not built. Every element is copied
     * before a sub-pattern is bound: a sub-pattern may assign a variable
     * that a later element reads, as in [(a, b) = (b, a)]. *)
    | Some (tok, elements) ->
        let copies, bindings =
          elements
          |> List_.map (fun ((element : exp), (sub_pattern : G.pattern)) ->
                 let copy = fresh_lval env tok in
                 let sub_eorig = Related (G.P sub_pattern) in
                 ( mk_s (Instr (mk_i (Assign (copy, element)) eorig)),
                   pattern_assign_statements env ~eorig:sub_eorig
                     (mk_e (Fetch copy) sub_eorig)
                     sub_pattern ))
          |> List.split
        in
        copies @ List.concat bindings
    | None ->
        let pre_ss, lval, post_ss = pattern env pat in
        pre_ss @ [ mk_s (Instr (mk_i (Assign (lval, exp)) eorig)) ] @ post_ss
  with
  | Fixme (kind, any_generic) ->
      fixme_stmt kind any_generic

(* Lower `pat = e`: evaluate [e], then bind the pattern's variables. The
 * single lowering behind both [G.LetPattern] and the destructuring
 * [VarDef] case of [stmt_aux]. The caller chooses [env]: pass
 * [assign_pattern_env env] to also bind lvalue targets (member/index
 * forms) inside the pattern, see [pattern_binds_lvals]. The flag only
 * scopes over the pattern, not the right-hand side. *)
and let_pattern_stmts env ~eorig pat e : stmt list =
  let ss_e, exp = expr { env with pattern_binds_lvals = false } e in
  ss_e @ pattern_assign_statements env ~eorig exp pat

(*****************************************************************************)
(* Pattern-match cond extraction                                              *)
(*                                                                            *)
(* Boolean predicate over the scrutinee expressing whether the scrutinee      *)
(* structurally matches a [G.pattern]. Bindings introduced by the pattern     *)
(* are produced separately by [pattern_assign_statements] inside the          *)
(* matched-case body, after the cond.                                         *)
(*****************************************************************************)

(* [And] conjunction via the engine's smart constructor: absorbs
 * [Literal true], short-circuits on [Literal false], detects direct
 * complements. Naive folding leaves [X && true] in the IL, which
 * [Eval_il_partial.eval] does not fold for non-Python langs and
 * makes otherwise-decidable conds opaque at call sites. *)
and pm_conjoin _tok conds = IL_helpers.wrap_and conds

(* [scrutinee op bound] for a bound of a range pattern, a literal or a path
 * to a constant. *)
and pm_range_bound env (scrutinee : exp) (op : G.operator) (tok : Tok.t)
    (bound : G.pattern) : stmts * exp =
  let bound_expr =
    match bound with
    | G.PatConstructor (name, []) -> Some (G.N name |> G.e)
    | _ -> (
        try Some (AST_generic_helpers.pattern_to_expr bound) with
        | AST_generic_helpers.NotAnExpr -> None)
  in
  match bound_expr with
  | Some e ->
      let ss, bound_il = expr env e in
      ( ss,
        mk_e (Operator ((op, tok), [ Unnamed scrutinee; Unnamed bound_il ])) NoOrig
      )
  | None -> ([], fixme_exp ToDo (G.P bound) (related_tok tok))

(* [length(e) op n]. *)
and pm_len_cond tok e op n =
  let len = mk_e (Operator ((G.Length, tok), [ Unnamed e ])) NoOrig in
  let n_lit = int_literal_exp n in
  mk_e (Operator ((op, tok), [ Unnamed len; Unnamed n_lit ])) NoOrig

(* Split a [PatList] body into [(fixed_pat, slot_index)] prefix and an
 * optional rest-position. Mirrors the lang-specific split in [pattern]:
 * Clojure [&], Elixir [|], a trailing [...], Dart [...] (anywhere in the
 * list). *)
and pm_split_rest env pats =
  let rec go acc i = function
    | [] -> (List.rev acc, None)
    | [ G.PatConstructor (G.Id (("&", _), _), [ _rest ]) ]
      when env.lang =*= Lang.Clojure ->
        (List.rev acc, Some i)
    | [ G.PatConstructor (G.Id (("|", _), _), [ last_fixed; _tail ]) ]
      when env.lang =*= Lang.Elixir ->
        (List.rev ((last_fixed, i) :: acc), Some (i + 1))
    | [ G.PatConstructor (G.Id (("...", _), _), [ _rest ]) ] ->
        (List.rev acc, Some i)
    (* Dart rest element, with or without a pattern, anywhere in the list:
     * the slots before it are exact; those after it are end-relative and
     * stay untested. *)
    | G.PatConstructor (G.Id (("...", _), _), ([] | [ _ ])) :: _
      when Lang.equal env.lang Lang.Dart ->
        (List.rev acc, Some i)
    | p :: rest -> go ((p, i) :: acc) (i + 1) rest
  in
  go [] 0 pats

(* Per-slot access on a scrutinee. Returns [Some e] when the slot can
 * be expressed without interposing a tmp -- a Fetch extended with an
 * [Index] offset (keeps the base's param anchor), or the i-th element
 * of a statically-shaped Composite. [None] otherwise; the caller emits
 * [true] for the slot's cond, since indexing through a tmp would
 * break the anchoring chain that guards rely on. *)
and pm_slot_of scrutinee i =
  match scrutinee.e with
  | Fetch lval ->
      let off = { o = Index (int_literal_exp i); oorig = NoOrig } in
      Some
        (mk_e
           (Fetch { lval with rev_offset = off :: lval.rev_offset })
           NoOrig)
  | Composite (_, (_, xs, _)) when i < List.length xs -> Some (List.nth xs i)
  | _ -> None

(* Cond for [PatList] / [PatTuple]: length check on [scrutinee] directly
 * + per-slot recursion. No tmp is materialised between [scrutinee] and
 * the cond: the engine's guard machinery requires the cond's Fetches
 * to anchor in the enclosing function's params via [cond_param_refs]
 * (sid-aware match), and a tmp would erase that anchor. *)
and pm_lower_sequence env scrutinee ~allow_rest pats _tok =
  let op_tok = Tok.unsafe_fake_tok "patmatch" in
  let fixed, opt_rest =
    if allow_rest then pm_split_rest env pats
    else (List.mapi (fun i p -> (p, i)) pats, None)
  in
  let n = List.length fixed in
  let length_op = if Option.is_some opt_rest then G.GtE else G.Eq in
  let lc = pm_len_cond op_tok scrutinee length_op n in
  let slot_setups, slot_conds =
    fixed
    |> List.map (fun (p, i) ->
           match pm_slot_of scrutinee i with
           (* A Clojure slot is a binding form, which never fails: a short
            * vector or a missing key binds nil. *)
           | Some slot when not (env.lang =*= Lang.Clojure) ->
               pattern_match_cond env slot p
           | Some _
           | None ->
               ( [],
                 mk_e
                   (Literal (G.Bool (true, op_tok)))
                   (related_tok op_tok) ))
    |> List.split
  in
  (List.concat slot_setups, pm_conjoin op_tok (lc :: slot_conds))

and pm_entry_of scrutinee (key : exp option) (off : offset option) =
  let text_of_key (e : exp) =
    match e.e with
    | Literal (G.String (_, (s, _), _))
    | Literal (G.Atom (_, (s, _))) ->
        Some s
    | _ -> None
  in
  let same_kind (e1 : exp) (e2 : exp) =
    match (e1.e, e2.e) with
    | Literal (G.String _), Literal (G.String _)
    | Literal (G.Atom _), Literal (G.Atom _) ->
        true
    | _ -> false
  in
  match (scrutinee.e, off, key) with
  | Fetch lval, Some off, _ ->
      Some (mk_e (Fetch { lval with rev_offset = off :: lval.rev_offset }) NoOrig)
  | RecordOrDict fields, _, Some key -> (
      match text_of_key key with
      | None -> None
      | Some text ->
          fields
          |> List.fold_left
               (fun value field ->
                 match field with
                 | Entry (k, v) -> (
                     match text_of_key k with
                     | Some s when String.equal s text && same_kind k key -> Some v
                     | Some _ -> value
                     | None -> (
                         match k.e with
                         | Literal _ -> value
                         | _ -> None))
                 | Field (name, v) ->
                     if String.equal (fst name.ident) text then
                       match key.e with
                       | Literal (G.String _) -> Some v
                       | _ -> None
                     else value
                 | Spread _ -> None)
               None)
  | _ -> None

and pm_lower_entries env scrutinee
    (entries : (G.expr option * offset option * G.pattern) list) =
  let op_tok = Tok.unsafe_fake_tok "patmatch" in
  let setups, conds =
    entries
    |> List.map (fun (key_opt, off_opt, p) ->
           let key_ss, key_il_opt =
             match key_opt with
             | Some key ->
                 let ss, key_il = expr env key in
                 (ss, Some key_il)
             | None -> ([], None)
           in
           let present =
             match key_il_opt with
             | Some key_il ->
                 mk_e
                   (Operator ((G.In, op_tok), mk_unnamed_args [ key_il; scrutinee ]))
                   NoOrig
             | None -> fixme_exp ToDo (G.P p) (related_tok op_tok)
           in
           let value_ss, value_cond =
             match pm_entry_of scrutinee key_il_opt off_opt with
             | Some entry -> pattern_match_cond env entry p
             | None ->
                 ([], mk_e (Literal (G.Bool (true, op_tok))) (related_tok op_tok))
           in
           (key_ss @ value_ss, pm_conjoin op_tok [ present; value_cond ]))
    |> List.split
  in
  (List.concat setups, pm_conjoin op_tok conds)

(* Cond for [PatType] with a named type ([TyN]). *)
and pm_lower_type scrutinee name =
  let op_tok = Tok.unsafe_fake_tok "patmatch" in
  mk_e
    (Operator
       ( (G.Is, op_tok),
         [ Unnamed scrutinee; Unnamed (type_name_lit op_tok name) ] ))
    NoOrig

and pattern_match_cond env (scrutinee : IL.exp) (pat : G.pattern) :
    stmts * IL.exp =
  let op_tok = Tok.unsafe_fake_tok "patmatch" in
  let true_at tok =
    mk_e (Literal (G.Bool (true, tok))) (related_tok tok)
  in
  let value_test (g_exp : G.expr) : stmts * IL.exp =
    let ss, value_il = expr env g_exp in
    (ss, case_value_test env.lang op_tok ~eorig:NoOrig scrutinee value_il)
  in
  match pat with
  | G.PatWildcard tok
  | G.PatEllipsis tok
  | G.OtherPat (("PatternHole", tok), []) ->
      ([], true_at tok)
  | G.PatId (id, id_info) when IdFlags.is_path_pattern !(id_info.G.id_flags) ->
      value_test (G.N (G.Id (id, id_info)) |> G.e)
  | G.PatId ((_, tok), _) -> ([], true_at tok)
  | G.PatAs (inner, _) -> pattern_match_cond env scrutinee inner
  (* A subpattern `a: p` of a C# positional pattern (`(a: FOO, ...)`): `p` is
   * tested at the element's position. *)
  | G.OtherPat (("Subpattern", _), [ G.I _; G.P inner ]) ->
      pattern_match_cond env scrutinee inner
  (* A pattern built by [H.map_pattern] tests its key-value entries; an open one
   * matches a map with other entries too, so without entries (Dart `{}`,
   * Elixir `%{}`) it tests only that the value is a map, and a closed one
   * also tests the number of entries. *)
  (* A Clojure map binding form never fails: a missing key binds nil, and
   * any value destructures. *)
  | G.OtherPat (("MapPattern", tok), _) when env.lang =*= Lang.Clojure ->
      ([], true_at tok)
  | G.OtherPat ((("MapPattern" | "ClosedMapPattern"), tok), _) -> (
      match H.map_pattern_entries pat with
      | Some (l, entries, r) ->
          let pairs = List.filter H.is_map_pair_pattern entries in
          let ss, pairs_cond =
            match pairs with
            | [] ->
                ( [],
                  pm_lower_type scrutinee
                    (G.Id (("Map", tok), G.empty_id_info ())) )
            | _ -> pattern_match_cond env scrutinee (G.PatList (l, pairs, r))
          in
          if H.is_closed_map_pattern pat then
            ( ss,
              pm_conjoin op_tok
                [
                  pairs_cond;
                  pm_len_cond op_tok scrutinee G.Eq (List.length pairs);
                ] )
          else (ss, pairs_cond)
      | None -> ([], fixme_exp ToDo (G.P pat) (related_tok op_tok)))
  (* A typed pattern tests the type of the value when the type is a name
   * ([pm_lower_type]), then its inner pattern. *)
  | G.PatTyped (inner, ty) -> (
      let ss, inner_cond = pattern_match_cond env scrutinee inner in
      match ty.t with
      | G.TyN name ->
          (ss, pm_conjoin op_tok [ pm_lower_type scrutinee name; inner_cond ])
      | _ -> (ss, inner_cond))
  (* The guard of a case of a switch is tested in [case_tests],
   * after the bindings of the pattern; a guard nested in a pattern is
   * not. *)
  | G.PatWhen (inner, _guardTODO) ->
      pattern_match_cond env scrutinee inner
  | G.PatLiteral _
  | G.OtherPat ((("ExprToPattern" | "expr" | "PatPin"), _), [ G.E _ ]) ->
      (* An expression nested in a tuple pattern compares with that slot;
       * it must not turn into a binding or an unsupported condition. The
       * same holds for Ruby's value pattern (`expr`) and for a pinned
       * variable (`^x` in Ruby and Elixir). *)
      value_test
        (match pat with
        | G.OtherPat (_, [ G.E e ]) -> e
        | _ -> AST_generic_helpers.pattern_to_expr pat)
  (* A tuple of `name = pattern` elements, as a Scala named-tuple pattern:
   * each pattern against the element of its name, as for a map pattern. *)
  | G.PatTuple (l, pats, r) when H.is_map_pair_list pats ->
      pattern_match_cond env scrutinee (G.PatList (l, pats, r))
  | G.PatTuple (_, pats, t2) ->
      pm_lower_sequence env scrutinee ~allow_rest:false pats t2
  (* A map pattern (map pairs, see [H.is_map_pair_pattern]): each value
   * against the entry of its key. It matches a map with other entries too,
   * so there is no length test. *)
  | G.PatList (_, pats, _) when H.is_map_pair_list pats ->
      pats
      |> List_.map (fun p ->
             match H.unwrap_map_pair_pattern p with
             | G.PatKeyVal (key, value) ->
                 (key_expr_of_pattern key, key_offset_of_pattern key, value)
             | other -> (None, None, other))
      |> pm_lower_entries env scrutinee
  | G.PatList (_, pats, t2) ->
      pm_lower_sequence env scrutinee ~allow_rest:true pats t2
  (* A record pattern: each field's pattern against that field. *)
  | G.PatRecord (_, fields, t2) ->
      fields
      |> List.filter_map (fun (dot_ident, p) ->
             match p with
             (* Rest-field marker, e.g. Rust `Q { f, .. }`. *)
             | G.OtherPat (("..", _), []) -> None
             | _ ->
                 let field =
                   match List.rev dot_ident with
                   | (s, tok) :: _ -> Some (G.L (G.String (tok, (s, tok), tok)) |> G.e)
                   | [] -> None
                 in
                 Some (field, Some (record_field_offset t2 dot_ident), p))
      |> pm_lower_entries env scrutinee
  | G.PatType { t = G.TyN name; _ } ->
      ([], pm_lower_type scrutinee name)
  (* A Scala `given T` pattern tests the type of the value, as `_: T` does;
   * for `C[A]` the test is on `C`, as type arguments are erased. *)
  | G.OtherPat (("given", _), [ G.T { t = G.TyN name; _ } ])
  | G.OtherPat
      (("given", _), [ G.T { t = G.TyApply ({ t = G.TyN name; _ }, _); _ } ])
    ->
      ([], pm_lower_type scrutinee name)
  (* A Crystal implicit-object call ([when .even?]) is called on the value,
   * and its result is the condition. *)
  | G.OtherPat (("ImplicitObjectCall", _), [ G.E call ]) ->
      expr { env with implicit_object = Some scrutinee } call
  (* C# relational patterns (`< 5`, `>= 0`, …) and Kotlin `when` range tests
   * (`in r`, `!in r`). The frontend records only the
   * operator and the rhs; the scrutinee is implicit. We reconstruct the real
   * comparison [scrutinee <op> rhs] here, against the single (already
   * materialised) scrutinee, so it is evaluated once and stays anchored on
   * the scrutinee for cond evaluation. *)
  | G.OtherPat ((tag, tok), [ G.E rhs ]) -> (
      match relational_pattern_operator tag with
      | Some op ->
          let ss, rhs_il = expr env rhs in
          ( ss,
            mk_e
              (Operator ((op, tok), [ Unnamed scrutinee; Unnamed rhs_il ]))
              NoOrig )
      | None -> ([], fixme_exp ToDo (G.P pat) (related_tok op_tok)))
  (* A Rust range pattern: the scrutinee against each bound that the range
   * has, inclusive or exclusive. A bound is a literal or a path to a
   * constant. *)
  | G.OtherPat
      ( (("RangePatternInclusive" | "RangePatternExclusive" as tag), tok),
        [ G.P lower; G.P upper ] ) ->
      let ss_lower, lower_cond = pm_range_bound env scrutinee G.GtE tok lower in
      let upper_op =
        if String.equal tag "RangePatternInclusive" then G.LtE else G.Lt
      in
      let ss_upper, upper_cond = pm_range_bound env scrutinee upper_op tok upper in
      (ss_lower @ ss_upper, IL_helpers.wrap_and [ lower_cond; upper_cond ])
  | G.OtherPat (("RangePatternRightUnbounded", tok), [ G.P lower ]) ->
      pm_range_bound env scrutinee G.GtE tok lower
  | G.OtherPat (("RangePatternLeftUnboundedInclusive", tok), [ G.P upper ]) ->
      pm_range_bound env scrutinee G.LtE tok upper
  | G.OtherPat (("RangePatternLeftUnboundedExclusive", tok), [ G.P upper ]) ->
      pm_range_bound env scrutinee G.Lt tok upper
  | G.PatDisj (a, b) ->
      let sa, ca = pattern_match_cond env scrutinee a in
      let sb, cb = pattern_match_cond env scrutinee b in
      (sa @ sb, IL_helpers.wrap_or [ ca; cb ])
  | G.OtherPat (("AndPattern", _), [ G.P a; G.P b ]) ->
      let sa, ca = pattern_match_cond env scrutinee a in
      let sb, cb = pattern_match_cond env scrutinee b in
      (sa @ sb, IL_helpers.wrap_and [ ca; cb ])
  | G.OtherPat (("NotPattern", _), [ G.P a ]) ->
      let sa, ca = pattern_match_cond env scrutinee a in
      (sa, IL_helpers.wrap_not ca)
  | _ -> ([], fixme_exp ToDo (G.P pat) (related_tok op_tok))

(*****************************************************************************)
(* Exceptions *)
(*****************************************************************************)
and try_catch_else_finally env ~try_st ~catches ~opt_else ~opt_finally : stmts =
  let try_stmt = stmt env try_st in
  let catches_stmt_rev =
    List.map
      (fun (ctok, exn, catch_st) ->
        (* TODO: Handle exn properly. *)
        let name = fresh_var env ctok in
        let todo_pattern = fixme_stmt ToDo (G.Ce exn) in
        let catch_stmt = stmt env catch_st in
        (name, todo_pattern @ catch_stmt))
      catches
  in
  let else_stmt =
    match opt_else with
    | None -> []
    | Some (_tok, else_st) -> stmt env else_st
  in
  let finally_stmt =
    match opt_finally with
    | None -> []
    | Some (_tok, finally_st) -> stmt env finally_st
  in
  [ mk_s (Try (try_stmt, catches_stmt_rev, else_stmt, finally_stmt)) ]

(*****************************************************************************)
(* Assign *)
(*****************************************************************************)
(* The read [rhs_var[key_exp]] that a destructuring pattern assigns to
   [target]. *)
and index_read (rhs_var : name) (key_exp : exp) (target : G.expr) : exp =
  mk_e
    (Fetch
       { base = Var rhs_var; rev_offset = [ { o = Index key_exp; oorig = NoOrig } ] })
    (related_exp target)

(* The literal that a key of a PHP array literal or pattern is, when
   'AST_modifications.php_field_key' gives its value: PHP casts the key
   ['1'] of an array to the integer 1. An index expression keeps its key:
   its receiver can be an object that receives the offset as written. *)
and php_key_literal env (key : G.expr) : exp option =
  AST_modifications.php_key_value env.lang key
  |> Option.map (fun (value : AST_modifications.php_key) ->
         let literal =
           match value with
           | `Int n -> G.Int (Parsed_int.of_int n)
           | `Str s ->
               G.String
                 (Tok.unsafe_fake_bracket
                    (s, AST_generic_helpers.first_info_of_any (G.E key)))
         in
         mk_e (Literal literal) (SameAs key))

(* The key of an element of an array literal or of a PHP pattern. A PHP
   literal that 'AST_modifications.php_field_key' rejects is held in a
   variable: the key is then not that literal, whose value PHP unescapes. *)
and array_key env (key : G.expr) : stmts * exp =
  match php_key_literal env key with
  | Some (key_exp : exp) -> ([], key_exp)
  | None ->
      let key_ss, key_exp = expr env key in
      if AST_modifications.is_php_literal_key_without_field env.lang key then
        let aux_ss, _, key_lval =
          aux_var ~force:true env
            (AST_generic_helpers.first_info_of_any (G.E key))
            key_exp
        in
        (key_ss @ aux_ss, mk_e (Fetch key_lval) (related_exp key))
      else (key_ss, key_exp)

(* The assignment of [element] to [target]. A PHP pattern that has a key
   takes [element_literal], the expression of the literal that [element] is
   an element of, when there is one: the origin of [element] is [target]. *)
and assign_destructured_element env (tok : Tok.t)
    ~(element_literal : G.expr option) (target : G.expr) (element : exp) :
    stmts =
  match target.G.e with
  | G.Container ((G.Array | G.List), (_, elems, _))
    when AST_modifications.is_php_pattern_with_key env.lang elems ->
      fst
        (php_destructure env target elems tok element
           ~rhs_literal:element_literal)
  | _ -> fst (assign env ~g_expr:target target tok element)

(* The PHP destructuring [lhs = rhs_exp] of a pattern [elems] that has a
   key, 'AST_modifications.is_php_pattern_with_key'. [rhs_literal] is the
   expression of [rhs_exp] when it is known. An element reads null at a key
   that a keyed array literal lacks. *)
and php_destructure env (lhs : G.expr) (elems : G.expr list) (tok : Tok.t)
    (rhs_exp : exp) ~(rhs_literal : G.expr option) : stmts * exp =
  let aux_ss, rhs_var, rhs_lval = aux_var env tok rhs_exp in
  let literal_values =
    Option.bind rhs_literal
      (AST_modifications.php_keyed_array_values env.lang)
  in
  let assign_element_at_key (key : G.expr) (key_exp : exp) (target : G.expr)
      : stmts =
    let read = index_read rhs_var key_exp target in
    match (literal_values, AST_modifications.php_field_key key) with
    | Some values, Some (field_key : AST_modifications.php_key) -> (
        match
          AST_modifications.Php_field_key_map.find_opt field_key values
        with
        | Some (value : G.expr) ->
            assign_destructured_element env tok target
              ~element_literal:(Some value) read
        | None ->
            assign_destructured_element env tok target ~element_literal:None
              (mk_e (Literal (G.Null tok)) read.eorig))
    | Some _, None
    | None, (Some _ | None) ->
        assign_destructured_element env tok target ~element_literal:None read
  in
  let elems_ss =
    if AST_modifications.is_php_array_of_pairs env.lang elems then
      (* PHP keyed destructure [k1 => p1, ..., kN => pN] = RHS, or
       * list(k1 => p1, ...) = RHS ---->
       *   tmp = RHS; p1 = tmp[k1]; ...; pN = tmp[kN] *)
      AST_modifications.php_keyed_array_entries elems
      |> List.concat_map (fun ((key, target) : G.expr * G.expr) ->
             let key_ss, key_exp = array_key env key in
             key_ss @ assign_element_at_key key key_exp target)
    else
      (* PHP positional destructure [p0, p1, ...] = RHS with a keyed pattern
       * inside ----> tmp = RHS; p0 = tmp[0]; p1 = tmp[1]; ..., so that the
       * keyed pattern reads its keys; an empty slot assigns nothing. *)
      elems
      |> List.mapi (fun (i : int) (target : G.expr) ->
             if AST_modifications.is_php_pattern_hole target then []
             else
               assign_element_at_key
                 (G.L (G.Int (Parsed_int.of_int i)) |> G.e)
                 (int_literal_exp i) target)
      |> List.concat
  in
  (aux_ss @ elems_ss, mk_e (Fetch rhs_lval) (related_exp lhs))

and assign env ~g_expr lhs tok rhs_exp : stmts * exp =
  let eorig = SameAs g_expr in
  match lhs.G.e with
  | G.N _
  | G.DotAccess _
  | G.ArrayAccess _
  | G.OtherExpr (("ArrayAppend", _), [ G.E _ ])
  | G.DeRef _ -> (
      try
        let ss_lv, lval = lval env lhs in
        let instr = mk_s (Instr (mk_i (Assign (lval, rhs_exp)) eorig)) in
        (ss_lv @ [instr], mk_e (Fetch lval) (SameAs lhs))
      with
      | Fixme (kind, any_generic) ->
          (* lval translation failed, we use a fresh lval instead *)
          let fixme_lval = fresh_lval env ~str:"_FIXME" tok in
          let instr = mk_s (Instr (mk_i (Assign (fixme_lval, rhs_exp)) eorig)) in
          ([instr], fixme_exp kind any_generic (related_exp g_expr)))
  | G.Container ((G.Array | G.List), (_, elems, _))
    when AST_modifications.is_php_pattern_with_key env.lang elems ->
      php_destructure env lhs elems tok rhs_exp
        ~rhs_literal:
          (match rhs_exp.eorig with
          | SameAs (rhs : G.expr) -> Some rhs
          | Related _
          | NoOrig ->
              None)
  | G.Container ((G.Tuple | G.List | G.Array), _) -> (
      (* Body destructure [a, b, ...rest] = RHS shares its lowering
       * with parameter destructure: convert the LHS into a [PatList] and
       * dispatch through [pattern]. The trailing-rest recogniser
       * lives in [split_trailing_rest]. *)
      try
        let pat = H.expr_to_pattern lhs in
        let pre_ss, tmp_lval, post_ss = pattern (assign_pattern_env env) pat in
        let assign_stmt =
          mk_s (Instr (mk_i (Assign (tmp_lval, rhs_exp)) eorig))
        in
        ( pre_ss @ [ assign_stmt ] @ post_ss,
          mk_e (Fetch tmp_lval) (related_exp lhs) )
      with
      | Fixme (kind, any_generic) ->
          let fixme_lval = fresh_lval env ~str:"_FIXME" tok in
          let instr =
            mk_s (Instr (mk_i (Assign (fixme_lval, rhs_exp)) eorig))
          in
          ([ instr ], fixme_exp kind any_generic (related_exp lhs)))
  | G.Record (tok1, fields, tok2) ->
      assign_to_record env (tok1, fields, tok2) rhs_exp (related_exp lhs)
  | _ ->
      let instr = mk_s (Instr (fixme_instr ToDo (G.E g_expr) (related_exp g_expr))) in
      ([instr], fixme_exp ToDo (G.E g_expr) (related_exp lhs))

and assign_to_record env (tok1, fields, tok2) rhs_exp lhs_orig : stmts * exp =
  (* Assignments of the form
   *
   *     {x1: p1, ..., xN: pN} = RHS
   *
   * where `xi` are field names, and `pi` are patterns.
   *
   * In the simplest case, where the patterns are variables
   * v1, ..., VN, this becomes:
   *
   *     tmp = RHS
   *     v1 = tmp.x1
   *     ...
   *     vN = tmp.xN
   *)
  let aux_ss, tmp, _tmp_lval = aux_var env tok1 rhs_exp in
  (* The property name captured by a non-rest field binding, i.e. the key that
   * a sibling `...rest` in the same object pattern excludes. [None] for a rest
   * binding or any shape we do not lower into a keyed field. *)
  let field_key_name (f : G.field) : name option =
    match f with
    | G.F
        {
          s = G.DefStmt ({ name = EN (G.Id (id1, ii1)); _ }, G.FieldDefColon _);
          _;
        } ->
        Some (var_of_id_info id1 ii1)
    | G.F { s = G.ExprStmt ({ e = G.LetPattern (G.PatId (id, ii), _); _ }, _); _ }
      ->
        Some (var_of_id_info id ii)
    | _ -> None
  in
  let rec do_fields acc_rev_offsets fs =
    let sibling_keys = List.filter_map field_key_name fs in
    let results =
      List.map (fun x -> do_field acc_rev_offsets sibling_keys x) fs
    in
    let ss = List.concat_map fst results in
    let fields = List.map snd results in
    (ss, fields)
  and do_field acc_rev_offsets sibling_keys f =
    match f with
    | G.F
        {
          s =
            G.DefStmt
              ( { name = EN (G.Id (id1, ii1)); _ },
                G.FieldDefColon
                  { vinit = Some { e = G.N (G.Id (id2, ii2)); _ }; _ } );
          _;
        } ->
        (* fld = var ----> var := tmp. ... <accumulated offsets> ... .fld *)
        let tok = snd id1 in
        let fldi = var_of_id_info id1 ii1 in
        let offset = { o = Dot fldi; oorig = NoOrig } in
        let vari = var_of_id_info id2 ii2 in
        let vari_lval = lval_of_base (Var vari) in
        let ei =
          mk_e
            (Fetch { base = Var tmp; rev_offset = offset :: acc_rev_offsets })
            (related_tok tok)
        in
        let instr = mk_s (Instr (mk_i (Assign (vari_lval, ei)) (related_tok tok))) in
        ([instr], Field (fldi, mk_e (Fetch vari_lval) (related_tok tok)))
    | G.F
        {
          s =
            G.DefStmt
              ( { name = EN (G.Id (id1, ii1)); _ },
                G.FieldDefColon
                  { vinit = Some { e = G.Record (_, fields, _); _ }; _ } );
          _;
        } ->
        (* fld = { ... }, nested record pattern, we recurse. *)
        let tok = snd id1 in
        let fldi = var_of_id_info id1 ii1 in
        let offset = { o = Dot fldi; oorig = NoOrig } in
        let ss, fields = do_fields (offset :: acc_rev_offsets) fields in
        (ss, Field (fldi, mk_e (RecordOrDict fields) (related_tok tok)))
    | G.F
        {
          s =
            G.ExprStmt
              ({ e = G.LetPattern (G.PatId (id, ii), _default); _ }, _);
          _;
        } ->
        (* JS/TS object-shorthand destructure with a default value:
         * `{ fld = default }`. The binding name and the field name are the
         * same identifier `fld`; lower as [fld := tmp. ... .fld], exactly
         * like the no-default `{ fld }` case above. The default is a fallback
         * taken only when the field is absent, so for taint (a may-analysis)
         * the field-present value dominates; ignoring it here matches the
         * lowering of the renamed form `{ fld: v = default }`. *)
        let tok = snd id in
        let fldi = var_of_id_info id ii in
        let offset = { o = Dot fldi; oorig = NoOrig } in
        let vari_lval = lval_of_id_info id ii in
        let ei =
          mk_e
            (Fetch { base = Var tmp; rev_offset = offset :: acc_rev_offsets })
            (related_tok tok)
        in
        let instr =
          mk_s (Instr (mk_i (Assign (vari_lval, ei)) (related_tok tok)))
        in
        ([ instr ], Field (fldi, mk_e (Fetch vari_lval) (related_tok tok)))
    | G.F
        {
          s =
            G.ExprStmt
              ( {
                  e =
                    G.Call
                      ( { e = G.IdSpecial (G.Spread, _); _ },
                        (_, [ G.Arg { e = G.N (G.Id (id, ii)); _ } ], _) );
                  _;
                },
                _ );
          _;
        } ->
        let tok = snd id in
        let vari = var_of_id_info id ii in
        let vari_lval = lval_of_base (Var vari) in
        let ei =
          mk_e
            (Fetch { base = Var tmp; rev_offset = acc_rev_offsets })
            (related_tok tok)
        in
        let instr =
          mk_s (Instr (mk_i (Assign (vari_lval, ei)) (related_tok tok)))
        in
        (* `rest` excludes the sibling keys destructured at this level. After
         * copying the whole (sub-)scrutinee, strong-update each such key on
         * `rest` to a clean value, so field-specific taint on a taken key does
         * not leak into `rest`. Whole-object (root) taint survives, as it
         * covers `rest`'s other/unknown fields. *)
        let clear_instrs =
          List.map
            (fun key ->
              let clear_lval =
                { base = Var vari; rev_offset = [ { o = Dot key; oorig = NoOrig } ] }
              in
              let clean_exp =
                mk_e (Literal (G.Null (Tok.unsafe_fake_tok "_"))) NoOrig
              in
              mk_s
                (Instr (mk_i (Assign (clear_lval, clean_exp)) (related_tok tok))))
            sibling_keys
        in
        (instr :: clear_instrs, Spread (mk_e (Fetch vari_lval) (related_tok tok)))
    | field ->
        (* TODO: What other patterns could be nested ? *)
        (* __FIXME_AST_to_IL__: FixmeExp ToDo *)
        let xi = ("__FIXME_AST_to_IL_assign_to_record__", tok1) in
        let xn =
          {
            ident = xi;
            sid = G.SId.unsafe_default;
            id_info = G.empty_id_info ();
          }
        in
        let ei = fixme_exp ToDo (G.Fld field) (related_tok tok1) in
        let tmpi = fresh_var env tok2 in
        let tmpi_lval = lval_of_base (Var tmpi) in
        let instr = mk_s (Instr (mk_i (Assign (tmpi_lval, ei)) (related_tok tok1))) in
        ([instr], Field (xn, mk_e (Fetch tmpi_lval) (Related (G.Fld field))))
  in
  let fields_ss, fields = do_fields [] fields in
  (* {x1: E1, ..., xN: En} *)
  (aux_ss @ fields_ss, mk_e (RecordOrDict fields) lhs_orig)

(*****************************************************************************)
(* Expression *)
(*****************************************************************************)
(* Bash dispatches a simple command by its name, after the expansions: a
 * command whose name is the literal word 'break', 'continue', 'return' or
 * 'exit' runs that builtin, which leaves or resumes a loop, leaves the
 * function, or ends the shell (or the subshell that runs it). They are lowered
 * as those jumps; a 'break n' or 'continue n' outside any loop, which bash
 * reports, is an ordinary call, as is a 'return' outside a function, which
 * leaves a sourced script and fails in a script that a shell runs, which goes
 * on after it. A first word '--' ends the options and is skipped. With
 * '--help' the builtin prints its usage, and it is lowered as an ordinary
 * call, which it is outside POSIX mode; in POSIX mode that usage error ends a
 * shell that is not interactive. A level without an expansion below 1 leaves
 * all the loops, and one that is not a number ends the shell; a level with an
 * expansion is an ordinary call. An 'exit' whose status has no expansion and
 * is not a number reports it and, outside POSIX mode, goes on, so it is an
 * ordinary call; a status with an expansion is taken as a number. The prefix
 * assignments of a builtin outside POSIX mode set the environment of the
 * builtin only: their values are evaluated and not assigned. Outside POSIX
 * mode a function of the same name is called instead of the builtin
 * (H.shell_command_runs_function). 'exit' in a function ends the function
 * here, the extent of the CFG of its body. *)
and shell_control (env : env) (callee : G.expr) (args : G.argument list) :
    stmts option =
  match H.shell_command_parts args with
  | _ when H.shell_command_runs_function callee -> None
  | { e = G.L (G.String (_, (name, tok), _)); _ } :: words, values -> (
      match Shell.jump_arguments words with
      | None -> None
      | Some words ->
          let ss_values =
            List.concat_map
              (fun (value : G.expr) -> fst (expr env value))
              values
          in
          let leave () : stmts =
            let ss, e =
              match words with
              | [ status ] -> expr env status
              | _ -> expr_opt env tok None
            in
            ss @ [ return_or_leave_subshell env tok e ]
          in
          (* the text of the only argument, when it has no expansion *)
          let static_argument : string option =
            match words with
            | [ word ] -> Shell.literal (Shell.of_expr word)
            | _ -> None
          in
          let goto_level (labels : label list) : stmts option =
            let goto (lbl : label option) : stmts option =
              Option.map (fun (lbl : label) -> [ mk_s (Goto (tok, lbl)) ]) lbl
            in
            match (labels, words, static_argument) with
            | [], _, _ -> None
            | _ :: _, [], _ -> goto (nth_enclosing_label env labels 1)
            | _ :: _, [ _ ], Some level -> (
                match Shell.loop_level level with
                | Shell.Loops n -> goto (nth_enclosing_label env labels n)
                | Shell.Out_of_range -> goto (List_.last_opt env.break_labels)
                | Shell.Not_a_number -> Some (leave ()))
            | _ :: _, _, _ -> None
          in
          let jump =
            match Shell.jump name (List.length words) with
            | Some Shell.Break -> goto_level env.break_labels
            | Some Shell.Continue -> goto_level env.cont_labels
            | Some Shell.Return when not env.inside_function -> None
            | Some Shell.Exit
              when Option.is_some static_argument
                   && Option.is_none
                        (Option.bind static_argument Shell.number_argument) ->
                None
            | Some (Shell.Return | Shell.Exit) -> Some (leave ())
            | None -> None
          in
          Option.map (fun (ss : stmts) -> ss_values @ ss) jump)
  | _ -> None

(* less: we could pass in an optional lval that we know the caller want
 * to assign into, which would avoid creating useless fresh_var intermediates.
 *)
(* We set `void` to `true` when the value of the expression is being discarded, in
 * which case, for certain expressions and in certain languages, we assume that the
 * expression has side-effects. See translation of operators below. *)
(* A call of a hidden function of the shell front ends is lowered as its
 * construct, the other expressions by [expr_aux_generic] *)
and expr_aux (env : env) ?(void : bool option) (g_expr : G.expr) : stmts * exp =
  match g_expr.G.e with
  | G.Call (callee, args) -> (
      match H.shell_construct_of_callee callee with
      | Some construct ->
          shell_construct env
            ~void:(Option.value void ~default:false)
            (SameAs g_expr) construct callee args
      | None -> expr_aux_generic env ?void g_expr)
  | _ -> expr_aux_generic env ?void g_expr

(* The value of a construct of the shell front ends: a command, which may
 * be a builtin that jumps; a coprocess, which runs in a subshell; the
 * expansion of a variable without operators, which is its value, also in
 * double quotes ([H.variable_of_quoted_expansion]); a concatenation, of the
 * values of its parts; a substitution, an arithmetic
 * expansion or command, a test, a 'time' and a translated string, the
 * value of their operand; an expansion with operators, a tuple of the
 * variable and the words of the operators; a brace expansion, the list of
 * the values of its elements, which the words it expands to are made of,
 * without listing them: neither is a string that constant propagation
 * could take for the value. The others are calls of unknown functions. *)
and shell_construct (env : env) ~(void : bool) (eorig : orig)
    (construct : H.shell_construct)
    (callee : G.expr) (args : G.argument list G.bracket) : stmts * exp =
  let call () = call_generic env ~void (G.fake "call") eorig callee args in
  let positional, options = H.shell_command_parts (Tok.unbracket args) in
  (* the value of the operand, which has the range of the construct *)
  let operand_value () : stmts * exp =
    match positional with
    | [ operand ] ->
        let ss, e = expr env operand in
        (ss, { e with eorig })
    | [] -> ([], mk_unit (G.fake "shell") eorig)
    | _ :: _ :: _ -> call ()
  in
  match construct with
  | H.Command -> (
      match shell_control env callee (Tok.unbracket args) with
      | Some ss -> (ss, mk_unit (G.fake "builtin") eorig)
      | None -> command env ~void eorig callee args)
  | H.Coproc ->
      (* the standard input of a coprocess is a pipe from the shell *)
      let ss, args =
        subshell_arguments
          { env with shell = { env.shell with stdin = None; stdout = None } }
          (Tok.unbracket args)
      in
      let ss_callee, callee = expr env callee in
      let tmp = fresh_lval env (G.fake "coproc") in
      ( ss_callee @ ss
        @ [ mk_s (Instr (mk_i (Call (Some tmp, callee, args)) eorig)) ],
        mk_e (Fetch tmp) eorig )
  | H.Expand -> (
      match options with
      | [] -> operand_value ()
      | _ :: _ ->
          (* '${x:-y}', '${x#p}', '${x/p/r}', '${x@Q}': a value computed
             from the variable and the words of the operators, a tuple
             that constant propagation does not take for a string *)
          let l, _, r = args in
          let ss, values =
            List.split (List_.map (expr env) (positional @ options))
          in
          (List.concat ss, mk_e (Composite (CTuple, (l, values, r))) eorig))
  | H.Concat
  | H.Quoted_concat -> (
      match H.variable_of_quoted_expansion callee (Tok.unbracket args) with
      | Some variable ->
          (* The value keeps the quoted word as its original expression:
           * the symbolic value of a variable assigned the word is the word,
           * or the value of the expanded variable when that has one. *)
          let ss, variable_exp = expr env variable in
          (ss, { variable_exp with eorig })
      | None ->
          let ss, args = arguments env (Tok.unbracket args) in
          (ss, mk_e (Operator ((G.Concat, G.fake "concat"), args)) eorig))
  (* the value of '$(...)', '<(...)' and zsh's '=(...)' is the output of
   * their commands *)
  | H.Cmd_subst
  | H.Proc_subst
  | H.Proc_subst_temp -> (
      match positional with
      | [ operand ] ->
          let output = fresh_lval env (G.fake "output") in
          let ss, _ =
            expr
              { env with shell = { env.shell with stdout = Some output } }
              operand
          in
          ( empty_output output @ ss,
            mk_e (Fetch output) eorig )
      | [] -> ([], mk_unit (G.fake "shell") eorig)
      | _ :: _ :: _ -> call ())
  | H.Proc_subst_out
  | H.Arithm_exp
  | H.Arithm_cmd
  | H.Test
  | H.Time
  | H.Translate ->
      operand_value ()
  | H.Brace_exp
  | H.Brace_seq ->
      let (l, _, r) = args in
      let ss, elements = List.split (List_.map (expr env) positional) in
      (List.concat ss, mk_e (Composite (CList, (l, elements, r))) eorig)
  | H.Var_names
  | H.Array_keys
  | H.Redirect ->
      call ()

and expr_aux_generic (env : env) ?(void = false) (g_expr : G.expr) :
    stmts * exp =
  let eorig = SameAs g_expr in
  match g_expr.G.e with
  (* Bash runs each command of a pipeline, a command in the background and
   * the command of a coprocess in a subshell. With the 'lastpipe' option,
   * off by default, the last command of a pipeline would run in the shell
   * itself; the lowering follows the default. The standard input of a
   * command in the background is unknown: a non-interactive shell
   * redirects it from /dev/null. *)
  | G.Call ({ e = G.IdSpecial (G.Op G.Pipe, tok); _ }, args)
    when commands_run_in_subshells env.lang ->
      pipeline env tok eorig (pipeline_operands (Tok.unbracket args))
  | G.Call ({ e = G.IdSpecial (G.Op (G.Background as op), tok); _ }, args)
    when commands_run_in_subshells env.lang ->
      let ss, args =
        subshell_arguments
          { env with shell = { env.shell with stdin = None } }
          (Tok.unbracket args)
      in
      (ss, mk_e (Operator ((op, tok), args)) eorig)
  | G.Call
      ( { e = G.IdSpecial (G.Op ((G.And | G.Or) as op), tok); _ },
        (_, arg0 :: args, _) )
    when (not void) || and_or_statements_are_lazy env.lang ->
      expr_lazy_op env op tok arg0 args eorig
  | G.Call (callee, (_, [ G.Arg e ], _))
    when AST_modifications.is_php_error_suppression env.lang callee ->
      (* The value keeps '@e' as its original expression, which symbolic
       * propagation reads: so does the instruction that computes it when
       * [e] is a call, whose value is that of the temporary it assigns. *)
      let ss, operand_exp = expr_aux env ~void e in
      let ss =
        match (operand_exp.e, List.rev ss) with
        | ( Fetch { base = Var result; rev_offset = [] },
            {
              s =
                Instr
                  ({
                     i =
                       Call
                         ( Some { base = Var assigned; rev_offset = [] },
                           _,
                           _ );
                     _;
                   } as instr);
            }
            :: earlier )
          when Int.equal (IL.compare_name result assigned) 0 ->
            List.rev ({ s = Instr { instr with iorig = eorig } } :: earlier)
        | _ -> ss
      in
      (ss, { operand_exp with eorig })
  | G.Call ({ e = G.IdSpecial (G.Op op, tok); _ }, args) -> (
      match op with
      | G.Elvis when env.lang =*= Lang.Kotlin || env.lang =*= Lang.Csharp -> (
          (* This implements the logic:
           * result = lhs
           * if (result == null) { result = rhs; }
           * This ensures the lhs expression is evaluated exactly once.
           *)
          match Tok.unbracket args with
          | [ G.Arg lhs_gen; G.Arg rhs_gen ] -> begin
              let result_lval = fresh_lval env tok in
              (* Evaluate lhs and assign its value to a temp var ('result = lhs;') *)
              let ss_for_lhs, lhs_exp = expr env lhs_gen in
              let lhs_assign = mk_s (Instr (mk_i (Assign (result_lval, lhs_exp)) NoOrig)) in
              let result_val_exp = mk_e (Fetch result_lval) (related_tok tok) in
              (* Create the condition 'result == null' *)
              let null_literal =
                mk_e (Literal (G.Null tok)) (related_tok tok)
              in
              let condition_exp =
                mk_e
                  (Operator
                     ( (G.Eq, tok),
                       [ Unnamed result_val_exp; Unnamed null_literal ] ))
                  (related_tok tok)
              in
              (* Define the 'then' branch, which evaluates rhs and updates the temp var. *)
              let ss_for_rhs, rhs_exp = expr env rhs_gen in
              let then_branch =
                ss_for_rhs
                @ [ mk_s (Instr (mk_i (Assign (result_lval, rhs_exp)) NoOrig)) ]
              in
              let if_stmt = mk_s (If (tok, condition_exp, then_branch, [])) in
              (ss_for_lhs @ [lhs_assign; if_stmt], mk_e (Fetch result_lval) eorig)
            end
          (* TODO: simply getting rid of the elvis here is semantically not correct, *)
          (* but should not affect the analysis in practical cases. The proper implememntation *)
          (* requires more gymnastics with IL, for which we first need a deeper refactoring *)
          (* of AST_to_IL *)
          | [ G.Arg arg ] when env.lang =*= Lang.Csharp ->
              expr_aux env ~void arg
          | _ -> impossible (G.E g_expr))
      | _ -> (
          (* All other operators *)
          let is_type_test =
            match op with
            | G.Is
            | G.NotIs ->
                true
            | _ -> false
          in
          let ss_args, args =
            if is_type_test then type_test_arguments env (Tok.unbracket args)
            else arguments env (Tok.unbracket args)
          in
          (* A type test has no side effect, also where its result is not
           * used. *)
          if (not void) || is_type_test then
            (ss_args, mk_e (Operator ((op, tok), args)) eorig)
          else
            (* The operation's result is not being used, so it may have side-effects.
             * We then assume this is just syntax sugar for a method call. E.g. in
             * Ruby `s << "hello"` is syntax sugar for `s.<<("hello")` and it mutates
             * the string `s` appending "hello" to it. *)
            match args with
            | [] -> impossible (G.E g_expr)
            | obj :: args' ->
                let aux_ss, obj_var, _obj_lval =
                  aux_var env tok (IL_helpers.exp_of_arg obj)
                in
                let method_name =
                  fresh_var env tok ~str:(Tok.content_of_tok tok)
                in
                let offset = { o = Dot method_name; oorig = NoOrig } in
                let method_lval =
                  { base = Var obj_var; rev_offset = [ offset ] }
                in
                let method_ =
                  { e = Fetch method_lval; eorig = related_tok tok }
                in
                let call_ss, call_exp = call_instr env tok eorig ~void (fun res ->
                    Call (res, method_, args')) in
                (ss_args @ aux_ss @ call_ss, call_exp)))
  | G.Call
      ( ({ e =
             G.IdSpecial
               ((G.This | G.Super | G.Self | G.Parent | G.LateStatic), tok);
           _ } as
         e),
        args ) ->
      call_generic env ~void tok eorig e args
  | G.Call
      ({ e = G.IdSpecial (G.IncrDecr (incdec, _prepostIGNORE), tok); _ }, args)
    -> (
      (* in theory in expr() we should return each time a list of pre-instr
       * and a list of post-instrs to execute before and after the use
       * of the expression. However this complicates the interface of 'expr()'.
       * Right now, for the pre-instr we agglomerate them instead in env
       * and use them in 'expr_with_pre_instr()' below, but for the post
       * we dont. Anyway, for our static analysis purpose it should not matter.
       * We don't do fancy path-sensitive-evaluation-order-sensitive analysis.
       *)
      match Tok.unbracket args with
      | [ G.Arg e ] ->
          let ss_lv, lval = lval env e in
          (* TODO: This `lval` should have a new svalue ref given that we
           * are translating `lval++` as `lval = lval + 1`. *)
          let lvalexp = mk_e (Fetch lval) (related_exp e) in
          let op =
            ( (match incdec with
              | G.Incr -> G.Plus
              | G.Decr -> G.Minus),
              tok )
          in
          let one = G.Int (Parsed_int.of_int 1) in
          let one_exp = mk_e (Literal one) (related_tok tok) in
          let opexp =
            mk_e
              (Operator (op, [ Unnamed lvalexp; Unnamed one_exp ]))
              (related_tok tok)
          in
          let instr = mk_s (Instr (mk_i (Assign (lval, opexp)) eorig)) in
          (ss_lv @ [instr], lvalexp)
      | _ -> impossible (G.E g_expr))
  | G.Call
      ( {
          e =
            G.DotAccess
              ( obj,
                tok,
                G.FN
                  (G.Id
                     (("concat", _), { G.id_resolved = { contents = None }; _ }))
              );
          _;
        },
        args ) ->
      (* obj.concat(args) *)
      (* NOTE: Often this will be string concatenation but not necessarily! *)
      let ss_obj, obj_expr = expr env obj in
      let obj_arg' = Unnamed obj_expr in
      let ss_args, args' = arguments env (Tok.unbracket args) in
      let ss_res, res =
        match env.lang with
        (* Ruby's concat method is side-effectful and updates the object. *)
        (* TODO: The lval in the LHs should have a differnt svalue than the
         * one in the RHS. *)
        | Lang.Ruby -> (
            try
              let ss_lv, lv = lval env obj in
              (ss_lv, lv)
            with
            | Fixme _ ->
                ([], fresh_lval env ~str:"Fixme" tok))
        | _ -> ([], fresh_lval env tok)
      in
      let instr = mk_s (Instr (mk_i (CallSpecial (Some res, (Concat, tok), obj_arg' :: args')) eorig)) in
      (ss_obj @ ss_args @ ss_res @ [instr], mk_e (Fetch res) eorig)
  (* todo: if the xxx_to_generic forgot to generate Eval *)
  | G.Call
      ( {
          e =
            G.N
              (G.Id (("eval", tok), { G.id_resolved = { contents = None }; _ }));
          _;
        },
        args ) ->
      let lval = fresh_lval env tok in
      let special = (Eval, tok) in
      let ss_args, args = arguments env (Tok.unbracket args) in
      let instr = mk_s (Instr (mk_i (CallSpecial (Some lval, special, args)) eorig)) in
      (ss_args @ [instr], mk_e (Fetch lval) (related_tok tok))
  | G.Call
      ({ e = G.IdSpecial (G.InterpolatedElement, _); _ }, (_, [ G.Arg e ], _))
    ->
      (* G.InterpolatedElement is useful for matching certain patterns against
       * interpolated strings, but we do not have an use for it yet during
       * semantic analysis, so in the IL we just unwrap the expression. *)
      expr env e
  | G.New (tok, ty, _cons_id_info, args) ->
      (* HACK: Fall-through case where we don't know to what variable the allocated
       * object is being assigned to. See HACK(new), we expect to intercept `New`
       * already in 'stmt_aux'.
       *)
      let lval = fresh_lval env tok in
      let ss_args, args = arguments env (Tok.unbracket args) in
      let ss_ty, t = type_ env ty in
      let instr = mk_s (Instr (mk_i (New (lval, t, None, args)) eorig)) in
      (ss_args @ ss_ty @ [instr], mk_e (Fetch lval) NoOrig)
  | G.Call ({ e = G.IdSpecial spec; _ }, args) -> (
      let tok = snd spec in
      let ss_args, args = arguments env (Tok.unbracket args) in
      try
        let special = call_special env spec in
        let call_ss, call_exp = call_instr env tok eorig ~void (fun res ->
            CallSpecial (res, special, args)) in
        (ss_args @ call_ss, call_exp)
      with
      | Fixme (kind, any_generic) ->
          let fixme = fixme_exp kind any_generic (related_exp g_expr) in
          let call_ss, call_exp = call_instr env tok eorig ~void (fun res -> Call (res, fixme, args)) in
          (ss_args @ call_ss, call_exp))
  (* Clojure keyword-as-function [(:body m)]: a single-argument map
   * lookup by the atom [:body]. Lower as a field access
   * [Fetch (m, [Dot :body])] so the shape layer projects the caller's
   * [Obj] by the matching [Ostr] offset, symmetric with the
   * map-literal key lowering in [dict]. Macro-expanded chains like
   * [(-> m :body :nested)] arrive as nested [Call] forms, so the
   * recursive [nested_lval] on the argument handles the threaded
   * case. *)
  | G.Call
      ( { e = G.OtherExpr
              ( ("Atom", _),
                [ G.Name (G.IdQualified {
                    name_last = (s, atom_tok), _;
                    name_middle = Some (G.QDots [ ((prefix, _), _) ]);
                    _ }) ] ); _ } as callee,
        ( _, [ G.Arg map_expr ], _ ) )
    when env.lang =*= Lang.Clojure
         && (String.equal prefix ":" || String.equal prefix "::") ->
      let bare = String_.strip_wrapping_char ':' s in
      let field_name =
        { ident = (prefix ^ bare, atom_tok);
          sid = G.SId.unsafe_default;
          id_info = G.empty_id_info () }
      in
      let ss_map, map_lval = nested_lval env atom_tok map_expr in
      let offset = { o = Dot field_name; oorig = SameAs callee } in
      let field_lval =
        { map_lval with rev_offset = offset :: map_lval.rev_offset }
      in
      (ss_map, mk_e (Fetch field_lval) eorig)
  (* Clojure [(:body m default)]: two-argument form with a default
   * returned when the key is absent. Lower as [tmp = m.:body; if tmp
   * is falsy: tmp = default] so both the field-access and default
   * paths contribute to the result via [Lval_env]'s branch union. *)
  | G.Call
      ( { e = G.OtherExpr
              ( ("Atom", _),
                [ G.Name (G.IdQualified {
                    name_last = (s, atom_tok), _;
                    name_middle = Some (G.QDots [ ((prefix, _), _) ]);
                    _ }) ] ); _ } as callee,
        ( _, [ G.Arg map_expr; G.Arg default_expr ], _ ) )
    when env.lang =*= Lang.Clojure
         && (String.equal prefix ":" || String.equal prefix "::") ->
      let bare = String_.strip_wrapping_char ':' s in
      let field_name =
        { ident = (prefix ^ bare, atom_tok);
          sid = G.SId.unsafe_default;
          id_info = G.empty_id_info () }
      in
      let ss_map, map_lval = nested_lval env atom_tok map_expr in
      let offset = { o = Dot field_name; oorig = SameAs callee } in
      let field_lval =
        { map_lval with rev_offset = offset :: map_lval.rev_offset }
      in
      let tmp = fresh_var env atom_tok in
      let tmp_lval = lval_of_base (Var tmp) in
      let assign_field =
        mk_s
          (Instr (mk_i (Assign (tmp_lval, mk_e (Fetch field_lval) eorig)) eorig))
      in
      (* Clojure is strict: [default] is evaluated eagerly at the call
       * site regardless of whether [m.:body] is nil. Lift its side
       * effects out of the [if] so they always run. *)
      let ss_default, default_exp = expr env default_expr in
      let null_lit = mk_e (Literal (G.Null atom_tok)) NoOrig in
      let cond_exp =
        mk_e
          (Operator
             ( (G.Eq, atom_tok),
               [ Unnamed (mk_e (Fetch tmp_lval) NoOrig); Unnamed null_lit ] ))
          NoOrig
      in
      let then_branch =
        [ mk_s (Instr (mk_i (Assign (tmp_lval, default_exp)) eorig)) ]
      in
      let if_stmt = mk_s (If (atom_tok, cond_exp, then_branch, [])) in
      ( ss_map @ [ assign_field ] @ ss_default @ [ if_stmt ],
        mk_e (Fetch tmp_lval) eorig )
  (* Bare constructor call: ClassName(args) or module.ClassName(args) not
     wrapped in an assignment.  Emits a [New] targeting a fresh temporary
     so that chained calls like ClassName(tainted).method() produce the
     correct IL.  See also the Assign + is_constructor case above. *)
  | G.Call
      (({ e =
            ( G.N (G.Id (_, ({ G.id_type = { contents = Some ret_ty }; _ } as id_info)))
            | G.DotAccess (_, _, FN (G.Id (_, ({ G.id_type = { contents = Some ret_ty }; _ } as id_info)))) );
          _;
        } as _origin_callee),
       args)
    when is_constructor env ret_ty id_info ->
      let tok = G.fake "new" in
      let obj = fresh_var env tok in
      let lval, ss =
        class_construction env obj g_expr ret_ty id_info args
      in
      (ss, mk_e (Fetch lval) eorig)
  | G.Call (e, args) when env.lang =*= Lang.Clojure ->
      let tok = G.fake "call" in
      let arg_list = Tok.unbracket args in
      let arg_list_unwrapped =
        List_.map (function
            | G.Arg expr -> expr
            | _ -> failwith "Expected G.Arg")
          arg_list
      in
      let arg_container =
            [ G.Arg
                (G.Container
                   (G.List, Tok.unsafe_fake_bracket arg_list_unwrapped)
                 |> G.e) ]
      in
      call_generic env ~void tok eorig e (Tok.unsafe_fake_bracket arg_container)
  (* Ruby/Crystal [Proc.new { |x| body }] returns the block as a Proc. Lower
     just the inner Lambda so [cb = Proc.new { ... }] takes the
     [AssignAnon(_tmp_lambda, Lambda)] path and [cb] inherits the
     lambda's [Fun] shape, which the HOF dispatch needs. The pattern
     must come before the do-block flattening below since both match
     [Call(Call(_, []), [Arg Lambda])]. *)
  | G.Call
      ( { e = G.Call
              ( { e = G.DotAccess
                      ( { e = G.N (G.Id (("Proc", _), _)); _ },
                        _,
                        G.FN (G.Id (("new", _), _)) ); _ },
                (_, [], _) ); _ },
        (_, [ G.Arg ({ G.e = G.Lambda _; _ } as lambda_e) ], _) )
    when env.lang =*= Lang.Ruby || env.lang =*= Lang.Crystal ->
      expr_aux env ~void lambda_e
  (* Ruby/Crystal do-block flattening: `f(args) do |x| ... end` is parsed as
     Call(Call(f, args), [Lambda]) but the block is semantically an argument
     to f, not to its return value. Flatten into Call(f, args @ [Lambda]). *)
  | G.Call ({ e = G.Call (callee, inner_args); _ },
            (_, ([ G.Arg { G.e = G.Lambda _; _ } ] as outer_arg), _ ))
    when env.lang =*= Lang.Ruby || env.lang =*= Lang.Crystal ->
      let merged_args =
        Tok.unsafe_fake_bracket
          (Tok.unbracket inner_args @ outer_arg)
      in
      expr_aux env ~void (G.Call (callee, merged_args) |> G.e)
  (* Ruby library-call field-access idioms: [h.fetch(:k)],
   * [h.fetch(:k, default)], [obj.send(:k)], [obj.public_send(:k)],
   * [h.dig(:a, :b, …)]. Lower as a [Fetch] with a [Dot] offset (and
   * a conditional default-assign for the two-argument [fetch] form)
   * so the shape layer projects the caller's [Obj] by the matching
   * [Ostr] offset, symmetric with bracket access [h[:k]] and with
   * the Clojure keyword-as-function lowering above. [ruby_field_
   * access_decode] returns [None] for dynamic keys or unrecognised
   * shapes; in that case we fall through to the generic call
   * lowering rather than mis-rewriting. *)
  | G.Call
      ( { e = G.DotAccess (_, _, G.FN (G.Id ((method_name, _), _))); _ } as
          callee,
        args )
    when env.lang =*= Lang.Ruby
         && (match method_name with
            | "fetch"
            | "send"
            | "public_send"
            | "dig" ->
                true
            | _ -> false) -> (
      match (callee.G.e, ruby_field_access_decode method_name args) with
      | ( G.DotAccess (receiver, _, _),
          Some (first_id :: rest_ids, [], default_opt) ) ->
          let ss_recv, head_lval = build_field_lval env ~callee receiver first_id in
          let chained_lval =
            List.fold_left
              (fun acc id -> extend_field_lval ~callee id acc)
              head_lval rest_ids
          in
          let ss_fetch, result =
            emit_fetch_with_optional_default env ~eorig chained_lval
              (snd first_id) default_opt
          in
          (ss_recv @ ss_fetch, result)
      | ( G.DotAccess (receiver, _, _),
          Some (first_id :: rest_ids, (_ :: _ as tail_args), None) ) ->
          (* Hybrid [h.dig(:a, :b, x, …)]: the literal prefix
           * [:a; :b] is precise; the tail starts with a dynamic key
           * so we hand it back to the generic call as
           * [prefix_tmp.dig(tail_args)]. Emit the prefix Fetch into a
           * tmp, then reconstruct a synthetic [G.Call (G.DotAccess
           * (prefix_tmp_as_expr, _, dig), tail_args)] and feed it
           * through [expr_aux]. *)
          let first_tok = snd first_id in
          let ss_recv, head_lval = build_field_lval env ~callee receiver first_id in
          let chained_lval =
            List.fold_left
              (fun acc id -> extend_field_lval ~callee id acc)
              head_lval rest_ids
          in
          let ss_fetch, prefix_exp =
            emit_fetch_with_optional_default env ~eorig chained_lval
              first_tok None
          in
          let ss_prefix = ss_recv @ ss_fetch in
          let prefix_tmp = fresh_var env first_tok in
          let prefix_tmp_lval = lval_of_base (Var prefix_tmp) in
          let assign_prefix =
            mk_s (Instr (mk_i (Assign (prefix_tmp_lval, prefix_exp)) eorig))
          in
          let prefix_tmp_g_expr =
            G.N (G.Id (prefix_tmp.ident, prefix_tmp.id_info)) |> G.e
          in
          let tail_call_gexpr =
            G.Call
              ( G.DotAccess
                  ( prefix_tmp_g_expr,
                    first_tok,
                    G.FN (G.Id (("dig", first_tok), G.empty_id_info ())) )
                |> G.e,
                Tok.unsafe_fake_bracket tail_args )
            |> G.e
          in
          let ss_call, call_exp = expr env tail_call_gexpr in
          (ss_prefix @ [ assign_prefix ] @ ss_call, call_exp)
      | ( G.DotAccess (_, _, _),
          Some (_, _ :: _, Some _) ) ->
          (* Unreachable: [fetch] is a 1- or 2-arg form, [dig] never
           * carries a default. Fall through defensively rather than
           * assert. *)
          Log.warn (fun m ->
              m
                "Ruby field-access decode produced an unexpected \
                 (default + tail) combination; falling through");
          let tok = G.fake "call" in
          call_generic env ~void tok eorig callee args
      | G.DotAccess (receiver, dot, G.FN (G.Id (_, send_info))), None
        when (match method_name with
              | "send"
              | "public_send" -> true
              | _ -> false) -> (
          match Tok.unbracket args with
          | G.Arg key_expr :: (_ :: _ as sent_args) -> (
              match literal_field_ident key_expr with
              | Some (sent_id : G.ident) ->
                  expr_aux env ~void
                    (G.Call
                       ( G.DotAccess (receiver, dot,
                                      G.FN (G.Id (sent_id, send_info)))
                         |> G.e,
                         Tok.unsafe_fake_bracket sent_args )
                     |> G.e)
              | None ->
                  let tok = G.fake "call" in
                  call_generic env ~void tok eorig callee args)
          | _ ->
              let tok = G.fake "call" in
              call_generic env ~void tok eorig callee args)
      | _ ->
          let tok = G.fake "call" in
          call_generic env ~void tok eorig callee args)
  (* Python library-call field-access: [getattr(obj, "k")] /
   * [getattr(obj, "k", default)], the built-in reflective attribute
   * read. Lower as a [Fetch] with a [Dot] offset so the shape layer
   * projects the caller's [Obj] by the matching [Ostr] offset; the
   * default variant emits [tmp = obj.k; if tmp == nil then tmp =
   * default] with eager default evaluation. Dynamic keys fall
   * through to the generic call.
   *
   * [d.get("k")] is deliberately NOT rewritten: [.get] is overloaded
   * across Python's stdlib and third-party libraries (dict, Session,
   * Queue, Popen, …), and without type information a dict receiver
   * cannot be distinguished from another object. A heuristic
   * rewrite would mis-lower e.g. [requests.Session().get(url)] as
   * [Session.url] and break unrelated rules. *)
  | G.Call
      ( { e = G.N (G.Id (("getattr", _), _)); _ } as callee,
        (_, [ G.Arg obj_expr; G.Arg key_expr ], _) )
    when env.lang =*= Lang.Python
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_access env ~callee ~eorig obj_expr id None
  | G.Call
      ( { e = G.N (G.Id (("getattr", _), _)); _ } as callee,
        (_, [ G.Arg obj_expr; G.Arg key_expr; G.Arg default_expr ], _) )
    when env.lang =*= Lang.Python
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_access env ~callee ~eorig obj_expr id (Some default_expr)
  (* Elixir library-call field-access idioms:
   * - [Map.get(m, :k)] / [Map.get(m, :k, default)]
   * - [Map.fetch(m, :k)] / [Map.fetch!(m, :k)]: both lower to a
   *   plain [Fetch]; the [{:ok, _} | :error] wrapping of [fetch] is
   *   erased (precision loss is acceptable for taint purposes).
   * - [get_in(m, [:a, :b, …])]: nested lookup; each list element
   *   must be a literal atom/string.
   * Dynamic keys fall through to the generic call. *)
  (* [Map.get(m, :k)] / [Map.fetch!(m, :k)]: both return the value
   * directly (one as nil-on-absent, the other as raise-on-absent).
   * Lower as plain [Fetch]. *)
  | G.Call
      ( { e = G.DotAccess
              ( { e = G.N (G.Id (("Map", _), _)); _ },
                _,
                G.FN (G.Id ((method_name, _), _)) ); _ } as callee,
        (_, [ G.Arg map_expr; G.Arg key_expr ], _) )
    when env.lang =*= Lang.Elixir
         && (match method_name with "get" | "fetch!" -> true | _ -> false)
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_access env ~callee ~eorig map_expr id None
  (* [Map.get(m, :k, default)]: eager default, conditional assign. *)
  | G.Call
      ( { e = G.DotAccess
              ( { e = G.N (G.Id (("Map", _), _)); _ },
                _,
                G.FN (G.Id (("get", _), _)) ); _ } as callee,
        (_, [ G.Arg map_expr; G.Arg key_expr; G.Arg default_expr ], _) )
    when env.lang =*= Lang.Elixir
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_access env ~callee ~eorig map_expr id (Some default_expr)
  (* [Map.fetch(m, :k)] returns [{:ok, value} | :error]. Emit both
   * branches so a caller [case] pattern-matching [{:ok, v}] or
   * [:error] destructures correctly. The branch condition
   * [tmp == nil] is a rough approximation (a stored [nil] value
   * conflates with "key absent"); for taint both branches are
   * visited so imprecision here does not affect flow. *)
  | G.Call
      ( { e = G.DotAccess
              ( { e = G.N (G.Id (("Map", _), _)); _ },
                _,
                G.FN (G.Id (("fetch", _), _)) ); _ } as callee,
        (_, [ G.Arg map_expr; G.Arg key_expr ], _) )
    when env.lang =*= Lang.Elixir
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      let _, key_tok = id in
      let ss_map, map_lval = nested_lval env key_tok map_expr in
      let field_name =
        { ident = id; sid = G.SId.unsafe_default;
          id_info = G.empty_id_info () }
      in
      let offset = { o = Dot field_name; oorig = SameAs callee } in
      let field_lval =
        { map_lval with rev_offset = offset :: map_lval.rev_offset }
      in
      let tmp = fresh_var env key_tok in
      let tmp_lval = lval_of_base (Var tmp) in
      let assign_field =
        mk_s (Instr (mk_i (Assign (tmp_lval, mk_e (Fetch field_lval) eorig)) eorig))
      in
      let result_tmp = fresh_var env key_tok in
      let result_lval = lval_of_base (Var result_tmp) in
      let ok_atom =
        mk_e (Literal (G.Atom (key_tok, ("ok", key_tok)))) NoOrig
      in
      let error_atom =
        mk_e (Literal (G.Atom (key_tok, ("error", key_tok)))) NoOrig
      in
      let ok_tuple =
        mk_e
          (Composite
             ( CTuple,
               Tok.unsafe_fake_bracket
                 [ ok_atom; mk_e (Fetch tmp_lval) NoOrig ] ))
          NoOrig
      in
      let null_lit = mk_e (Literal (G.Null key_tok)) NoOrig in
      let cond_exp =
        mk_e
          (Operator
             ( (G.Eq, key_tok),
               [ Unnamed (mk_e (Fetch tmp_lval) NoOrig); Unnamed null_lit ]
             ))
          NoOrig
      in
      let then_branch =
        [ mk_s (Instr (mk_i (Assign (result_lval, error_atom)) eorig)) ]
      in
      let else_branch =
        [ mk_s (Instr (mk_i (Assign (result_lval, ok_tuple)) eorig)) ]
      in
      let if_stmt =
        mk_s (If (key_tok, cond_exp, then_branch, else_branch))
      in
      ( ss_map @ [ assign_field; if_stmt ],
        mk_e (Fetch result_lval) eorig )
  (* Java library-call field-access idioms, type-gated on the
   * receiver being a known [java.util.Map] subtype: [.get] and
   * [.getOrDefault] exist on many unrelated Java types, so we only
   * rewrite when [id_info.id_type] resolves to a Map-family class.
   * Untyped receivers (e.g. parameters without populated [id_type])
   * fall through to the generic call. *)
  | G.Call
      ( { e = G.DotAccess (receiver, _, G.FN (G.Id (("get", _), _))); _ } as
          callee,
        (_, [ G.Arg key_expr ], _) )
    when env.lang =*= Lang.Java
         && java_receiver_is_map receiver
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_access env ~callee ~eorig receiver id None
  | G.Call
      ( { e = G.DotAccess
              (receiver, _, G.FN (G.Id (("getOrDefault", _), _))); _ } as
          callee,
        (_, [ G.Arg key_expr; G.Arg default_expr ], _) )
    when env.lang =*= Lang.Java
         && java_receiver_is_map receiver
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_access env ~callee ~eorig receiver id (Some default_expr)
  (* [m.put(literal, v)] on a Map-typed receiver: lower as a field
   * assign [m.literal = v] so literal-key construction builds a
   * per-field [Obj] shape and field-sensitive [.get] reads flow
   * through. [put] returns the previous value; the emit helper
   * captures that precisely via [tmp = Fetch m.k] before the
   * write. *)
  | G.Call
      ( { e = G.DotAccess (receiver, _, G.FN (G.Id (("put", _), _))); _ } as
          callee,
        (_, [ G.Arg key_expr; G.Arg value_expr ], _) )
    when env.lang =*= Lang.Java
         && java_receiver_is_map receiver
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_write_returning_prior env ~callee ~eorig receiver id value_expr
  (* C# library-call field-access idioms, type-gated on the receiver
   * being a known [System.Collections.Generic.IDictionary] subtype.
   * The bare [d[k]] indexer is already field-sensitive after the C#
   * parser's single-argument unwrap; these recognisers add the same
   * treatment to the explicit method-call forms. *)
  | G.Call
      ( { e = G.DotAccess
              (receiver, _, G.FN (G.Id (("GetValueOrDefault", _), _))); _ } as
          callee,
        (_, [ G.Arg key_expr ], _) )
    when env.lang =*= Lang.Csharp
         && csharp_receiver_is_dictionary receiver
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_access env ~callee ~eorig receiver id None
  | G.Call
      ( { e = G.DotAccess
              (receiver, _, G.FN (G.Id (("GetValueOrDefault", _), _))); _ } as
          callee,
        (_, [ G.Arg key_expr; G.Arg default_expr ], _) )
    when env.lang =*= Lang.Csharp
         && csharp_receiver_is_dictionary receiver
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_access env ~callee ~eorig receiver id (Some default_expr)
  (* [d.Add(literal, v)] and [d.TryAdd(literal, v)] on a dictionary-
   * typed receiver: lower as [d.literal = v]. [Add] throws on
   * duplicate keys and [TryAdd] returns a bool; both return the
   * prior value, which the emit helper captures precisely. *)
  | G.Call
      ( { e = G.DotAccess
              (receiver, _, G.FN (G.Id ((("Add" | "TryAdd"), _), _))); _ } as
          callee,
        (_, [ G.Arg key_expr; G.Arg value_expr ], _) )
    when env.lang =*= Lang.Csharp
         && csharp_receiver_is_dictionary receiver
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_write_returning_prior env ~callee ~eorig receiver id value_expr
  (* Kotlin library-call field-access idioms, type-gated on the
   * receiver being in the [kotlin.collections.Map] /
   * [kotlin.collections.MutableMap] family. The bare indexer
   * [m[k]] is already field-sensitive; these recognisers cover the
   * explicit method-call forms. *)
  | G.Call
      ( { e = G.DotAccess
              (receiver, _, G.FN (G.Id ((("get" | "getValue"), _), _))); _ } as
          callee,
        (_, [ G.Arg key_expr ], _) )
    when env.lang =*= Lang.Kotlin
         && kotlin_receiver_is_map receiver
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_access env ~callee ~eorig receiver id None
  | G.Call
      ( { e = G.DotAccess
              (receiver, _, G.FN (G.Id (("getOrDefault", _), _))); _ } as
          callee,
        (_, [ G.Arg key_expr; G.Arg default_expr ], _) )
    when env.lang =*= Lang.Kotlin
         && kotlin_receiver_is_map receiver
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_access env ~callee ~eorig receiver id (Some default_expr)
  (* [m.put(k, v)] / [m.set(k, v)]: field assign, return prior. *)
  | G.Call
      ( { e = G.DotAccess
              (receiver, _, G.FN (G.Id ((("put" | "set"), _), _))); _ } as
          callee,
        (_, [ G.Arg key_expr; G.Arg value_expr ], _) )
    when env.lang =*= Lang.Kotlin
         && kotlin_receiver_is_map receiver
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_write_returning_prior env ~callee ~eorig receiver id value_expr
  (* [m.putIfAbsent(k, v)]: conditional field assign, return prior. *)
  | G.Call
      ( { e = G.DotAccess
              (receiver, _, G.FN (G.Id (("putIfAbsent", _), _))); _ } as
          callee,
        (_, [ G.Arg key_expr; G.Arg value_expr ], _) )
    when env.lang =*= Lang.Kotlin
         && kotlin_receiver_is_map receiver
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_write_if_absent env ~callee ~eorig receiver id value_expr
  (* [m.remove(k)]: clear cell, return prior. *)
  | G.Call
      ( { e = G.DotAccess
              (receiver, _, G.FN (G.Id (("remove", _), _))); _ } as
          callee,
        (_, [ G.Arg key_expr ], _) )
    when env.lang =*= Lang.Kotlin
         && kotlin_receiver_is_map receiver
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_remove env ~callee ~eorig receiver id
  (* [m.getOrElse(k) { body }]: Kotlin trailing-lambda. The parser
   * encodes this as [Call(Call(m.getOrElse, [k]), [lambda])], so we
   * match the nested-Call shape and invoke the lambda with the key
   * on the fall-through branch. *)
  | G.Call
      ( { e = G.Call
              ( { e = G.DotAccess
                      ( receiver,
                        _,
                        G.FN (G.Id (("getOrElse", _), _)) );
                  _
                } as callee,
                (_, [ G.Arg key_expr ], _) );
          _
        },
        (_, [ G.Arg lambda_expr ], _) )
    when env.lang =*= Lang.Kotlin
         && kotlin_receiver_is_map receiver
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_access_or_lambda env ~callee ~eorig receiver id key_expr
        lambda_expr
  (* Scala library-call field-access idioms, type-gated on the
   * receiver being in the [scala.collection.Map] /
   * [scala.collection.mutable.Map] family. The [m(k) = v]
   * apply-assign sugar is desugared to [m.update(k, v)] by the
   * [assign] helper, so it flows through the [.update] recogniser
   * below. *)
  | G.Call
      ( { e = G.DotAccess
              (receiver, _, G.FN (G.Id ((("get" | "apply"), _), _))); _ } as
          callee,
        (_, [ G.Arg key_expr ], _) )
    when env.lang =*= Lang.Scala
         && scala_receiver_is_map receiver
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_access env ~callee ~eorig receiver id None
  | G.Call
      ( { e = G.DotAccess
              (receiver, _, G.FN (G.Id (("getOrElse", _), _))); _ } as
          callee,
        (_, [ G.Arg key_expr; G.Arg default_expr ], _) )
    when env.lang =*= Lang.Scala
         && scala_receiver_is_map receiver
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_access env ~callee ~eorig receiver id (Some default_expr)
  (* [m.put(k, v)] and [m.update(k, v)]: field assign, return
   * prior. [put] returns [Option[V]], [update] returns [Unit];
   * both are captured identically by the helper. *)
  | G.Call
      ( { e = G.DotAccess
              (receiver, _, G.FN (G.Id ((("put" | "update"), _), _))); _ } as
          callee,
        (_, [ G.Arg key_expr; G.Arg value_expr ], _) )
    when env.lang =*= Lang.Scala
         && scala_receiver_is_map receiver
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_write_returning_prior env ~callee ~eorig receiver id value_expr
  (* [m += (k -> v)]: the tuple is constructed via the [.->] method
   * call on the key, so we match the nested Call shape. *)
  | G.Call
      ( { e = G.DotAccess
              (receiver, _, G.FN (G.Id (("+=", _), _))); _ } as
          callee,
        (_, [ G.Arg
                { e = G.Call
                        ( { e = G.DotAccess
                                  ( key_expr,
                                    _,
                                    G.FN (G.Id (("->", _), _)) );
                            _
                          },
                          (_, [ G.Arg value_expr ], _) );
                  _
                } ], _) )
    when env.lang =*= Lang.Scala
         && scala_receiver_is_map receiver
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_write_returning_prior env ~callee ~eorig receiver id value_expr
  (* Bare apply-read [m(k)]: Scala's apply-syntax, equivalent to
   * [m.apply(k)]. The callee is a plain [Name] (not a DotAccess).
   * Gate on the name resolving to a variable-kind (LocalVar /
   * Parameter / Global / EnclosedVar) so constructor calls like
   * [Map("a" -> 1)] where [Map] resolves to an [ImportedEntity] /
   * [TypeName] / [None] are not rewritten as reads. *)
  | G.Call
      ( ({ e =
             ( G.N (G.Id (_, id_info))
             | G.N (G.IdQualified { name_info = id_info; _ }) );
           _
         } as receiver),
        (_, [ G.Arg key_expr ], _) )
    when env.lang =*= Lang.Scala
         && (match !(id_info.G.id_resolved) with
            | Some ((G.LocalVar | G.Parameter | G.Global | G.EnclosedVar), _) ->
                true
            | _ -> false)
         && scala_receiver_is_map receiver
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_access env ~callee:receiver ~eorig receiver id None
  (* Go [delete(m, literal)]: builtin for clearing a map entry.
   * Unique to maps in Go, so no type gate is needed. [delete]
   * returns nothing; we reuse [emit_field_remove] which also emits
   * a Fetch of the prior value, but that return is never consumed
   * in Go source. *)
  | G.Call
      ( { e = G.N (G.Id (("delete", _), _)); _ } as callee,
        (_, [ G.Arg map_expr; G.Arg key_expr ], _) )
    when env.lang =*= Lang.Go
         && Option.is_some (literal_field_ident key_expr) ->
      let id = Option.get (literal_field_ident key_expr) in
      emit_field_remove env ~callee ~eorig map_expr id
  | G.Call
      ( { e = G.N (G.Id (("get_in", _), _)); _ } as callee,
        ((_, [ G.Arg map_expr; G.Arg keys_expr ], _) as args) )
    when env.lang =*= Lang.Elixir
         && (match keys_expr.G.e with
            | G.Container (G.List, (_, elts, _)) ->
                elts <> []
                && List.for_all
                     (fun e -> Option.is_some (literal_field_ident e))
                     elts
            | _ -> false) -> (
      match keys_expr.G.e with
      | G.Container (G.List, (_, first_id :: rest_ids, _))
        when List.for_all
               (fun e -> Option.is_some (literal_field_ident e))
               (first_id :: rest_ids) ->
          let first = Option.get (literal_field_ident first_id) in
          let rest = List.filter_map literal_field_ident rest_ids in
          let ss_recv, head_lval =
            build_field_lval env ~callee map_expr first
          in
          let chained_lval =
            List.fold_left
              (fun acc id -> extend_field_lval ~callee id acc)
              head_lval rest
          in
          let ss_fetch, result =
            emit_fetch_with_optional_default env ~eorig chained_lval
              (snd first) None
          in
          (ss_recv @ ss_fetch, result)
      | _ ->
          let tok = G.fake "call" in
          call_generic env ~void tok eorig callee args)
  | G.Call (e, args) ->
      let tok = G.fake "call" in
      call_generic env ~void tok eorig e args
  | G.L lit -> ([], mk_e (Literal lit) eorig)
  | G.DotAccess ({ e = N (Id (("var", _), _)); _ }, _, FN (Id ((s, t), id_info)))
    when is_hcl env.lang ->
      (* We need to change all uses of a variable, which looks like a DotAccess, to a name which
         reads the same. This is so that our parameters to our function can properly be recognized
         as tainted by the taint engine.
      *)
      expr_aux env (G.N (Id (("var." ^ s, t), id_info)) |> G.e)
  | G.N _
  | G.DotAccess (_, _, _)
  | G.ArrayAccess (_, _)
  | G.DeRef (_, _) ->
      let ss_lv, lval = lval env g_expr in
      (ss_lv, mk_e (Fetch lval) eorig)
  (* x = ClassName(args ...) in Python *)
  (* ClassName has been resolved to __init__ by the pro engine. *)
  (* Identified and treated as x = New ClassName(args ...) to support
     field sensitivity. See HACK(new) *)
  | G.Assign
      ( ({
           e =
             G.N
               (G.Id ((_, _), { id_type = { contents = Some ret_ty }; _ }) as
                obj);
           _;
         } as obj_e),
        _,
        ({
           e =
             G.Call
               ( {
                   e =
                     ( G.N (Id (_, id_info))
                     (* Module paths are currently parsed into
                        dotaccess so m.ClassName() is completely
                        valid. *)
                     | G.DotAccess (_, _, FN (Id (_, id_info))) );
                   _;
                 },
                 args );
           _;
         } as origin_exp) )
    when is_constructor env ret_ty id_info ->
      let obj' = var_of_name obj in
      let lval, ss =
        class_construction env obj' origin_exp ret_ty id_info args
      in
      (ss, mk_e (Fetch lval) (SameAs obj_e))
  (* Scala [m(k) = v] is sugar for [m.update(k, v)]. The parser
   * faithfully produces [Assign(Call(m, [k]), _, v)] so the surface
   * form [$M($K) = $V] stays distinct from the explicit
   * [$M.update($K, $V)] at the pattern layer. Rewrite the AST to a
   * plain method call before the rhs gets lowered. *)
  | G.Assign
      ({ e = G.Call (receiver, (lb, args_list, rb)); _ }, tok, rhs)
    when env.lang =*= Lang.Scala ->
      let update_callee =
        G.DotAccess
          ( receiver,
            tok,
            G.FN (G.Id (("update", tok), G.empty_id_info ())) )
        |> G.e
      in
      let update_call =
        G.Call (update_callee, (lb, args_list @ [ G.Arg rhs ], rb))
        |> G.e
      in
      expr_aux env ~void update_call
  (* Go [x, ok = <-ch], see [receive_into]. *)
  | G.Assign
      ( ({ e = G.Container (G.Tuple, (_, [ _; _ ], _)); _ } as lhs),
        tok,
        { e = G.OtherExpr (("Receive", rtok), [ G.E ch ]); _ } )
  | G.AssignOp
      ( ({ e = G.Container (G.Tuple, (_, [ _; _ ], _)); _ } as lhs),
        (G.Eq, tok),
        { e = G.OtherExpr (("Receive", rtok), [ G.E ch ]); _ } ) ->
      let ss, ch = channel env rtok ch in
      (ss @ receive_into env ~g_expr lhs tok rtok ch, mk_unit tok eorig)
  | G.Assign (e1, tok, e2) ->
      let ss_e2, exp = expr env e2 in
      let ss_assign, result = assign env ~g_expr e1 tok exp in
      (ss_e2 @ ss_assign, result)
  | G.AssignOp (e1, (G.Eq, tok), e2) ->
      (* AsssignOp(Eq) is used to represent plain assignment in some languages,
       * e.g. Go's `:=` is represented as `AssignOp(Eq)`, and C#'s assignments
       * are all represented this way too. *)
      let ss_e2, exp = expr env e2 in
      let ss_assign, result = assign env ~g_expr e1 tok exp in
      (ss_e2 @ ss_assign, result)
  | G.AssignOp (e1, op, e2) ->
      let ss_e2, exp = expr env e2 in
      let ss_lv, lval = lval env e1 in
      let lvalexp = mk_e (Fetch lval) (SameAs e1) in
      let opexp =
        mk_e
          (Operator (op, [ Unnamed lvalexp; Unnamed exp ]))
          (related_tok (snd op))
      in
      let instr = mk_s (Instr (mk_i (Assign (lval, opexp)) eorig)) in
      (ss_e2 @ ss_lv @ [instr], lvalexp)
  | G.LetPattern (pat, e) ->
      (let_pattern_stmts env ~eorig pat e, mk_unit (G.fake "()") NoOrig)
  (* TODO: Use instead of ExprBlock? But we also have scope for block. *)
  | G.Seq xs -> (
      match List.rev xs with
      | [] -> impossible (G.E g_expr)
      | last :: xs ->
          let xs = List.rev xs in
          let ss_list = List.map (fun x ->
              let ss, _e = expr env x in ss) xs
          in
          let ss_last, e_last = expr env last in
          (List.concat ss_list @ ss_last, e_last))
  | G.Record fields ->
      let ss, e = record env fields in
      (ss, e)
  (* A record updating another value, C# [x with { A = v }], Jsonnet
     [e1 { a: v }], Rust [S { a: v, ..x }]: the fields of the record, and the
     others those of [x]. [x] is an entry before the fields, which take
     precedence over it. A record that does more than set fields is lowered
     as any other [OtherExpr], below. *)
  | G.OtherExpr (("RecordWith", _), [ G.E base; G.E update ])
    when record_sets_fields_only update -> (
      let ss1, x1 = expr env base in
      let ss2, x2 = expr env update in
      match x2.e with
      | RecordOrDict fields ->
          (ss1 @ ss2, mk_e (RecordOrDict (Spread x1 :: fields)) eorig)
      | _ -> todo (G.E g_expr))
  | G.Container (G.Dict, (l, entries, r))
    when AST_modifications.is_lua_array_table env.lang entries ->
      (* Lua array-like table: {1, 2, 3} parsed as Dict with NextArrayIndex keys *)
      let values = AST_modifications.extract_lua_array_values entries in
      let results = List.map (fun v ->
        let ss, e = expr env v in (ss, e)) values in
      let ss = List.concat_map fst results in
      let vs = List.map snd results in
      (ss, mk_e (Composite (CList, (l, vs, r))) eorig)
  | G.Container (G.Dict, xs) ->
      let ss, e = dict env xs g_expr in
      (ss, e)
  | G.Container (G.Array, ((_, elems, _) as xs))
    when AST_modifications.is_php_array_of_pairs env.lang elems ->
      let ss, e = dict env xs g_expr in
      (ss, e)
  | G.Container (kind, xs) ->
      let l, xs, r = xs in
      let results = List.map (fun x ->
        let ss, e = expr env x in (ss, e)) xs in
      let ss = List.concat_map fst results in
      let xs = List.map snd results in
      let kind = composite_kind ~g_expr kind in
      (ss, mk_e (Composite (kind, (l, xs, r))) eorig)
  | G.Comprehension (_op, (_l, (er, clauses), _r)) ->
      comprehension env er clauses
  | G.Lambda fdef ->
      let lval = fresh_lval env ~str:"_tmp_lambda" (snd fdef.fkind) in
      let final_fdef =
        (* NOTE: Reset control-flow labels so that break/continue/recur from
         * the enclosing scope don't bleed into the lambda body. *)
        function_definition (function_body_env env) fdef
      in
      let instr = mk_s (Instr (mk_i (AssignAnon (lval, Lambda final_fdef)) eorig)) in
      ([instr], mk_e (Fetch lval) eorig)
  | G.AnonClass def ->
      (* TODO: should use def.ckind *)
      let tok = Common2.fst3 def.G.cbody in
      let lval = fresh_lval env tok in
      let instr = mk_s (Instr (mk_i (AssignAnon (lval, AnonClass def)) eorig)) in
      ([instr], mk_e (Fetch lval) eorig)
  | G.IdSpecial (spec, tok) -> (
      let opt_var_special =
        match spec with
        | G.This -> Some This
        | G.Super -> Some Super
        | G.Self -> Some Self
        | G.Parent -> Some Parent
        | G.LateStatic -> Some Self
        | _ -> None
      in
      match opt_var_special with
      | Some var_special ->
          let lval = lval_of_base (VarSpecial (var_special, tok)) in
          ([], mk_e (Fetch lval) eorig)
      | None -> impossible (G.E g_expr))
  (* A slice is read into a fresh variable, so a write through the slice, as
   * in [x[1:][0] = e], does not reach the base. [x[n:]], with [n] a
   * non-negative integer literal, is the [Slice n] view; any other slice is
   * an index whose value is a [Range] over the bounds and the step that are
   * present. *)
  | G.SliceAccess (e1orig, (l, (lower, upper, step), _)) ->
      let ss_base, base = nested_lval env l e1orig in
      let ss_bounds, bounds =
        [ lower; upper; step ] |> List.filter_map Fun.id
        |> List_.map (expr env) |> List.split
      in
      let start =
        match (lower, upper, step) with
        | Some { G.e = G.L (G.Int start); _ }, None, None -> (
            match Parsed_int.to_int_opt start with
            | Some n when n >= 0 -> Some n
            | Some _
            | None ->
                None)
        | _ -> None
      in
      let offset =
        match start with
        | Some n -> Slice n
        | None ->
            Index
              (mk_e (Operator ((G.Range, l), mk_unnamed_args bounds)) NoOrig)
      in
      let slice =
        {
          base with
          rev_offset = { o = offset; oorig = eorig } :: base.rev_offset;
        }
      in
      let slice_copy = fresh_lval env l in
      let copy =
        mk_s
          (Instr
             (mk_i
                (Assign (slice_copy, mk_e (Fetch slice) eorig))
                (related_exp g_expr)))
      in
      ( ss_base @ List.concat ss_bounds @ [ copy ],
        mk_e (Fetch slice_copy) eorig )
  (* e1 ? e2 : e3 ==>
   *  pre: lval = e1;
   *       if(lval) { lval = e2 } else { lval = e3 }
   *  exp: lval
   *)
  | G.Conditional (e1_gen, e2_gen, e3_gen) ->
      let tok = G.fake "conditional" in
      let lval = fresh_lval env tok in

      let ss_for_e1, e1 = expr env e1_gen in
      let ss_for_e2, e2 = expr env e2_gen in
      let ss_for_e3, e3 = expr env e3_gen in

      let if_stmt =
        mk_s
          (If
             ( tok,
               e1,
               ss_for_e2 @ [ mk_s (Instr (mk_i (Assign (lval, e2)) NoOrig)) ],
               ss_for_e3 @ [ mk_s (Instr (mk_i (Assign (lval, e3)) NoOrig)) ]
             ))
      in
      (ss_for_e1 @ [if_stmt], mk_e (Fetch lval) eorig)
  | G.Await (tok, e1orig) ->
      let ss_e1, e1 = expr env e1orig in
      let tmp = fresh_lval env tok in
      let instr = mk_s (Instr (mk_i (CallSpecial (Some tmp, (Await, tok), [ Unnamed e1 ])) eorig)) in
      (ss_e1 @ [instr], mk_e (Fetch tmp) NoOrig)
  | G.Yield (tok, e1orig_opt, _) ->
      let ss_yield, yield_args =
        match e1orig_opt with
        | None -> ([], [])
        | Some e1orig ->
            let ss, y = expr env e1orig in
            (ss, [ y ])
      in
      (* In Ruby and Crystal 'yield' calls the block, and its value is what
       * the block returns. In a generator it is what the caller sends in,
       * which the arguments say nothing about. *)
      if env.lang =*= Lang.Ruby || env.lang =*= Lang.Crystal then
        let tmp = fresh_lval env tok in
        let call =
          match env.yield_block with
          | Some block ->
              let block = mk_e (Fetch (lval_of_base (Var block))) NoOrig in
              Call (Some tmp, block, mk_unnamed_args yield_args)
          | None -> CallSpecial (Some tmp, (Yield, tok), mk_unnamed_args yield_args)
        in
        let instr = mk_s (Instr (mk_i call eorig)) in
        (ss_yield @ [instr], mk_e (Fetch tmp) NoOrig)
      else
        let instr = mk_s (Instr (mk_i (CallSpecial (None, (Yield, tok), mk_unnamed_args yield_args)) eorig)) in
        (ss_yield @ [instr], mk_unit tok NoOrig)
  | G.Ref (tok, e1orig) ->
      let ss_e1, e1 = expr env e1orig in
      let tmp = fresh_lval env tok in
      let instr = mk_s (Instr (mk_i (CallSpecial (Some tmp, (Ref, tok), [ Unnamed e1 ])) eorig)) in
      (ss_e1 @ [instr], mk_e (Fetch tmp) NoOrig)
  (* Rust struct expression [S { f1: v1, f2: v2, ..base }]: its value is the
   * record of its fields, updating [base] ([RecordWith]), so the shape layer
   * builds per-field cells and caller-side field-sensitivity survives the
   * struct construction; the default [Composite (Constructor, …)] is
   * positional and collapses fields. A tuple field [S { 0: v }] is the entry
   * of its integer, as its access [s.0] is. *)
  | G.Constructor
      ( _cname,
        ( _,
          [ ({ G.e = G.Record _ | G.OtherExpr (("RecordWith", _), _); _ } as body) ],
          _ ) )
    when env.lang =*= Lang.Rust ->
      (* The record keeps the struct expression as its origin: it is the
         expression that [Implicit_return] marks and that a pattern matches. *)
      let ss, record = expr env body in
      (ss, { record with eorig })
  | G.Constructor (cname, (tok1, esorig, tok2)) ->
      let cname = var_of_name cname in
      let results = List.map (fun eiorig ->
          let ss, e = expr env eiorig in (ss, e)) esorig
      in
      let ss = List.concat_map fst results in
      let es = List.map snd results in
      (ss, mk_e (Composite (Constructor cname, (tok1, es, tok2))) eorig)
  | G.RegexpTemplate ((l, e, r), _opt) ->
      let ss_e, e = expr env e in
      (ss_e, mk_e (Composite (Regexp, (l, [ e ], r))) NoOrig)
  | G.Xml xml -> xml_expr env ~void eorig xml
  | G.Cast (typ, _, e) ->
      let ss_e, e = expr env e in
      (ss_e, mk_e (Cast (typ, e)) eorig)
  | G.Alias (_alias, e) -> expr env e
  | G.LocalImportAll (_module, _tk, e) ->
      (* TODO: what can we do with _module? *)
      expr env e
  | G.Ellipsis _
  | G.TypedMetavar (_, _, _)
  | G.DisjExpr (_, _)
  | G.DeepEllipsis _
  | G.DotAccessEllipsis _ ->
      sgrep_construct (G.E g_expr)
  | G.StmtExpr st -> stmt_expr env ~g_expr st
  (* Go [<-ch] and [ch <- v], see [channel_element] and [sent_element]. *)
  | G.OtherExpr (("Receive", tok), [ G.E ch ]) ->
      let ss, ch = channel env tok ch in
      (ss, mk_e (Fetch (channel_element env tok ch)) eorig)
  | G.OtherExpr (("Send", tok), [ G.E ch; G.E value ]) ->
      let ss_ch, ch = channel env tok ch in
      let ss_value, value = expr env value in
      ( ss_ch @ ss_value
        @ [ mk_s (Instr (mk_i (Assign (sent_element ch, value)) eorig)) ],
        mk_unit tok eorig )
  | G.OtherExpr (("ImplicitObject", tok), []) -> (
      match env.implicit_object with
      | Some e -> ([], e)
      | None -> ([], fixme_exp ToDo (G.E g_expr) (related_tok tok)))
  (* [&.foo] is the block [{ |x| x.foo }]. *)
  | G.OtherExpr (("ImplicitObjectBlock", tok), [ G.E body ]) ->
      let id : G.ident = ("!implicit_object!", tok) in
      let pinfo = G.empty_id_info () in
      let param : exp =
        mk_e (Fetch (lval_of_base (Var (var_of_id_info id pinfo)))) (related_tok tok)
      in
      let fdef : G.function_definition =
        {
          fkind = (G.LambdaKind, tok);
          fparams = Tok.unsafe_fake_bracket [ G.Param { (G.param_of_id id) with pinfo } ];
          frettype = None;
          fbody = G.FBExpr body;
          fattrs = [];
        }
      in
      expr { env with implicit_object = Some param } (G.Lambda fdef |> G.e)
  | G.OtherExpr (("ShortLambda", _), _) when env.lang =*= Lang.Elixir ->
      let lambda_expr = AST_modifications.convert_elixir_short_lambda g_expr in
      expr env lambda_expr
  (* Pipe operator: OtherExpr("PipelineCall", [E call]) is a desugared
   * 'x |> f(a)' => 'f(x, a)', produced by Elixir_to_generic (Elixir) and
   * Php_to_generic (PHP 8.5). The tag preserves the search distinction
   * between a piped and a direct call; for IL/taint we evaluate the inner
   * call transparently.
   * coupling: a language that grows a pipe operator and emits this tag must
   * be added here too, or taint will not flow through its pipes. *)
  | G.OtherExpr (("PipelineCall", _tk), [ G.E inner ])
    when env.lang =*= Lang.Elixir || env.lang =*= Lang.Php ->
      expr env inner
  (* The idea here is that this is like a block, and we only
   * really care about the last expression. *)
  (* TODO: What if a statement creeps in? E.g. an If, `fn`..?
   * What we really must avoid is Block. *)
  | G.OtherExpr
      (* Other cases are macroexpanded to these. TODO: Confirm which. *)
      ((todo_kind,
        tok), any_exprs)
    when env.lang =*= Lang.Clojure && CLJ_ME1.expands_as_block todo_kind ->
    let results =
      List.map
        (fun any_expr ->
          match any_expr with
          | G.E exp ->
              let ss, e = expr env exp in (ss, e)
          | _else_ -> ([], fixme_exp ToDo any_expr (related_tok tok)))
        any_exprs
    in
    let all_ss = List.concat_map fst results in
    let exprs = List.map snd results in
    begin match List.rev exprs with
    | [] -> (all_ss, mk_unit (G.fake "()") NoOrig)
    | e_last :: _e_rest -> (all_ss, e_last)
    end
  (* Clojure loop. *)
  | G.OtherExpr (("Loop", tok),
                 G.E { e = G.OtherExpr
                           (("LoopPatternBindings", lpbs_tok),
                            bindings); _ }
                 :: body_exprs)
    when env.lang =*= Lang.Clojure ->
    let env =
      {env with rec_point_lvals = None; rec_point_label = None}
    in
    let (binding_ss_rev, lvals) =
      List.fold_left
        (fun (ss_acc, lvals) any_expr ->
          match any_expr with
          | G.E {e = G.LetPattern (pat, e); _} ->
            let ss_e, exp = expr env e in
            let lval, new_stmts =
              try
                let pre_ss, lval, post_ss = pattern env pat in
                (Some lval,
                 pre_ss @ [ mk_s (Instr (mk_i (Assign (lval, exp)) eorig)) ] @ post_ss)
              with
              | Fixme (kind, any_generic) ->
                  (None, fixme_stmt kind any_generic)
            in
            begin match lval with
              | Some lval -> (ss_e @ new_stmts) :: ss_acc, lval :: lvals
              | None -> (ss_e @ new_stmts) :: ss_acc, lvals
            end
          | _else_ -> (* This should not happen in our translation *) ss_acc, lvals)
        ([], []) bindings
    in
    let binding_ss = List.concat (List.rev binding_ss_rev) in
    let env =
      { env with rec_point_lvals = Loop_rec_point (List.rev lvals) |> Option.some }
    in
    let _rec_point_label, rec_point_label_stmts, rec_point_env =
      recursion_point_label env lpbs_tok
    in
    let env = rec_point_env in
    let body_results =
      List.map
        (fun any_expr ->
          match any_expr with
          | G.E exp ->
              let ss, e = expr env exp in (ss, e)
          | _else_ -> ([], fixme_exp ToDo any_expr (related_tok tok)))
        body_exprs
    in
    let body_ss = List.concat_map fst body_results in
    let exprs = List.map snd body_results in
    begin match List.rev exprs with
    | [] -> (binding_ss @ rec_point_label_stmts @ body_ss, mk_unit (G.fake "()") NoOrig)
    | e_last :: _e_rest -> (binding_ss @ rec_point_label_stmts @ body_ss, e_last)
    end
  (* Clojure recur. *)
  | G.OtherExpr (("Recur", tok), args)
    when env.lang =*= Lang.Clojure ->
    let recur_ss =
      match env.rec_point_lvals with
      | Some (Loop_rec_point rec_point_lvals) ->
        let rec_point_lvals, args =
        match (List.length rec_point_lvals) - (List.length args) with
        | 0 -> (rec_point_lvals, args)
        (* User did not pass all values for bindings, add nil bindings. *)
        | n when n > 0 ->
          (rec_point_lvals,
           args @ (List.init n (fun _ ->
               G.E (G.L (G.Null (G.fake "nil")) |> G.e))))
        (* User passed more values than expected for bindings; ignore
         * the extra ones. *)
        | n (* < 0 *) -> (List.take n rec_point_lvals, args)
      in
      (* Assign bindings to recursion point lvals. *)
      List.fold_left2
        (fun ss_acc lval arg_expr ->
           let arg = match arg_expr with
             | G.E e -> e
             | _else_ -> impossible (G.E g_expr)
           in
          let ss_arg, arg_exp = expr env arg in
          let instr = mk_s (Instr (mk_i (Assign (lval, arg_exp)) NoOrig)) in
          ss_acc @ ss_arg @ [instr])
        [] rec_point_lvals args
      (* In this case there is one lval, which is where the unique
       * parameter is stored in clojure, ie, before destructuring.
       * TODO: How about short lambdas? *)
      | Some (Fn_rec_point lval) ->
        let args = List_.map (function
            | G.E e -> e
            | _else_ -> impossible (G.E g_expr))
          args
        in
        let ss_cont, arg_container_exp =
          G.Container (G.List, Tok.unsafe_fake_bracket args) |> G.e
          |> expr env
        in
        let instr = mk_s (Instr (mk_i (Assign (lval, arg_container_exp)) NoOrig)) in
        ss_cont @ [instr]
      | _ ->
        impossible (G.E g_expr)
    in
    begin match env.rec_point_label with
      | None ->
        impossible (G.Tk tok)
      | Some lbl ->
        (recur_ss @ [ mk_s (Goto (tok, lbl)) ], mk_unit tok NoOrig)
    end
  (* OtherExpr("Apply", Call) ~> Call(concat [a_1 .. n_k] a_k+1).
   * So the difference is in how we construct the arguments vector. *)
  | G.OtherExpr (("Apply", _tok), [ G.E ({e = Call(e, args); _} as call_exp) ])
    when env.lang =*= Lang.Clojure ->
      let tok = G.fake "call" in
      let arg_list = Tok.unbracket args in
      let arg_list_unwrapped =
        List_.map (function
            | G.Arg expr -> expr
            | _ -> failwith "Expected G.Arg")
          arg_list
      in
      begin match e.G.e, List.rev arg_list_unwrapped with
        | G.IdSpecial _, _ | _, [] ->
          (* No arguments or special, fallback to standard call.
           * TODO: For idSpecial with args, use Call IdSpecial Spread
           * to at least show the correct semantics. *)
          expr env call_exp
        | _, last_arg :: rest_args_rev ->
          let rest_args_container =
                (G.Container
                   (G.List, Tok.unsafe_fake_bracket (List.rev rest_args_rev))
                 |> G.e)
          in
          let apply_arg =
            [ G.Arg (G.opcall (G.Concat, G.fake "concat")
                       [ rest_args_container; last_arg ]) ]
          in
          call_generic env ~void tok eorig e (Tok.unsafe_fake_bracket apply_arg)
      end
  (* Clojure: a kind of macroexpansion (macroexpand-1). *)
  | G.OtherExpr ((todo_kind, tok), _ :: _)
    when env.lang =*= Lang.Clojure && CLJ_ME1.is_macroexpandable todo_kind ->
    (try let macro_expanded = CLJ_ME1.macro_expand_1 (* env? *) g_expr in
    expr env macro_expanded
    with
    | CLJ_ME1.Macroexpansion_error (_msg, any_expr) ->
      ([], fixme_exp ToDo any_expr (related_tok tok))
    | exn -> raise exn)
  (* a first-class callable, as PHP's 'f(...)', is the value of its callee
   * coupling: php_to_generic.ml, Callback_extraction.ml *)
  | G.OtherExpr (("FirstClassCallable", _), [ G.E callee ]) -> expr env callee
  (* Default. *)
  | G.OtherExpr ((str, tok), xs) ->
      let results =
        List.map
          (fun x ->
            match x with
            | G.E e1orig ->
                let ss, e = expr env e1orig in (ss, e)
            | __else__ -> ([], fixme_exp ToDo x (related_tok tok)))
          xs
      in
      let ss = List.concat_map fst results in
      let es = List.map snd results in
      let other_expr = mk_e (Composite (CTuple, (tok, es, tok))) eorig in
      let aux_ss, _, tmp = aux_var ~str env tok other_expr in
      let partial = mk_e (Fetch tmp) (related_tok tok) in
      (ss @ aux_ss, fixme_exp ToDo (G.E g_expr) (related_tok tok) ~partial)
  | G.RawExpr _ -> todo (G.E g_expr)

and expr env ?void e_gen : stmts * exp =
  try expr_aux env ?void e_gen with
  | Fixme (kind, any_generic) ->
      ([], fixme_exp kind any_generic (related_exp e_gen))

and expr_opt env tok : G.expr option -> stmts * exp = function
  | None ->
      let void = G.Unit tok in
      ([], mk_e (Literal void) (related_tok tok))
  | Some e -> expr env e

and expr_lazy_op env op tok arg0 args eorig : stmts * exp =
  let ss0, arg0' = argument env arg0 in
  let (acc_ss, _), args' =
    (* Consider A && B && C, side-effects in B must only take effect `if A`,
     * and side-effects in C must only take effect `if A && B`. In
     * A || B || C they take effect in the else branch instead. *)
    args
    |> List.fold_left_map
         (fun (acc_ss, cond) argi ->
           let ssi, argi' = argument env argi in
           let if_ss =
             if ssi <> [] then
               match op with
               | G.Or -> [ mk_s @@ If (tok, cond, [], ssi) ]
               | _ -> [ mk_s @@ If (tok, cond, ssi, []) ]
             else []
           in
           let condi =
             mk_e (Operator ((op, tok), [ Unnamed cond; argi' ])) eorig
           in
           ((acc_ss @ if_ss, condi), argi'))
         ([], IL_helpers.exp_of_arg arg0')
  in
  (ss0 @ acc_ss, mk_e (Operator ((op, tok), arg0' :: args')) eorig)

and call_generic env ?(void = false) tok eorig e args : stmts * exp =
  call_with_callee env ~void tok eorig (expr env e) args

(* Bash looks the first word of a command up among functions, builtins and
   programs, never among variables, and IL has one namespace for both: the
   callee is identified by the site of its word, so it is not the variable
   of the same identifier. *)
and shell_command_callee env (callee : G.expr) : stmts * exp =
  match callee.G.e with
  | G.N (G.Id (((_, word_tok) as id), id_info)) ->
      let name =
        { ident = id; sid = G.SId.of_site ~file:env.file word_tok; id_info }
      in
      ([], mk_e (Fetch { base = Var name; rev_offset = [] }) (SameAs callee))
  | _ -> expr env callee

and call_with_callee env ~void tok eorig (ss_e, e) args : stmts * exp =
  let ss_args, args = arguments env (Tok.unbracket args) in
  let call_ss, call_exp = call_instr env tok eorig ~void (fun res -> Call (res, e, args)) in
  (ss_e @ ss_args @ call_ss, call_exp)

and call_special _env (x, tok) : call_special * Tok.t =
  ( (match x with
    | G.Op _
    | G.IncrDecr _
    | G.This
    | G.Super
    | G.Self
    | G.Parent
    | G.LateStatic
    | G.InterpolatedElement ->
        impossible (G.E (G.IdSpecial (x, tok) |> G.e))
    (* should be intercepted before *)
    | G.Eval -> Eval
    | G.Typeof -> Typeof
    | G.Instanceof -> Instanceof
    | G.Sizeof -> Sizeof
    | G.ConcatString _kindopt -> Concat
    | G.Spread -> SpreadFn
    | G.Require -> Require
    | G.EncodedString _
    | G.Defined
    | G.HashSplat
    | G.ForOf
    | G.NextArrayIndex ->
        todo (G.E (G.IdSpecial (x, tok) |> G.e))),
    tok )

and composite_kind ~g_expr : G.container_operator -> IL.composite_kind = function
  | G.Array -> CArray
  | G.List -> CList
  | G.Dict -> impossible (E g_expr)
  | G.Set -> CSet
  | G.Tuple -> CTuple

(* TODO: dependency of order between arguments for instr? *)
and arguments env xs : stmts * exp argument list =
  let results = List.map (argument env) xs in
  let ss = List.concat_map fst results in
  let args = List.map snd results in
  (ss, args)

(* The operands of a type test, a type that is a name written as
   [pm_lower_type] writes it, so the two forms of the same test give the same
   condition. *)
and type_test_arguments env (xs : G.argument list) : stmts * exp argument list =
  match xs with
  | [ value; G.ArgType { t = G.TyN name; _ } ] ->
      let ss, value = argument env value in
      (ss, [ value; Unnamed (type_name_lit (G.fake "type") name) ])
  | _ -> arguments env xs

and argument env arg : stmts * exp argument =
  match arg with
  | G.Arg e ->
      let ss, arg = expr env e in
      (ss, Unnamed arg)
  | G.ArgKwd (id, e)
  | G.ArgKwdOptional (id, e) ->
      let ss, arg = expr env e in
      (ss, Named (id, arg))
  | G.ArgType { t = TyExpr e; _ } ->
      let ss, arg = expr env e in
      (ss, Unnamed arg)
  | G.OtherArg ((tag, tok), [ G.E e ]) when String.equal tag G.using_tag ->
      let ss, arg = expr env e in
      (ss, Named ((context_arg, tok), arg))
  | __else__ ->
      let any = G.Ar arg in
      ([], Unnamed (fixme_exp ToDo any (Related any)))

and record env ((_tok, origfields, _) as record_def) : stmts * exp =
  let e_gen = G.Record record_def |> G.e in
  let results =
    List.map
      (fun x ->
        match x with
        | G.F
            {
              s =
                G.DefStmt
                  ( { G.name = G.EN (G.Id (id, id_info)); tparams = None; _ },
                    def_kind );
              _;
            } as forig ->
            let field_name = var_of_id_info id id_info in
            let ss, field_def =
              match def_kind with
              (* TODO: Consider what to do with vtype. *)
              | G.VarDef { G.vinit = Some fdeforig; _ }
              | G.FieldDefColon { G.vinit = Some fdeforig; _ } ->
                  expr env fdeforig
              (* Some languages such as javascript allow function
                 definitions in object literal syntax. *)
              | G.FuncDef fdef ->
                  let lval = fresh_lval env ~str:"_tmp_lambda" (snd fdef.fkind) in
                  (* See NOTE about resetting control-flow labels for lambdas. *)
                  let fdef =
                    function_definition (function_body_env env) fdef
                  in
                  let forig = Related (G.Fld forig) in
                  let instr = mk_s (Instr (mk_i (AssignAnon (lval, Lambda fdef)) forig)) in
                  ([instr], mk_e (Fetch lval) forig)
              | ___else___ -> todo (G.E e_gen)
            in
            (ss, Some (Field (field_name, field_def)))
        (* A field whose key is an expression (Jsonnet [[e]: v], an HCL key
           that is not a name, a Rust tuple field [0: v]) is the entry of that
           key. *)
        | G.F
            {
              s =
                G.DefStmt
                  ( { G.name = G.EDynamic key; tparams = None; _ },
                    ( G.VarDef { G.vinit = Some value; _ }
                    | G.FieldDefColon { G.vinit = Some value; _ } ) );
              _;
            } ->
            let ss_key, key = expr env key in
            let ss_value, value = expr env value in
            (ss_key @ ss_value, Some (Entry (key, value)))
        | G.F
            {
              s =
                G.ExprStmt
                  ( {
                      e =
                        Call
                          ({ e = IdSpecial (Spread, _); _ }, (_, [ Arg e ], _));
                      _;
                    },
                    _ );
              _;
            } ->
            let ss, expression = expr env e in
            (ss, Some (Spread expression))
        | G.F
            {
              s =
                G.ExprStmt
                  ( ({
                       e =
                         Call
                           ( { e = N (Id (id, id_info)); _ },
                             (_, [ Arg { e = Record fields; _ } ], _) );
                       _;
                     } as prior_expr),
                    _ );
              _;
            }
          when is_hcl env.lang ->
            let field_name = var_of_id_info id id_info in
            let ss, field_expr = record env fields in
            (ss, Some
              (Field
                 (field_name, { field_expr with eorig = SameAs prior_expr })))
        | _ when is_hcl env.lang ->
            (* For HCL constructs such as `lifecycle` blocks within a module call, the
                IL translation engine will brick the whole record if it is encountered.
                To avoid this, we will just ignore any unrecognized fields for HCL specifically.
             *)
            Log.warn (fun m ->
                m "%s" (locate "Skipping HCL record field during IL translation"));
            ([], None)
        | G.F _ -> todo (G.E e_gen))
      origfields
  in
  let all_ss = List.concat_map fst results in
  let fields = List.filter_map snd results in
  (all_ss, mk_e (RecordOrDict fields) (SameAs e_gen))

(* Extract a literal field-key identifier from an expression used as
 * an index or an atom/string library-call key. Used by the per-
 * language library-call field-access recognisers to decide when to
 * lower [x.fetch(:k)] / [Map.get(m, :k)] / similar idioms as a
 * [Fetch] with a [Dot] offset. Returns [None] for dynamic keys so
 * callers can fall through to the generic call lowering without
 * losing correctness.
 *
 * The leading [:] is stripped from atom tokens so the produced key
 * matches map-literal entries from the same language consistently:
 * Ruby parses [:body] as a bare ["body"] atom while Elixir keeps
 * the [:] in the token text, and Elixir's keyword-map emitter
 * strips the trailing [:] from keys, so both ends converge on
 * ["body"]. *)
and literal_field_ident (e : G.expr) : G.ident option =
  match e.G.e with
  | G.L (G.Atom (_, (s, tok))) ->
      Some (String_.strip_wrapping_char ':' s, tok)
  | G.L (G.String (_, id, _)) -> Some id
  | _ -> None

(* Extract the head class name from a [G.type_], unwrapping [TyApply]
 * to its inner [TyN]. Returns [None] for types that are not a named
 * class (function types, arrays, tuples, anonymous, …). Used to
 * gate Java [.get]/[.getOrDefault] rewrites on the receiver having
 * a known Map-family type. *)
and type_head_name (ty : G.type_) : string option =
  let name_head = function
    | G.Id ((s, _), _) -> Some s
    | G.IdQualified { name_last = (s, _), _; _ } -> Some s
  in
  match ty.G.t with
  | G.TyN name -> name_head name
  | G.TyApply (inner, _) -> (
      match inner.G.t with
      | G.TyN name -> name_head name
      | _ -> None)
  | _ -> None

(* Read the head class name of [receiver]'s declared type, if any.
 * Relies on [id_info.id_type] being populated by [Naming_AST];
 * currently set for locals and fields with explicit annotation,
 * not for bare parameters. Used to gate language-specific library-
 * call field-access rewrites on the receiver's type family. *)
and receiver_type_head (receiver : G.expr) : string option =
  let id_info_opt =
    match receiver.G.e with
    | G.N (G.Id (_, id_info)) -> Some id_info
    | G.N (G.IdQualified { name_info; _ }) -> Some name_info
    | _ -> None
  in
  match id_info_opt with
  | None -> None
  | Some id_info -> (
      match !(id_info.G.id_type) with
      | None -> None
      | Some ty -> type_head_name ty)

(* Is [receiver] known to have a [java.util.Map]-family type? *)
and java_receiver_is_map (receiver : G.expr) : bool =
  match receiver_type_head receiver with
  | None -> false
  | Some s ->
      List.exists (String.equal s)
        [
          "Map";
          "HashMap";
          "LinkedHashMap";
          "ConcurrentHashMap";
          "Hashtable";
          "Properties";
          "TreeMap";
          "IdentityHashMap";
          "EnumMap";
          "WeakHashMap";
          "SortedMap";
          "NavigableMap";
        ]

(* Is [receiver] known to have a [System.Collections.*.IDictionary]-
 * family type? Covers the mutable generic dictionaries, the
 * read-only views, the concurrent and immutable variants, and the
 * non-generic legacy collections. Non-dictionary receivers fall
 * through to the generic call. *)
and csharp_receiver_is_dictionary (receiver : G.expr) : bool =
  match receiver_type_head receiver with
  | None -> false
  | Some s ->
      List.exists (String.equal s)
        [
          "Dictionary";
          "IDictionary";
          "IReadOnlyDictionary";
          "ConcurrentDictionary";
          "SortedDictionary";
          "SortedList";
          "ImmutableDictionary";
          "ImmutableSortedDictionary";
          "FrozenDictionary";
          "ReadOnlyDictionary";
          "Hashtable";
          "StringDictionary";
          "OrderedDictionary";
          "HybridDictionary";
          "ListDictionary";
          "NameValueCollection";
        ]

(* Is [receiver] known to have a Kotlin [Map] / [MutableMap] family
 * type? Covers the Kotlin stdlib interfaces and the Java collections
 * commonly used via interop. Non-map receivers fall through to the
 * generic call. *)
and kotlin_receiver_is_map (receiver : G.expr) : bool =
  match receiver_type_head receiver with
  | None -> false
  | Some s ->
      List.exists (String.equal s)
        [
          "Map";
          "MutableMap";
          "HashMap";
          "LinkedHashMap";
          "TreeMap";
          "ConcurrentHashMap";
          "ConcurrentMap";
          "SortedMap";
          "NavigableMap";
          "Hashtable";
        ]

(* Is [receiver] known to have a Scala [Map] / [mutable.Map] family
 * type? Covers the stdlib interfaces and the Java collections
 * commonly used via interop. Non-map receivers fall through to the
 * generic call. *)
and scala_receiver_is_map (receiver : G.expr) : bool =
  match receiver_type_head receiver with
  | None -> false
  | Some s ->
      List.exists (String.equal s)
        [
          "Map";
          "MutableMap";
          "HashMap";
          "LinkedHashMap";
          "TreeMap";
          "SortedMap";
          "ConcurrentHashMap";
          "ConcurrentMap";
          "NavigableMap";
          "Hashtable";
          "WeakHashMap";
        ]

(* Walk a [G.argument] list and return the longest prefix of literal
 * field keys together with whatever follows (possibly empty). Used
 * to give partial field-sensitivity to mixed-key accessors like
 * Ruby's [h.dig(:a, :b, x, :c)]: the [:a; :b] prefix is a precise
 * [Fetch] chain, while [x, :c] fall back to a generic call on the
 * intermediate result. *)
and longest_literal_key_prefix (args : G.argument list) :
    G.ident list * G.argument list =
  let rec go acc = function
    | G.Arg e :: rest -> (
        match literal_field_ident e with
        | Some id -> go (id :: acc) rest
        | None -> (List.rev acc, G.Arg e :: rest))
    | other -> (List.rev acc, other)
  in
  go [] args

(* Decode a Ruby library-call field-access. Returns [None] for
 * dynamic keys or unrecognised shapes so the caller can fall back
 * to the generic call lowering. Covers:
 * - [h.fetch(:k)]             → ([:k], [], None)
 * - [h.fetch(:k, default)]    → ([:k], [], Some default)
 * - [obj.send(:m)]            → ([:m], [], None)
 * - [obj.public_send(:m)]     → ([:m], [], None)
 * - [h.dig(:a, :b, …)]        → ([:a; :b; …], [tail_args], None)
 * The [tail_args] list is empty when every [dig] key is literal;
 * when non-empty, the literal prefix is precise and the tail is
 * handed to the generic call as [prefix_lval.dig(tail_args)]. *)
and ruby_field_access_decode (method_name : string) (args : G.arguments) :
    (G.ident list * G.argument list * G.expr option) option =
  let arg_list = Tok.unbracket args in
  match (method_name, arg_list) with
  | ("fetch" | "send" | "public_send"), [ G.Arg key_expr ] -> (
      match literal_field_ident key_expr with
      | Some id -> Some ([ id ], [], None)
      | None -> None)
  | "fetch", [ G.Arg key_expr; G.Arg default_expr ] -> (
      match literal_field_ident key_expr with
      | Some id -> Some ([ id ], [], Some default_expr)
      | None -> None)
  | "dig", (_ :: _ as key_args) ->
      let prefix, tail = longest_literal_key_prefix key_args in
      if List.compare_length_with prefix 0 > 0 then Some (prefix, tail, None)
      else None
  | _ -> None

(* Build the [receiver.id] lval with a single [Dot] offset, for
 * both the field-access read path and the field-write/remove paths. *)
and build_field_lval env ~callee (receiver : G.expr) (id : G.ident) :
    stmts * lval =
  let tok = snd id in
  let ss_recv, recv_lval = nested_lval env tok receiver in
  let field_name =
    {
      ident = id;
      sid = G.SId.unsafe_default;
      id_info = G.empty_id_info ();
    }
  in
  let offset = { o = Dot field_name; oorig = SameAs callee } in
  let field_lval =
    { recv_lval with rev_offset = offset :: recv_lval.rev_offset }
  in
  (ss_recv, field_lval)

(* Extend an existing [lval] with a further [Dot id] offset. Chained
 * callers (Ruby [dig], Elixir [get_in]) fold this over their key
 * list after a [build_field_lval] for the head. *)
and extend_field_lval ~callee (id : G.ident) (lval : lval) : lval =
  let field_name =
    {
      ident = id;
      sid = G.SId.unsafe_default;
      id_info = G.empty_id_info ();
    }
  in
  let offset = { o = Dot field_name; oorig = SameAs callee } in
  { lval with rev_offset = offset :: lval.rev_offset }

(* Emit [Fetch field_lval] with an optional [if tmp == nil then tmp =
 * default] conditional when [default_opt] is [Some]. Shared between
 * single-field access and the chained [dig] / [get_in] paths. *)
and emit_fetch_with_optional_default env ~eorig (field_lval : lval)
    (tok : G.tok) (default_opt : G.expr option) : stmts * exp =
  let field_exp = mk_e (Fetch field_lval) eorig in
  match default_opt with
  | None -> ([], field_exp)
  | Some default_expr ->
      let tmp = fresh_var env tok in
      let tmp_lval = lval_of_base (Var tmp) in
      let assign_field =
        mk_s (Instr (mk_i (Assign (tmp_lval, field_exp)) eorig))
      in
      let ss_default, default_exp = expr env default_expr in
      let null_lit = mk_e (Literal (G.Null tok)) NoOrig in
      let cond_exp =
        mk_e
          (Operator
             ( (G.Eq, tok),
               [
                 Unnamed (mk_e (Fetch tmp_lval) NoOrig);
                 Unnamed null_lit;
               ] ))
          NoOrig
      in
      let then_branch =
        [ mk_s (Instr (mk_i (Assign (tmp_lval, default_exp)) eorig)) ]
      in
      let if_stmt = mk_s (If (tok, cond_exp, then_branch, [])) in
      ( [ assign_field ] @ ss_default @ [ if_stmt ],
        mk_e (Fetch tmp_lval) eorig )

(* Single-field convenience: build [receiver.id] and emit
 * [Fetch ...] with optional default. Used by the per-language
 * library-call recognisers (Ruby [fetch]/[send], Python
 * [get]/[getattr], …) that access one key. *)
and emit_field_access env ~callee ~eorig (receiver : G.expr)
    (id : G.ident) (default_opt : G.expr option) : stmts * exp =
  let ss_recv, field_lval = build_field_lval env ~callee receiver id in
  let ss_rest, result =
    emit_fetch_with_optional_default env ~eorig field_lval (snd id)
      default_opt
  in
  (ss_recv @ ss_rest, result)

(* Precise [m.k = v] lowering that mirrors Java/Kotlin [put] /
 * C# [Add]/[TryAdd] / Kotlin [set] and returns the prior value of
 * [m.k] as these APIs do:
 *   tmp = Fetch m.k
 *   m.k = v
 *   return Fetch tmp
 *)
and emit_field_write_returning_prior env ~callee ~eorig (receiver : G.expr)
    (id : G.ident) (value_expr : G.expr) : stmts * exp =
  let _, key_tok = id in
  let ss_recv, field_lval = build_field_lval env ~callee receiver id in
  let prior_tmp = fresh_lval env key_tok in
  let read_prior =
    mk_s
      (Instr
         (mk_i
            (Assign (prior_tmp, mk_e (Fetch field_lval) eorig))
            eorig))
  in
  let ss_v, ve = expr env value_expr in
  let assign_stmt = mk_s (Instr (mk_i (Assign (field_lval, ve)) eorig)) in
  ( ss_recv @ [ read_prior ] @ ss_v @ [ assign_stmt ],
    mk_e (Fetch prior_tmp) eorig )

(* [m.putIfAbsent(k, v)]: assign only when the key is absent, return
 * the prior value (null when the key was absent, i.e. when the
 * assignment happened):
 *   tmp = Fetch m.k
 *   if tmp == null then m.k = v
 *   return Fetch tmp
 *)
and emit_field_write_if_absent env ~callee ~eorig (receiver : G.expr)
    (id : G.ident) (value_expr : G.expr) : stmts * exp =
  let _, key_tok = id in
  let ss_recv, field_lval = build_field_lval env ~callee receiver id in
  let prior_tmp = fresh_lval env key_tok in
  let read_prior =
    mk_s
      (Instr
         (mk_i
            (Assign (prior_tmp, mk_e (Fetch field_lval) eorig))
            eorig))
  in
  let null_lit = mk_e (Literal (G.Null key_tok)) NoOrig in
  let cond_exp =
    mk_e
      (Operator
         ( (G.Eq, key_tok),
           [
             Unnamed (mk_e (Fetch prior_tmp) NoOrig); Unnamed null_lit;
           ] ))
      NoOrig
  in
  let ss_v, ve = expr env value_expr in
  let then_branch =
    ss_v @ [ mk_s (Instr (mk_i (Assign (field_lval, ve)) eorig)) ]
  in
  let if_stmt = mk_s (If (key_tok, cond_exp, then_branch, [])) in
  ( ss_recv @ [ read_prior; if_stmt ],
    mk_e (Fetch prior_tmp) eorig )

(* [m.remove(k)]: clear the cell and return the prior value:
 *   tmp = Fetch m.k
 *   m.k = null
 *   return Fetch tmp
 *)
and emit_field_remove env ~callee ~eorig (receiver : G.expr) (id : G.ident) :
    stmts * exp =
  let _, key_tok = id in
  let ss_recv, field_lval = build_field_lval env ~callee receiver id in
  let prior_tmp = fresh_lval env key_tok in
  let read_prior =
    mk_s
      (Instr
         (mk_i
            (Assign (prior_tmp, mk_e (Fetch field_lval) eorig))
            eorig))
  in
  let null_lit = mk_e (Literal (G.Null key_tok)) NoOrig in
  let clear =
    mk_s (Instr (mk_i (Assign (field_lval, null_lit)) eorig))
  in
  (ss_recv @ [ read_prior; clear ], mk_e (Fetch prior_tmp) eorig)

(* Kotlin [m.getOrElse(k) { body }]: if [m.k] is missing, invoke the
 * trailing lambda with the key as argument:
 *   tmp = Fetch m.k
 *   if tmp == null then tmp = lambda(k)
 *   return Fetch tmp
 * The lambda parameter [it] is already resolved by the Kotlin parser;
 * synthesising a [G.Call(lambda, [key])] routes through the existing
 * call-arg-to-parameter binding in the taint engine. *)
and emit_field_access_or_lambda env ~callee ~eorig (receiver : G.expr)
    (id : G.ident) (key_expr : G.expr) (lambda_expr : G.expr) :
    stmts * exp =
  let _, key_tok = id in
  let ss_recv, field_lval = build_field_lval env ~callee receiver id in
  let prior_tmp = fresh_lval env key_tok in
  let read_prior =
    mk_s
      (Instr
         (mk_i
            (Assign (prior_tmp, mk_e (Fetch field_lval) eorig))
            eorig))
  in
  let null_lit = mk_e (Literal (G.Null key_tok)) NoOrig in
  let cond_exp =
    mk_e
      (Operator
         ( (G.Eq, key_tok),
           [
             Unnamed (mk_e (Fetch prior_tmp) NoOrig); Unnamed null_lit;
           ] ))
      NoOrig
  in
  let synth_call =
    G.Call (lambda_expr, Tok.unsafe_fake_bracket [ G.Arg key_expr ]) |> G.e
  in
  let ss_lambda_call, lambda_result = expr env synth_call in
  let then_branch =
    ss_lambda_call
    @ [ mk_s (Instr (mk_i (Assign (prior_tmp, lambda_result)) eorig)) ]
  in
  let if_stmt = mk_s (If (key_tok, cond_exp, then_branch, [])) in
  ( ss_recv @ [ read_prior; if_stmt ], mk_e (Fetch prior_tmp) eorig )

and clojure_atom_key_literal (e : G.expr) : exp option =
  (* When [env.lang] is Clojure, a map-literal key like [:body] or
   * [::body] arrives here as [OtherExpr("Atom", [Name IdQualified
   * {name_middle = Some (QDots [(prefix, _)]); name_last = (s, tok)}])],
   * where [prefix] is [":" / "::"] (the auto-resolved-namespace
   * marker) and [s] carries the atom's surface text (still prefixed
   * with a [:]). We need [:body] and [::body] to produce distinct
   * [Ostr] offsets downstream so field-sensitive taint can tell them
   * apart; emit a [String] literal whose text is [prefix ^ bare] so
   * that [:body] stays [":body"] and [::body] stays ["::body"].
   * [G.Atom] cannot currently carry the [:]/[::] distinction, hence
   * the bespoke path here; see the comment on
   * [key_offset_of_pattern] for the matching pattern-side. *)
  match e.G.e with
  | G.OtherExpr
      ( ("Atom", _),
        [
          G.Name
            (G.IdQualified
              {
                name_last = (s, tok), _;
                name_middle = Some (G.QDots [ ((prefix, _), _) ]);
                _;
              });
        ] )
    when String.equal prefix ":" || String.equal prefix "::" ->
      let bare = String_.strip_wrapping_char ':' s in
      Some
        (mk_e
           (Literal (G.String (Tok.unsafe_fake_bracket (prefix ^ bare, tok))))
           (SameAs e))
  (* A quoted symbol, ['x], is a key apart from ["x"] and [:x]. *)
  | G.L (G.Atom (_, (s, tok))) ->
      Some
        (mk_e
           (Literal
              (G.String
                 (Tok.unsafe_fake_bracket (CLJ_ME1.quoted_symbol_key s, tok))))
           (SameAs e))
  | _ -> None

and dict env (_, orig_entries, _) orig : stmts * exp =
  let entry_of_kv korig vorig =
    let ss_v, ve = expr env vorig in
    match
      if env.lang =*= Lang.Clojure then clojure_atom_key_literal korig else None
    with
    | Some ke -> (ss_v, Entry (ke, ve))
    | None ->
        let ss_k, ke = array_key env korig in
        (ss_k @ ss_v, Entry (ke, ve))
  in
  let results =
    List.map
      (fun orig_entry ->
        match orig_entry.G.e with
        | G.Container (G.Tuple, (_, [ korig; vorig ], _)) ->
            entry_of_kv korig vorig
        | G.OtherExpr ((("MapPairArrow" | "MapPairKeyword"), _), [ G.E inner ])
          when env.lang =*= Lang.Elixir ->
            (match inner.G.e with
            | G.Container (G.Tuple, (_, [ korig; vorig ], _)) ->
                entry_of_kv korig vorig
            | _ -> todo (G.E orig))
        (* Python `{**other}` and Ruby `{**other}` unpack a mapping. *)
        | G.Call
            ( { e = G.IdSpecial ((G.Spread | G.HashSplat), _); _ },
              (_, [ G.Arg e ], _) ) ->
            let ss, e' = expr env e in
            (ss, Spread e')
        | __else__ -> todo (G.E orig))
      orig_entries
  in
  let ss = List.concat_map fst results in
  let entries = List.map snd results in
  (ss, mk_e (RecordOrDict entries) (SameAs orig))

and xml_expr env ~void eorig xml : stmts * exp =
  let tok, jsx_name =
    match xml.G.xml_kind with
    | G.XmlClassic (tok, name, _, _)
    | G.XmlSingleton (tok, name, _) ->
        (tok, Some name)
    | G.XmlFragment (tok, _) -> (tok, None)
  in
  let body_results =
    List.map
      (fun x ->
        match x with
        | G.XmlExpr (tok, Some eorig, _) ->
            let ss_e, exp = expr env eorig in
            let aux_ss, _, lval = aux_var env tok exp in
            (ss_e @ aux_ss, Some (mk_e (Fetch lval) (SameAs eorig)))
        | G.XmlXml xml' ->
            let eorig' = SameAs (G.Xml xml' |> G.e) in
            let ss, xml_e = xml_expr env ~void:false eorig' xml' in
            (ss, Some xml_e)
        | G.XmlExpr (_, None, _)
        | G.XmlText _ ->
            ([], None))
      xml.G.xml_body
  in
  let body_ss = List.concat_map fst body_results in
  let filtered_body = List.filter_map snd body_results in
  match jsx_name with
  | Some jsx_name when Lang.is_js env.lang ->
      (* Model `<Foo x={y}>{bar}</Foo>` as `Foo({x: y, children: [bar])`
       *
       * Technically, this should be modeled as `React.createElement(Foo, {x:
       * y}, bar)`, and we should then correctly track taint through the call to
       * `React.createElement`. But realistically we can shortcut that and just
       * model it as a direct call.
       *
       * This works for functional components, which are standard practice these
       * days. In order to correctly model older kinds of React components,
       * we'll need to do more work. *)
      let name_eorig = SameAs (G.N jsx_name |> G.e) in
      let name_lval = name env jsx_name in
      let e = mk_e (Fetch name_lval) name_eorig in
      let attr_results =
        List.map
          (fun x ->
            match x with
            | G.XmlAttr (id, tok, eorig) ->
                (* e.g. <Foo x={y}/> *)
                let attr_name =
                  {
                    ident = id;
                    sid = G.SId.unsafe_default;
                    id_info = G.empty_id_info ();
                  }
                in
                let ss_e, e = expr env eorig in
                let aux_ss, _, lval = aux_var env tok e in
                let e = mk_e (Fetch lval) (SameAs eorig) in
                (ss_e @ aux_ss, Some (Field (attr_name, e)))
            | G.XmlAttrExpr (_l, eorig, _r) ->
                let ss, e = expr env eorig in
                (ss, Some (Spread e))
            | G.XmlEllipsis _ ->
                (* Should never encounter this in a target *)
                ([], None))
          xml.G.xml_attrs
      in
      let attrs_ss = List.concat_map fst attr_results in
      let body_exp =
        mk_e
          (Composite (CArray, Tok.unsafe_fake_bracket filtered_body))
          (Related (G.Xmls xml.G.xml_body))
      in
      let children_field_name =
        {
          ident = ("children", G.fake "children");
          sid = G.SId.unsafe_default;
          id_info = G.empty_id_info ();
        }
      in
      let filtered_fields = List.filter_map snd attr_results in
      let fields = Field (children_field_name, body_exp) :: filtered_fields in
      let fields_orig =
        let attrs = xml.G.xml_attrs |> List_.map (fun attr -> G.XmlAt attr) in
        let body = G.Xmls xml.G.xml_body in
        Related (G.Anys (body :: attrs))
      in
      let record = mk_e (RecordOrDict fields) fields_orig in
      let args = [ Unnamed record ] in
      let call_ss, call_exp = call_instr env tok eorig ~void (fun res -> Call (res, e, args)) in
      (body_ss @ attrs_ss @ call_ss, call_exp)
  | Some _
  | None ->
      let attr_results =
        List.map
          (fun x ->
            match x with
            | G.XmlAttr (_, tok, eorig)
            | G.XmlAttrExpr (tok, eorig, _) ->
                let ss_e, exp = expr env eorig in
                let aux_ss, _, lval = aux_var env tok exp in
                (ss_e @ aux_ss, Some (mk_e (Fetch lval) (SameAs eorig)))
            | _ -> ([], None))
          xml.G.xml_attrs
      in
      let attrs_ss = List.concat_map fst attr_results in
      let filtered_attrs = List.filter_map snd attr_results in
      ( body_ss @ attrs_ss,
        mk_e
          (Composite
             (CTuple, (tok, List.rev_append filtered_attrs filtered_body, tok)))
          (Related (G.Xmls xml.G.xml_body)) )

(* Build a single foreach loop around [inner_body] IL stmts.
 * Adjusted from for_each; used by [comprehension] below. *)
and comprehension_loop env tok_for (pat : G.pattern) (tok_in : tok)
    (collection_expr : G.expr) (inner_body : stmts) : stmts =
  let cont_label_s, break_label_s, env = break_continue_labels env tok_for in
  let ss, e' = expr env collection_expr in
  let next_lval = fresh_lval env tok_in in
  let hasnext_lval = fresh_lval env tok_in in
  let hasnext_call =
    mk_s
      (Instr
         (mk_i
            (CallSpecial
               (Some hasnext_lval, (ForeachHasNext, tok_in), [ Unnamed e' ]))
            (related_tok tok_in)))
  in
  let next_call =
    mk_s
      (Instr
         (mk_i
            (CallSpecial (Some next_lval, (ForeachNext, tok_in), [ Unnamed e' ]))
            (related_tok tok_in)))
  in
  let assign_st =
    pattern_assign_statements env
      (mk_e (Fetch next_lval) (related_tok tok_in))
      ~eorig:(related_tok tok_in) pat
  in
  let cond = mk_e (Fetch hasnext_lval) (related_tok tok_in) in
  ss @
  [ hasnext_call;
    mk_s
        (Loop
           ( tok_in,
             cond,
             next_call :: assign_st @ inner_body @ cont_label_s
             @ [ hasnext_call ] ));
  ]
  @ break_label_s

(* Recursively build nested loops/guards from comprehension clauses,
 * wrapping [inner_body] at the innermost level.
 * Mirrors the MultiForEach nesting in [stmt]. *)
and comprehension_clauses env (clauses : G.for_or_if_comp list)
    (inner_body : stmts) : stmts =
  match clauses with
  | [] -> inner_body
  | G.CompFor (tok_for, pat, tok_in, collection_expr) :: rest ->
      let body = comprehension_clauses env rest inner_body in
      comprehension_loop env tok_for pat tok_in collection_expr body
  | G.CompIf (tok_if, guard_expr) :: rest ->
      let body = comprehension_clauses env rest inner_body in
      let ss, e' = expr env guard_expr in
      ss @ [ mk_s (If (tok_if, e', body, [])) ]

(* Compile a comprehension: create an accumulator, build nested
 * loops from the clause list, append each result to the accumulator. *)
and comprehension env (result_expr : G.expr)
    (clauses : G.for_or_if_comp list) : stmts * exp =
  let tok = G.fake "comprehension" in
  let tmp = fresh_lval ~str:"_comprehension_tmp" env tok in
  let ss_res, e_eres = expr env ~void:false result_expr in
  let e_plus = mk_e (Operator ((G.Plus, Tok.unsafe_fake_tok "+="), [Unnamed e_eres])) NoOrig in
  let append_st = mk_s (Instr (mk_i (Assign (tmp, e_plus)) NoOrig)) in
  let inner_body = ss_res @ [ append_st ] in
  let loop_stmts = comprehension_clauses env clauses inner_body in
  (loop_stmts, mk_e (Fetch tmp) NoOrig)
  
and stmt_expr env ?g_expr st : stmts * exp =
  match st.G.s with
  | G.ExprStmt (eorig, tok) ->
      let ss, e = expr env eorig in
      if effective_implicit_return env eorig then
        let ret_stmt = mk_s (Return (tok, e)) in
        let ss_unit, unit_e = expr_opt env tok None in
        (ss @ [ret_stmt] @ ss_unit, unit_e)
      else (ss, e)
  | G.OtherStmt
      ( OS_Delete,
        ( [ (G.Tk tok as atok); G.E eorig ]
        | [ (G.Tk tok as atok); G.Tk _; G.Tk _; G.E eorig ] (* delete[] *) ) )
    ->
      let ss_e, e = expr env eorig in
      let special = (Delete, tok) in
      let instr = mk_s (Instr (mk_i (CallSpecial (None, special, [ Unnamed e ])) (Related atok))) in
      (ss_e @ [instr], mk_unit tok (Related atok))
  | G.If (tok, cond_e, st1, opt_st2) ->
      (* if cond then e1 else e2
       * -->
       * if cond {
       *   tmp = e1;
       * }
       * else {
       *   tmp = e2;
       * }
       * tmp
       *
       * TODO: Look at RIL (used by Diamondblack Ruby) for insiration,
       *       see https://www.cs.umd.edu/~mwh/papers/ril.pdf.
       *)
      let ss, e' = cond env cond_e in
      let pre_a1, e1 = stmt_expr env st1 in
      let pre_a2, e2 =
        match opt_st2 with
        | Some st2 -> stmt_expr env st2
        | None ->
            (* Coming from OCaml-land we would not expect this to happen... but
             * we got some Ruby examples from r2c's SR team where there is an `if`
             * expression without an `else`... anyways, if it happens we translate
             * what we can, and we fill-in the `else` with a "fixme" node. *)
            ([], fixme_exp ToDo (G.Tk tok) (Related (G.S st)))
      in
      let fresh = fresh_lval env tok in
      let a1 = mk_s (Instr (mk_i (Assign (fresh, e1)) (related_tok tok))) in
      let a2 = mk_s (Instr (mk_i (Assign (fresh, e2)) (related_tok tok))) in
      let if_stmt = mk_s (If (tok, e', pre_a1 @ [ a1 ], pre_a2 @ [ a2 ])) in
      let eorig =
        match g_expr with
        | None -> related_exp (G.e (G.StmtExpr st))
        | Some e_gen -> SameAs e_gen
      in
      (ss @ [if_stmt], mk_e (Fetch fresh) eorig)
  | G.Block (l, block, _) -> (
      (* See 'AST_generic.stmt_to_expr' *)
      match List.rev block with
      | st :: rev_sts ->
          let list_of_lists = List.map (stmt env) (List.rev rev_sts) in
          let prefix_ss = List_.flatten list_of_lists in
          let last_ss, last_e = stmt_expr env st in
          (prefix_ss @ last_ss, last_e)
      (* An empty block evaluates to the unit value (`Unit` in Kotlin, `()`
       * in Rust and Scala, `nil` in Ruby and Elixir). *)
      | [] -> ([], mk_unit l (Related (G.S st))))
  | G.Return (t, eorig, _) ->
      let ss_e, expression = expr_opt env t eorig in
      let ret_stmt = return_or_leave_subshell env t expression in
      let ss_unit, unit_e = expr_opt env t None in
      (ss_e @ [ret_stmt] @ ss_unit, unit_e)
  | G.DefStmt (ent, G.VarDef { G.vinit = Some e; vtype = opt_ty; vtok = _ })
    when def_expr_evaluates_to_value env.lang ->
      let ss_ty, () = type_opt env opt_ty in
      (* We may end up here due to Elixir_to_elixir's parsing. Other languages
       * such as Ruby, Julia, and C seem to result in Assignments, not DefStmts.
       *)
      let ss_e, e = expr env e in
      let ss_lv, lv = lval_of_ent env ent in
      let instr = mk_s (Instr (mk_i (Assign (lv, e)) (Related (G.S st)))) in
      (ss_ty @ ss_e @ ss_lv @ [instr], mk_e (Fetch lv) (related_exp (G.e (G.StmtExpr st))))
  | G.Switch (tok, switch_expr_opt, cases_and_bodies) ->
      (* Switch used as an expression (e.g. Elixir `case`).
       * Mirror the stmt-context Switch handler but lower each case body with
       * stmt_expr so the branch value is captured into a fresh variable. *)
      let ss, translate_case, switch_expr_opt' =
        match switch_expr_opt with
        | Some switch_expr ->
            let ss, switch_expr' = cond env switch_expr in
            (ss, switch_expr_and_case_to_exp switch_expr', Some switch_expr')
        | None -> ([], case_to_exp, None)
      in
      let break_label, break_label_s, switch_env =
        switch_break_label env tok
      in
      let fresh = fresh_lval env tok in
      let lower_body body =
        let pre_ss, e_val = stmt_expr switch_env body in
        let assign =
          mk_s (Instr (mk_i (Assign (fresh, e_val)) (related_tok tok)))
        in
        pre_ss @ [ assign ]
      in
      let jumps, bodies =
        cases_and_bodies_to_stmts switch_env switch_expr_opt' tok break_label
          translate_case lower_body cases_and_bodies
      in
      let eorig =
        match g_expr with
        | None -> related_exp (G.e (G.StmtExpr st))
        | Some e_gen -> SameAs e_gen
      in
      (ss @ jumps @ bodies @ break_label_s, mk_e (Fetch fresh) eorig)
  (* Bash: the redirections of a command, then the command, whose value is
   * the value of the statement *)
  | G.OtherStmtWithStmt (G.OSWS_Redirection, [ G.E objorig ], stmt1) ->
      let ss_redirections, command_env = redirections env objorig in
      let ss, e = stmt_expr command_env stmt1 in
      (ss_redirections @ ss, e)
  (* Bash: the value of a subshell, as '$(...)', is that of its statement *)
  | G.OtherStmtWithStmt
      (((G.OSWS_Subshell | G.OSWS_Shell_program _) as op), anys, stmt1) ->
      let eorig =
        match g_expr with
        | None -> related_exp (G.e (G.StmtExpr st))
        | Some e_gen -> SameAs e_gen
      in
      in_subshell env eorig (fun (body_env : env) ->
          let body_env = shell_program_env body_env op in
          let ss, e = subshell_value body_env op stmt1 in
          (shell_program_start body_env op anys @ ss, e))
  | __else__ ->
      (* In any case, let's make sure the statement is in the IL translation
       * so that e.g. taint can do its job. *)
      let new_stmts = stmt env st in
      (* Do not raise a [Fixme] here: it would lose new_stmts.
       * Instead, produce the fixme expression directly. *)
      let gany = match g_expr with
        | None -> G.E (G.e (G.StmtExpr st))
        | Some e_gen -> G.E e_gen
      in
      let eorig_for_fixme = related_exp (match g_expr with
        | None -> G.e (G.StmtExpr st)
        | Some e_gen -> e_gen)
      in
      (new_stmts, fixme_exp ToDo gany eorig_for_fixme)

(*****************************************************************************)
(* Exprs and instrs *)
(*****************************************************************************)
and lval_of_ent env ent : stmts * lval =
  match ent.G.name with
  | G.EN (G.Id (id, idinfo)) -> ([], lval_of_id_info id idinfo)
  | G.EN name -> lval env (G.N name |> G.e)
  | G.EDynamic eorig -> lval env eorig
  | G.EPattern (PatId (id, id_info)) -> lval env (G.N (Id (id, id_info)) |> G.e)
  (* Why not more here, if we are to support more patterns? *)
  | G.EPattern _ -> (
      let any = G.En ent in
      log_fixme ToDo any;
      let toks = AST_generic_helpers.ii_of_any any in
      match toks with
      | [] -> raise Impossible
      | x :: _ -> ([], fresh_lval env x))
  | G.OtherEntity _ -> (
      let any = G.En ent in
      log_fixme ToDo any;
      let toks = AST_generic_helpers.ii_of_any any in
      match toks with
      | [] -> raise Impossible
      | x :: _ -> ([], fresh_lval env x))

(* alt: could use H.cond_to_expr and reuse expr *)
and cond env cond_e : stmts * exp =
  match cond_e with
  | G.Cond e -> expr env e
  | G.OtherCond
      ( todok,
        [
          (Def (ent, VarDef { G.vinit = Some e; vtype = opt_ty; vtok = _ })
           as def);
        ] ) ->
      let ss_ty, _ = type_opt env opt_ty in
      (* e.g. C/C++: `if (const char *tainted_or_null = source("PATH"))` *)
      let ss_e, e' = expr env e in
      let ss_lv, lv = lval_of_ent env ent in
      let instr = mk_s (Instr (mk_i (Assign (lv, e')) (Related def))) in
      (ss_ty @ ss_e @ ss_lv @ [instr], mk_e (Fetch lv) (Related (G.TodoK todok)))
  (* Bash: 'until' runs its body while its condition fails *)
  | G.OtherCond ((kind, tok), [ G.E e ])
    when String.equal kind H.shell_until_kind ->
      expr env (G.opcall (G.Not, tok) [ e ])
  | G.OtherCond (categ, xs) ->
      let e = G.OtherExpr (categ, xs) |> G.e in
      log_fixme ToDo (G.E e);
      expr env e

and for_var_or_expr_list env xs : stmts =
  List.concat_map
    (fun x ->
      match x with
      | G.ForInitExpr e ->
          let ss, _eIGNORE = expr env e in
          ss
      | G.ForInitVar (ent, vardef) -> (
          (* copy paste of VarDef case in stmt *)
          match vardef with
          | { G.vinit = Some e; vtype = opt_ty; vtok = _ } ->
              let ss1, e' = expr env e in
              let ss2, () = type_opt env opt_ty in
              let ss_lv, lv = lval_of_ent env ent in
              ss1 @ ss2 @ ss_lv
                @ [
                    mk_s (Instr (mk_i (Assign (lv, e')) (Related (G.En ent))));
                  ]
          | _ -> []))
    xs

(*****************************************************************************)
(* Parameters *)
(*****************************************************************************)
and parameters env params : param list =
  params |> Tok.unbracket
  |> List_.mapi (fun idx gparam ->
       match gparam with
       (* a context parameter takes no positional argument, only a context
        * argument (IL.context_arg), also without a name, as in Scala's
        * `(using Ctx)` *)
       | G.Param { pname; pinfo; pdefault; _ } when H.is_context_param gparam ->
           let pname =
             match pname with
             | Some i -> var_of_id_info i pinfo
             | None ->
                 (* a name no source parameter has, one per position *)
                 fresh_var env
                   ~str:(Printf.sprintf "!context_param!%d" idx)
                   (G.fake G.using_tag)
           in
           ParamContext { pname; pdefault }
       | G.Param { pname = Some i; pinfo; pdefault; pattrs; _ }
         when List.exists
                (function
                  | G.KeywordAttr (G.KeywordOnly, _) -> true
                  | _ -> false)
                pattrs ->
           ParamKwd { pname = var_of_id_info i pinfo; pdefault }
       | G.Param { pname = Some i; pinfo; pdefault; _ } ->
           let pname = var_of_id_info i pinfo in
           (* Clojure/Elixir/OCaml encode multi-clause functions with a
              single synthetic !!_implicit_param! that already receives the
              CList of actual arguments (the call site wraps them). Keep it
              as a plain positional Param so the signature layer binds the
              CList directly instead of re-wrapping it. *)
           Param { pname; pdefault }
       | G.ParamRest (_, { pname = Some i; pinfo; pdefault; _ }) ->
           ParamRest { pname = var_of_id_info i pinfo; pdefault }
       | G.ParamPattern (pat, { pname = Some i; pinfo; pdefault; _ }) ->
           (* The synthetic [!!_implicit_param!] binder from
            * [implicit_param_classic] becomes the IL name_param. Rename
            * it to [!!_implicit_param!_idx] so multiple destructuring
            * params in the same function get distinguishable Arg entries
            * in the taint signature layer; the [is_implicit_param] prefix
            * check still recognises the indexed form. The inner pattern
            * is lowered separately by [function_definition] as a
            * [pattern_assign_statements] prelude over this name. *)
           let _, tk = i in
           let i = G.implicit_param_id_indexed idx tk in
           let pname = var_of_id_info i pinfo in
           ParamPattern ({ pname; pdefault }, pat)
       | G.ParamReceiver { pname = Some i; pinfo; pdefault; _ } ->
           ParamReceiver { pname = var_of_id_info i pinfo; pdefault }
       (* Ruby/PHP block parameter: &callback -> OtherParam("Ref", [Pa(Param(...))]) *)
       | G.OtherParam (("Ref", _), [ G.Pa (G.Param { pname = Some i; pinfo; pdefault; _ }) ])
         ->
           Param { pname = var_of_id_info i pinfo; pdefault }
       (* Ruby, Crystal: the anonymous block parameter '&' takes the block
        * like a named one does *)
       | G.OtherParam (("Ref", t), []) ->
           Param { pname = fresh_var env ~str:"block" t; pdefault = None }
       | G.ParamHashSplat (_, { pname = Some i; pinfo; pdefault; _ }) ->
           (* **kwargs in Python / **opts in Ruby: treat as rest param *)
           ParamRest { pname = var_of_id_info i pinfo; pdefault }
       | G.Param { pname = None; _ }
       | G.ParamReceiver { pname = None; _ }
       | G.ParamRest (_, _)
       | G.ParamHashSplat (_, _)
       | G.ParamEllipsis _
       | G.OtherParam (_, _) ->
           ParamFixme (* TODO *)
       | G.ParamPattern (_, { pname = None; _ }) ->
           (* Every [G.ParamPattern] is built via [implicit_param_classic]
            * which always sets [pname = Some ...]. This case cannot be
            * reached from any current parser. *)
           ParamFixme)

(*****************************************************************************)
(* Type *)
(*****************************************************************************)

and type_ env (ty : G.type_) : stmts * G.type_ =
  (* Expressions inside types also need to be analyzed.
   *
   * E.g., in C we need to be able to do const prop here:
   *
   *     int x = 3;
   *     int arr[x]; // should match 'int arr[3]'
   *)
  let ss_exps, exps =
    match ty.t with
    | G.TyArray ((_, Some e, _), _)
    | G.TyExpr e ->
        let ss, expression = expr env e in
        (ss, [ expression ])
    | __TODO__ -> ([], [])
  in
  let tok = G.fake "type" in
  let aux_ss_list =
    List.map
      (fun e ->
        let aux_ss, x, y = aux_var ~force:true ~str:"_type" env tok e in
        (aux_ss, (x, y)))
      exps
  in
  let aux_ss = List.concat_map fst aux_ss_list in
  (ss_exps @ aux_ss, ty)

and type_opt env opt_ty : stmts * unit =
  match opt_ty with
  | None -> ([], ())
  | Some ty ->
      let ss, _ = type_ env ty in
      (ss, ())

(*****************************************************************************)
(* Statement *)
(*****************************************************************************)

(* The target of a jump to the n-th enclosing level of [labels], the
 * innermost first. *)
and nth_enclosing_label (env : env) (labels : label list) (n : int) :
    label option =
  if n < 1 then None
  else
    match List.nth_opt labels (n - 1) with
    | Some lbl -> Some lbl
    | None when jump_level_beyond_loops_is_outermost env.lang ->
        List_.last_opt labels
    | None -> None

(* A `break v` or `next v` with no enclosing loop: a return of [v], or of
 * unit without a value, from the function being lowered. *)
and return_jump_value env tok (lbl_ident : G.label_ident) : stmts =
  let ss, e =
    match lbl_ident with
    | G.LDynamic v -> expr env v
    | _ -> expr_opt env tok None
  in
  ss @ [ mk_s (Return (tok, e)) ]

(* A `return` leaves the subshell that runs it, if any, and else the
 * function, which returns its output when its result is that output, not
 * the exit status [e]. *)
and return_or_leave_subshell (env : env) (tok : Tok.t) (e : exp) : IL.stmt =
  match (env.shell.subshell_exit, env.command_output) with
  | Some exit_label, _ -> mk_s (Goto (tok, exit_label))
  | None, Some output -> mk_s (Return (tok, mk_e (Fetch output) NoOrig))
  | None, None -> mk_s (Return (tok, e))

(* The arguments of a call, each of whose positional arguments runs in a
 * Bash subshell *)
and subshell_arguments (env : env) (args : G.argument list) :
    stmts * exp argument list =
  let rev_ss, args =
    args
    |> List.fold_left_map
         (fun (rev_ss : stmts list) (arg : G.argument) ->
           match arg with
           | G.Arg e ->
               let ss_e, e =
                 in_subshell env (SameAs e) (fun (body_env : env) -> expr body_env e)
               in
               (ss_e :: rev_ss, Unnamed e)
           | _ ->
               let ss_a, args = arguments env [ arg ] in
               (ss_a :: rev_ss, List.hd args))
         []
  in
  (List.concat (List.rev rev_ss), args)

(* A Bash simple command, a call of its words, its prefix assignments and
 * its standard input. A command whose first word is a literal calls that
 * word with the list of the other words, which a function of that name
 * receives as its positional parameters (H.call_of_shell_command); another
 * command calls the hidden function of the command with its words. Bash
 * runs a function only when the first word refers to it: 'command f',
 * 'sudo f' and the other wrappers call the wrapper, which runs a builtin or
 * a program f. The standard input is the named argument [stdin_argument],
 * located at the operator that connects it: taint on the standard input
 * reaches the command, as a sink or a sanitizer of the command, and its
 * output, the value of the call, as an argument does. A builtin or a program
 * that ignores its standard input does not take it. The builtins that read
 * variables assign them the standard input, and a fresh value when it is
 * unknown. These facts are those of the command that the wrappers run
 * (Shell.wrapper_length), and none holds for a function of the program,
 * which runs in place of a builtin or a program of its name
 * (H.shell_command_runs_function). *)
and command (env : env) ~(void : bool) (eorig : orig) (callee : G.expr)
    (args : G.argument list G.bracket) : stmts * exp =
  let ss_callee, callee', call_args =
    match H.call_of_shell_command callee (Tok.unbracket args) with
    | Some (name, positional_parameters) ->
        let _, prefix_assignments =
          H.shell_split_arguments (Tok.unbracket args)
        in
        let ss_callee, callee' = shell_command_callee env name in
        (ss_callee, callee', positional_parameters @ prefix_assignments)
    | None ->
        let ss_callee, callee' = expr env callee in
        (ss_callee, callee', Tok.unbracket args)
  in
  let ss_args, il_args = arguments env call_args in
  let words = H.shell_arguments_of_call (Tok.unbracket args) in
  let wrapper_words = List_.map Shell.of_expr words in
  let wrapped = Shell.wrapper_length wrapper_words in
  (* the name of the builtin or the program that runs, its token and its
     arguments *)
  let name =
    match
      ( List.drop wrapped words,
        List.drop wrapped wrapper_words )
    with
    | _ when H.shell_command_runs_function callee -> None
    | w :: words, Literal name :: texts ->
        Some
          ( name,
            H.first_info_of_any (G.E w),
            words,
            List_.map Shell.literal texts )
    | _ -> None
  in
  let ignores_stdin, writes_stdout =
    match name with
    | Some (name, _, _, texts) ->
        ( Shell.ignores_stdin name,
          Shell.writes_stdout name texts )
    | None -> (false, true)
  in
  let stdin_args =
    match env.shell.stdin with
    | Some (tok, value) when not ignores_stdin ->
        [ Named ((stdin_argument, Tok.fake_tok tok stdin_argument), value) ]
    | Some _
    | None ->
        []
  in
  let vars =
    match name with
    | Some (name, name_tok, words, _) ->
        Shell.input_variables name name_tok words
    | None -> []
  in
  (* a builtin that reads variables writes nothing to the standard output *)
  let output =
    match (env.shell.stdout, vars) with
    | Some output, [] when writes_stdout -> Some output
    | Some _, _
    | None, _ ->
        None
  in
  let call_ss, call_e =
    call_instr env (G.fake "call") eorig
      ~void:(void && Option.is_none output)
      (fun (res : lval option) -> Call (res, callee', il_args @ stdin_args))
  in
  let write =
    match output with
    | Some output -> write_output output call_e
    | None -> []
  in
  let assigns =
    vars
    |> List.concat_map (fun (var : G.ident) ->
           let ss_lval, lval =
             lval env (G.N (G.Id (var, G.empty_id_info ())) |> G.e)
           in
           let value =
             match env.shell.stdin with
             | Some (_, value) -> value
             | None -> mk_e (Fetch (fresh_lval env (snd var))) NoOrig
           in
           ss_lval @ [ mk_s (Instr (mk_i (Assign (lval, value)) eorig)) ])
  in
  (ss_callee @ ss_args @ call_ss @ assigns @ write, call_e)

(* The statements that start [output], the output of a stage or of a
 * substitution, empty *)
and empty_output (output : lval) : stmts =
  [
    mk_s
      (Instr
         (mk_i
            (Assign
               ( output,
                 mk_e
                   (Literal
                      (G.String (Tok.unsafe_fake_bracket ("", G.fake ""))))
                   NoOrig ))
            NoOrig));
  ]

(* The statement that adds [value], the output of a command, to [output] *)
and write_output (output : lval) (value : exp) : stmts =
  [
    mk_s
      (Instr
         (mk_i
            (Assign
               ( output,
                 mk_e
                   (Operator
                      ( (G.Concat, G.fake "output"),
                        [ Unnamed (mk_e (Fetch output) NoOrig); Unnamed value ]
                      ))
                   NoOrig ))
            NoOrig));
  ]

(* A Bash pipeline, its commands [operands] followed by the flags of its
 * pipes: each command runs in its own subshell, with the output of the
 * previous one as its standard input; the output of the commands of a
 * stage is collected in a variable of the stage, and that of the last one
 * is the output of the pipeline, as in '$(a | b)' *)
and pipeline (env : env) (tok : Tok.t) (eorig : orig)
    (operands : G.argument list) :
    stmts * exp =
  let commands, flags = H.shell_split_arguments operands in
  let ss_flags, _ = arguments env flags in
  let stage (stdin : (Tok.t * exp) option) (stdout : lval option) (e : G.expr)
      : stmts * exp =
    in_subshell
      { env with shell = { env.shell with stdin; stdout } }
      (SameAs e)
      (fun (body_env : env) -> expr body_env e)
  in
  (* the stages before the last one, each with the output of the previous
     one, and the standard input of the last one *)
  let rec stages (rev_ss : stmts list) (stdin : (Tok.t * exp) option)
      (commands : G.expr list) : stmts * exp =
    match commands with
    | [] -> (List.concat (List.rev rev_ss), mk_unit tok eorig)
    | [ e ] ->
        let ss, value = stage stdin env.shell.stdout e in
        (List.concat (List.rev (ss :: rev_ss)), { value with eorig })
    | e :: rest ->
        let output = fresh_lval env tok in
        let ss, _ = stage stdin (Some output) e in
        stages
          ((empty_output output @ ss) :: rev_ss)
          (Some (tok, mk_e (Fetch output) (SameAs e)))
          rest
  in
  let ss, value = stages [] env.shell.stdin commands in
  (ss @ ss_flags, value)

(* The statements of the redirections [redirections] of a Bash command, a
 * call of !sh_redirect!, and the environment of the command, after its last
 * redirections of the standard input and output: the standard input is the
 * value of a here-string or a here-document or the output of '<(...)' after
 * '<', is kept after '< /dev/stdin' and '<&0', and is unknown after another
 * file or descriptor; the standard output is kept after '> /dev/stdout' and
 * '>&1', and is not collected after another file or descriptor *)
and redirections (env : env) (redirections : G.expr) : stmts * env =
  match redirections.e with
  | G.Call (callee, (_, args, _)) ->
      let ss_callee, callee' = expr env callee in
      let ss_args, il_args = arguments env args in
      let call_ss, _ =
        call_instr env (G.fake "redirect") (SameAs redirections) ~void:true
          (fun (res : lval option) -> Call (res, callee', il_args))
      in
      let process_substitution (e : G.expr) : bool =
        match e.e with
        | G.Call (callee, _) -> (
            match H.shell_construct_of_callee callee with
            | Some H.Proc_subst -> true
            | Some _
            | None ->
                false)
        | _ -> false
      in
      let stdin, stdout =
        List.fold_left2
          (fun ((stdin, stdout) : (Tok.t * exp) option * lval option)
               (arg : G.argument) (il_arg : exp argument) ->
            match (arg, il_arg) with
            | G.ArgKwdOptional ((key, tok), target), Named (_, value) ->
                let stdin =
                  match
                    (Shell.input_of_redirection key, H.shell_literal target)
                  with
                  | Some Shell.Input_value, _ -> Some (tok, value)
                  | Some Shell.Input_file, Some "/dev/stdin"
                  | Some Shell.Input_descriptor, Some "0" ->
                      stdin
                  | Some Shell.Input_file, _ when process_substitution target
                    ->
                      Some (tok, value)
                  | Some (Shell.Input_file | Shell.Input_descriptor), _ ->
                      None
                  | None, _ -> stdin
                in
                let stdout =
                  match
                    (Shell.output_of_redirection key, H.shell_literal target)
                  with
                  | Some Shell.Output_file, Some "/dev/stdout"
                  | Some Shell.Output_descriptor, Some "1"
                  | None, _ ->
                      stdout
                  | Some (Shell.Output_file | Shell.Output_descriptor), _ ->
                      None
                in
                (stdin, stdout)
            | _ -> (stdin, stdout))
          (env.shell.stdin, env.shell.stdout) args il_args
      in
      ( ss_callee @ ss_args @ call_ss,
        { env with shell = { env.shell with stdin; stdout } } )
  | _ ->
      let ss, _ = expr env redirections in
      (ss, env)

(* The operands of a pipeline, a | b | c, which nests to the left: the
 * commands of a pipe in the first operand are those of the pipeline, each
 * run in its own subshell, followed by the flags of the pipes, as '|&' *)
and pipeline_operands (args : G.argument list) : G.argument list =
  match args with
  | G.Arg
      {
        e = G.Call ({ e = G.IdSpecial (G.Op G.Pipe, _); _ }, (_, inner, _));
        _;
      }
    :: rest ->
      let commands, flags = H.shell_split_arguments (pipeline_operands inner) in
      List_.map (fun (e : G.expr) -> G.Arg e) commands @ rest @ flags
  | _ -> args

(* The statements of a Bash subshell, [lower] in the environment of the
 * subshell, which returns the statements before and after its exit label:
 * its jumps stay in it, and its assignments are restored after it. The
 * statements start and end at the labels that [subshell_copies] of an
 * enclosing subshell skips. *)
and subshell_stmts (env : env) (lower : env -> stmts * stmts) : stmts =
  let exit_label, body_env = subshell_env env in
  let body, after_exit = lower body_env in
  let ss = body @ [ mk_s (Label exit_label) ] @ after_exit in
  let saves, restores = subshell_copies env ss in
  subshell_bounded env (saves @ ss @ restores)

(* The start of a shell program run by a shell of its own: the variables
 * of the shell that runs it that the program reads and does not inherit,
 * which [anys] lists, are empty *)
and shell_program_start (env : env) (op : G.other_stmt_with_stmt_operator)
    (anys : G.any list) : stmts =
  match op with
  | G.OSWS_Shell_program _ ->
      List.concat_map
        (fun (any : G.any) ->
          match any with
          | G.E ({ e = G.N (G.Id ((_, tok), _)); _ } as var) ->
              let ss, lval = lval env var in
              let empty =
                mk_e (Literal (G.String (tok, ("", tok), tok))) NoOrig
              in
              ss @ [ mk_s (Instr (mk_i (Assign (lval, empty)) NoOrig)) ]
          | _ -> [])
        anys
  | _ -> []

(* The environment of the statement of a subshell [op]: a shell program
 * runs in a shell of its own, outside the functions of the file, and does
 * not read the standard input around it: the script of a here-document is
 * the standard input of its shell, and the program of a Dockerfile
 * instruction the argument of 'sh -c'. The expansions of the script of a
 * here-document with an unquoted delimiter, which the shell of the file
 * runs with that standard input, are lowered in this environment too, so
 * they do not read it. *)
and shell_program_env (env : env) (op : G.other_stmt_with_stmt_operator) :
    env =
  match op with
  | G.OSWS_Shell_program _ ->
      {
        env with
        inside_function = false;
        shell = { env.shell with stdin = None };
      }
  | _ -> env

(* The value of the statement [st] of a subshell: that of its last
 * statement. For the script of a here-document, it is the text that the
 * shell of the script reads: a constant when the delimiter is quoted, and
 * else the concatenation of the values of the statements of the script,
 * which are those of their commands; the value of a compound statement
 * does not include its expansions. *)
and subshell_value (env : env) (op : G.other_stmt_with_stmt_operator)
    (st : G.stmt) : stmts * exp =
  match (op, st.s) with
  | G.OSWS_Shell_program G.Heredoc_expanded, G.Block (_, sts, _) ->
      let ss, values = List.split (List_.map (stmt_expr env) sts) in
      ( List_.flatten ss,
        mk_e
          (Operator
             ( (G.Concat, G.fake "script"),
               List_.map (fun (e : exp) -> Unnamed e) values ))
          NoOrig )
  | G.OSWS_Shell_program G.Heredoc_literal, _ ->
      let tok = G.fake "script" in
      (stmt env st, mk_e (Literal (G.String (tok, ("", tok), tok))) NoOrig)
  | _ -> stmt_expr env st

(* The statements [ss] of a subshell between the labels that
 * [subshell_copies] of an enclosing subshell skips *)
and subshell_bounded (env : env) (ss : stmts) : stmts =
  let enter = fresh_label env ~label:subshell_enter_label (G.fake "subshell") in
  let leave = fresh_label env ~label:subshell_leave_label (G.fake "subshell") in
  let bounds = !(env.shell.subshell_bounds) in
  env.shell.subshell_bounds :=
    {
      enters = SIdSet.add (snd enter) bounds.enters;
      leaves = SIdSet.add (snd leave) bounds.leaves;
    };
  [ mk_s (Label enter) ] @ ss @ [ mk_s (Label leave) ]

(* The value of [lower] in a Bash subshell. The value is computed after the
 * exit label; it is copied to a fresh variable before the assignments of
 * the subshell are restored, and is the value itself when the subshell
 * restores none. *)
and in_subshell (env : env) (eorig : orig) (lower : env -> stmts * exp) :
    stmts * exp =
  let exit_label, body_env = subshell_env env in
  let body, e = lower body_env in
  let ss = body @ [ mk_s (Label exit_label) ] in
  match subshell_copies env ss with
  | [], [] -> (subshell_bounded env ss, { e with eorig })
  | saves, restores ->
      let value = fresh_lval env (G.fake "subshell") in
      let copy = mk_s (Instr (mk_i (Assign (value, e)) NoOrig)) in
      ( subshell_bounded env (saves @ ss @ [ copy ] @ restores),
        mk_e (Fetch value) eorig )

(* The environment of the statement of a Bash subshell: a `break` or a
 * `continue` there does not reach the loops of the shell that runs it, and
 * a `return` or an `exit` ends the subshell, at [exit_label]. The loops of
 * the statement have their own labels. *)
and subshell_env (env : env) : label * env =
  let exit_label =
    fresh_label env ~label:subshell_exit_label (G.fake "subshell")
  in
  ( exit_label,
    {
      env with
      break_labels = [];
      cont_labels = [];
      shell = { env.shell with subshell_exit = Some exit_label };
    } )

and break_continue_labels env tok : stmts * stmts * env =
  let cont_label = fresh_label env ~label:"__loop_continue" tok in
  let break_label = fresh_label env ~label:"__loop_break" tok in
  let st_env =
    {
      env with
      break_labels = break_label :: env.break_labels;
      cont_labels = cont_label :: env.cont_labels;
    }
  in
  let cont_label_s = [ mk_s (Label cont_label) ] in
  let break_label_s = [ mk_s (Label break_label) ] in
  (cont_label_s, break_label_s, st_env)

(* The channel of a Go send or receive, evaluated once. *)
and channel env tok (ch : G.expr) : stmts * lval =
  let ss, ch = expr env ch in
  match ch.e with
  | Fetch lval -> (ss, lval)
  | _ ->
      let aux_ss, _, lval = aux_var env tok ch in
      (ss @ aux_ss, lval)

(* A Go channel is a container of its elements. [<-ch] reads one at an index
   that is not known: it is [ch[e]], with [e] a fresh variable, so an element
   is at the offset [*] of the channel. *)
and channel_element env tok (ch : lval) : lval =
  let index =
    mk_e (Fetch (lval_of_base (Var (fresh_var ~str:"element" env tok)))) NoOrig
  in
  { ch with rev_offset = { o = Index index; oorig = NoOrig } :: ch.rev_offset }

(* [ch <- v] adds an element to the channel and leaves those already sent: it
   is [ch[] = v]. *)
and sent_element (ch : lval) : lval =
  { ch with rev_offset = { o = Append; oorig = NoOrig } :: ch.rev_offset }

(* [lhs = <-ch]. In the Go form [x, ok = <-ch], [x] receives the element and
   [ok] is a Boolean that says whether a send delivered it. *)
and receive_into env ~(g_expr : G.expr) (lhs : G.expr) tok rtok (ch : lval) :
    stmts =
  let element = mk_e (Fetch (channel_element env rtok ch)) (SameAs g_expr) in
  match lhs.e with
  | G.Container (G.Tuple, (_, [ x; ok ], _)) ->
      let delivered =
        mk_e (Fetch (lval_of_base (Var (fresh_var ~str:"delivered" env rtok)))) NoOrig
      in
      fst (assign env ~g_expr x tok element) @ fst (assign env ~g_expr ok tok delivered)
  | _ -> fst (assign env ~g_expr lhs tok element)

(* Go [select]: on entry every channel operand and every sent value is
   evaluated once, in source order; then one case is chosen, which the
   analysis does not decide, and only that case sends or receives, a receive
   assigning its left side there, before its body. [default] runs when no
   case is chosen; without it [select] waits for a case, so one of them
   runs. *)
and select env tok (cases_and_bodies : G.case_and_body list) : stmts =
  let _break_label, break_label_s, select_env = switch_break_label env tok in
  (* the statements run on entry, and those run once the case is chosen *)
  let communication (comm : G.expr) : stmts * stmts =
    match comm.e with
    | G.OtherExpr (("Receive", rtok), [ G.E ch ]) ->
        let ss, _ch = channel env rtok ch in
        (ss, [])
    | G.Assign (lhs, atok, { e = G.OtherExpr (("Receive", rtok), [ G.E ch ]); _ })
      ->
        let ss, ch = channel env rtok ch in
        (ss, receive_into select_env ~g_expr:comm lhs atok rtok ch)
    | G.OtherExpr (("Send", stok), [ G.E ch; G.E value ]) ->
        let ss_ch, ch = channel env stok ch in
        let ss_value, value = expr env value in
        ( ss_ch @ ss_value,
          [ mk_s (Instr (mk_i (Assign (sent_element ch, value)) (SameAs comm))) ] )
    | _ ->
        let ss, _ = expr env comm in
        (ss, [])
  in
  let entry, cases, default =
    cases_and_bodies
    |> List.fold_left
         (fun (entry, cases, default) (case_and_body : G.case_and_body) ->
           match case_and_body with
           | G.CasesAndBody ([ G.CaseEqualExpr (ctok, comm) ], body) ->
               let on_entry, on_choice = communication comm in
               (entry @ on_entry, cases @ [ (ctok, on_choice, body) ], default)
           | G.CasesAndBody ([ G.Default _ ], body) -> (entry, cases, Some body)
           | G.CasesAndBody _
           | G.CaseEllipsis _ ->
               todo (G.S (G.Switch (tok, None, [ case_and_body ]) |> G.s)))
         ([], [], None)
  in
  let chosen_case ((_ : Tok.t), (on_choice : stmts), (body : G.stmt)) : stmts =
    on_choice @ stmt select_env body
  in
  (* the cases that may not be chosen, and what runs when none of them is *)
  let cases, otherwise =
    match (default, List.rev cases) with
    | Some body, _ -> (cases, stmt select_env body)
    | None, last :: rev_cases -> (List.rev rev_cases, chosen_case last)
    | None, [] -> ([], [])
  in
  let chosen =
    List.fold_right
      (fun (((ctok : Tok.t), _, _) as case) (otherwise : stmts) ->
        let choice =
          mk_e (Fetch (lval_of_base (Var (fresh_var ~str:"select_case" env ctok)))) NoOrig
        in
        [ mk_s (If (ctok, choice, chosen_case case, otherwise)) ])
      cases otherwise
  in
  entry @ chosen @ break_label_s

and switch_break_label env tok : label * stmts * env =
  let break_label = fresh_label env ~label:"__switch_break" tok in
  let switch_env =
    if break_skips_switch env.lang then env
    else { env with break_labels = break_label :: env.break_labels }
  in
  (break_label, [ mk_s (Label break_label) ], switch_env)

and recursion_point_label env tok : label * stmts * env =
  let rec_point_label = fresh_label env ~label:"__rec_point" tok in
  let rec_point_env =
    { env with rec_point_label = Some rec_point_label }
  in
  (rec_point_label, [ mk_s (Label rec_point_label) ], rec_point_env)

and implicit_return env eorig tok : stmts =
  (* We always expect a value from an expression that is implicitly
   * returned, so void is set to false here.
   *)
  let ss, e = expr env ~void:false eorig in
  let ret = mk_s (Return (tok, e)) in
  ss @ [ ret ]

and expr_stmt env (eorig : G.expr) tok : IL.stmt list =
  (* optimize? pass context to expr when no need for return value? *)
  let ss, e = expr env ~void:true eorig in

  (* Some expressions may return unit, and if we call aux_var below, not only
   * is it extraneous, but it also interferes with implicit return analysis.
   *
   * For example,
   *   call f()
   *   tmp = unit
   * interferes with implicit return analysis, because the analysis walks
   * backwards from the exit node to mark the first instr node it sees on each
   * path.
   *
   * If we have
   *   call f()
   *   tmp = unit
   * then `unit` will be marked as a returning expression when we actually
   * want to mark `f()`, so we must avoid creating `tmp = unit` following
   * a function call that doesn't expect results.
   *)
  let aux_ss =
    match e.e with
    | Literal (G.Unit _) -> []
    | _else_ ->
        let aux_ss, _, _ = aux_var env tok e in
        aux_ss
  in

  match ss @ aux_ss with
  | [] ->
      (* This case may happen when we have a function like
       *
       *   function some_function(some_var) {
       *     some_var
       *   }
       *
       * the `some_var` will not show up in the CFG. Neither expr
       * nor aux_var will cause nodes to be created.
       *
       * This is typically OK, because it doesn't make sense to write
       * `some_var` for side-effects.
       *
       * The issue is that for some languages
       * when `some_var` is the last evaluated expression in the function,
       * `some_var` is also implicitly returned from the function. In this case
       * `some_var` actually means `return some_var`, so there should be a return
       * node in the CFG.
       *
       * We'd like to always create an IL node here as a fake "no-op" assignment
       *   tmp = some_var
       * because we'd like to mark some_var's eorig as an implicit return node
       * so later we can convert
       *   some_var
       * to
       *   return some_var
       * when some_var is marked as an implicit return node.
       *
       * If some_var isn't a returning expression, we have created an unneeded node
       * but it doesn't affect correctness.
       *)
      let var = fresh_var env tok in
      let lval = lval_of_base (Var var) in
      let fake_i = mk_i (Assign (lval, e)) NoOrig in
      [ mk_s (Instr fake_i) ]
  | ss'' -> ss''

and class_construction env obj origin_exp ty cons_id_info args :
    lval * stmt list =
  (* We encode `obj = new T(args)` as `obj = new obj.T(args)` so that taint
     analysis knows that the reciever when calling `T` is the variable
     `obj`. It's kinda hacky but works for now. *)
  let lval = lval_of_base (Var obj) in
  let ss1, args' = arguments env (Tok.unbracket args) in
  let opt_cons =
    let* cons = mk_class_constructor_name ty cons_id_info in
    let cons' = var_of_name cons in
    let cons_exp =
      mk_e
        (Fetch { lval with rev_offset = [ { o = Dot cons'; oorig = NoOrig } ] })
        (SameAs (G.N cons |> G.e))
      (* THINK: ^^^^^ We need to construct a `SameAs` eorig here because Pro
       * looks at the eorig, but maybe it shouldn't? *)
    in
    Some cons_exp
  in
  let ss2, ty = type_ env ty in
  ( lval,
    ss1 @ ss2
    @ [
        mk_s
          (Instr (mk_i (New (lval, ty, opt_cons, args')) (SameAs origin_exp)));
      ] )

and stmt_aux env st : stmts =
  match st.G.s with
  | G.ExprStmt (eorig, tok) -> (
      match eorig with
      | _ when effective_implicit_return env eorig ->
          implicit_return env eorig tok
      (* Python's yield statement functions similarly to a return
         statement but with the added capability of saving the
         function's state. While this analogy isn't entirely precise,
         we currently treat it as a return statement for simplicity's
         sake. *)
      | { e = Yield (_, Some e, _); _ } when env.lang =*= Lang.Python ->
          implicit_return env e tok
      | _ -> expr_stmt env eorig tok)
  | G.DefStmt
      ( { name = EN obj; _ },
        G.VarDef
          {
            G.vinit =
              Some ({ e = G.New (_tok, ty, cons_id_info, args); _ } as new_exp);
            _;
          } ) ->
      (* x = new T(args) *)
      (* HACK(new): Because of field-sensitivity hacks, we need to know to which
       * variable are we assigning the `new` object, so we intercept the assignment. *)
      let obj' = var_of_name obj in
      let _, new_stmts =
        class_construction env obj' new_exp ty cons_id_info args
      in
      new_stmts
  (* Destructuring declaration, e.g. `(uint256 a, uint256 b) = f();`. Without
   * this case [lval_of_ent] hands back a throwaway [fresh_lval], so none of
   * the variables the pattern binds are ever assigned in the IL and no
   * dataflow can reach them. Lower through [let_pattern_stmts], the same
   * lowering [G.LetPattern] uses; only the type has no slot there. *)
  | G.DefStmt
      ( { name = G.EPattern pat; _ },
        G.VarDef { G.vinit = Some e; vtype = opt_ty; vtok = _ } )
    when is_destructuring_pattern pat ->
      let ss_ty, () = type_opt env opt_ty in
      ss_ty
      @ let_pattern_stmts (assign_pattern_env env) ~eorig:(Related (G.S st))
          pat e
  | G.DefStmt (ent, G.VarDef { G.vinit = Some e; vtype = opt_ty; vtok = _ }) ->
      let ss1, e' = expr env e in
      let ss_lv, lv = lval_of_ent env ent in
      let ss2, () = type_opt env opt_ty in
      ss1 @ ss_lv @ ss2 @ [ mk_s (Instr (mk_i (Assign (lv, e')) (Related (G.S st)))) ]
  | G.DefStmt (ent, G.VarDef { G.vinit = None; vtype = Some ty; vtok = _ })
    when env.lang =*= Lang.Cpp ->
      (* Handle C++ constructor calls like: User user(taintedInput) *)
      (match ty.t with
      | G.TyFun (params, return_ty) ->
          (match ent.name, return_ty.t with
          | G.EN (G.Id (var_name, var_info)), G.TyN (G.Id (_, class_info)) ->
              (* This is a C++ constructor: ClassName varName(args) *)
              let obj' = var_of_name (G.Id (var_name, var_info)) in
              (* Convert params to argument expressions *)
              let args = List.map (fun param ->
                match param with
                | G.Param { ptype; _ } ->
                    (match ptype with
                    | Some { t = G.TyN (G.Id (arg_name, arg_info)); _ } ->
                        G.Arg (G.N (G.Id (arg_name, arg_info)) |> G.e)
                    | _ ->
                        (* Fallback for complex parameter types *)
                        G.Arg (G.N (G.Id (("_unknown", Tok.unsafe_fake_tok ""), G.empty_id_info ())) |> G.e)
                    )
                | _ ->
                    (* Fallback for non-Param parameter types *)
                    G.Arg (G.N (G.Id (("_unknown", Tok.unsafe_fake_tok ""), G.empty_id_info ())) |> G.e)
              ) params in
              (* Create fake New expression for class_construction *)
              let fake_new_exp = G.New (Tok.unsafe_fake_tok "", return_ty, class_info, (Tok.unsafe_fake_tok "", args, Tok.unsafe_fake_tok "")) |> G.e in
              let _, new_stmts =
                class_construction env obj' fake_new_exp return_ty class_info (Tok.unsafe_fake_tok "", args, Tok.unsafe_fake_tok "")
              in
              new_stmts
          | _ ->
              (* Not a constructor pattern, fall back to type analysis *)
              let ss, _ = type_ env ty in
              ss
          )
      | _ ->
          (* Not TyFun, fall back to type analysis *)
          let ss, _ = type_ env ty in
          ss
      )
  | G.DefStmt (_ent, G.VarDef { G.vinit = None; vtype = Some ty; vtok = _ }) ->
      (* We want to analyze any expressions in 'ty'. *)
      let ss, _ = type_ env ty in
      ss
  | G.DefStmt ({ G.name = G.EDynamic lhs; _ }, G.FuncDef fdef) ->
      let ss_lambda, rhs = expr env (G.Lambda fdef |> G.e) in
      let ss_assign, _ = assign env ~g_expr:lhs lhs (snd fdef.fkind) rhs in
      ss_lambda @ ss_assign
  | G.DefStmt (ent, G.FuncDef fdef) when env.inside_function ->
      (* Translate nested function declarations as lambda assignments so that
       * the CFG builder extracts them into lambdas_cfgs, enabling the taint
       * engine to propagate closure-captured variables through them. *)
      let ss_lv, lv = lval_of_ent env ent in
      let il_fdef =
        (* See NOTE about resetting control-flow labels for lambdas. *)
        function_definition (function_body_env env) fdef
      in
      ss_lv @ [ mk_s (Instr (mk_i (AssignAnon (lv, Lambda il_fdef)) (Related (G.S st)))) ]
  | G.DefStmt def -> [ mk_s (MiscStmt (DefStmt def)) ]
  | G.DirectiveStmt dir -> [ mk_s (MiscStmt (DirectiveStmt dir)) ]
  | G.Block xs ->
      let xs = xs |> Tok.unbracket in
      List.concat_map (stmt env) xs
  (* Rust: if let Some(x) = some_x { ... } etc. *)
  (* TODO: Handle LetChain too, see Parse_rust_tree_sitter. *)
  | G.If (tok, G.OtherCond (("LetCond", _tk), [G.P pat; G.E e]), st1, st2)
    when env.lang =*= Lang.Rust ->
    (* Convert to switch(e) { pat -> if_branch, _ -> else_branch }. *)
    let cond_opt = Some (G.Cond e) in
    let if_case_and_body =
      G.CasesAndBody ([ G.Case (G.fake "case", pat) ], st1)
    in
    let cases_and_bodies =
      match st2 with
      | Some st2 ->
          [
            if_case_and_body;
            G.CasesAndBody ([ G.Case (G.fake "case", G.PatWildcard (G.fake "_")) ], st2);
          ]
      | None -> [ if_case_and_body ]
    in
    let switch =
      G.Switch (tok, cond_opt, cases_and_bodies) |> G.s
    in
    stmt env switch
  | G.If (tok, cond_e, st1, st2) ->
      let ss, e' = cond env cond_e in
      let st1 = stmt env st1 in
      let st2 = List.concat_map (stmt env) (Option.to_list st2) in
      ss @ [ mk_s (If (tok, e', st1, st2)) ]
  | G.Switch (tok, Some (G.OtherCond (("Select", _), [])), cases_and_bodies) ->
      select env tok cases_and_bodies
  | G.Switch (tok, switch_expr_opt, cases_and_bodies) ->
      let ss, translate_case, switch_expr_opt' =
        match switch_expr_opt with
        | Some switch_expr ->
            let ss, switch_expr' = cond env switch_expr in
            (ss, switch_expr_and_case_to_exp switch_expr', Some switch_expr')
        | None -> ([], case_to_exp, None)
      in
      let break_label, break_label_s, switch_env =
        switch_break_label env tok
      in

      let jumps, bodies =
        cases_and_bodies_to_stmts switch_env switch_expr_opt' tok break_label translate_case
          (stmt switch_env) cases_and_bodies
      in
      ss @ jumps @ bodies @ break_label_s
  | G.While (tok, e, st) ->
      let cont_label_s, break_label_s, st_env =
        break_continue_labels env tok
      in
      let ss, e' = cond env e in
      let st = stmt st_env st in
      ss @ [ mk_s (Loop (tok, e', st @ cont_label_s @ ss)) ] @ break_label_s
  | G.DoWhile (tok, st, e) ->
      let cont_label_s, break_label_s, st_env =
        break_continue_labels env tok
      in
      let st = stmt st_env st in
      let ss, e' = expr env e in
      st @ ss
        @ [ mk_s (Loop (tok, e', st @ cont_label_s @ ss)) ]
        @ break_label_s
  | G.For (tok, G.ForEach (pat, tok2, e), st) ->
      for_each env tok (pat, tok2, e) st
  | G.For (_, G.MultiForEach [], st) -> stmt env st
  | G.For (_, G.MultiForEach (FEllipsis _ :: _), _) ->
      sgrep_construct (G.S st)
  | G.For (tok, G.MultiForEach (FECond (fr, tok2, e) :: for_eachs), st) ->
      let loop = G.For (tok, G.MultiForEach for_eachs, st) |> G.s in
      let st = G.If (tok2, Cond e, loop, None) |> G.s in
      for_each env tok fr st
  | G.For (tok, G.MultiForEach (FE fr :: for_eachs), st) ->
      for_each env tok fr (G.For (tok, G.MultiForEach for_eachs, st) |> G.s)
  | G.For (tok, G.ForClassic (xs, eopt1, eopt2), st) ->
      let cont_label_s, break_label_s, st_env =
        break_continue_labels env tok
      in
      let ss1 = for_var_or_expr_list env xs in
      let st = stmt st_env st in
      let ss2, cond_e =
        match eopt1 with
        | None ->
            let vtrue = G.Bool (true, tok) in
            ([], mk_e (Literal vtrue) (related_tok tok))
        | Some e -> expr env e
      in
      let next =
        match eopt2 with
        | None -> []
        | Some e ->
            let ss, _eIGNORE = expr env e in
            ss
      in
      ss1 @ ss2
        @ [ mk_s (Loop (tok, cond_e, st @ cont_label_s @ next @ ss2)) ]
        @ break_label_s
  | G.For (_, G.ForEllipsis _, _) -> sgrep_construct (G.S st)
  (* TODO: repeat env work of controlflow_build.ml *)
  | G.Continue (tok, lbl_ident, _) -> (
      match lbl_ident with
      | G.LNone -> (
          match env.cont_labels with
          | [] when jumps_outside_loops_return env.lang -> return_jump_value env tok lbl_ident
          | [] -> impossible (G.Tk tok)
          | lbl :: _ -> [ mk_s (Goto (tok, lbl)) ])
      | G.LId lbl -> [ mk_s (Goto (tok, label_of_label lbl)) ]
      | G.LDynamic _
        when List.is_empty env.cont_labels && jumps_outside_loops_return env.lang ->
          return_jump_value env tok lbl_ident
      | G.LInt _
      | G.LDynamic _ ->
          todo (G.S st))
  | G.Break (tok, lbl_ident, _) -> (
      match lbl_ident with
      | G.LNone -> (
          match env.break_labels with
          | [] when jumps_outside_loops_return env.lang -> return_jump_value env tok lbl_ident
          | [] -> impossible (G.Tk tok)
          | lbl :: _ -> [ mk_s (Goto (tok, lbl)) ])
      | G.LId lbl -> [ mk_s (Goto (tok, label_of_label lbl)) ]
      | G.LInt (i, _) -> (
          match List.nth_opt env.break_labels i with
          | None -> impossible (G.Tk tok)
          | Some lbl -> [ mk_s (Goto (tok, lbl)) ])
      | G.LDynamic _
        when List.is_empty env.break_labels && jumps_outside_loops_return env.lang ->
          return_jump_value env tok lbl_ident
      | G.LDynamic _ -> impossible (G.Tk tok))
  | G.Label (lbl, st) ->
      let lbl = label_of_label lbl in
      let st = stmt env st in
      [ mk_s (Label lbl) ] @ st
  | G.Goto (tok, lbl, _sc) ->
      let lbl = lookup_label lbl in
      [ mk_s (Goto (tok, lbl)) ]
  | G.Return (tok, eopt, _) ->
      let ss, e = expr_opt env tok eopt in
      ss @ [ return_or_leave_subshell env tok e ]
  | G.Assert (tok, args, _) ->
      let ss, args = arguments env (Tok.unbracket args) in
      let special = (Assert, tok) in
      (* less: wrong e? would not be able to match on Assert, or
       * need add sorig:
       *)
      ss
      @ [
          mk_s
            (Instr
               (mk_i (CallSpecial (None, special, args)) (Related (G.S st))));
        ]
  | G.Throw (tok, e, _) ->
      let ss, e = expr env e in
      ss @ [ mk_s (Throw (tok, e)) ]
  | G.OtherStmt (G.OS_Go, [G.E call]) ->
      expr_stmt env call G.sc
  | G.OtherStmt (G.OS_ThrowNothing, [ G.Tk tok ]) ->
      (* Python's `raise` without arguments *)
      let eorig = related_tok tok in
      let todo_exp = fixme_exp ToDo (G.Tk tok) eorig in
      [ mk_s (Throw (tok, todo_exp)) ]
  | G.OtherStmt
      (G.OS_ThrowFrom, [ G.E from; G.S ({ s = G.Throw _; _ } as throw_stmt) ])
    ->
      (* Python's `raise E1 from E2` *)
      let todo_stmt = fixme_stmt ToDo (G.E from) in
      let rest = stmt_aux env throw_stmt in

      todo_stmt @ rest
  | G.Try (_tok, try_st, catches, opt_else, opt_finally) ->
      try_catch_else_finally env ~try_st ~catches ~opt_else ~opt_finally
  | G.WithUsingResource (_, stmt1, stmt2) ->
      let stmt1 = List.concat_map (stmt env) stmt1 in
      let stmt2 = stmt env stmt2 in
      stmt1 @ stmt2
  | G.DisjStmt _ -> sgrep_construct (G.S st)
  | G.OtherStmtWithStmt (G.OSWS_With, [ G.E manager_as_pat ], body) ->
      let opt_pat, manager =
        (* Extract <manager> and <pat> from `with <manager> as <pat>`;
         * <manager> is an expression that evaluates to a context manager,
         * <pat> is optional. *)
        match manager_as_pat.G.e with
        | G.LetPattern (pat, manager) -> (Some pat, manager)
        | _ -> (None, manager_as_pat)
      in
      python_with_stmt env manager opt_pat body
  | G.OtherStmtWithStmt
      (((G.OSWS_Subshell | G.OSWS_Shell_program _) as op), anys, stmt1) ->
      subshell_stmts env (fun (body_env : env) ->
          let body_env = shell_program_env body_env op in
          (shell_program_start body_env op anys @ stmt body_env stmt1, []))
  (* Bash: the redirections of a command, then the command *)
  | G.OtherStmtWithStmt (G.OSWS_Redirection, [ G.E objorig ], stmt1) ->
      let ss, command_env = redirections env objorig in
      ss @ stmt command_env stmt1
  (* Java: synchronized (E) S *)
  | G.OtherStmtWithStmt (G.OSWS_Block _, [ G.E objorig ], stmt1) ->
      (* TODO: Restrict this to a syncrhonized block ? *)
      let ss, _TODO_obj = expr env objorig in
      let new_stmts = stmt env stmt1 in
      ss @ new_stmts
  (* Rust: unsafe block *)
  | G.OtherStmtWithStmt (G.OSWS_Block ("Unsafe", tok), [], stmt1) ->
      let todo_stmt = fixme_stmt ToDo (G.TodoK ("unsafe_block", tok)) in
      let new_stmts = stmt env stmt1 in
      todo_stmt @ new_stmts
  | G.OtherStmt (OS_Async, [ G.S stmt1 ]) ->
      let todo_stmt = fixme_stmt ToDo (G.TodoK ("async", G.fake "async")) in
      let new_stmts = stmt env stmt1 in
      todo_stmt @ new_stmts
  | G.OtherStmt _
  | G.OtherStmtWithStmt _ ->
      todo (G.S st)
  | G.RawStmt _ -> todo (G.S st)

and for_each env tok (pat, tok2, e) st : stmts =
  let cont_label_s, break_label_s, st_env = break_continue_labels env tok in
  let ss, e' = expr env e in
  let st = stmt st_env st in
  let next_lval = fresh_lval env tok2 in
  let hasnext_lval = fresh_lval env tok2 in
  let hasnext_call =
    mk_s
      (Instr
         (mk_i
            (CallSpecial
               (Some hasnext_lval, (ForeachHasNext, tok2), [ Unnamed e' ]))
            (related_tok tok2)))
  in
  let next_call =
    mk_s
      (Instr
         (mk_i
            (CallSpecial (Some next_lval, (ForeachNext, tok2), [ Unnamed e' ]))
            (related_tok tok2)))
  in
  (* same semantic? or need to take Ref? or pass lval
   * directly in next_call instead of using intermediate next_lval?
   *)
  let assign_st =
    pattern_assign_statements env
      (mk_e (Fetch next_lval) (related_tok tok2))
      ~eorig:(related_tok tok2) pat
  in
  let cond = mk_e (Fetch hasnext_lval) (related_tok tok2) in

  (ss @ [ hasnext_call ])
  @ [
      mk_s
        (Loop
           ( tok,
             cond,
             [ next_call ] @ assign_st @ st @ cont_label_s
             @ [ (* ss @ ?*) hasnext_call ] ));
    ]
  @ break_label_s

(* TODO: Maybe this and the following function could be merged *)
and switch_expr_and_case_to_exp switch_expr env (case : G.case) : stmts * exp =
  (* If there is a scrutinee, the cases are expressions we need to check for equality with the scrutinee  *)
  match case with
  | G.Case (tok, G.PatLiteral l) ->
      ( [],
        case_value_test env.lang tok ~eorig:(related_tok tok) switch_expr
          (mk_e (Literal l) (related_tok tok)) )
  | G.Case (_tok, (G.OtherPat ((tag, _), [ E _ ]) as pat))
    when Option.is_some (relational_pattern_operator tag) ->
      (* Relational pattern (`case < 0:`) or Kotlin range test
       * (`in 1..5 ->`): a structural cond, not an
       * equality. Route it through [pattern_match_cond], which rebuilds
       * [switch_expr <op> rhs]. Must come before the generic
       * [OtherPat (_, [E c])] equality shortcut below, which would
       * otherwise turn it into [switch_expr == rhs]. *)
      pattern_match_cond env switch_expr pat
  (* A Crystal implicit-object call ([when .even?]) is a condition, not a
   * value to compare with the scrutinee. *)
  | G.Case (_tok, (G.OtherPat (("ImplicitObjectCall", _), [ E _ ]) as pat)) ->
      pattern_match_cond env switch_expr pat
  (* A spread among the values of a case ([when *[1, 2]] in Ruby) stands for
   * each of its elements: the case matches if one of them does. *)
  | G.Case
      ( tok,
        G.OtherPat
          ( _,
            [
              E
                {
                  e =
                    G.Call
                      ( { e = G.IdSpecial (G.Spread, _); _ },
                        ( _,
                          [
                            G.Arg
                              {
                                e =
                                  G.Container
                                    ((G.Array | G.List | G.Tuple), (_, elements, _));
                                _;
                              };
                          ],
                          _ ) );
                  _;
                };
            ] ) ) ->
      let ss, tests =
        List.fold_left
          (fun (ss, tests) (element : G.expr) ->
            let element_ss, element = expr env element in
            ( ss @ element_ss,
              tests
              @ [ case_value_test env.lang tok ~eorig:(related_tok tok) switch_expr element ] ))
          ([], []) elements
      in
      let test =
        match tests with
        | [] -> mk_e (Literal (G.Bool (false, tok))) (related_tok tok)
        | [ test ] -> test
        | _ -> mk_e (Operator ((G.Or, tok), mk_unnamed_args tests)) (related_tok tok)
      in
      (ss, test)
  | G.Case (tok, G.OtherPat (_, [ E c ]))
  | G.CaseEqualExpr (tok, c) ->
      let c_ss, c' = expr env c in
      (c_ss, case_value_test env.lang tok ~eorig:(related_tok tok) switch_expr c')
  | G.Default tok ->
      (* Default is not tested: cases_and_bodies_to_stmts leaves it out
         of the cases it tests and sends control to it when they all fail.
      *)
      impossible (G.Tk tok)
  | G.Case (_tok, pat) ->
      (* Generic structural cond via [pattern_match_cond]: covers
       * [PatLiteral] (when nested), [PatList]/[PatTuple] (length +
       * per-slot recursion) and [PatType]. A PatWhen
       * guard is not part of this condition: [case_tests]
       * tests it after the bindings of its pattern. *)
      pattern_match_cond env switch_expr pat
  | G.OtherCase ((_todo_categ, tok), _any) ->
      ([], fixme_exp ToDo (G.Tk tok) (related_tok tok))

and case_to_exp env (case : G.case) : stmts * exp =
  (* If we have no scrutinee, the cases are boolean expressions *)
  match case with
  | G.Case (tok, G.PatLiteral l) -> ([], { e = Literal l; eorig = related_tok tok })
  | G.Case (_, G.OtherPat (_, [ E c ]))
  | G.CaseEqualExpr (_, c) ->
      expr env c
  | G.Default tok ->
      (* Default is not tested: cases_and_bodies_to_stmts leaves it out
         of the cases it tests and sends control to it when they all fail.
      *)
      impossible (G.Tk tok)
  (* TODO: Other patterns? Maybe not worth it. *)
  | G.Case (tok, _) -> ([], fixme_exp ToDo (G.Tk tok) (related_tok tok))
  | G.OtherCase ((_, tok), _) -> ([], fixme_exp ToDo (G.Tk tok) (related_tok tok))

(* The assignments of a subshell do not reach the shell that runs it: each
 * variable that [ss] assigns is copied before [ss] and restored after, as
 * is a function that [ss] defines, an AssignAnon of its name. The
 * temporaries of the lowering are left out. *)
and subshell_copies (env : env) (ss : stmts) : stmts * stmts =
  (* the assignments of [ss] outside the subshells that it runs, which
   * restore their own: [depth] is the number of subshells that the
   * statement is in *)
  let bounds = !(env.shell.subshell_bounds) in
  let rec assigned (acc : NameSet.t) (ss : stmts) : NameSet.t =
    snd
      (List.fold_left
         (fun ((depth : int), (acc : NameSet.t)) (st : IL.stmt) ->
           match st.s with
           | Label (_, sid) when SIdSet.mem sid bounds.enters ->
               (depth + 1, acc)
           | Label (_, sid) when SIdSet.mem sid bounds.leaves ->
               (depth - 1, acc)
           | _ when depth > 0 -> (depth, acc)
           | _ -> (depth, assigned_by acc st))
         (0, acc) ss)
  and assigned_by (acc : NameSet.t) (st : IL.stmt) : NameSet.t =
    match st.s with
    | Instr i -> (
        match IL_helpers.lvar_of_instr_opt i with
        | Some name when not (G.SId.is_temp name.sid) -> NameSet.add name acc
        | Some _
        | None ->
            acc)
    | If (_, _, ss1, ss2) -> assigned (assigned acc ss1) ss2
    | Loop (_, _, ss1) -> assigned acc ss1
    | Try (ss1, catches, ss2, ss3) ->
        List.fold_left
          (fun (acc : NameSet.t) ((_, ss) : name * stmts) -> assigned acc ss)
          (assigned (assigned (assigned acc ss1) ss2) ss3)
          catches
    | Return _
    | Goto _
    | Label _
    | Throw _
    | MiscStmt _
    | FixmeStmt _ ->
        acc
  in
  let copy (dst : name) (src : name) : IL.stmt =
    mk_s
      (Instr
         (mk_i
            (Assign
               (lval_of_base (Var dst), mk_e (Fetch (lval_of_base (Var src))) NoOrig))
            NoOrig))
  in
  assigned NameSet.empty ss |> NameSet.elements
  |> List_.map (fun (var : name) ->
         let saved = fresh_var env (snd var.ident) in
         (copy saved var, copy var saved))
  |> List.split

(* The statement that ends the body of a branch of a switch, if it is one
 * that sends the control to the next branch. *)
and branch_end (body : G.stmt) : G.other_stmt_operator option =
  match body.s with
  | G.OtherStmt ((G.OS_Fallthrough | G.OS_CaseResume) as op, _) -> Some op
  | G.Block (_, stmts, _) -> (
      match List_.last_opt stmts with
      | Some last -> branch_end last
      | None -> None)
  | _ -> None

(* The branches of a switch: their tests, then their bodies, in order. The
 * cases of every branch are tested in order, `default` excepted; when they
 * all fail, control goes to the branch with the `default`, wherever it is,
 * and otherwise to [break_label]. Each body keeps its place: in a language
 * with fallthrough, a body that does not break falls into the next one,
 * except the body of a Java switch rule (`case 1 -> s`, tagged "->"). *)
and cases_and_bodies_to_stmts env switch_expr_opt tok break_label translate_case
    lower_body (cases_and_bodies : G.case_and_body list) : stmts * stmts =
  let is_default = function
    | G.Default _ -> true
    | _ -> false
  in
  let default_label = fresh_label env ~label:"__switch_default" tok in
  let default_tok =
    cases_and_bodies
    |> List.find_map (function
         | G.CasesAndBody (cases, _) ->
             List.find_map
               (function
                 | G.Default t -> Some t
                 | _ -> None)
               cases
         | G.CaseEllipsis _ -> None)
  in
  (* The tests of the branches, from the first of [branches], and their
   * bodies. When [resumed], the previous body ends with Bash's `;;&`, which
   * jumps to the label that starts the tests, returned with them. *)
  let tests_start (resumed : bool) (tests : stmts) : stmts * label option =
    if resumed then
      let tests_label = fresh_label env ~label:"__switch_tests" tok in
      (mk_s (Label tests_label) :: tests, Some tests_label)
    else (tests, None)
  in
  let rec branches (resumed : bool) (cases_and_bodies : G.case_and_body list)
      : stmts * stmts * label option =
    match cases_and_bodies with
    | [] ->
        let jump =
          match default_tok with
          | Some dtok -> mk_s (Goto (dtok, default_label))
          | None -> mk_s (Goto (tok, break_label))
        in
        let jumps, tests_label = tests_start resumed [ jump ] in
        (jumps, [], tests_label)
    | G.CaseEllipsis tok :: _ -> sgrep_construct (G.Tk tok)
    | G.CasesAndBody (cases, body) :: xs ->
        (* an explicit fallthrough changes nothing where every body falls
           into the next one *)
        let end_ =
          if no_switch_fallthrough env.lang then branch_end body else None
        in
        let resumes =
          match end_ with
          | Some G.OS_CaseResume -> true
          | Some _
          | None ->
              false
        in
        let jumps, bodies, next_tests_label =
          branches resumes xs (* TODO this is not tail recursive *)
        in
        let label = fresh_label env ~label:"__switch_case" tok in
        let tested =
          List.filter (fun c -> not (is_default c || H.is_switch_rule_arrow c)) cases
        in
        let jump =
          match tested with
          | [] -> jumps
          | _ -> case_tests env switch_expr_opt tok translate_case label tested jumps
        in
        let default_s =
          if List.exists is_default cases then [ mk_s (Label default_label) ]
          else []
        in
        let new_stmts = lower_body body in
        let body = [ mk_s (Label label) ] @ default_s @ new_stmts in
        (* A branch with a PatWhen guard breaks like any other: its body is
         * reached only through a case that matched, with its guard if it has
         * one; a failed case or guard has already gone on to the next case
         * or branch. *)
        (* A body that ends with an explicit fallthrough (Go's
         * `fallthrough`, Bash's `;&`) runs into the next body; one that ends
         * with Bash's `;;&` goes on with the tests of the next branches. *)
        let break_if_no_fallthrough =
          match (end_, next_tests_label) with
          | Some G.OS_CaseResume, Some next_tests_label ->
              [ mk_s (Goto (tok, next_tests_label)) ]
          | Some _, _ -> []
          | None, _ ->
              if
                no_switch_fallthrough env.lang
                || List.exists H.is_switch_rule_arrow cases
              then [ mk_s (Goto (tok, break_label)) ]
              else []
        in
        let jump, tests_label = tests_start resumed jump in
        (jump, body @ break_if_no_fallthrough @ bodies, tests_label)
  in
  let jumps, bodies, _tests_label = branches false cases_and_bodies in
  (jumps, bodies)

(* The tests of a branch of a switch: its cases in order. A case is tested
 * after the expressions of the earlier cases and branches have been
 * evaluated, side effects included (Elixir's `cond` conditions, such as
 * `y = source()`), and only when they have all failed. A case that matches
 * binds its pattern against the scrutinee, as a LetPattern does, then a
 * guard ([PatWhen]) is tested, which may read the bindings. When a case or
 * its guard fails, matching goes on with the next case, then with [jumps],
 * the tests of the next branches.
 * Each test ends in a jump, to [body_label] or to the next test, and the
 * bindings sit here rather than before the body, which a previous body may
 * fall into. *)
and case_tests env cond_opt tok translate_case body_label cases jumps : stmts =
  let goto label = mk_s (Goto (tok, label)) in
  let rec tests = function
    | [] -> jumps
    | case :: rest ->
        let next_label = fresh_label env ~label:"__switch_next" tok in
        let case_ss, case_cond = translate_case env case in
        let bind pat =
          match cond_opt with
          | Some cond when pattern_binds pat ->
              pattern_assign_statements env ~eorig:(Related (G.P pat)) cond pat
          | Some _
          | None ->
              []
        in
        let on_match =
          match case with
          | G.Case (_, G.PatWhen (inner, guard)) ->
              let guard_ss, guard_e = expr env guard in
              bind inner @ guard_ss
              @ [ mk_s (IL.If (tok, guard_e, [ goto body_label ], [ goto next_label ])) ]
          | G.Case (_, pat) -> bind pat @ [ goto body_label ]
          | _ -> [ goto body_label ]
        in
        let case_stmts =
          case_ss
          @ [ mk_s (IL.If (tok, case_cond, on_match, [ goto next_label ]));
              mk_s (Label next_label) ]
        in
        case_stmts @ tests rest
  in
  tests cases

and stmt env st : stmt list =
  (* A destructuring-assignment context never spans a statement boundary;
   * clearing here keeps [pattern_binds_lvals] from leaking into a nested
   * function body reached from inside a pattern (e.g. a lambda in a
   * [PatWhen] guard). *)
  let env = { env with pattern_binds_lvals = false } in
  try stmt_aux env st with
  | Fixme (kind, any_generic) -> fixme_stmt kind any_generic

(* We keep it really simple, very far from what would be the proper translation
 * (see https://www.python.org/dev/peps/pep-0343/):
 *
 *     with MANAGER as PAT:
 *         BODY
 *
 * ~>
 *
 *     PAT = MANAGER
 *     BODY
 *
 * Previously we used this more accurate (yet not 100% accurate) translation:
 *
 *     mgr = MANAGER
 *     value = type(mgr).__enter__(mgr)
 *     try:
 *         PAT = value
 *         BODY
 *     finally:
 *         type(mgr).__exit__(mgr)
 *
 * but to be honest we had no use for all that extra complexity, and this
 * translated prevented symbolic propagation to match e.g.
 * `Session(...).execute(...)` against:
 *
 *   with Session(engine) as s:
 *       s.execute("<query>")
 *)
and python_with_stmt env manager opt_pat body : stmts =
  (* mgr = MANAGER *)
  let mgr = fresh_lval env G.sc in
  let ss_mk_mgr, manager' = expr env manager in
  let ss_def_mgr = ss_mk_mgr @ [ mk_s (Instr (mk_i (Assign (mgr, manager')) NoOrig)) ] in
  (* PAT = mgr *)
  let ss_def_pat =
    match opt_pat with
    | None -> []
    | Some pat ->
        pattern_assign_statements env (mk_e (Fetch mgr) NoOrig) ~eorig:NoOrig
          pat
  in
  let new_stmts = stmt env body in
  ss_def_mgr @ ss_def_pat @ new_stmts

(*****************************************************************************)
(* Defs *)
(*****************************************************************************)

and function_body env fbody : stmts =
  let body_stmt = H.funcbody_to_stmt fbody in
  stmt env body_stmt

(* Ruby, Crystal: a method that yields takes a block, whether it declares it
 * ('&block') or not, and the caller passes the block as its last argument.
 * The block of an undeclared one becomes a last parameter, so that a 'yield'
 * is a call of a parameter like 'block.call' is. A 'yield' in a block of the
 * method still calls the block of the method; a 'yield' in a 'def' nested in
 * the method calls the block of that inner method, and says nothing about
 * the outer one. *)
and block_of_yielding_method env fdef fparams : (name * param list) option =
  let is_def (fdef : G.function_definition) =
    match fst fdef.G.fkind with
    | G.Function
    | G.Method ->
        true
    | G.LambdaKind
    | G.Arrow
    | G.BlockCases ->
        false
  in
  let is_yield (e : G.expr) =
    match e.G.e with
    | G.Yield _ -> true
    | _ -> false
  in
  if
    (env.lang =*= Lang.Ruby || env.lang =*= Lang.Crystal)
    && is_def fdef
    && Walker.fold_exprs_in_fdef ~skip_nested_fdef:is_def
         (fun found e -> found || is_yield e)
         false fdef
  then
    (* '&blk' and the anonymous '&' are both a 'Param' in [fparams], at the
     * position of the 'Ref' they come from. *)
    let declared_block =
      List.combine (Tok.unbracket fdef.G.fparams) fparams
      |> List.find_map (function
           | G.OtherParam (("Ref", _), _), Param { pname; _ } -> Some pname
           | _ -> None)
    in
    match declared_block with
    | Some block -> Some (block, fparams)
    | None ->
        let block = fresh_var env ~str:"block" (snd fdef.G.fkind) in
        Some (block, fparams @ [ Param { pname = block; pdefault = None } ])
  else None

(* Crystal: a parameter [@x] assigns its argument to the field [@x] of
 * [self] when the method is entered. *)
and instance_var_param_assigns env (fparams : G.parameters) : stmts =
  Tok.unbracket fparams
  |> List.concat_map (fun (param : G.parameter) ->
         match param with
         | G.Param { pname = Some i; pinfo; pattrs; _ }
           when List.exists
                  (function
                    | G.OtherAttribute (("InstanceVar", _), []) -> true
                    | _ -> false)
                  pattrs ->
             let tok = snd i in
             let field =
               G.DotAccess
                 (G.IdSpecial (G.Self, tok) |> G.e, tok, G.FN (G.Id (i, G.empty_id_info ())))
               |> G.e
             in
             let ss, lv = lval env field in
             let arg = mk_e (Fetch (lval_of_base (Var (var_of_id_info i pinfo)))) NoOrig in
             ss @ [ mk_s (Instr (mk_i (Assign (lv, arg)) NoOrig)) ]
         | _ -> [])

and function_definition env fdef : function_definition =
  let fparams = parameters env fdef.G.fparams in
  let fparams, env =
    match block_of_yielding_method env fdef fparams with
    | None -> (fparams, env)
    | Some (block, fparams) -> (fparams, { env with yield_block = Some block })
  in
  let env, rec_point_label_stmts = match env.lang, fparams with
    (* NOTE: Clojure functions are translated to have one formal parameter,
     * which is then destructured in a Switch (this is how multi-arity works). *)
    | Lang.Clojure, [ Param { pname; _ } ] ->
      let lval = IL_helpers.lval_of_var pname in
      let _rec_point_label, rec_point_label_stmts, rec_point_env =
        recursion_point_label env (G.fake "fun_rec_point")
      in
      {rec_point_env with rec_point_lvals = Some (Fn_rec_point lval)},
      rec_point_label_stmts
    | _ -> env, []
  in
  (* The commands of the body of a shell function write to the output of
   * the function and read the standard input of its caller, which a call
   * passes as its named argument [stdin_argument] (see [command]). *)
  let fparams, env =
    let tok = snd fdef.G.fkind in
    if H.returns_command_output fdef then
      let output = lval_of_base (Var (fresh_var env ~str:"output" tok)) in
      let stdin = fresh_var env ~str:stdin_argument tok in
      ( fparams @ [ ParamKwd { pname = stdin; pdefault = None } ],
        {
          env with
          inside_function = true;
          command_output = Some output;
          shell =
            {
              env.shell with
              stdout = Some output;
              stdin =
                Some (tok, mk_e (Fetch (lval_of_base (Var stdin))) NoOrig);
            };
        } )
    else (fparams, { env with inside_function = true; command_output = None })
  in
  let command_output = env.command_output in
  (* ParamPattern destructuring is expressed declaratively: the
   * parameter_classic's implicit binder is the signature's Arg slot,
   * and each leaf of the pattern is pre-seeded at taint-env setup
   * time with shape [Arg (taint_arg, offset_path)]. See
   * [Taint_signature_extractor.mk_param_assumptions]. No IL
   * instructions are needed here: the shape system handles the
   * projection from caller's argument to leaf at call-site
   * signature instantiation. This avoids the destructive overwrite
   * that an IL [Assign] would cause on [mk_fun_input_env]'s pre-
   * seeded source taints, and avoids introducing origs that would
   * falsely match enclosing-sink ranges via
   * [Match_taint_spec.any_is_in_matches_OSS]. *)
  let fbody = function_body env fdef.G.fbody in
  (* The output starts with the arguments (see
   * [AST_generic_helpers.command_output_attribute]). *)
  let output_of_arguments =
    match command_output with
    | Some output ->
        let arguments =
          fparams
          |> List.filter_map (fun (param : param) ->
                 match param with
                 | Param { pname; _ }
                 | ParamPattern ({ pname; _ }, _) ->
                     Some (Unnamed (mk_e (Fetch (lval_of_base (Var pname)))
                                      NoOrig))
                 | ParamRest _
                 | ParamKwd _
                 | ParamContext _
                 | ParamReceiver _
                 | ParamFixme ->
                     None)
        in
        let tok = snd fdef.G.fkind in
        let value = mk_e (Operator ((G.Concat, tok), arguments)) NoOrig in
        [ mk_s (Instr (mk_i (Assign (output, value)) NoOrig)) ]
    | None -> []
  in
  let return_output =
    match command_output with
    | Some output ->
        [ mk_s (Return (snd fdef.G.fkind, mk_e (Fetch output) NoOrig)) ]
    | None -> []
  in
  let fbody =
    rec_point_label_stmts @ instance_var_param_assigns env fdef.G.fparams
    @ output_of_arguments @ fbody @ return_output
  in
  { fkind = fdef.fkind; fparams; frettype = fdef.G.frettype; fbody;
    forig = fdef }

(****************************************************************************)
(* Entry points *)
(****************************************************************************)

(* The real file of the program being lowered, read off its first real token.
   Every synthetic-temp sid is stamped with this file, so it must be the
   genuine source path (never empty/fake) whenever the AST carries a token,
   which it does in practice. *)
let file_of_any (any : G.any) : string =
  match AST_generic_helpers.range_of_any_opt any with
  | Some (loc, _) -> Fpath.to_string (Fpath.normalize loc.Tok.pos.file)
  | None -> ""

let function_definition lang fdef : function_definition =
  let env =
    empty_env lang (file_of_any (G.Partial (G.PartialLambdaOrFuncDef fdef)))
  in
  function_definition env fdef

let stmt lang st : stmts =
  let env = empty_env lang (file_of_any (G.S st)) in
  stmt env st

let expr lang e : exp =
  let env = empty_env lang (file_of_any (G.E e)) in
  let _stmts, e = expr env e in
  e

let lval lang e : lval =
  let env = empty_env lang (file_of_any (G.E e)) in
  let _stmts, lv = lval env e in
  lv
