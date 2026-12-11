(* Iago Abal
 *
 * Copyright (C) 2020 Semgrep Inc.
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
module G = AST_generic
module H = AST_generic_helpers
module Log = Log_analyzing.Log

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* Constness evaluation on the IL.
 *
 * See Eval_generic_partial.ml for similar code but operating on the generic
 * AST.
 * See also Eval_generic.ml
 *)

(*****************************************************************************)
(* Types *)
(*****************************************************************************)
type env = { lang : Lang.t; vars : G.svalue Dataflow_var_env.t }

let mk_env lang vars = { lang; vars }

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)
let fb = Tok.unsafe_fake_bracket

(*****************************************************************************)
(* Error management *)
(*****************************************************************************)

let warning _tok s =
  (* TODO: Report these errors as matches of a builtin_div_by_zero rule. *)
  Log.warn (fun m -> m "CFGError: %s" s)

(*****************************************************************************)
(* Svalue Lattice *)
(*****************************************************************************)
let eq_literal l1 l2 = G.equal_literal l1 l2
let eq_ctype t1 t2 = t1 =*= t2

let eq (c1 : G.svalue) (c2 : G.svalue) : bool =
  match (c1, c2) with
  | G.Lit l1, G.Lit l2 -> eq_literal l1 l2
  | G.Cst t1, G.Cst t2 -> eq_ctype t1 t2
  | G.Sym e1, G.Sym e2 ->
      (* We only consider two `Sym`s equal when they are exactly the same. If two
       * `Sym`s are structuraly equal but their `id_svalue` pointers are different
       * it may not be safe to use them interchangeably. (TBH I'm not sure if/when
       * it's safe so I'm erring on the side of caution!) *)
      phys_equal e1 e2
  | G.NotCst, G.NotCst -> true
  | G.Lit _, _
  | G.Cst _, _
  | G.Sym _, _
  | G.NotCst, _ ->
      false

let union_ctype t1 t2 = if eq_ctype t1 t2 then t1 else G.Cany

(* aka merge *)
let union c1 c2 =
  match (c1, c2) with
  | _any, G.NotCst
  | G.NotCst, _any ->
      G.NotCst
  | c1, c2 when eq c1 c2 -> c1
  (* Note that merging symbolic expressions can be tricky.
   *
   * Example: Both branches assign `y = x.foo`, but `x` may have a different
   * value in each branch. When merging symbolic expressions like `x.foo` we
   * must first merge their dependencies (in our example, `x`).
   *
   *     if c:
   *       x = a
   *       y = x.foo
   *     else:
   *       x = b
   *       y = x.foo
   *
   * Example: If we are not careful, when analyzing loops, we could introduce
   * circular dependencies! (See tests/rules/sym_prop_no_merge1.go)
   *
   *     for cond {
   *       x = f(x)
   *     }
   *)
  | _any, G.Sym _
  | G.Sym _, _any ->
      G.NotCst
  | G.Lit l1, G.Lit l2 ->
      let t1 = H.ctype_of_literal l1 and t2 = H.ctype_of_literal l2 in
      G.Cst (union_ctype t1 t2)
  | G.Lit l1, G.Cst t2
  | G.Cst t2, G.Lit l1 ->
      let t1 = H.ctype_of_literal l1 in
      G.Cst (union_ctype t1 t2)
  | G.Cst t1, G.Cst t2 -> G.Cst (union_ctype t1 t2)

(* THINK: This assumes that analyses are sound... but they are not
   (e.g. due to aliasing). *)
let refine (c1 : G.svalue) (c2 : G.svalue) : G.svalue =
  match (c1, c2) with
  | _ when eq c1 c2 -> c1
  | c, G.NotCst
  | G.NotCst, c ->
      c
  | G.Lit _, _
  | G.Cst _, G.Cst _
  | G.Sym _, G.Sym _ ->
      c1
  | G.Cst _, G.Sym _ -> c1
  | G.Cst _, G.Lit _ -> c2
  | G.Sym _, G.Lit _
  | G.Sym _, G.Cst _ ->
      c2

(*****************************************************************************)
(* Eval helpers *)
(*****************************************************************************)

let literal_of_bool b =
  let b_str = string_of_bool b in
  (* TODO: use proper token when possible? *)
  let tok = Tok.unsafe_fake_tok b_str in
  G.Bool (b, tok)

let literal_of_int i64 =
  (* TODO: use proper token when possible? *)
  G.Int (Parsed_int.of_int64 i64)

let int_of_literal = function
  | G.Int (opt, _) -> opt
  | ___else___ -> None

(* Whether an integer and a float can be equal under [op], as in `1 == 1.0`.
 * Elixir is not listed: its `case` is tested with [Eq] too, and there `1.0`
 * does not match `1`. Go and C# are not listed: a variable declared as an
 * interface or as `object` holds its literal's value here but not its type,
 * and there an integer never equals a float. *)
let int_can_equal_float (lang : Lang.t) (op : G.operator) : bool =
  match (lang, op) with
  | (Lang.Js | Lang.Ts), (G.Eq | G.NotEq | G.PhysEq | G.NotPhysEq) -> true
  | ( ( Lang.Python | Lang.Python2 | Lang.Python3 | Lang.Java | Lang.C
      | Lang.Cpp | Lang.Scala | Lang.Dart | Lang.Ruby | Lang.Php | Lang.Vb ),
      (G.Eq | G.NotEq) ) ->
      true
  | _ -> false

(* Two literals of the same kind among integers, floats, strings, symbols,
 * booleans and nil. *)
let literals_of_one_kind (cs : G.svalue list) : bool =
  match cs with
  | [ G.Lit l1; G.Lit l2 ] -> (
      match (l1, l2) with
      | G.Int _, G.Int _
      | G.Float _, G.Float _
      | G.String _, G.String _
      | G.Atom _, G.Atom _
      | G.Bool _, G.Bool _
      | G.Null _, G.Null _ ->
          true
      | _ -> false)
  | _ -> false

let literal_of_string ?tok s : G.literal =
  let tok =
    match tok with
    | None -> Tok.unsafe_fake_tok s
    | Some tok ->
        (* THIHK: IMO this should be `Parse_info.fake_info tok s`. Yet right now
         * we are picking an arbitrary token from one of the strings involved in
         * computing `s` and prentending it is a real token for `s`, but it's NOT.
         * This may not interact well with Autofix (?). Anyways for now we have
         * to do this because an $MVAR could match `s` and Semgrep assumes that
         * an $MVAR always has a source location. *)
        tok
  in
  G.String (fb (s, tok))

let eval_unop_bool op b =
  match op with
  | G.Not -> G.Lit (literal_of_bool (not b))
  | _else -> G.Cst G.Cbool

let eval_binop_bool op b1 b2 =
  match op with
  | G.Or -> G.Lit (literal_of_bool (b1 || b2))
  | G.And -> G.Lit (literal_of_bool (b1 && b2))
  | _else -> G.Cst G.Cbool

let eval_unop_int op opt_i =
  match (op, opt_i) with
  | G.Plus, Some i -> G.Lit (literal_of_int i)
  | G.Minus, Some i -> G.Lit (literal_of_int (Int64.neg i))
  | ___else____ -> G.Cst G.Cint

(* This reduces arithmetic "exceptions" to `G.Cst G.Cint`, it does NOT
 * detect overflows for any other language than OCaml. Note that OCaml
 * integers have just 63-bits in 64-bit architectures!
 *)
let eval_binop_int tok op opt_i1 opt_i2 =
  let open Int64_ in
  let sign_bit i = i asr Int.sub Sys.int_size 1 =|= 1L in
  match (op, opt_i1, opt_i2) with
  | G.Plus, Some i1, Some i2 ->
      let r = i1 + i2 in
      if sign_bit i1 =:= sign_bit i2 && sign_bit r <> sign_bit i1 then
        G.Cst G.Cint (* overflow *)
      else G.Lit (literal_of_int (i1 + i2))
  | G.Minus, Some i1, Some i2 ->
      let r = i1 - i2 in
      if sign_bit i1 <> sign_bit i2 && sign_bit r <> sign_bit i1 then
        G.Cst G.Cint (* overflow *)
      else G.Lit (literal_of_int (i1 - i2))
  | G.Mult, Some i1, Some i2 ->
      let overflow =
        i1 <> 0L && i2 <> 0L
        && ((i1 < 0L && i2 =|= min_int) (* >max_int *)
           || (i1 =|= min_int && i2 < 0L) (* >max_int *)
           ||
           if sign_bit i1 =:= sign_bit i2 then abs i1 > abs (max_int / i2)
             (* >max_int *)
           else abs i1 > abs (min_int / i2) (* <min_int *))
      in
      if overflow then G.Cst G.Cint else G.Lit (literal_of_int (i1 * i2))
  | G.Div, Some i1, Some i2 -> (
      if i1 =|= min_int && i2 =|= -1L then
        G.Cst G.Cint (* = max_int+1, overflow *)
      else
        try G.Lit (literal_of_int (i1 / i2)) with
        | Division_by_zero ->
            warning tok "Found division by zero";
            G.Cst G.Cint)
  | G.Lt, Some i1, Some i2 -> G.Lit (literal_of_bool (i1 < i2))
  | G.LtE, Some i1, Some i2 -> G.Lit (literal_of_bool (i1 <= i2))
  | G.Gt, Some i1, Some i2 -> G.Lit (literal_of_bool (i1 > i2))
  | G.GtE, Some i1, Some i2 -> G.Lit (literal_of_bool (i1 >= i2))
  | ___else____ -> G.Cst G.Cint

let eval_binop_string ?tok op s1 s2 =
  match op with
  | G.Plus
  | G.Concat ->
      G.Lit (literal_of_string ?tok (s1 ^ s2))
  | G.Lt -> G.Lit (literal_of_bool (String.compare s1 s2 < 0))
  | G.LtE -> G.Lit (literal_of_bool (String.compare s1 s2 <= 0))
  | G.Gt -> G.Lit (literal_of_bool (String.compare s1 s2 > 0))
  | G.GtE -> G.Lit (literal_of_bool (String.compare s1 s2 >= 0))
  | __else__ -> G.Cst G.Cstr

let eval_ordering_float op (f1 : float) (f2 : float) : G.svalue =
  match op with
  | G.Lt -> G.Lit (literal_of_bool (f1 < f2))
  | G.LtE -> G.Lit (literal_of_bool (f1 <= f2))
  | G.Gt -> G.Lit (literal_of_bool (f1 > f2))
  | G.GtE -> G.Lit (literal_of_bool (f1 >= f2))
  | __else__ -> G.NotCst

(* Two characters are ordered by the code points their front end decoded. *)
let eval_ordering_char op (code_point1 : int) (code_point2 : int) : G.svalue =
  match op with
  | G.Lt -> G.Lit (literal_of_bool (code_point1 < code_point2))
  | G.LtE -> G.Lit (literal_of_bool (code_point1 <= code_point2))
  | G.Gt -> G.Lit (literal_of_bool (code_point1 > code_point2))
  | G.GtE -> G.Lit (literal_of_bool (code_point1 >= code_point2))
  | __else__ -> G.NotCst

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)

(* [memo] keys on the physical identity of an [exp]. Guard conds built by
 * cross-call substitution ([Sig_inst]) are shared DAGs whose tree expansion
 * is exponential in the call depth; folding each distinct node once keeps
 * evaluation linear in the DAG. The table is created per top-level [eval]
 * (one domain) where [env] is fixed, so cached values stay valid. *)
let rec eval_memo memo (env : env) (exp : IL.exp) : G.svalue =
  match IL_helpers.PhysExpTbl.find_opt memo exp with
  | Some v -> v
  | None ->
      let v = eval_node memo env exp in
      IL_helpers.PhysExpTbl.add memo exp v;
      v

and eval_node memo (env : env) (exp : IL.exp) : G.svalue =
  match exp.e with
  | Fetch lval -> eval_lval env lval
  | Literal li -> G.Lit li
  (* Python: cond and <then-exp> or <else-exp> *)
  | Operator
      ( ((Or, _) as op),
        ([
           Unnamed { e = Operator ((And, _), [ _cond; Unnamed a_then ]); _ };
           Unnamed a_else;
         ] as args) ) -> (
      let c_then = eval_memo memo env a_then in
      let c_else = eval_memo memo env a_else in
      match (c_then, c_else) with
      | G.Lit (G.String _), G.Lit (G.String _) -> G.Cst G.Cstr
      | G.Lit (G.Int _), G.Lit (G.Int _) -> G.Cst G.Cstr
      (* Fall-back to default evaluation strategy. *)
      | __else__ -> eval_op memo env op args)
  | Operator (op, args) -> eval_op memo env op args
  | Composite _
  | RecordOrDict _
  | Cast _
  | FixmeExp _ ->
      G.NotCst

and eval_lval env lval =
  match lval with
  | { base = Var x; rev_offset = [] } -> (
      let opt_c =
        Dataflow_var_env.VarMap.find_opt (IL.str_of_name x) env.vars
      in
      match (!(x.id_info.id_svalue), opt_c) with
      | None, None -> G.NotCst
      | Some c, None
      | None, Some c ->
          c
      | Some c1, Some c2 -> refine c1 c2)
  | ___else___ -> G.NotCst

(* A comparison, a membership test or a type test gives a boolean, whatever
 * the type of its operands. Where [fold_op] does not decide it, it gives the
 * type of the constant operands, which is replaced here by a constant
 * boolean. *)
and eval_op memo (env : env) wop args =
  let value = fold_op memo env wop args in
  match (fst wop, value) with
  | ( ( G.Eq | G.NotEq | G.PhysEq | G.NotPhysEq | G.Lt | G.LtE | G.Gt | G.GtE
      | G.In | G.NotIn | G.Is | G.NotIs ),
      (G.Lit (G.Bool _) | G.Cst G.Cbool | G.NotCst | G.Sym _) ) ->
      value
  | ( ( G.Eq | G.NotEq | G.PhysEq | G.NotPhysEq | G.Lt | G.LtE | G.Gt | G.GtE
      | G.In | G.NotIn | G.Is | G.NotIs ),
      (G.Lit _ | G.Cst _) ) ->
      G.Cst G.Cbool
  | _ -> value

and fold_op memo (env : env) wop args =
  let op, tok = wop in
  (* Length is handled separately so we can fold it on a Composite argument.
   * Eval.eval on Composite returns NotCst, so routing through [cs] first
   * would discard the shape we need. *)
  match (op, args) with
  | G.Length, [ Unnamed arg ] -> eval_length memo env arg
  | _ ->
  let cs =
    args |> List_.map IL_helpers.exp_of_arg |> List_.map (eval_memo memo env)
  in
  match (op, cs) with
  | G.Plus, [ c1 ] -> c1
  | op, [ G.Lit (G.Bool (b, _)) ] -> eval_unop_bool op b
  | op, [ G.Lit (G.Int _ as li) ] -> eval_unop_int op (int_of_literal li)
  | G.And, [ G.Lit (G.Bool (true, _)); c ] when Lang.equal env.lang Lang.Python
    ->
      c (* Python: True and 42 -> 42 *)
  | G.Or, [ G.Lit (G.Bool (false, _)); c ] when Lang.equal env.lang Lang.Python
    ->
      c (* Python: False or 42 -> 42 *)
  (* Ruby's and Crystal's `===`, which their front ends write as [PhysEq],
   * is case equality: its result depends on the class of the receiver (a
   * Regexp matches, a Range includes, a class tests membership,
   * `1 === 1.0`). It agrees with `==` only between two literals of the same
   * kind among integers, floats, strings, symbols, booleans and nil;
   * otherwise it is not decided on the operands' values. *)
  | G.PhysEq, _
    when (Lang.equal env.lang Lang.Ruby || Lang.equal env.lang Lang.Crystal)
         && not (literals_of_one_kind cs) ->
      G.Cst G.Cbool
  (* Equality / inequality fold via [eq] on [G.svalue], or by numeric value
   * for an integer and a float ([int_can_equal_float]), so any
   * two [Lit] operands — Bool, Int, String, etc. — produce a [Lit Bool].
   * [PhysEq]/[NotPhysEq] are JS [===]/[!==] and OCaml [==]/[!=]; folding
   * them on literals gives the same result as value equality since
   * literals have no object identity distinct from their value.
   *
   * String contents are compared as lexed, which under-determines the
   * runtime value when escapes are involved ('\n' vs a literal newline
   * can denote the same string), so inequality of backslash-bearing
   * strings is not a runtime verdict and stays undecided — folding it
   * to false would prune a live branch or drop a live guard (missed
   * findings). Equality of identical contents is always sound: one
   * language, one lexing. *)
  | ( (G.Eq | G.NotEq | G.PhysEq | G.NotPhysEq),
      [ (G.Lit l1 as c1); (G.Lit l2 as c2) ] ) ->
      let equal =
        match (l1, l2) with
        | G.Int (Some i, _), G.Float (Some f, _)
        | G.Float (Some f, _), G.Int (Some i, _)
          when int_can_equal_float env.lang op ->
            Float.equal (Int64.to_float i) f
        | _ -> eq c1 c2
      in
      let lexed_inequality_unsound =
        (not equal)
        &&
        match (l1, l2) with
        | G.String (_, (s1, _), _), G.String (_, (s2, _), _) ->
            String.contains s1 '\\' || String.contains s2 '\\'
        | _ -> false
      in
      if lexed_inequality_unsound then G.Cst G.Cbool
      else
        let r =
          match op with
          | G.Eq | G.PhysEq -> equal
          | _ -> not equal
        in
        G.Lit (literal_of_bool r)
  | op, [ G.Lit (G.Bool (b1, _)); G.Lit (G.Bool (b2, _)) ] ->
      eval_binop_bool op b1 b2
  | op, [ G.Lit (G.Int _ as li1); G.Lit (G.Int _ as li2) ] ->
      eval_binop_int tok op (int_of_literal li1) (int_of_literal li2)
  | op, [ G.Lit (G.String (_, (s1, _), _)); G.Lit (G.String (_, (s2, _), _)) ]
    ->
      eval_binop_string ~tok op s1 s2
  | ( ((G.Lt | G.LtE | G.Gt | G.GtE) as op),
      [ G.Lit (G.Float (Some f1, _)); G.Lit (G.Float (Some f2, _)) ] ) ->
      eval_ordering_float op f1 f2
  | ( ((G.Lt | G.LtE | G.Gt | G.GtE) as op),
      [ G.Lit (G.Char (_, Some c1)); G.Lit (G.Char (_, Some c2)) ] ) ->
      eval_ordering_char op c1 c2
  | G.Mult, [ (G.Lit (G.String _) | G.Cst G.Cstr); _N ]
    when Lang.equal env.lang Lang.Python ->
      (* Python: "..." * N, NOTE that we don't check the type of N, partly because
         * we lack good type inference for Python, but should be fine. *)
      G.Cst G.Cstr
  | _op, [ (G.Cst _ as c1) ] -> c1
  | _op, [ G.Cst t1; G.Cst t2 ] -> G.Cst (union_ctype t1 t2)
  | _op, [ G.Lit l1; G.Cst t2 ]
  | _op, [ G.Cst t2; G.Lit l1 ] ->
      let t1 = H.ctype_of_literal l1 in
      G.Cst (union_ctype t1 t2)
  | ___else___ -> G.NotCst

(* Fold [length(arg)] when [arg] denotes a sequence whose size we can recover:
 *   - a Composite (CList | CTuple | CArray | CSet) literal in the IL;
 *   - a variable whose svalue is a G.Sym of a Generic Container (same kinds);
 *   - a string literal.
 * Otherwise NotCst. *)
and eval_length memo (env : env) arg =
  match arg.e with
  | Composite ((CList | CTuple | CArray | CSet), (_, xs, _)) ->
      G.Lit (literal_of_int (Int64.of_int (List.length xs)))
  | RecordOrDict fields
    when not
           (List.exists
              (function IL.Spread _ -> true | _ -> false)
              fields) ->
      (* IL-side dict literal. Each [Field] or [Entry] is one entry; a
       * [Spread] makes the count unknown, so we bail. *)
      G.Lit (literal_of_int (Int64.of_int (List.length fields)))
  | _ -> (
      match eval_memo memo env arg with
      | G.Sym { G.e = G.Container ((G.List | G.Tuple | G.Array | G.Set), (_, xs, _)); _ } ->
          G.Lit (literal_of_int (Int64.of_int (List.length xs)))
      | G.Sym { G.e = G.Container (G.Dict, (_, xs, _)); _ } ->
          (* Sym-propagated dict literal. Each [xs] element is the AST
           * for one [k: v] pair; the parser produces one element per
           * entry (no Spread normalisation here). *)
          G.Lit (literal_of_int (Int64.of_int (List.length xs)))
      | G.Lit (G.String (_, (s, _), _)) ->
          G.Lit (literal_of_int (Int64.of_int (String.length s)))
      | _ -> G.NotCst)

let eval (env : env) (exp : IL.exp) : G.svalue =
  (* [eval] is hot and most inputs are a handful of nodes; the table grows
   * itself on the rare shared-DAG cond. *)
  eval_memo (IL_helpers.PhysExpTbl.create 8) env exp

let eval_concat (env : env) args =
  match List_.map (eval env) args with
  | [] -> G.Lit (literal_of_string "")
  | G.Lit (G.String (_, (r, tok), _)) :: args' ->
      List.fold_left
        (fun res e ->
          match (res, e) with
          | G.Lit (G.String (_l, (x, tok), _r)), G.Lit (G.String (_, (s, _), _))
            ->
              (* should reuse l/r? *)
              G.Lit (literal_of_string ~tok (x ^ s))
          | (G.Lit _ | G.Cst _), G.Cst G.Cstr -> G.Cst G.Cstr
          | _____else_____ -> G.NotCst)
        (G.Lit (literal_of_string ~tok r))
        args'
  | ___else___ -> G.NotCst
