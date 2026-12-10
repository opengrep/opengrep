(* Iago Abal
 *
 * Copyright (C) 2024 Semgrep Inc.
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
module Log = Log_tainting.Log
module G = AST_generic
module R = Rule
module T = Taint
module Taints = T.Taint_set
open Shape_and_sig.Shape
module Fields = Shape_and_sig.Fields
module Effects = Shape_and_sig.Effects
module Signature = Shape_and_sig.Signature

(*********************************************************)
(* Helpers *)
(*********************************************************)

(* UNSAFE: Violates INVARIANT(cell), see 'internal_UNSAFE_find_offset_in_obj' *)
let cell_none_bot = Cell (`None, Bot)

(* Temporarily breaks INVARIANT(cell) by initializing a field with the shape
 * 'cell<0>(_|_)', but right away the field should be either tainted or cleaned.
 * The caller must restore the invariant. *)
let internal_UNSAFE_find_offset_in_obj o obj =
  match Fields.find_opt o obj with
  | Some _ -> (o, obj)
  | None ->
      let num_fields = Fields.cardinal obj in
      if num_fields <= Limits_semgrep.taint_MAX_OBJ_FIELDS then
        let obj = Fields.add o cell_none_bot obj in
        (o, obj)
      else (
        Log.warn (fun m ->
            m "Already tracking too many fields, will not track %s"
              (T.show_offset o));
        (Oany, obj))

let debug_offset offset =
  match offset with
  | [] -> "<NO OFFSET>"
  | _ :: _ -> offset |> List_.map T.show_offset |> String.concat ""

(*********************************************************)
(* Misc *)
(*********************************************************)

(* Does [shape] carry any content relevant to taint propagation?
 * - [`Tainted] xtaint on any cell — direct taint.
 * - [Arg _] — polymorphic caller-supplied taint yet to be instantiated.
 * - [Fun _] — function reference; HOF analysis tracks the callback's
 *   signature via this shape, so an assignment of a lambda to a
 *   variable is not a sanitizer even though no [`Tainted] cell is
 *   reachable through the shape.
 * - [`Clean] cell with [Bot] subshape — literal construction observed
 *   no taint here; does NOT count as content.
 * - [Bot] — nothing. *)
let rec shape_has_relevant_content = function
  | Bot -> false
  | Arg _
  | Fun _ ->
      true
  | Obj obj ->
      Fields.exists (fun _ cell -> cell_has_relevant_content cell) obj

and cell_has_relevant_content (Cell (xtaint, shape)) =
  Xtaint.is_tainted xtaint || shape_has_relevant_content shape

let taints_and_shape_are_relevant taints shape =
  (* An assignment whose RHS carries neither taints nor tainted shape
   * content triggers the [Lval_env.clean] side-effect in the transfer
   * function — i.e. the RHS acts as a sanitizer for the LHS's prior
   * taint. Before literal record/dict construction could produce
   * [Obj {field = Cell (`Clean, Bot); …}] shapes (all fields known
   * clean), a non-[Bot] shape was guaranteed to carry taint by the
   * invariant, and a [shape ≠ Bot] check was enough. With the clean-
   * cell preservation in [add_field_to_obj_check_invariant], we must
   * now walk the shape and confirm it contains at least one [`Tainted]
   * cell (or an [Arg] polymorphic taint) before treating the RHS as
   * "relevant". *)
  (not (Taints.is_empty taints)) || shape_has_relevant_content shape

(* TODO: This should fix shapes too. *)
(* Deep-struct languages over large codebases explode poly-taint width
   at the default bound; lower them. See [taint_MAX_POLY_OFFSET]. *)
let max_poly_offset (lang : Lang.t) : int =
  match lang with
  (* Cap 2 measured on grafana (2026-07, 13 go rules): converges at ~4x
     the cap-1 scan time (488s vs ~120s) and removes 22 of 806 findings
     by source/sink identity, all field-confusion FPs (at cap 1 every
     field of a depth-1-truncated struct aliases, so e.g. an int
     threshold "flows" into a filepath.Join sink). No sink location
     gains or loses coverage. Raising the cap is a 4x-cost /
     trace-precision tradeoff; cap 4 explodes (composition width).
     Go takes cap 2: a read of a field of a field, such as [r.inner.a],
     keeps its own key; at 1 it reads every field of [r.inner]. *)
  | Lang.Go -> Limits_semgrep.taint_MAX_POLY_OFFSET_DEEP_STRUCT
  | _ -> Limits_semgrep.taint_MAX_POLY_OFFSET

(* A repeated segment is a composition cycle only when it is the same
   OCCURRENCE — [x = x.getX ()] re-composes the same field token each
   round.  Same-named distinct fields ([x.data.data]) are legitimate
   chains, and field idents carry default sids, so [T.equal_offset]
   alone cannot tell the two apart: compare source positions as well.
   Tokenless segments (ints, strings, slices) have no occurrence to
   compare; identical repetition still counts as a cycle there, and
   the cap bounds composition regardless. *)
let same_offset_occurrence (o1 : T.offset) (o2 : T.offset) : bool =
  T.equal_offset o1 o2
  &&
  match (o1, o2) with
  | T.Ofld n1, T.Ofld n2 -> (
      match
        (Tok.loc_of_tok (snd n1.ident), Tok.loc_of_tok (snd n2.ident))
      with
      | Ok l1, Ok l2 -> Pos.equal l1.Tok.pos l2.Tok.pos
      | _ -> true)
  | _ -> true

(* Append [offset]'s segments to [base] one at a time, under the same two
   bounds as [add_offset_to_lval] below: stop at the first segment already
   present as the same occurrence (the cycle guard, cf. [x = x.getX ()])
   and at [max_poly_offset] segments total.  [base] is respected as-is;
   only extensions are guarded. *)
(* [max] overrides [max_poly_offset lang]: a recursive call composes under
   the flat bound, see [Taint_rule_inst.recursive]. *)
let compose_offset ?(max : int option) ~(lang : Lang.t)
    (base : T.offset list) (offset : T.offset list) : T.offset list =
  let cap = Option.value max ~default:(max_poly_offset lang) in
  let rec go (rev_acc : T.offset list) (n : int) (os : T.offset list) =
    match os with
    | [] -> List.rev rev_acc
    | o :: rest ->
        if n >= cap then (
          (* Dropping segments loses field-sensitivity past the cap: the
             truncated taint over-approximates every sibling under the
             kept prefix (pinned by test_poly_offset_cap_python). Debug,
             not warn: this composes in the fixpoint's hottest loops. *)
          Log.debug (fun m ->
              m "compose_offset: dropping %d segment(s) past poly-offset cap %d: base=%s offset=%s"
                (List.length os) cap (debug_offset base) (debug_offset offset));
          List.rev rev_acc)
        else if List.exists (same_offset_occurrence o) rev_acc then
          List.rev rev_acc
        else go (o :: rev_acc) (n + 1) rest
  in
  go (List.rev base) (List.length base) offset

(* Whether [o] is a field of function type, the offset of a method call. *)
let is_method_offset (o : T.offset) : bool =
  match o with
  | T.Ofld n -> (
      match !(n.id_info.id_type) with
      | Some { t = G.TyFun _; _ } -> true
      | _ -> false)
  | T.Oint _
  | T.Ostr _
  | T.Oslice _
  | T.Oany ->
      false

let is_excluded (o : T.offset) (excluded : T.offset list list) : bool =
  match excluded with
  | [] -> false
  | _ :: _ ->
      List.exists
        (function
          | [ o' ] -> Int.equal (T.compare_offset o o') 0
          | _ -> false)
        excluded

(* The offsets of [excluded] under the field [o], relative to it. *)
let excluded_under (o : T.offset) (excluded : T.offset list list) :
    T.offset list list =
  match excluded with
  | [] -> []
  | _ :: _ ->
      excluded
      |> List.filter_map (function
           | o' :: (_ :: _ as rest) when Int.equal (T.compare_offset o o') 0
             ->
               Some rest
           | _ -> None)

let fix_poly_taint_with_offset ?(max : int option) ~(lang : Lang.t) offset
    taints =
  let extend_lval (o : T.offset) ({ offset; _ } as orig_lval : T.lval) :
      T.lval option =
    let extended_lval = { orig_lval with offset = orig_lval.offset @ [ o ] } in
    if
      (* If the offset we are trying to take is already in the
           list of offsets, don't append it! This is so we don't
           never-endingly loop the dataflow and make it think the
           Arg taint is never-endingly changing.

           For instance, this code example would previously loop,
           if `x` started with an `Arg` taint:
           while (true) { x = x.getX(); }
      *)
      (* For perf reasons we don't allow offsets to get too long.
       * Otherwise in a long chain of function calls where each
       * function adds some offset, we could end up a very large
       * amount of polymorphic taint.
       * This actually happened with rule
       * semgrep.perf.rules.express-fs-filename from the Pro
       * benchmarks, and file
       * WebGoat/src/main/resources/webgoat/static/js/libs/ace.js.
       *
       * TODO: This is way less likely to happen if we had better
       *   type info and we used it to remove taint, e.g. if Boolean
       *   and integer expressions didn't propagate taint. *)
      (* Both bounds live in [compose_offset]; extension happened iff the
         composed offset is longer. *)
      List.compare_lengths (compose_offset ?max ~lang offset [ o ]) offset > 0
    then Some extended_lval
    else (
      (* Debug, not warn: fires per capped lval in the fixpoint's hottest
         loop — tens of millions of times on offset-heavy scans. *)
      Log.debug (fun m ->
          m "Taint_lval_env.fix_poly_taint_with_offset: %s is too long"
            (T.show_lval extended_lval));
      None)
  in
  offset
  |> List.fold_left
       (fun taints o ->
         match o with
         | _ when is_method_offset o ->
            (* We have an l-value like `o.f` where `f` has a function type,
             * so it's a method call, we return nothing here. We cannot just
             * return `xtaint`, which is the taint of `o` in the environment;
             * whether that taint propagates or not is determined in
             * 'check_tainted_instr'/'Call'. Otherwise, if `o` had taint var
             * 'o@i', the call `o.getX()` would have taints '{o@i, o@i.x}'
             * when it should only have taints '{o@i.x}'. *)
            Taints.empty
         | T.Oany ->
            (* Cannot handle this offset. *)
            taints
         | (T.Ofld _ | T.Ostr _ | T.Oint _ | T.Oslice _) as o ->
            (* Not a method call (to the best of our knowledge) or
             * an unresolved Java `getX` method. *)
             taints
             (* The fields of [lval.o] are clean when [o] is excluded. *)
             |> Taints.filter (fun (b : T.guarded_taint) ->
                    match b.taint.orig with
                    | Shape_var (lval, excluded) ->
                        not
                          (is_excluded o excluded
                          && Option.is_some (extend_lval o lval))
                    | Var _
                    | Src _
                    | Control ->
                        true)
             (* [f] rewrites the taint identity (Map key), so must re-key. *)
             |> Taints.map_taint (fun (taint : T.taint) ->
                    match taint.orig with
                    | Var lval ->
                        let lval' =
                          Option.value (extend_lval o lval) ~default:lval
                        in
                        { taint with orig = Var lval' }
                    | Shape_var (lval, excluded) -> (
                        match extend_lval o lval with
                        | None ->
                            (* [lval] stands for [lval.o] too, whose
                             * excluded offsets are not those of [lval]. *)
                            { taint with orig = Shape_var (lval, []) }
                        | Some lval' ->
                            {
                              taint with
                              orig = Shape_var (lval', excluded_under o excluded);
                            })
                    | Src _
                    | Control ->
                        taint))
       taints

(* The 'Shape_var' of the l-value of each 'Var' taint in [taints], under the
 * same guard, except the offsets [excluded]. *)
let shape_vars_of_vars ~(excluded : T.offset list list) (taints : Taints.t) :
    Taints.t =
  Taints.fold
    (fun (b : T.guarded_taint) (acc : Taints.t) ->
      match b.taint.orig with
      | T.Var lval ->
          Taints.add
            { b with taint = { b.taint with orig = T.Shape_var (lval, excluded) } }
            acc
      | T.Src _
      | T.Shape_var _
      | T.Control ->
          acc)
    taints Taints.empty

module Lval_set = Set.Make (struct
  type t = T.lval

  let compare = T.compare_lval
end)

let lvals_of_taints (lval_of_orig : T.orig -> T.lval option)
    (taints : Taints.t) : Lval_set.t =
  Taints.fold
    (fun (b : T.guarded_taint) (acc : Lval_set.t) ->
      match lval_of_orig b.taint.orig with
      | Some (lval : T.lval) -> Lval_set.add lval acc
      | None -> acc)
    taints Lval_set.empty

let var_lvals_of_taints : Taints.t -> Lval_set.t =
  lvals_of_taints (function
    | T.Var lval -> Some lval
    | T.Shape_var _
    | T.Src _
    | T.Control ->
        None)

let shape_var_lvals_of_taints : Taints.t -> Lval_set.t =
  lvals_of_taints (function
    | T.Shape_var (lval, _) -> Some lval
    | T.Var _
    | T.Src _
    | T.Control ->
        None)

let var_taints_outside (lvals : Lval_set.t) (taints : Taints.t) : Taints.t =
  taints
  |> Taints.filter (fun (b : T.guarded_taint) ->
         match b.taint.orig with
         | T.Var lval -> not (Lval_set.mem lval lvals)
         | T.Shape_var _
         | T.Src _
         | T.Control ->
             false)

(* The taint of a read of [offset] that finds no cell for it in [shape], on a
 * value that carries [taints]. A value with shape 'Bot' records nothing of
 * its fields, which need not be fields of the values its taints refer to:
 * the read carries [taints] and the 'Shape_var' of each 'Var' taint whose
 * l-value has none in [taints]. On another shape, a 'Var' taint with its
 * 'Shape_var' beside it is that of a value derived from its l-value, as the
 * result of an unknown call, whatever shape writes to the value have since
 * given it: the read keeps both, and the 'Shape_var' keeps the offsets clean
 * where it was made; the read extends the other polymorphic taints by
 * [offset]. A method offset reads no taint. *)
let taints_of_missed_read ?(max : int option) ~(lang : Lang.t) ~(shape : shape)
    (offset : T.offset list) (taints : Taints.t) : Taints.t =
  let is_method_read = List.exists is_method_offset offset in
  match shape with
  | Bot when not is_method_read ->
      let vars_without_shape_var =
        var_taints_outside (shape_var_lvals_of_taints taints) taints
      in
      Taints.union taints
        (shape_vars_of_vars ~excluded:[] vars_without_shape_var)
  | (Obj _ | Arg _ | Fun _) when not is_method_read ->
      let shape_var_lvals = shape_var_lvals_of_taints taints in
      if Lval_set.is_empty shape_var_lvals then
        fix_poly_taint_with_offset ?max ~lang offset taints
      else
        let var_lvals = var_lvals_of_taints taints in
        let has_counterpart (b : T.guarded_taint) : bool =
          match b.taint.orig with
          | T.Var lval -> Lval_set.mem lval shape_var_lvals
          | T.Shape_var (lval, _) -> Lval_set.mem lval var_lvals
          | T.Src _
          | T.Control ->
              false
        in
        let paired = Taints.filter has_counterpart taints in
        taints
        |> Taints.filter (fun (b : T.guarded_taint) -> not (has_counterpart b))
        |> fix_poly_taint_with_offset ?max ~lang offset
        |> Taints.union paired
  | Bot
  | Obj _
  | Arg _
  | Fun _ ->
      fix_poly_taint_with_offset ?max ~lang offset taints

(* Whether a value that carries [taints] is derived from an l-value, as the
 * result of an unknown call on it: it carries a 'Shape_var'. *)
let is_derived (taints : Taints.t) : bool =
  Taints.exists
    (fun (b : T.guarded_taint) ->
      match b.taint.orig with
      | T.Shape_var _ -> true
      | T.Var _
      | T.Src _
      | T.Control ->
          false)
    taints

(* The shape of the value that a read finds no cell for in [shape], on a
 * value that carries [read_taints], carrying [taints], the result of
 * 'taints_of_missed_read'. When every polymorphic taint of that value refers
 * to one base and the value read is not derived from one (no 'Shape_var' in
 * [read_taints]), the value is that base at those paths,
 * 'Arg (base, paths)'; otherwise it records nothing, 'Bot'. *)
let shape_of_missed_read (shape : shape) ~(read_taints : Taints.t)
    (taints : Taints.t) : shape =
  let shape = if is_derived read_taints then Bot else shape in
  let base_paths =
    Taints.fold
      (fun (b : T.guarded_taint) (acc : (T.base * T.offset list) list option) ->
        match (b.taint.orig, acc) with
        | T.Var { base; offset }, Some paths -> (
            match paths with
            | (base', _) :: _ when not (T.equal_base base base') -> None
            | _ -> Some ((base, offset) :: paths))
        | _, None -> None
        | (T.Src _ | T.Shape_var _ | T.Control), Some _ -> acc)
      taints (Some [])
  in
  match (shape, base_paths) with
  | (Obj _ | Arg _ | Fun _), Some (((base, _) :: _) as paths) ->
      Arg
        (base, List.sort_uniq (List.compare T.compare_offset) (List.map snd paths))
  | Bot, _
  | (Obj _ | Arg _ | Fun _), (Some [] | None) ->
      Bot

(* A read of [offset] on the shape 'Arg (arg, base_offsets)' of a parameter, a
 * field of 'this' or a global, whose value carries [taints]: the polymorphic
 * taints extended by [offset], under the shape extended the same way. 'None'
 * when [offset] is a method call. *)
let find_in_arg ?max ~lang ~taints offset arg base_offsets =
  (* Mirror the method-vs-field discriminator from
   * [fix_poly_taint_with_offset]: when any offset segment has a
   * function type ([TyFun]), this is a method call on an [Arg]-shaped
   * value (e.g. [arr.begin()] in C++). Extending the Arg shape through
   * the method would make the receiver look like a callback and fire
   * false HOF dispatch. Fall through to the poly-taint path instead. *)
  if List.exists is_method_offset offset then None
  else
    (* Extend each alternative path with the additional [offset],
     * via [compose_offset] (cycle guard + [taint_MAX_POLY_OFFSET]
     * cap). The poly-taints
     * below are bounded by [fix_poly_taint_with_offset]; without the
     * same bound here the Arg shape's offset grows with structure depth
     * (e.g. a deep [x = x.f] forwarding chain). Since [Shape.equal] and
     * [Shape.compare] traverse the whole offset list, an unbounded
     * offset makes each shape comparison O(depth) and degrades
     * performance on such chains. *)
    let extended =
      base_offsets
      |> List.map (fun base_off -> compose_offset ?max ~lang base_off offset)
      |> List.sort_uniq (List.compare T.compare_offset)
    in
    let taints = fix_poly_taint_with_offset ?max ~lang offset taints in
    Some (Cell (Xtaint.of_taints taints, Arg (arg, extended)))

(*********************************************************)
(* Unification (merging shapes) *)
(*********************************************************)

(* [cell] with every 'Clean' leaf, at any depth, given the taint a read of
 * the leaf gives on the other path: [leaf], the taint of that path's whole
 * value, extended by the leaf's [offset] from the joined cell
 * ('fix_poly_taint_with_offset'; a method offset gives none). The leaf is
 * dropped when a read of it would carry exactly [leaf] down to it anyway
 * ([carry] is what the read carries into [cell]: the taint of the nearest
 * enclosing cell that has one, 'find_in_cell_w_carry'), else replaced by a
 * cell holding that taint. Every other cell keeps its own taint. 'None' when
 * nothing is left
 * of [cell] (INVARIANT(cell)); [cell] itself when it has no 'Clean' leaf, in
 * one pass, so a join that changes nothing allocates nothing. *)
let rec replace_clean_leaves ~lang ~offset ~carry ~leaf
    (Cell (xtaint, shape) as cell) =
  match (xtaint, shape) with
  | `Clean, _ ->
      if Taints.equal leaf carry then None
      else
        let taints = fix_poly_taint_with_offset ~lang offset leaf in
        if Taints.is_empty taints then None
        else Some (Cell (`Tainted taints, Bot))
  | _, Obj obj -> (
      let carry =
        match xtaint with
        | `Tainted taints -> taints
        | `None
        | `Clean ->
            carry
      in
      let obj' =
        Fields.fold
          (fun o c acc ->
            match
              replace_clean_leaves ~lang ~offset:(offset @ [ o ]) ~carry ~leaf c
            with
            | Some c' when phys_equal c' c -> acc
            | Some c' -> Fields.add o c' acc
            | None -> Fields.remove o acc)
          obj obj
      in
      if phys_equal obj' obj then Some cell
      else
        match (xtaint, Fields.is_empty obj') with
        | (`None | `Clean), true -> None
        | `Tainted _, true -> Some (Cell (xtaint, Bot))
        | _, false -> Some (Cell (xtaint, Obj obj')))
  | _, (Bot | Arg _ | Fun _) -> Some cell

let rec unify_cell ~lang cell1 cell2 =
  let (Cell (xtaint1, shape1)) = cell1 in
  let (Cell (xtaint2, shape2)) = cell2 in
  (* TODO: Apply 'Flag_semgrep.max_taint_set_size' here too ? *)
  let xtaint = Xtaint.union xtaint1 xtaint2 in
  let carry = Xtaint.to_taints xtaint in
  let shape =
    unify_shape ~lang
      (taint_untracked_fields ~lang ~carry ~other:cell2 shape1)
      (taint_untracked_fields ~lang ~carry ~other:cell1 shape2)
  in
  match (xtaint, shape) with
  (* Restore INVARIANT(cell).2: 'Xtaint.union' gives 'Clean ∪ None = Clean'
   * while 'unify_shape' gives 'Bot ∪ shape = shape', so unifying
   * 'Cell(Clean, Bot)' with 'Cell(None, Obj _)' would produce
   * 'Cell(Clean, Obj _)'. The 'Clean' claim only held on one side, and a
   * join must not hide the taint recorded under the other side's shape
   * ('find_in_cell_w_carry' stops at a 'Clean' cell). *)
  | `Clean, (Obj _ | Arg _ | Fun _) -> Cell (`None, shape)
  | ( (`Clean | `None | `Tainted _),
      (Bot | Obj _ | Arg _ | Fun _) ) ->
      Cell (xtaint, shape)

(* [shape] as it must be seen at a join whose other side is [other].
 *
 * A field of [shape] that [other] does not track is, on the path of [other],
 * what a read of it there gives ('find_in_cell_w_carry'): the 'Oany' entry
 * of an object, the field of a parameter, or else the taint of the whole
 * value. The first two are joined into the field. For the third only the
 * 'Clean' leaves of the field take the taint ('replace_clean_leaves'), and
 * only when a read of the leaf would not carry it there by itself. A cell
 * of the field with a taint of its own keeps just that, although a read of
 * it on the other path gives the whole value's taint too: joining that into
 * every cell of the field would store the same set once per cell, at every
 * depth, for every later walk of the shape to pay for. Otherwise the field
 * would survive the join as it is, because 'unify_shape' keeps the object
 * ('Bot ∪ Obj = Obj', 'Arg ∪ Obj = Obj') and 'unify_obj' keeps a field that
 * is on one side only, and a 'Clean' field would hide the taint of the whole
 * value, e.g. 'q' in
 *
 *     p, q = s.split("?", 1) if c else (s, "")
 *
 * A literal records its untainted fields as 'Clean', and so does a
 * sanitizer. A field that [other] tracks is left to 'unify_obj'. *)
and taint_untracked_fields ~lang ~carry ~other:(Cell (xtaint, other_shape))
    shape =
  match shape with
  | Obj obj ->
      let whole =
        match xtaint with
        | `Tainted taints -> Some taints
        | `None
        | `Clean ->
            None
      in
      let read_on_other o =
        match (other_shape, xtaint) with
        | Obj other_obj, _ when Fields.mem o other_obj -> `Tracked
        | Obj other_obj, _ -> (
            match Fields.find_opt T.Oany other_obj with
            | Some any_cell -> `Cell any_cell
            | None -> `Whole)
        | Arg (arg, base_offsets), `Tainted taints -> (
            match find_in_arg ~lang ~taints [ o ] arg base_offsets with
            | Some cell -> `Cell cell
            | None -> `Whole)
        | Arg _, (`None | `Clean)
        | (Bot | Fun _), _ ->
            `Whole
      in
      let obj =
        Fields.filter_map
          (fun o field ->
            match (read_on_other o, whole) with
            | `Tracked, _
            | `Whole, None ->
                Some field
            | `Cell cell, _ -> Some (unify_cell ~lang cell field)
            | `Whole, Some leaf ->
                replace_clean_leaves ~lang ~offset:[ o ] ~carry ~leaf field)
          obj
      in
      if Fields.is_empty obj then Bot else Obj obj
  | Bot
  | Arg _
  | Fun _ ->
      shape

and unify_shape ~lang shape1 shape2 =
  match (shape1, shape2) with
  | Bot, shape
  | shape, Bot ->
      (* 'Bot' acts like a do-not-care. *)
      shape
  | Obj obj1, Obj obj2 -> Obj (unify_obj ~lang obj1 obj2)
  | ( Fun { params = params1; params_il = params_il1; effects = effects1 },
      Fun { params = params2; params_il = params_il2; effects = effects2 } )
    ->
      if Signature.equal_params params1 params2
         && Signature.equal_params_il params_il1 params_il2
      then
        Fun {
          params = params1;
          params_il = params_il1;
          effects = Effects.union effects1 effects2;
        }
      else (
        (* Two Fun shapes from different lambdas. Their effects'
         * guards anchor in distinct IL.names (sids differ), so we
         * cannot pick a single [params_il] that lets the walker
         * substitute both sides' captures. Keep shape1; drop shape2.
         * Same precedent as below for non-equal simplified params. *)
        Log.warn (fun m ->
            m
              "Trying to unify two fun shapes with different parameters: %s ~ \
               %s"
              (Signature.show_params params1)
              (Signature.show_params params2));
        shape1)
  | Arg (arg1, offsets1), Arg (arg2, offsets2) when T.equal_base arg1 arg2 ->
      (* Same base: set-union the alternative offsets so a value
       * bound to different offsets across branches retains every
       * alternative. [sort_uniq] gives a canonical order and dedups. *)
      let merged =
        List.sort_uniq (List.compare T.compare_offset) (offsets1 @ offsets2)
      in
      Arg (arg1, merged)
  | Arg ((T.BThis | T.BGlob _), _), (Arg (T.BArg _, _) as param_shape)
  | (Arg (T.BArg _, _) as param_shape), Arg ((T.BThis | T.BGlob _), _) ->
      (* A parameter's shape stands for a callback the caller passes; the
       * shape of a field of 'this' or of a global only says which l-value
       * the value is, which its 'Var' taint says too. *)
      param_shape
  | Arg (arg1, _), Arg (arg2, _) ->
      (* Different bases: the shape lattice would need constraint
       * solving to handle this precisely. See e.g.
       *
       *     def foo(a, b):
       *       tup = (a,)
       *       tup[0] = b
       *       return tup
       *
       * Here the signature of [foo] would ignore the shape of [b].
       * TODO: record and solve constraints. *)
      Log.warn (fun m ->
          m "Trying to unify two different arg shapes: %s ~ %s"
            (T.show_base arg1) (T.show_base arg2));
      shape1
  (* 'Arg' acts like a shape variable. *)
  | Arg _, (Obj _ as obj)
  | (Obj _ as obj), Arg _ ->
      obj
  | Arg _, (Fun _ as func)
  | (Fun _ as func), Arg _ ->
      func
  | Obj _, Fun _
  | Fun _, Obj _ ->
      (* This could be caused by bugs in Semgrep, or by an if-then-else in a
       * dynamic language like Python where the same variable has different types
       * in each branch, or by unsafe casts in C/C++ perhaps. *)
      Log.err (fun m ->
          m "Trying to unify incompatible shapes: %s ~ %s" (show_shape shape1)
            (show_shape shape2));
      (* Not sure what to do here, so we just pick one arbitrary shape. *)
      shape1

and unify_obj ~lang obj1 obj2 =
  (* THINK: Apply taint_MAX_OBJ_FIELDS limit ? *)
  Fields.union (fun _ x y -> Some (unify_cell ~lang x y)) obj1 obj2

(*********************************************************)
(* Object shapes *)
(*********************************************************)

let field_cell (taints : Taints.t) (shape : shape) : cell =
  match (Xtaint.of_taints taints, shape) with
  | `None, Bot ->
      (* Literal record/tuple construction observed this field with no
       * taint and no sub-structure. Record it as [`Clean] rather than
       * dropping it: a missing entry in an [Obj] makes
       * [find_in_obj_w_carry] fall through to [`Not_found] and leak
       * the caller's flattened poly-taint, breaking field-sensitive
       * taint across literal record/dict construction. [`Clean] blocks
       * that fallback in [find_in_cell_w_carry] while still letting
       * later writes (e.g. [obj.body = source()]) take effect via
       * [Xtaint.union `Clean (`Tainted _) = `Tainted _]. The cell
       * [(`Clean, Bot)] satisfies INVARIANT(cell).1 (xtaint ≠ None)
       * and INVARIANT(cell).2 (Clean ⇒ shape = Bot). *)
      Cell (`Clean, Bot)
  | xtaint, shape -> Cell (xtaint, shape)

let add_field_to_obj_check_invariant obj offset taints shape =
  Fields.add offset (field_cell taints shape) obj

let tuple_like_obj taints_and_shapes : shape =
  let _index, obj =
    taints_and_shapes
    |> List.fold_left
         (fun (i, obj) (taints, shape) ->
           let obj =
             add_field_to_obj_check_invariant obj (T.Oint i) taints shape
           in
           (i + 1, obj))
         (0, Fields.empty)
  in
  (* See INVARIANT(cell) *)
  if Fields.is_empty obj then Bot else Obj obj

(* The offset of an entry of a dict literal at the key [e], as
   'T.offset_of_IL' gives it for an index: the key is [e], or the literal
   that constant propagation gives a variable or an attribute. *)
let offset_of_entry_key (lang : Lang.t) (e : IL.exp) : T.offset =
  let offset_of_key (key : IL.exp) : T.offset =
    T.offset_of_IL lang { IL.o = IL.Index key; oorig = IL.NoOrig }
  in
  match e.IL.e with
  | Fetch { base = Var (name : IL.name); rev_offset = [] }
  | Fetch { rev_offset = { o = Dot (name : IL.name); _ } :: _; _ } -> (
      match !(name.id_info.id_svalue) with
      | Some (G.Lit literal) -> offset_of_key { e with e = Literal literal }
      | Some (G.Cst _ | G.Sym _ | G.NotCst)
      | None ->
          T.Oany)
  | __else__ -> offset_of_key e

(* The variable that the key of an entry at 'Oany' is: two entries at one
   variable write one key. *)
let variable_of_unknown_key (lang : Lang.t) (e : IL.exp) : IL.name option =
  match (offset_of_entry_key lang e, e.IL.e) with
  | T.Oany, Fetch { base = Var (name : IL.name); rev_offset = [] } -> Some name
  | __else__ -> None

(* The entries of [obj] are those before an entry whose key is unknown (a
 * dynamic key or a spread), which may override any of them: each joins
 * [entry]. *)
let join_entries_before_unknown_key ~lang (obj : obj) (entry : cell) : obj =
  Fields.map (fun (cell : cell) -> unify_cell ~lang cell entry) obj

(* A dict literal is the dict of its entries written in order. An entry at
   an unknown key, 'Oany', joins the cell of every key written before it, as
   a write through 'Oany' does, unless a later entry is at the same
   variable: that one overwrites it. *)
let record_or_dict_like_obj ~lang taints_and_shapes : shape =
  let _later_variables, entries =
    List.fold_right
      (fun field ((later : IL.NameSet.t), entries) ->
        match field with
        | `Entry ((e : IL.exp), _, _) -> (
            match variable_of_unknown_key lang e with
            | Some (name : IL.name) when IL.NameSet.mem name later ->
                (later, entries)
            | Some (name : IL.name) ->
                (IL.NameSet.add name later, field :: entries)
            | None -> (later, field :: entries))
        | `Field _
        | `Spread _ ->
            (later, field :: entries))
      taints_and_shapes
      (IL.NameSet.empty, [])
  in
  let obj =
    entries
    |> List.fold_left
         (fun obj field ->
           match field with
           | `Field (name, taints, shape) ->
               add_field_to_obj_check_invariant obj (T.Ofld name) taints shape
           | `Entry (e, taints, shape) -> (
               match offset_of_entry_key lang e with
               | T.Oany ->
                   let entry = field_cell taints shape in
                   join_entries_before_unknown_key ~lang obj entry
                   |> Fields.update T.Oany (function
                        | Some (cell : cell) -> Some cell
                        | None -> Some entry)
               | (T.Ofld _ | T.Oint _ | T.Ostr _ | T.Oslice _) as offset ->
                   add_field_to_obj_check_invariant obj offset taints shape)
           | `Spread (taints, shape) -> (
               let obj =
                 if Taints.is_empty taints then obj
                 else
                   join_entries_before_unknown_key ~lang obj
                     (Cell (Xtaint.of_taints taints, Bot))
               in
               match shape with
               | Obj obj' ->
                   let obj =
                     match Fields.find_opt T.Oany obj' with
                     | Some (unknown_key : cell) ->
                         join_entries_before_unknown_key ~lang obj unknown_key
                     | None -> obj
                   in
                   unify_obj ~lang obj obj'
               | Bot
               | Arg _
               | Fun _ ->
                   Log.err (fun m ->
                       m
                         "record_or_dict_like_obj: expected Obj shape but \
                          found %s"
                         (show_shape shape));
                   obj))
         Fields.empty
  in
  (* See INVARIANT(cell) *)
  if Fields.is_empty obj then Bot else Obj obj

(*********************************************************)
(* Collect/union all taints *)
(*********************************************************)

(* THINK: Generalize to "fold" ? *)
(* The taints in a cell, a shape or an object, except those under the
   offsets [excluded]. *)
let rec gather_taints_in_cell_acc ~(excluded : T.offset list list) acc cell =
  let (Cell (xtaint, shape)) = cell in
  match xtaint with
  | `Clean ->
      (* Due to INVARIANT(cell) we can just stop here. *)
      acc
  | `None -> gather_taints_in_shape_acc ~excluded acc shape
  | `Tainted taints ->
      gather_taints_in_shape_acc ~excluded (Taints.union taints acc) shape

and gather_taints_in_shape_acc ~(excluded : T.offset list list) acc = function
  | Bot -> acc
  | Obj obj -> gather_taints_in_obj_acc ~excluded acc obj
  | Arg (base, offsets) ->
      (* One [Shape_var] per alternative offset. *)
      List.fold_left
        (fun (acc : Taints.t) (off : T.offset list) ->
          let lval = { T.base; offset = off } in
          let taint =
            { T.orig = T.Shape_var (lval, excluded); tokens = Taint_trace.Nil }
          in
          Taints.add_taint taint acc)
        acc offsets
  | Fun _ ->
      (* Consider a third-party/opaque function to which we pass a record that
       * contains a function object. Should be gather the taints in the function
       * shape? In principle, no, since taints within a function shape aren't
       * reachable until the function gets called...
       *
       * TODO: We could perhaps consider gathering the concrete taint sources
       * that may be reachable if the function ever gets called? *)
      acc

and gather_taints_in_obj_acc ~(excluded : T.offset list list) acc obj =
  Fields.fold
    (fun (o : T.offset) o_cell acc ->
      if is_excluded o excluded then acc
      else
        gather_taints_in_cell_acc
          ~excluded:(excluded_under o excluded)
          acc o_cell)
    obj acc

let gather_all_taints_in_cell =
  gather_taints_in_cell_acc ~excluded:[] Taints.empty

let gather_all_taints_in_shape =
  gather_taints_in_shape_acc ~excluded:[] Taints.empty

(*********************************************************)
(* Depth widening (shape truncation) *)
(*********************************************************)

(* Widen a cell to at most [budget] further levels of [Obj] nesting.
 *
 * A self-recursive tree-builder (a function that wraps its own recursive
 * result in a fresh container) has no fixpoint in the shape domain: each
 * SCC round of the interfile fold nests its return shape one level deeper,
 * and branch unification can double the node count per round.
 * [Limits_semgrep.taint_MAX_SHAPE_DEPTH] only widens the *equality* test,
 * which stops the iteration after near-depth-50 shapes have already been
 * built and instantiated — far past any practical cost. This truncates
 * where the cost is incurred, when a signature is stored.
 *
 * Subtrees below the cutoff collapse into the cutoff cell's xtaint via
 * [gather_all_taints_in_cell]: fields below the cutoff then inherit the
 * cell's own taint (see the 'x.a.v' example in INVARIANT(cell)'s doc), so
 * reachability of the deep taints is preserved at the price of offset
 * precision. [`Clean] markers below the cutoff are dropped (conservative
 * towards taint). [Fun] shapes are left untouched here: truncating one would
 * drop its effects (real false negatives), they don't participate in the
 * tree-builder ascending chain bounded here, and their inner shapes were
 * already truncated when the lambda's own signature was stored. Their own
 * nesting is bounded separately by [bound_fun_shape].
 *
 * Returns [None] when the truncated cell carries no information
 * ([`None]/[Bot]), so obj entries can be dropped and INVARIANT(cell) is
 * preserved. *)
let rec truncate_cell ~budget cell : cell option =
  let (Cell (xtaint, shape)) = cell in
  match shape with
  | Bot
  | Arg _
  | Fun _ ->
      Some cell
  | Obj obj ->
      if budget <= 0 then (
        let deep = gather_all_taints_in_cell cell in
        if Taints.is_empty deep then None
        else Some (Cell (`Tainted deep, Bot)))
      else
        let obj' =
          Fields.filter_map
            (fun _o inner -> truncate_cell ~budget:(budget - 1) inner)
            obj
        in
        let shape' = if Fields.is_empty obj' then Bot else Obj obj' in
        (match (xtaint, shape') with
        (* Restore INVARIANT(cell).1 *)
        | `None, Bot -> None
        (* Restore INVARIANT(cell).2, see 'unify_cell'. *)
        | `Clean, (Obj _ | Arg _ | Fun _) -> Some (Cell (`None, shape'))
        | ( (`Clean | `None | `Tainted _),
            (Bot | Obj _ | Arg _ | Fun _) ) ->
            Some (Cell (xtaint, shape')))

(* Fast path for [truncate_shape]: [record_effects] truncates every effect
 * it records, and almost all shapes are nowhere near the cutoff, so don't
 * rebuild (reallocate) a shape that is already within budget. Short-circuits
 * via [Fields.exists]. *)
let rec cell_depth_exceeds ~budget (Cell (_xtaint, shape)) =
  shape_depth_exceeds ~budget shape

and shape_depth_exceeds ~budget shape =
  match shape with
  | Bot
  | Arg _
  | Fun _ ->
      false
  | Obj obj ->
      budget <= 0
      || Fields.exists
           (fun _o cell -> cell_depth_exceeds ~budget:(budget - 1) cell)
           obj

(* Widen [shape] to at most [max_depth] levels of [Obj] nesting;
 * see [truncate_cell]. *)
let truncate_shape ~max_depth shape =
  if max_depth < 1 then shape
  else
    match shape with
    | Bot
    | Arg _
    | Fun _ ->
        shape
    | Obj obj ->
        if not (shape_depth_exceeds ~budget:max_depth shape) then shape
        else
          let obj' =
            Fields.filter_map
              (fun _o cell -> truncate_cell ~budget:(max_depth - 1) cell)
              obj
          in
          if Fields.is_empty obj' then Bot else Obj obj'

(* Widen the shapes an effect stores: [Obj] nesting by [truncate_shape],
 * [Fun] nesting by [bound_fun_shape]. Identity-preserving: returns [eff] itself
 * when no shape changed (both widenings return a shape physically unchanged
 * when it is within budget), so [Effects.map] in [truncate_signature] can
 * keep the original set without re-inserting structurally-equal effects. *)
let rec map_effect_shapes ~(widen : shape -> shape)
    (eff : Shape_and_sig.Effect.t) : Shape_and_sig.Effect.t =
  match eff with
  | Shape_and_sig.Effect.ToReturn tr ->
      let data_shape = widen tr.data_shape in
      if phys_equal data_shape tr.data_shape then eff
      else Shape_and_sig.Effect.ToReturn { tr with data_shape }
  | Shape_and_sig.Effect.ToSinkInCall r ->
      let widen_arg arg =
        match arg with
        | IL.Unnamed (taints, shape) ->
            let shape' = widen shape in
            if phys_equal shape' shape then arg
            else IL.Unnamed (taints, shape')
        | IL.Named (ident, (taints, shape)) ->
            let shape' = widen shape in
            if phys_equal shape' shape then arg
            else IL.Named (ident, (taints, shape'))
      in
      let args_taints = List_.map widen_arg r.args_taints in
      if List.for_all2 phys_equal args_taints r.args_taints then eff
      else Shape_and_sig.Effect.ToSinkInCall { r with args_taints }
  | Shape_and_sig.Effect.ToSink _
  | Shape_and_sig.Effect.ToLval _ ->
      eff

(* Bound the nesting of [Fun] shapes to [levels] below this point; see
 * [Limits_semgrep.taint_MAX_SIG_FUN_DEPTH] for why a stored signature
 * otherwise grows without bound. A [Fun] past the budget collapses to
 * [Bot]; within it, the same bound applies one level down to the shapes
 * its own effects store. Identity-preserving like [truncate_shape]. *)
and bound_fun_shape ~levels (shape : shape) : shape =
  match shape with
  | Bot
  | Arg _ ->
      shape
  | Fun sig_ ->
      if levels <= 0 then Bot
      else
        let effects =
          Effects.map
            (map_effect_shapes ~widen:(bound_fun_shape ~levels:(levels - 1)))
            sig_.Signature.effects
        in
        if phys_equal effects sig_.Signature.effects then shape
        else Fun { sig_ with Signature.effects }
  | Obj obj ->
      let changed = ref false in
      let obj' =
        Fields.map
          (fun (Cell (xtaint, inner) as cell) ->
            let inner' = bound_fun_shape ~levels inner in
            if phys_equal inner' inner then cell
            else (
              changed := true;
              Cell (xtaint, inner')))
          obj
      in
      if !changed then Obj obj' else shape

let truncate_effect ~max_depth (eff : Shape_and_sig.Effect.t) :
    Shape_and_sig.Effect.t =
  let widen shape =
    truncate_shape ~max_depth shape
    |> bound_fun_shape ~levels:Limits_semgrep.taint_MAX_SIG_FUN_DEPTH
  in
  map_effect_shapes ~widen eff

(* Widen every shape stored in a signature's effects; the entry point used
 * by the interfile fold when a signature is (re-)stored. [Effects.map]
 * returns the set physically unchanged when [truncate_effect] is the
 * identity on every element, so the common case allocates nothing. *)
let truncate_signature ~max_depth (s : Signature.t) : Signature.t =
  let effects = Effects.map (truncate_effect ~max_depth) s.effects in
  if phys_equal effects s.effects then s else { s with effects }

(*********************************************************)
(* Find an offset *)
(*********************************************************)

let rec find_in_cell_w_carry ?max ~lang ~taints offset cell =
  let (Cell (xtaint, shape)) = cell in
  match offset with
  | [] -> `Found cell
  | _ :: _ -> (
      match xtaint with
      | `Clean ->
          if shape <> Bot then
            Log.err (fun m ->
                m "BUG: Taint_shape.find_in_cell: INVARIANT(cell).2 is broken");
          `Clean
      | `None -> find_in_shape_w_carry ?max ~lang ~taints offset shape
      | `Tainted taints ->
          find_in_shape_w_carry ?max ~lang ~taints offset shape)

and find_in_shape_w_carry ?max ~lang ~taints offset shape =
  let not_found = `Not_found (taints, shape, offset) in
  match shape with
  (* offset <> [] *)
  | Bot -> not_found
  | Obj obj -> find_in_obj_w_carry ?max ~lang ~taints offset obj
  | Arg (arg, base_offsets) -> (
      match find_in_arg ?max ~lang ~taints offset arg base_offsets with
      | Some cell -> `Found cell
      | None ->
          Log.debug (fun m ->
              m "Could not find offset %s in polymorphic shape %s"
                (debug_offset offset) (show_shape shape));
          not_found)
  | Fun _ ->
      (* This is an error, we just don't want to crash here. *)
      Log.err (fun m ->
          m "Could not find offset %s in function shape %s"
            (debug_offset offset) (show_shape shape));
      not_found

and find_in_obj_w_carry ?max ~lang ~taints (offset : T.offset list) obj =
  let not_found = `Not_found (taints, Obj obj, offset) in
  (* offset <> [] *)
  match offset with
  | [] ->
      Log.err (fun m -> m "BUG: Taint_shape.fix_xtaint_obj: empty offset");
      not_found
  | o :: offset -> (
      match o with
      | Oany (* arbitrary index [*] *) -> (
          (* consider all fields/indexes *)
          match
            Fields.fold
              (fun _ cell acc ->
                match (acc, find_in_cell_w_carry ?max ~lang ~taints offset cell) with
                | None, (`Not_found _ | `Clean) -> None
                | Some cell, (`Not_found _ | `Clean)
                | None, `Found cell ->
                    Some cell
                | Some cell1, `Found cell2 ->
                    Some (unify_cell ~lang cell1 cell2))
              obj None
          with
          | None -> not_found
          | Some cell -> `Found cell)
      | Oslice n -> (
          (* Read the trailing-rest from index [n]. Filter [Fields] to
           * entries that intersect the slice [n, infinity), recurse with
           * the appropriate composed offset, unify all matches.
           * The composition law lets a coarser sub-slice [Oslice m]
           * (m < n) contribute its tail-from-(n-m):
           *   Oslice n :: Oslice m :: rest = Oslice (n-m) :: rest.
           * Per INVARIANT(obj), the [Oany] entry carries every index that
           * is not tracked, some of which are in the slice. *)
          match
            Fields.fold
              (fun key cell acc ->
                let recur_offset =
                  match key with
                  | Oint k when k >= n -> Some offset
                  | Oslice m when m >= n -> Some offset
                  | Oslice m ->
                      (* m < n by case order; n - m > 0 *)
                      Some (T.Oslice (n - m) :: offset)
                  | Oany -> Some offset
                  | Oint _
                  | Ofld _
                  | Ostr _ ->
                      None
                in
                match recur_offset with
                | None -> acc
                | Some recur_offset -> (
                    match
                      (acc, find_in_cell_w_carry ?max ~lang ~taints recur_offset cell)
                    with
                    | None, (`Not_found _ | `Clean) -> None
                    | Some cell, (`Not_found _ | `Clean)
                    | None, `Found cell ->
                        Some cell
                    | Some c1, `Found c2 -> Some (unify_cell ~lang c1 c2)))
              obj None
          with
          | None -> not_found
          | Some cell -> `Found cell)
      | Ofld _
      | Oint _
      | Ostr _ -> (
          match Fields.find_opt o obj with
          | Some o_cell -> find_in_cell_w_carry ?max ~lang ~taints offset o_cell
          | None -> (
              (* Per INVARIANT(obj) in [Shape_and_sig], an [Oany] entry
               * carries the taint and shape of any field that is not
               * explicitly tracked — e.g. after `arr[i] = tainted` the
               * taint lives under [Oany], and a read of the untracked
               * `arr[0]` must find it. A *tracked* field does not consult
               * [Oany]: writes through [Oany] weak-update every tracked
               * entry (see [update_offset_in_obj]), so tracked entries
               * are already up to date. *)
              match Fields.find_opt T.Oany obj with
              | None -> not_found
              | Some any_cell ->
                  find_in_cell_w_carry ?max ~lang ~taints offset any_cell)))

let find_in_cell ?max ~lang offset cell =
  find_in_cell_w_carry ?max ~lang ~taints:Taints.empty offset cell

let option_of_find_result ?max ~lang res =
  match res with
  | `Clean -> None
  | `Not_found (taints, shape, offset) ->
      let read_taints = taints in
      let taints = taints_of_missed_read ?max ~lang ~shape offset read_taints in
      Some (taints, shape_of_missed_read shape ~read_taints taints)
  | `Found (Cell (xtaint, shape)) -> Some (Xtaint.to_taints xtaint, shape)

let find_in_cell_poly ?max ~lang offset cell =
  find_in_cell ?max ~lang offset cell
  |> option_of_find_result ?max ~lang

let find_in_shape_poly ?max ~lang ~taints offset shape =
  match offset with
  | [] -> Some (taints, shape)
  | _ :: _ ->
      find_in_shape_w_carry ?max ~lang ~taints offset shape
      |> option_of_find_result ?max ~lang

(*********************************************************)
(* Update the xtaint and shape of an offset *)
(*********************************************************)

(* Finds an 'offset' within a 'cell' and updates it via 'f'. *)
let rec update_offset_in_cell ~f offset cell =
  let xtaint, shape =
    match (cell, offset) with
    | Cell (xtaint, shape), [] -> f xtaint shape
    | Cell (xtaint, shape), _ :: _ ->
        let shape = update_offset_in_shape ~f offset shape in
        (xtaint, shape)
  in
  match (xtaint, shape) with
  (* Restore INVARIANT(cell).1 *)
  | `None, Bot -> None
  | `Tainted taints, Bot when Taints.is_empty taints -> None
  (* Restore INVARIANT(cell).2 *)
  | `Clean, (Obj _ | Arg _ | Fun _) ->
      (* If we are tainting an offset of this cell, the cell cannot be
         considered clean anymore. *)
      Some (Cell (`None, shape))
  | `Clean, Bot
  | `None, (Obj _ | Arg _ | Fun _)
  | `Tainted _, (Bot | Obj _ | Arg _ | Fun _) ->
      Some (Cell (xtaint, shape))

and update_offset_in_shape ~f offset shape =
  match shape with
  | Bot
  | Arg _ ->
      let shape = Obj Fields.empty in
      update_offset_in_shape ~f offset shape
  | Obj obj -> (
      match update_offset_in_obj ~f offset obj with
      | None -> Bot
      | Some obj -> Obj obj)
  | Fun _ ->
      (* This is an error, we just don't want to crash here. *)
      Log.err (fun m ->
          m "Could not update offset %s in function shape %s"
            (debug_offset offset) (show_shape shape));
      shape

and update_offset_in_obj ~f offset obj =
  let obj' =
    match offset with
    | [] ->
        Log.err (fun m ->
            m "internal_UNSAFE_update_obj: Impossible happened: empty offset");
        obj
    | o :: offset -> (
        let o, obj = internal_UNSAFE_find_offset_in_obj o obj in
        match o with
        | Oany (* arbitrary index [*] *) ->
            (* consider all fields/indexes *)
            Fields.filter_map (fun _o' -> update_offset_in_cell ~f offset) obj
        | Oslice n ->
            (* Update the trailing-rest from index [n]. For each entry
             * intersecting [n, infinity), apply the update with the
             * appropriately composed inner offset; entries outside the
             * slice pass through unchanged. *)
            Fields.filter_map
              (fun key cell ->
                match key with
                | Oint k when k >= n -> update_offset_in_cell ~f offset cell
                | Oslice m when m >= n -> update_offset_in_cell ~f offset cell
                | Oslice m ->
                    (* m < n by case order; n - m > 0 *)
                    update_offset_in_cell ~f (T.Oslice (n - m) :: offset) cell
                | Oint _
                | Ofld _
                | Ostr _
                | Oany ->
                    Some cell)
              obj
        | Ofld _
        | Oint _
        | Ostr _ ->
            obj
            |> Fields.update o (fun opt_cell ->
                   let* cell = opt_cell in
                   update_offset_in_cell ~f offset cell))
  in
  if Fields.is_empty obj' then None else Some obj'

(*********************************************************)
(* Updating an offset *)
(*********************************************************)

let update_offset_and_unify ~lang new_taints new_shape offset opt_cell =
  if taints_and_shape_are_relevant new_taints new_shape then
    let new_xtaint =
      (* THINK: Maybe Dataflow_tainting 'check_xyz' should be returning 'Xtaint.t'? *)
      Xtaint.of_taints new_taints
    in
    let cell = opt_cell ||| cell_none_bot in
    let add_new_taints xtaint shape =
      let shape = unify_shape ~lang new_shape shape in
      match xtaint with
      | `None
      | `Clean ->
          (* Since we're adding taint we cannot have `Clean here. *)
          (new_xtaint, shape)
      | `Tainted taints as xtaint ->
          if
            !Flag_semgrep.max_taint_set_size =|= 0
            || Taints.cardinal taints < !Flag_semgrep.max_taint_set_size
          then (Xtaint.union new_xtaint xtaint, shape)
          else (
            (* nosemgrep: no-logs-in-library *)
            Log.warn (fun m ->
                m
                  "TAINT_SET_SATURATED: offset=%s cardinal=%d dropping=%d"
                  (offset |> List_.map T.show_offset |> String.concat "")
                  (Taints.cardinal taints)
                  (match new_xtaint with
                   | `Tainted new_ts -> Taints.cardinal new_ts
                   | _ -> 0));
            (xtaint, shape))
    in
    update_offset_in_cell ~f:add_new_taints offset cell
  else
    (* To maintain INVARIANT(cell) we cannot return 'cell_none_bot'! *)
    opt_cell

(*********************************************************)
(* Clean taint *)
(*********************************************************)

(* TODO: Reformulate in terms of 'update_offset_in_cell' *)
let rec clean_cell (offset : T.offset list) cell =
  let (Cell (xtaint, shape)) = cell in
  match offset with
  | [] ->
      (* See INVARIANT(cell)
       *
       * THINK: If we had aliasing, we would have to keep the previous shape
       *  and just clean it all ? And we would also need to remove the 'Clean'
       *  mark from other cells that may be pointing to this cell in order to
       *  maintain the invariant ? *)
      Cell (`Clean, Bot)
  | [ Oany ] ->
      (* If an object is tainted, and we clean all its fields/indexes, then we
       * just clean the object itself. For example, if we assume that an array `a`
       * is tainted, and then we see `a[*]` being sanitized, then we assume that
       * `a` itself is being sanitized; otherwise `sink(a)` could be reported. *)
      Cell (`Clean, Bot)
  | _ :: _ ->
      let shape = clean_shape offset shape in
      Cell (xtaint, shape)

and clean_shape offset shape =
  match shape with
  | Bot
  | Arg _ ->
      let shape = Obj Fields.empty in
      clean_shape offset shape
  | Obj obj -> Obj (clean_obj offset obj)
  | Fun _ ->
      (* This is an error, we just don't want to crash here. *)
      Log.err (fun m ->
          m "Could not update offset %s in function shape %s"
            (debug_offset offset) (show_shape shape));
      shape

and clean_obj offset obj =
  match offset with
  | [] ->
      Log.err (fun m -> m "clean_obj: Impossible happened: empty offset");
      obj
  | o :: offset -> (
      match (o, internal_UNSAFE_find_offset_in_obj o obj) with
      | Oany, (_, obj) -> Fields.map (clean_cell offset) obj
      (* [o] is past the limit of tracked fields, so it has no cell, and the
         cells of the other fields are not written. *)
      | (Ofld _ | Oint _ | Ostr _ | Oslice _), (Oany, obj) -> obj
      | (Ofld _ | Oint _ | Ostr _ | Oslice _), (o, obj) ->
          Fields.update o (Option.map (fun cell -> clean_cell offset cell)) obj)

(* The offsets of the 'Clean' cells in [shape]. A cell at 'Oany' stands for
 * the fields past 'Limits_semgrep.taint_MAX_OBJ_FIELDS', not for every
 * field, and gives none. *)
let rec clean_offsets_in_shape (shape : shape) : T.offset list list =
  match shape with
  | Obj obj ->
      Fields.fold
        (fun o (Cell (xtaint, sub_shape)) acc ->
          match (o, xtaint) with
          | T.Oany, _ -> acc
          | _, `Clean -> [ o ] :: acc
          | _, (`None | `Tainted _) ->
              List.rev_append
                (List.map (fun (offset : T.offset list) -> o :: offset)
                   (clean_offsets_in_shape sub_shape))
                acc)
        obj []
  | Bot
  | Arg _
  | Fun _ ->
      []

(* The offsets that the 'Shape_var' of a value with [shape] excludes: those
 * of [excluded] and those clean in [shape]. A value tracks at most
 * 'Limits_semgrep.taint_MAX_OBJ_FIELDS' fields, and longer exclusions are
 * dropped. *)
let shape_var_exclusions ~(excluded : T.offset list list) (shape : shape) :
    T.offset list list =
  let exclusions = List.rev_append excluded (clean_offsets_in_shape shape) in
  if List.compare_length_with exclusions Limits_semgrep.taint_MAX_OBJ_FIELDS > 0
  then []
  else List.sort_uniq (List.compare T.compare_offset) exclusions

(* The taints reachable from a value that carries [taints] under [shape],
 * except those under the offsets [excluded]: the taints in [shape] outside
 * [excluded], and the 'Shape_var' of each 'Var' taint, which stands for the
 * fields of that l-value that [shape] does not track, except those clean in
 * [shape] or in [excluded]. *)
let gather_reachable_taints ~(excluded : T.offset list list) (taints : Taints.t)
    (shape : shape) : Taints.t =
  Taints.union
    (gather_taints_in_shape_acc ~excluded Taints.empty shape)
    (shape_vars_of_vars ~excluded:(shape_var_exclusions ~excluded shape) taints)

let gather_all_taints_in_args_taints
    (args_taints : (Taints.t * shape) IL.argument list) : Taints.t =
  args_taints
  |> List.fold_left
       (fun (acc : Taints.t) (arg : (Taints.t * shape) IL.argument) ->
         match arg with
         | IL.Named (_, (taints, shape))
         | IL.Unnamed (taints, shape) ->
             let shape_taints = gather_all_taints_in_shape shape in
             (* A 'Var' taint that no cell of [shape] holds is that of the
              * l-value the argument is: the value the call returns is
              * derived from it, and its 'Shape_var' stands for the fields
              * of that l-value except those clean in [shape]. *)
             let own_vars =
               var_taints_outside (var_lvals_of_taints shape_taints) taints
             in
             if Taints.is_empty own_vars then Taints.union shape_taints acc
             else
               let own_shape_vars =
                 shape_vars_of_vars
                   ~excluded:(shape_var_exclusions ~excluded:[] shape)
                   own_vars
               in
               (* The 'Shape_var' of an 'Arg' shape at that l-value has no
                * trace, and a union keeps the taint with the shorter one: it
                * gives way to the one of the 'Var', which has the trace. *)
               Taints.diff shape_taints own_shape_vars
               |> Taints.union own_shape_vars |> Taints.union acc)
       Taints.empty

(*********************************************************)
(* Enumerate tainted offsets *)
(*********************************************************)

let rec enum_in_cell cell : (T.offset list * Taints.t) Seq.t =
  let (Cell (taints, shape)) = cell in
  let x =
    match taints with
    | `Tainted taints -> Seq.cons ([], taints) Seq.empty
    | `Clean
    | `None ->
        Seq.empty
  in
  Seq.append x (enum_in_shape shape)

and enum_in_shape = function
  | Bot -> Seq.empty
  | Obj obj -> enum_in_obj obj
  | Arg _ ->
      (* TODO: First need to record taint shapes in 'ToLval'.  *)
      Seq.empty
  | Fun _ -> Seq.empty

and enum_in_obj obj =
  obj
  |> Fields.to_seq
  |> Seq.map (fun (o, cell) ->
         enum_in_cell cell
         |> Seq.map (fun (offset, taints) -> (o :: offset, taints)))
  |> Seq.concat
