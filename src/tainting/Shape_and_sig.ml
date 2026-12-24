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

(** Taint types. *)

open Common
module R = Rule
module T = Taint
module Log = Log_tainting.Log

(*****************************************************************************)
(* Taint shapes *)
(*****************************************************************************)

module Fields = Map.Make (struct
  type t = T.offset

  (* In taint shapes we consider 'Ofld' and 'Ostr' to be the same, given that
     in some languages like JS/TS you can treat records as if they were dicts
     with string keys. *)
  let compare (o1 : t) (o2 : t) =
    match (o1, o2) with
    | Ofld fld1, Ofld fld2 -> String.compare (fst fld1.ident) (fst fld2.ident)
    | Ostr str1, Ostr str2 -> String.compare str1 str2
    | Ofld fld1, Ostr str2 -> String.compare (fst fld1.ident) str2
    | Ostr str1, Ofld fld2 -> String.compare str1 (fst fld2.ident)
    | Oint i1, Oint i2 -> Int.compare i1 i2
    | Oslice n1, Oslice n2 -> Int.compare n1 n2
    | Oany, Oany -> 0
    | (Ofld _ | Ostr _), (Oint _ | Oslice _ | Oany) -> -1
    | Oint _, (Oslice _ | Oany) -> -1
    | Oslice _, Oany -> -1
    | Oany, (Ofld _ | Ostr _ | Oint _ | Oslice _) -> 1
    | Oslice _, (Ofld _ | Ostr _ | Oint _) -> 1
    | Oint _, (Ofld _ | Ostr _) -> 1
end)

(** A shape approximates an object or data structure, and tracks the taint
 * associated with its fields and indexes.
 *
 * Taint shapes are a bit like types. Right now this is mainly to support
 * field- and index-sensitivity, but shapes also provide a good foundation to
 * later add alias analysis.  This is somewhat inspired by
 *
 *     "Polymorphic type, region and effect inference"
 *     by Jean-Pierre Talpin and Pierre Jouvelot
 *
 * History
 * -------
 * Previously, we had a flat environment from l-values to their taint, and we had
 * to "reconstruct" the shape of objects when needed. For example, to check if a
 * variable was a struct, we looked for l-values in the environment that were an
 * "extension" of that variable. By recording shapes explicitly, implementing
 * field-sensitivity becomes more natural.
 *
 * Example
 * -------
 * For example, a record expression `{ a: "taint", b: "safe" }` would have
 * the shape `Obj { .a -> Cell({"taint"}, _|_) }`, recording that the field `a`
 * is tainted by the string literal `"taint"`. A field like '.a' (the dot '.'
 * indicates that it's a field) or an index like '[0]' will always have a 'cell'
 * shape, because they denote l-values. The first argument of a 'Cell' is its
 * xtaint or "taint status" (see 'Xtaint.t'). For each field and index, we track
 * its xtaint individually (field- and index-sensitivity). Field '.a' in
 * `Obj { .a -> Cell({"taint"}, _|_) }` has the taint set {"taint"} attached.
 * The second argument of 'Cell' is the shape of the objects stored in that cell.
 * The shape of field '.a' is '_|_' ("bottom") which is given to primitive types,
 * or whenever we "don't care" (or to act as "to-do" as well).
 *
 * TODO: Add 'Ptr' shapes and track aliasing.
 *)
module rec Shape : sig
  type shape =
    | Bot  (** _|_, don't know or don't care *)
    | Obj of obj
        (** An "object" or struct-like thing.

            Tuples or lists are also represented by 'Obj' shapes! We just treat
            constant indexes as if they were fields, and use 'Oany' to capture
            the non-constant indexes. *)
    | Arg of Taint.base * Taint.offset list list
        (** Represents the yet-unknown shape of the value of a polymorphic
            taint base: a function/method parameter, 'this' or a variable,
            optionally extended with one or more offset paths into it. Each
            inner [Taint.offset list] is a single path; the
            outer list is a disjunction of paths — a [cb] bound across two
            branches as [opts.a] in one and [opts.b] in the other has
            [Arg (opts, [[Ostr "a"]; [Ostr "b"]])]. Bare parameters use
            [Arg (BArg arg, [[]])]: one path, empty. At HOF dispatch the engine
            enumerates each path; at call-site instantiation each path is
            resolved against the caller's actual argument. *)
    | Fun of Signature.t
        (** Function shapes. These enable Semgrep to handle HOFs. *)

  and cell =
    | Cell of Xtaint.t * shape
        (** A cell or "reference" represents the "storage" of a value, like
            a variable in C.

            A cell may be explicitly tainted ('`Tainted'), not explicitly tainted
            ('`None' / "0"),  or explicitly clean ('`Clean' / "C").

            A cell that is not explicitly tainted inherits any taints from "parent"
            refs. A cell that is explicitly clean it is clean regardless.

            For example, given a variable `x` and the following statements:

                x.a := "taint";
                x.a.u := "clean";

            We could assign the following shape to `x`:

                Cell(`None, Obj {
                        .a -> Cell({"taint"}, Obj {
                                .u -> Cell(`Clean, _|_)
                                })
                        })

            We have that `x` itself has no taint directly assigned to it, but `x.a` is
            tainted (by the string `"taint"`). Other fields like `x.b` are not tainted.
            When it comes to `x.a`, we have that `x.a.u` has been explicitly marked clean,
            so `x.a.u` will be considered clean despite `x.a` being tainted. Any other field
            of `x.a` such as `x.a.v` will inherit the same taint as `x.a`.

            INVARIANT(cell): To keep shapes minimal:
              1. If the xtaint is '`None', then the shape is not 'Bot' and we can reach
                 another 'cell' whose xtaint is either '`Tainted' or '`Clean'.
              2. If the xtaint is '`Clean', then the shape is 'Bot'.
                 (If we add aliasing we may need to revisit this, and instead just mark
                  every reachable 'cell' as clean too.)

            TODO: We can attach "region ids" to refs and assign taints to regions rather than
              to refs directly, then we can have alias analysis.
          *)

  and obj = cell Fields.t
  (**
      * This a mapping from a 'Taint.offset' to a shape 'cell'.
      *
      * If an 'Obj' shape tracks an 'Oany' offset (an arbitrary index,
      * see 'Taint.offset'), then the taint and shape given to 'Oany' would
      * also be the taint and shape given to any field that is not being
      * explicitly tracked. If there is no 'Oany' in the 'Obj' shape, then a
      * field that is not explicitly tracked would just have an arbitrary or
      * "don't care" shape, and the taint that it inherits from its "parent"
      * 'cell's.
      *
      * THINK: Instead of 'Oany' maybe have an explicit field ?
      *
      * For example, given the assignment `x = { a: "taint", b: "safe" }`,
      * the shape of `x` would be `Cell(`None, Obj { .a -> Cell({"taint"}, _|_) })`.
      * The field `b` is omitted in the shape, and if we ask for it's taint and
      * shape we would get the empty taint set (because `x`'s outermost 'Cell'
      * has no taint), and the shape '_|_' because, given that we are not
      * tracking `b`, it means we don't care about it's shape. In a shape like
      * `{ [*] -> Cell({"taint"}, _|_) }}` where `[*]` denotes 'Oany', the taint
      * and shape  of any concrete index would be given by the taint and shape
      * of '[*]'.
      *)

  val equal_cell : cell -> cell -> bool

  val equal_cell_with_guards : cell -> cell -> bool
  (** Like [equal_cell] but a difference only in a taint's guard counts as
      a difference, recursively ([Fun] shapes compare via
      [Signature.equal_with_guards]). For the dataflow fixpoint's stability
      test; identity and fusion keying keep using [equal_cell]. *)

  val equal_shape : shape -> shape -> bool

  val equal_shape_with_guards : shape -> shape -> bool
  (** Like [equal_shape], with guards compared as [equal_cell_with_guards]
      compares them. *)

  val conjoin_guard_in_shape : Effect_guard.t -> shape -> shape
  (** The shape with the guard conjoined into the guards of the effects of
      each of its [Fun] shapes. *)

  val join_equal_shapes : shape -> shape -> shape
  (** The join of two shapes that [compare_shape] equates: the taints and
      the effects of both, each with its own guards. *)

  val compare_shape : shape -> shape -> int
  val show_cell : cell -> string
  val show_shape : shape -> string
  val show_obj : obj -> string
end = struct
  type shape =
    | Bot
    | Obj of obj
    | Arg of T.base * T.offset list list
    | Fun of Signature.t
  and cell = Cell of Xtaint.t * shape
  and obj = cell Fields.t
  [@@deriving eq]

  (*************************************)
  (* Equality *)
  (*************************************)
  (* TODO: Should we just define these in terms of `compare_*` ? *)

  (* Depth-limited equality to prevent infinite recursion and force convergence
   * for pathological patterns like obj[key] = [obj[key], item] that create
   * unbounded recursive structures. If both shapes exceed MAX_SHAPE_DEPTH,
   * we consider them equal (widening approximation). *)
  let rec equal_cell_depth depth cell1 cell2 =
    if depth > Limits_semgrep.taint_MAX_SHAPE_DEPTH then true
    else
      let (Cell (taints1, shape1)) = cell1 in
      let (Cell (taints2, shape2)) = cell2 in
      Xtaint.equal taints1 taints2 && equal_shape_depth depth shape1 shape2

  and equal_shape_depth depth shape1 shape2 =
    if depth > Limits_semgrep.taint_MAX_SHAPE_DEPTH then true
    else
      match (shape1, shape2) with
      | Bot, Bot -> true
      | Obj obj1, Obj obj2 -> equal_obj_depth (depth + 1) obj1 obj2
      | Arg (base1, offsets1), Arg (base2, offsets2) ->
          T.equal_base base1 base2
          && Int.equal
               (List.compare (List.compare T.compare_offset)
                  offsets1 offsets2)
               0
      | Fun sig1, Fun sig2 -> Signature.equal sig1 sig2
      | Bot, _
      | Obj _, _
      | Arg _, _
      | Fun _, _ ->
          false

  and equal_obj_depth depth obj1 obj2 =
    Fields.equal (equal_cell_depth depth) obj1 obj2

  (* Public API uses depth 0 *)
  let equal_cell cell1 cell2 = equal_cell_depth 0 cell1 cell2

  (* Guard-aware twin of the chain above; structure identical, but cell
   * taints compare via [Xtaint.equal_with_guards] and [Fun] shapes via
   * [Signature.equal_with_guards]. *)
  let rec equal_cell_with_guards_depth depth cell1 cell2 =
    if depth > Limits_semgrep.taint_MAX_SHAPE_DEPTH then true
    else
      let (Cell (taints1, shape1)) = cell1 in
      let (Cell (taints2, shape2)) = cell2 in
      Xtaint.equal_with_guards taints1 taints2
      && equal_shape_with_guards_depth depth shape1 shape2

  and equal_shape_with_guards_depth depth shape1 shape2 =
    if depth > Limits_semgrep.taint_MAX_SHAPE_DEPTH then true
    else
      match (shape1, shape2) with
      | Bot, Bot -> true
      | Obj obj1, Obj obj2 -> equal_obj_with_guards_depth (depth + 1) obj1 obj2
      | Arg (base1, offsets1), Arg (base2, offsets2) ->
          T.equal_base base1 base2
          && Int.equal
               (List.compare (List.compare T.compare_offset)
                  offsets1 offsets2)
               0
      | Fun sig1, Fun sig2 -> Signature.equal_with_guards sig1 sig2
      | Bot, _
      | Obj _, _
      | Arg _, _
      | Fun _, _ ->
          false

  and equal_obj_with_guards_depth depth obj1 obj2 =
    Fields.equal (equal_cell_with_guards_depth depth) obj1 obj2

  let equal_cell_with_guards cell1 cell2 =
    equal_cell_with_guards_depth 0 cell1 cell2

  let equal_shape_with_guards (shape1 : shape) (shape2 : shape) : bool =
    equal_shape_with_guards_depth 0 shape1 shape2

  (*************************************)
  (* Guards in shapes *)
  (*************************************)

  let rec contains_fun (shape : shape) : bool =
    match shape with
    | Bot
    | Arg _ ->
        false
    | Fun _ -> true
    | Obj obj ->
        Fields.exists (fun _ (Cell (_, shape) : cell) -> contains_fun shape) obj

  let rec conjoin_guard_in_fun_shapes (guard : Effect_guard.t) (shape : shape)
      : shape =
    match shape with
    | Bot
    | Arg _ ->
        shape
    | Obj obj ->
        Obj
          (Fields.map
             (fun (Cell (xtaint, shape) : cell) ->
               Cell (xtaint, conjoin_guard_in_fun_shapes guard shape))
             obj)
    | Fun sig_ ->
        Fun
          {
            sig_ with
            effects = Effects.map (Effect.add_guards guard) sig_.effects;
          }

  let conjoin_guard_in_shape (guard : Effect_guard.t) (shape : shape) : shape =
    if contains_fun shape then conjoin_guard_in_fun_shapes guard shape
    else shape

  (* [compare_shape] equates the two shapes, so they have the same
     constructors, fields, taint identities and effect identities. *)
  let rec join_equal_cells (cell1 : cell) (cell2 : cell) : cell =
    let (Cell (xtaint1, shape1)) = cell1 in
    let (Cell (xtaint2, shape2)) = cell2 in
    let xtaint =
      match (xtaint1, xtaint2) with
      | `Tainted taints1, `Tainted taints2 ->
          `Tainted (T.Taint_set.union taints1 taints2)
      | (`Tainted _ | `None | `Clean), _ -> xtaint1
    in
    Cell (xtaint, join_equal_shapes shape1 shape2)

  and join_equal_shapes (shape1 : shape) (shape2 : shape) : shape =
    match (shape1, shape2) with
    | Obj obj1, Obj obj2 ->
        Obj
          (Fields.union
             (fun _ (cell1 : cell) (cell2 : cell) ->
               Some (join_equal_cells cell1 cell2))
             obj1 obj2)
    | Fun sig1, Fun sig2 ->
        (* Two lambdas bind different IL names, so neither [params_il]
           anchors the guards of the other's effects; as for a signature
           merged from several implementations, the join has none. *)
        Fun
          {
            params = sig1.params;
            params_il =
              (if Signature.equal_params_il sig1.params_il sig2.params_il then
                 sig1.params_il
               else []);
            effects = Effects.union sig1.effects sig2.effects;
          }
    | (Bot | Obj _ | Arg _ | Fun _), _ -> shape1

  (*************************************)
  (* Comparison *)
  (*************************************)

  let rec compare_cell cell1 cell2 =
    let (Cell (taints1, shape1)) = cell1 in
    let (Cell (taints2, shape2)) = cell2 in
    match Xtaint.compare taints1 taints2 with
    | 0 -> compare_shape shape1 shape2
    | other -> other

  and compare_shape shape1 shape2 =
    match (shape1, shape2) with
    | Bot, Bot -> 0
    | Obj obj1, Obj obj2 -> compare_obj obj1 obj2
    | Arg (base1, offsets1), Arg (base2, offsets2) -> (
        match T.compare_base base1 base2 with
        | 0 -> List.compare (List.compare T.compare_offset) offsets1 offsets2
        | other -> other)
    | Fun sig1, Fun sig2 -> Signature.compare sig1 sig2
    | Bot, (Obj _ | Arg _ | Fun _)
    | Obj _, (Arg _ | Fun _)
    | Arg _, Fun _ ->
        -1
    | Obj _, Bot
    | Arg _, (Bot | Obj _)
    | Fun _, (Bot | Obj _ | Arg _) ->
        1

  and compare_obj obj1 obj2 = Fields.compare compare_cell obj1 obj2

  (*************************************)
  (* Pretty-printing *)
  (*************************************)

  let rec show_cell cell =
    let (Cell (xtaint, shape)) = cell in
    spf "cell<%s>(%s)" (Xtaint.show xtaint) (show_shape shape)

  and show_shape = function
    | Bot -> "_|_"
    | Obj obj -> spf "obj {|%s|}" (show_obj obj)
    | Arg (base, []) ->
        (* No offsets recorded — should not arise from normal
           construction. *)
        "'{" ^ T.show_base base ^ "}"
    | Arg (base, [ [] ]) ->
        (* Single empty offset: the l-value itself. *)
        "'{" ^ T.show_base base ^ "}"
    | Arg (base, [ off ]) ->
        (* Single non-empty offset. *)
        "'{" ^ T.show_base base
        ^ (off |> List.map T.show_offset |> String.concat "")
        ^ "}"
    | Arg (base, offsets) ->
        (* Disjunctive — multiple alternative offsets, rendered
           [arg<off1 | off2 | ...>]. *)
        let show_offset_path off =
          off |> List.map T.show_offset |> String.concat ""
        in
        let offsets_str =
          offsets |> List.map show_offset_path |> String.concat " | "
        in
        "'{" ^ T.show_base base ^ offsets_str ^ "}"
    | Fun fsig -> Signature.show fsig

  and show_obj obj =
    obj |> Fields.to_seq
    |> Seq.map (fun (o, o_cell) ->
           spf "%s: %s" (T.show_offset o) (show_cell o_cell))
    |> List.of_seq |> String.concat "; "
end

(*****************************************************************************)
(* Taint results & signatures *)
(*****************************************************************************)
and Effect : sig
  type sink = { pm : Core_match.t; rule_sink : R.taint_sink }
  (** A sink match with its corresponding sink specification (one of the
      `pattern-sinks`). *)

  type taint_to_sink_item = {
    taint : Taint.taint;
    sink_trace : unit Taint.call_trace;
        (** This trace is from the current calling context of the taint finding,
            to the sink. It's a `unit` call_trace because we don't actually need
            the item at the end, and we need to be able to dispatch on the
            particular variant of taint (source or arg). *)
    guard : Effect_guard.t;
        (** The guard the taint carried when it reached the sink
            ([Taint.guarded_taint]); evaluated, like the effect-level
            [guards], when the effect becomes a match — an item whose guard
            folds to false is not reported. Ignored by [compare]; fused
            per-item by [fuse_guards]. *)
  }

  type taints_to_sink = {
    taints_with_precondition : taint_to_sink_item list * Rule.precondition;
        (** Taints reaching the sink and the precondition for the sink to apply.
        *)
    sink : sink;
    merged_env : Metavariable.bindings;
        (** The metavariable environment that results of merging the environment
            from * matching the source and the one from matching the sink. *)
    guards : Effect_guard.t;
        (** Engine-emitted arity/shape/branch guard. Evaluated at signature
            instantiation against the caller's actual arguments; if it folds
            to definitely-false the effect is dropped before producing a
            finding. [Effect_guard.top] = unconstrained. *)
  }

  type taints_to_return = {
    data_taints : Taint.taints;
        (** The taints of the data being returned (typical data propagated via
            data flow). *)
    data_shape : Shape.shape;  (** The shape of the data being returned. *)
    control_taints : Taint.taints;
        (** The taints propagated via the control flow (cf., `control: true`
            sources) * used for reachability queries. *)
    return_tok : AST_generic.tok;
    guards : Effect_guard.t;
        (** See note on [taints_to_sink.guards]. *)
  }

  type taints_to_lval = {
    taints : Taint.taints;
    lval : Taint.lval;
    guards : Effect_guard.t;
        (** See note on [taints_to_sink.guards]. *)
  }

  type args_taints = (Taint.taints * Shape.shape) IL.argument list [@@deriving eq]
  (** The taints and shapes associated with the actual arguments in a * function
      call. *)

  (** Function-level result. * * 'ToSink' results where a taint source reaches a
      sink are candidates for * actual Semgrep findings, although some may be
      dropped by deduplication. * * Results are computed for each
      function/method definition, and formulated * using 'lval' taints to act as
      placeholders of the taint that may be passed * by an arbitrary caller via
      the function arguments. Thus the results are *
      polymorphic/context-sensitive, as the 'lval' taints can be instantiated *
      accordingly at each call site. *)
  type t =
    | ToSink of taints_to_sink
        (** Taints reach a sink.
        *
        * For example:
        *
        *     def foo(x):
        *         y = x
        *         sink(y)
        *
        * The parameter `x` could be tainted depending on the calling context,
        * so we infer:
        *
        *     ToSink { taints_with_precondition = (["taint"], PBool true);
        *              sink = "sink(y)";
        *              ... }
        *)
    | ToReturn of taints_to_return
        (** Taints reach a `return` statement. * * For example: * * def foo(): *
            x = "taint" * return x * * We infer: * * ToReturn(["taint"], Bot,
            ...) *)
    | ToLval of taints_to_lval
        (** Taints reach an l-value in the scope of the function/method. * * For
            example: * * x = ["ok"] * * def foo(): * global x * x[0] = "taint" *
            * We infer: * * ToLval {taints = ["taint"]; lval = "x[0]"; guards =
            []} * * TODO: Record taint shapes. *)
    | ToSinkInCall of {
        callee : IL.exp;
            (** The function expression being called, it is used for recording a
                taint trace. *)
        arg : Taint.arg;
            (** The formal parameter corresponding to the function shape, this
                is what we instantiate at a specific call site. *)
        arg_offset : Taint.offset list;
            (** When the callback was obtained via indexing/field access into
                [arg] (e.g. [callback = impl[0]] after destructuring a packed
                argument list), this is the offset path from [arg] to the
                callback. Empty when [arg] itself is the callback. *)
        args_taints : args_taints;
        guards : Effect_guard.t;
            (** See note on [taints_to_sink.guards]. *)
      }
        (** Essentially a preliminary form of "effect variable". It represents *
            the 'ToSink' effects of a function call where the function is not *
            yet known (the function is an argument to be instantiated at call *
            site). * * TODO: Handle 'ToReturn' (probably easy) and 'ToLval' (may
            be trickier). *)

  val compare : t -> t -> int
  (** Guard-excluding: two effects equal up to their [guards] compare as 0,
      and so do two [ToLval] effects on one l-value, whatever their taints,
      and two [ToSinkInCall] effects on one call whose arguments differ only
      in sources of one same label. An [Effects] set holds one element per
      such identity; on insertion it fuses guards and joins those taints (see
      [fuse_guards]). *)

  val fuse_guards : t -> t -> t
  (** [fuse_guards e1 e2], where [compare e1 e2 = 0], is [e1] with every
      guard-bearing payload fused disjunctively: the effect-level guard, the
      per-item [ToSink] guards, and the bundle guards inside the [Taints.t]
      payloads. The fused effect applies iff either of the two would. The
      taints of two [ToLval] effects, and of the arguments of two
      [ToSinkInCall] effects, are joined. Where
      [e2] has the shorter trace, it takes [e2]'s [ToSink] item, its
      [ToReturn] taint and [return_tok], or its [ToLval] taint. *)

  val guards_equal : t -> t -> bool
  (** Whether two identity-equal effects carry the same guards in every
      guard-bearing payload and, for [ToLval] and [ToSinkInCall], the same
      taints. Insertion no-op checks and fixpoint stability tests must use
      this; effect identity ([compare]) is blind to both. *)

  val shorter_trace : t -> t -> bool
  (** Whether the first of two identity-equal [ToSink], [ToReturn] or [ToLval]
      effects has a shorter path for one of its taints than the second. *)

  val show : ?truncate_guards:bool -> t -> string

  val add_guards : Effect_guard.t -> t -> t
  (** [add_guards g eff] returns [eff] with [g] composed via [And] into its
      [guards] field, and for [ToReturn] into the effects of the [Fun]
      shapes of its [data_shape]. [Effect_guard.top] returns [eff]
      unchanged. Used by the
      transfer when stamping effects with the branch context they were
      recorded under. *)

  val guards_of : t -> Effect_guard.t
  (** Return the guard stamped on an effect. *)

  val compare_taints_to_return : taints_to_return -> taints_to_return -> int
  val compare_taints_to_sink : taints_to_sink -> taints_to_sink -> int
  (* Mainly for debugging *)
  val show_sink : sink -> string
  val show_args_taints : ?truncate_guards:bool -> args_taints -> string
  val show_taints_to_sink : ?truncate_guards:bool -> taints_to_sink -> string

  val show_taints_to_return :
    ?truncate_guards:bool -> taints_to_return -> string
end = struct
  module Taints = Taint.Taint_set

  type sink = { pm : Core_match.t; rule_sink : R.taint_sink }
  type taint_to_sink_item = {
    taint : T.taint;
    sink_trace : unit T.call_trace;
    guard : Effect_guard.t;
  }

  type taints_to_sink = {
    (* These taints were incoming to the sink, under a certain
       REQUIRES expression.
       When we discharge the taint signature, we will produce
       a certain number of findings suitable to how the sink was
       reached.
    *)
    taints_with_precondition : taint_to_sink_item list * R.precondition;
    sink : sink;
    merged_env : Metavariable.bindings;
    guards : Effect_guard.t;
  }

  type taints_to_return = {
    data_taints : Taint.taints;
    data_shape : Shape.shape;
    control_taints : Taint.taints;
    return_tok : AST_generic.tok;
    guards : Effect_guard.t;
  }

  type taints_to_lval = {
    taints : T.taints;
    lval : T.lval;
    guards : Effect_guard.t;
  }

  type args_taints = (Taints.t * Shape.shape) IL.argument list
  [@@deriving ord, eq]

  type t =
    | ToSink of taints_to_sink
    | ToReturn of taints_to_return
    | ToLval of taints_to_lval
    | ToSinkInCall of {
        callee : IL.exp;
        arg : Taint.arg;
        arg_offset : Taint.offset list;
        args_taints : args_taints;
        guards : Effect_guard.t;
      }

  (*************************************)
  (* Comparison *)
  (*************************************)

  let compare_sink { pm = pm1; rule_sink = sink1 }
      { pm = pm2; rule_sink = sink2 } =
    match String.compare sink1.Rule.sink_id sink2.Rule.sink_id with
    | 0 -> T.compare_matches pm1 pm2
    | other -> other

  let compare_taint_to_sink_item { taint = taint1; sink_trace = _; guard = _ }
      { taint = taint2; sink_trace = _; guard = _ } =
    T.compare_taint taint1 taint2

  (* The [compare_*] below ignore [guards]. The identity of a [ToSink] or a
   * [ToReturn] is its guard-less content; that of a [ToLval] is its l-value,
   * and that of a [ToSinkInCall] its call and its arguments, without the
   * taints that [compare_arg_taints] leaves out. [Effects] fuses the guards,
   * and joins those taints, of same-identity effects on insertion (see
   * [fuse_guards]). *)
  let compare_taints_to_sink
      {
        taints_with_precondition = ttsis1, pre1;
        sink = sink1;
        merged_env = env1;
        guards = _;
      }
      {
        taints_with_precondition = ttsis2, pre2;
        sink = sink2;
        merged_env = env2;
        guards = _;
      } =
    match compare_sink sink1 sink2 with
    | 0 -> (
        match List.compare compare_taint_to_sink_item ttsis1 ttsis2 with
        | 0 -> (
            match R.compare_precondition pre1 pre2 with
            | 0 -> T.compare_metavar_env env1 env2
            | other -> other)
        | other -> other)
    | other -> other

  let compare_taints_to_return
      {
        data_taints = data_taints1;
        data_shape = data_shape1;
        control_taints = control_taints1;
        return_tok = _;
        guards = _;
      }
      {
        data_taints = data_taints2;
        data_shape = data_shape2;
        control_taints = control_taints2;
        return_tok = _;
        guards = _;
      } =
    match Taints.compare data_taints1 data_taints2 with
    | 0 -> (
        match Shape.compare_shape data_shape1 data_shape2 with
        | 0 -> Taints.compare control_taints1 control_taints2
        | other -> other)
    | other -> other

  (* The taints are not part of the identity of a [ToLval]: [fuse_guards]
   * joins the taints that two effects give to the same l-value. *)
  let compare_taints_to_lval
      { taints = _; lval = lv1; guards = _ }
      { taints = _; lval = lv2; guards = _ } =
    T.compare_lval lv1 lv2

  (* The labels of the sources of an argument. *)
  type source_labels = No_source | One_label of string | Other_sources

  let source_labels (taints : Taints.t) : source_labels =
    Taints.fold
      (fun (bundle : T.guarded_taint) (labels : source_labels) ->
        match (labels, bundle.taint.orig) with
        | _, (T.Var _ | T.Shape_var _ | T.Control) -> labels
        | No_source, T.Src { label; precondition = None; _ } -> One_label label
        | One_label label', T.Src { label; precondition = None; _ }
          when String.equal label' label ->
            labels
        | (No_source | One_label _ | Other_sources), T.Src _ -> Other_sources)
      taints No_source

  (* The sources of an argument of a [ToSinkInCall] are outside its identity
   * when they all have one label and no precondition. A [requires] formula
   * reads the labels of the taints that reach a sink
   * ([Taint.solve_precondition]); two sets that differ only in such sources
   * have the same labels, and so has their join, whatever their other taints
   * become at a call. [fuse_guards] joins them. Any other set of taints is
   * part of the identity. *)
  let compare_arg_taints (taints1 : Taints.t) (taints2 : Taints.t) : int =
    if phys_equal taints1 taints2 then 0
    else
      match (source_labels taints1, source_labels taints2) with
      | One_label label1, One_label label2 -> (
          match String.compare label1 label2 with
          | 0 -> Taints.compare_non_sources taints1 taints2
          | other -> other)
      | One_label _, (No_source | Other_sources) -> -1
      | (No_source | Other_sources), One_label _ -> 1
      | (No_source | Other_sources), (No_source | Other_sources) ->
          Taints.compare taints1 taints2

  let compare_arg (arg1 : _ IL.argument) (arg2 : _ IL.argument) =
    let compare_taints_and_shape (taints1, shape1) (taints2, shape2) =
      match compare_arg_taints taints1 taints2 with
      | 0 -> Shape.compare_shape shape1 shape2
      | other -> other
    in
    match (arg1, arg2) with
    | Unnamed (taints1, shape1), Unnamed (taints2, shape2) ->
        compare_taints_and_shape (taints1, shape1) (taints2, shape2)
    | Named (name1, (taints1, shape1)), Named (name2, (taints2, shape2)) -> (
        match AST_generic.compare_ident name1 name2 with
        | 0 -> compare_taints_and_shape (taints1, shape1) (taints2, shape2)
        | other -> other)
    | Unnamed _, Named _ -> -1
    | Named _, Unnamed _ -> 1

  let compare r1 r2 =
    match (r1, r2) with
    | ToSink tts1, ToSink tts2 -> compare_taints_to_sink tts1 tts2
    | ToReturn ttr1, ToReturn ttr2 -> compare_taints_to_return ttr1 ttr2
    | ToLval ttl1, ToLval ttl2 -> compare_taints_to_lval ttl1 ttl2
    | ( ToSinkInCall
          {
            callee = fexp1;
            arg = fvar1;
            arg_offset = foff1;
            args_taints = args_taints1;
            guards = _;
          },
        ToSinkInCall
          {
            callee = fexp2;
            arg = fvar2;
            arg_offset = foff2;
            args_taints = args_taints2;
            guards = _;
          } ) -> (
        (* Comparing "fvar"s is cheap so better to do it first. *)
        match T.compare_arg fvar1 fvar2 with
        | 0 -> (
            match List.compare T.compare_offset foff1 foff2 with
            | 0 -> (
                match IL.compare_orig fexp1.eorig fexp2.eorig with
                | 0 -> List.compare compare_arg args_taints1 args_taints2
                | other -> other)
            | other -> other)
        | other -> other)
    | ToSink _, (ToReturn _ | ToLval _ | ToSinkInCall _) -> -1
    | ToReturn _, (ToLval _ | ToSinkInCall _) -> -1
    | ToLval _, ToSinkInCall _ -> -1
    | ToReturn _, ToSink _ -> 1
    | ToLval _, (ToSink _ | ToReturn _) -> 1
    | ToSinkInCall _, (ToSink _ | ToReturn _ | ToLval _) -> 1

  (*************************************)
  (* Pretty-printing *)
  (*************************************)

  let show_sink { rule_sink; pm } =
    let matched_str =
      let tok1, tok2 = pm.range_loc in
      let r = Range.range_of_token_locations tok1 tok2 in
      Range.content_at_range pm.path.internal_path_to_content r
    in
    let matched_line =
      let loc1, _ = pm.range_loc in
      loc1.Tok.pos.line
    in
    spf "(%s at l.%d by %s)" matched_str matched_line rule_sink.R.sink_id

  let show_taint_to_sink_item ?(truncate_guards = true)
      { taint; sink_trace; guard } =
    let sink_trace_str =
      match sink_trace with
      | T.PM _ -> ""
      | T.Call _ -> spf "@{%s}" (Taint.show_call_trace [%show: unit] sink_trace)
    in
    Printf.sprintf "%s%s%s" (T.show_taint taint)
      (Effect_guard.show_in_brackets ~truncate_guards guard)
      sink_trace_str

  let show_taints_and_traces ?(truncate_guards = true) taints =
    Common2.string_of_list (show_taint_to_sink_item ~truncate_guards) taints

  let show_taints_to_sink ?(truncate_guards = true)
      { taints_with_precondition = taints, _; sink; guards; _ } =
    Common.spf "%s%s ~~~> %s"
      (show_taints_and_traces ~truncate_guards taints)
      (Effect_guard.show_in_brackets ~truncate_guards guards)
      (show_sink sink)

  let show_taints_to_return ?(truncate_guards = true)
      { data_taints; data_shape; control_taints; guards; _ } =
    Printf.sprintf "return%s (%s & %s & CTRL:%s)"
      (Effect_guard.show_in_brackets ~truncate_guards guards)
      (T.show_taints ~truncate_guards data_taints)
      (Shape.show_shape data_shape)
      (T.show_taints ~truncate_guards control_taints)

  let show_arg ?(truncate_guards = true) (arg : _ IL.argument) =
    match arg with
    | Unnamed (taints, shape) ->
        spf "%s & %s" (T.show_taints ~truncate_guards taints) (Shape.show_shape shape)
    | Named (ident, (taints, shape)) ->
        spf "%s:(%s & %s)" (fst ident) (T.show_taints ~truncate_guards taints)
          (Shape.show_shape shape)

  let show_args_taints ?(truncate_guards = true) (args : _ IL.argument list) =
    spf "(%s)" (List_.map (show_arg ~truncate_guards) args |> String.concat ", ")

  let show ?(truncate_guards = true) = function
    | ToSink tts -> show_taints_to_sink ~truncate_guards tts
    | ToReturn ttr -> show_taints_to_return ~truncate_guards ttr
    | ToLval { taints; lval; guards; _ } ->
        Printf.sprintf "%s%s ----> %s" (T.show_taints ~truncate_guards taints)
          (Effect_guard.show_in_brackets ~truncate_guards guards) (T.show_lval lval)
    | ToSinkInCall { callee = _; arg; args_taints; guards; _ } ->
        Printf.sprintf "'call<%s>%s%s" (T.show_arg arg)
          (show_args_taints ~truncate_guards args_taints)
          (Effect_guard.show_in_brackets ~truncate_guards guards)

  let add_guards g eff =
    if Effect_guard.is_top g then eff
    else
      match eff with
      | ToSink tts ->
          ToSink { tts with guards = Effect_guard.compose_and tts.guards g }
      | ToReturn ttr ->
          ToReturn
            {
              ttr with
              guards = Effect_guard.compose_and ttr.guards g;
              data_shape = Shape.conjoin_guard_in_shape g ttr.data_shape;
            }
      | ToLval ttl ->
          ToLval { ttl with guards = Effect_guard.compose_and ttl.guards g }
      | ToSinkInCall r ->
          ToSinkInCall
            { r with guards = Effect_guard.compose_and r.guards g }

  let guards_of = function
    | ToSink { guards; _ } -> guards
    | ToReturn { guards; _ } -> guards
    | ToLval { guards; _ } -> guards
    | ToSinkInCall { guards; _ } -> guards

  (* Whether the path of [item1] to its sink is shorter than that of
     [item2], an identity-equal item: by the calls of the sink trace, then by
     the tokens of the whole path, those of the taint's trace and those
     inside the calls, then by the trace of the taint. *)
  let shorter_sink_path (item1 : taint_to_sink_item)
      (item2 : taint_to_sink_item) : bool =
    let rec tokens_in_calls (acc : int) (trace : unit T.call_trace) : int =
      match trace with
      | T.PM _ -> acc
      | T.Call (_, inside, rest) ->
          tokens_in_calls (acc + Taint_trace.size inside) rest
    in
    let path_tokens (item : taint_to_sink_item) : int =
      tokens_in_calls (Taint_trace.size item.taint.tokens) item.sink_trace
    in
    match
      Int.compare
        (T.length_of_call_trace item1.sink_trace)
        (T.length_of_call_trace item2.sink_trace)
    with
    | 0 -> (
        match Int.compare (path_tokens item1) (path_tokens item2) with
        | 0 -> T.shorter_trace item1.taint item2.taint
        | cmp -> cmp < 0)
    | cmp -> cmp < 0

  (* Precondition: [compare e1 e2 = 0], so both are the same constructor.
   * The fused effect applies iff either input would, hence the [Or]. *)
  let fuse_guards e1 e2 =
    match (e1, e2) with
    | ToSink tts1, ToSink tts2 ->
        (* [compare e1 e2 = 0] gives pairwise identity-equal items in the same
         * order, so the per-item guards fuse positionally. Each item keeps
         * the shorter of the two paths to the sink, with the preconditions
         * of the two merged. *)
        let items1, pre = tts1.taints_with_precondition in
        let items2, _ = tts2.taints_with_precondition in
        let items =
          List.map2
            (fun (i1 : taint_to_sink_item) (i2 : taint_to_sink_item) ->
              let taint1, taint2 =
                Taints.merge_preconditions i1.taint i2.taint
              in
              let i1 = { i1 with taint = taint1 } in
              let i2 = { i2 with taint = taint2 } in
              let shorter = if shorter_sink_path i2 i1 then i2 else i1 in
              { shorter with
                guard = Effect_guard.compose_or i1.guard i2.guard })
            items1 items2
        in
        ToSink
          { tts1 with
            taints_with_precondition = (items, pre);
            guards = Effect_guard.compose_or tts1.guards tts2.guards }
    | ToReturn ttr1, ToReturn ttr2 ->
        (* [Taints.union] fuses identity-equal bundles' guards via
         * [compose_or]; on identity-equal sets that is exactly per-bundle
         * guard fusion. *)
        (* The fused effect keeps the [return_tok] of [ttr1] unless [ttr2]
         * has shorter data traces, so that the return belongs to the path
         * of the data taints. Shapes that differ in their guards, such as
         * two returned callbacks, are joined: [add_guards] has conjoined
         * the guards of each effect into its shape. *)
        let kept =
          if Taints.shorter_traces ttr2.data_taints ttr1.data_taints then ttr2
          else ttr1
        in
        let data_shape =
          if
            phys_equal ttr1.data_shape ttr2.data_shape
            || Shape.equal_shape_with_guards ttr1.data_shape ttr2.data_shape
          then
            kept.data_shape
          else Shape.join_equal_shapes ttr1.data_shape ttr2.data_shape
        in
        ToReturn
          { kept with
            data_shape;
            data_taints = Taints.union ttr2.data_taints ttr1.data_taints;
            control_taints =
              Taints.union ttr1.control_taints ttr2.control_taints;
            guards = Effect_guard.compose_or ttr1.guards ttr2.guards }
    | ToLval ttl1, ToLval ttl2 ->
        ToLval
          { ttl1 with
            taints = Taints.union ttl1.taints ttl2.taints;
            guards = Effect_guard.compose_or ttl1.guards ttl2.guards }
    | ToSinkInCall c1, ToSinkInCall c2 ->
        let fuse_arg (a1 : (Taints.t * Shape.shape) IL.argument)
            (a2 : (Taints.t * Shape.shape) IL.argument) :
            (Taints.t * Shape.shape) IL.argument =
          (* Shapes compare guard-blind, so [a1]'s shape is kept; guard
           * refinement inside [Fun] shapes is a known gap of the
           * guard-blind [Signature] equality. *)
          match (a1, a2) with
          | IL.Unnamed (t1, s1), IL.Unnamed (t2, _) ->
              IL.Unnamed (Taints.union t1 t2, s1)
          | IL.Named (id1, (t1, s1)), IL.Named (_, (t2, _)) ->
              IL.Named (id1, (Taints.union t1 t2, s1))
          | (IL.Unnamed _ | IL.Named _), _ ->
              a1 (* unreachable: identity-equal args have equal shape *)
        in
        ToSinkInCall
          { c1 with
            args_taints = List.map2 fuse_arg c1.args_taints c2.args_taints;
            guards = Effect_guard.compose_or c1.guards c2.guards }
    | _ -> e1 (* unreachable: differing constructors compare non-zero *)

  (* Whether two identity-equal effects ([compare] = 0) carry the same
   * guards, including every guard-bearing payload: [ToSink] item guards
   * and the bundle guards inside the [Taints.t] payloads (effect
   * identity compares those guard-blind). The taints of a [ToLval], and
   * those of the arguments of a [ToSinkInCall] that [compare_arg_taints]
   * leaves out of the identity, are compared here too. The [Effects]
   * insertion no-op
   * check and the fixpoint stability tests must use this: comparing
   * [guards_of] alone misses payload-guard refinement, so a fused
   * [A or B] guard would be discarded for the narrower [A] — a lost
   * finding at any call site that refutes [A] but satisfies [B]. *)
  let guards_equal (e1 : t) (e2 : t) : bool =
    Effect_guard.equal (guards_of e1) (guards_of e2)
    &&
    match (e1, e2) with
    | ToSink tts1, ToSink tts2 ->
        List.for_all2
          (fun (i1 : taint_to_sink_item) (i2 : taint_to_sink_item) ->
            Effect_guard.equal i1.guard i2.guard)
          (fst tts1.taints_with_precondition)
          (fst tts2.taints_with_precondition)
    | ToReturn ttr1, ToReturn ttr2 ->
        Taints.equal_with_guards ttr1.data_taints ttr2.data_taints
        && Taints.equal_with_guards ttr1.control_taints ttr2.control_taints
        && (phys_equal ttr1.data_shape ttr2.data_shape
           || Shape.equal_shape_with_guards ttr1.data_shape ttr2.data_shape)
    | ToLval ttl1, ToLval ttl2 ->
        Taints.equal_with_guards ttl1.taints ttl2.taints
    | ToSinkInCall c1, ToSinkInCall c2 ->
        List.for_all2
          (fun (a1 : (Taints.t * Shape.shape) IL.argument)
               (a2 : (Taints.t * Shape.shape) IL.argument) ->
            match (a1, a2) with
            | IL.Unnamed (t1, _), IL.Unnamed (t2, _)
            | IL.Named (_, (t1, _)), IL.Named (_, (t2, _)) ->
                Taints.equal_with_guards t1 t2
            | (IL.Unnamed _ | IL.Named _), _ -> true)
          c1.args_taints c2.args_taints
    | _ -> true

  let shorter_trace (e1 : t) (e2 : t) : bool =
    match (e1, e2) with
    | ToSink tts1, ToSink tts2 ->
        List.exists2 shorter_sink_path
          (fst tts1.taints_with_precondition)
          (fst tts2.taints_with_precondition)
    | ToReturn ttr1, ToReturn ttr2 ->
        Taints.shorter_traces ttr1.data_taints ttr2.data_taints
    | ToLval ttl1, ToLval ttl2 -> Taints.shorter_traces ttl1.taints ttl2.taints
    | (ToSink _ | ToReturn _ | ToLval _ | ToSinkInCall _), _ -> false
end

and Effects : sig
  include Set.S with type elt = Effect.t

  val equal_with_guards : t -> t -> bool
  (** Like [equal] but also requires the guards of identity-equal elements to
      be equal ([Effect_guard.equal]). [Effect.compare] ignores guards, so
      plain [equal] treats a pass that only refines an effect's guard (fusing
      in a new disjunct) as unchanged; a fixpoint stability check using it
      would stop with the narrower guard and drop effects the refined guard
      keeps. The same holds for a pass that only adds taints to a [ToLval]
      or a [ToSinkInCall]. Use this for stability checks. *)

  val show : ?truncate_guards:bool -> t -> string
  val add_list : Effect.t list -> t -> t
  val union_list : t list -> t
end = struct
  include Set.Make (struct
    type t = Effect.t

    let compare effect1 effect2 = Effect.compare effect1 effect2
  end)

  (* [Effect.compare] ignores guards, and the taints of a [ToLval] and of the
   * arguments of a [ToSinkInCall], so the set holds one element per effect
   * identity. Every inserting operation below fuses the guards, and joins
   * those taints, of colliding elements via [Effect.fuse_guards]. Letting [Set]
   * keep one variant and discard the other's guard would be unsound: at
   * instantiation an effect whose guard folds to false is dropped, so at a
   * call site where the kept variant's guard folds to false the effect
   * would be dropped even though the discarded variant's guard would have
   * kept it. The [Effect.guards_equal] check makes re-adding an
   * already-fused effect a no-op (disjunction is idempotent under the
   * clause-set dedup), so the dataflow fixpoint still reaches a fixed
   * point; it compares every guard-bearing payload, not just the
   * effect-level guard — an item- or bundle-guard-only refinement must
   * not be discarded. An effect with a shorter trace for one of the taints
   * that [Effect.shorter_trace] compares replaces the stored one too, so a
   * shorter trace recorded later is kept; of two traces of equal length,
   * the stored one stays. Traces only shorten, so this happens finitely
   * often. *)
  let add eff set =
    match find_opt eff set with
    | None -> add eff set
    | Some existing ->
        let fused = Effect.fuse_guards existing eff in
        if
          Effect.guards_equal fused existing
          && not (Effect.shorter_trace eff existing)
        then set
        else add fused (remove existing set)

  let union s1 s2 =
    (* Fold the smaller set into the larger one. *)
    if cardinal s1 >= cardinal s2 then fold add s2 s1 else fold add s1 s2

  let of_list elts = List.fold_left (fun set e -> add e set) empty elts
  let map f s = fold (fun e acc -> add (f e) acc) s empty

  let filter_map f s =
    fold
      (fun e acc ->
        match f e with
        | Some e' -> add e' acc
        | None -> acc)
      s empty

  (* [equal] gives identity-equal element pairs at the same position of both
   * sorted element lists, so a parallel walk pairs each element with its
   * counterpart. [Effect.guards_equal] covers every guard-bearing payload,
   * not just the effect-level guard. *)
  let equal_with_guards s1 s2 =
    equal s1 s2
    && List.for_all2 Effect.guards_equal (elements s1) (elements s2)

  let show ?(truncate_guards = true) s =
    s |> to_seq |> List.of_seq
    |> List_.map (Effect.show ~truncate_guards)
    |> String.concat "; "

  let add_list elts t = List.fold_left (fun set e -> add e set) t elts
  let union_list ts = List.fold_left union empty ts
end

(** A (polymorphic) taint signature: simply a set of results for a function.
 *
 * Note that this signature is polymorphic/context-sensitive given that the
 * potential taints coming into the function via its arguments are represented
 * by 'lval' taints, that can be instantiated as needed.
 *
 * For example given:
 *
 *     def foo(x):
 *         sink(x.a)
 *
 * We infer the signature (simplified):
 *
 *     x => {ToSink {taints_with_precondition = [(x#0).a]; sink = ... ; ...}}
 *
 * where '(x#0).a' is taint variable that denotes the taint of the offset `.a`
 * of the parameter `x` (where '#0' means it is the first argument) of `foo`.
 * The signature tells us that '(x#0).a' will reach a sink.
 *
 * Given a concrete call `foo(obj)`, Semgrep will instantiate this signature with
 * taint assigned to `obj.a` in that calling context. If it is tainted, then
 * Semgrep will report a finding.
 *
 * Also note that, within each function, if there are multiple paths through
 * which a taint source may reach a sink, we do not keep all of them but only
 * the shortest one.
 *
 * THINK: Could we have a "taint shape" for functions/methods ?
 *)
and Signature : sig
  (** A simplified version of 'AST_generic.parameter', we use 'Other' to
      represent parameter kinds that we do not support yet. We don't want to
      just remove those unsupported parameters because we rely on the position
      of a parameter to represent taint variables, see 'Taint.arg'. *)
  type param =
    | P of string
    | POpt of string
    | PRest of string
    | PKwd of string
    | PContext of string
    | Other
  [@@deriving eq, ord, show]

  type params = param list [@@deriving eq, ord]

  type t = {
    params : params;
    params_il : IL.param list;
        (** The IL.param list the signature was extracted from. Added
            so that the call-site instantiator can rewrite [Fetch]es
            to those parameters inside guards stored on the
            signature's effects (see [Sig_inst.substitute_in_sig]).
            Excluded from [equal] and [compare]: this is
            instantiation metadata, not part of the signature's
            identity.

            TODO: [params] is fully derivable from [params_il] via
            [of_IL_params]. It was already present when [params_il]
            was added and is kept for now to avoid churning the
            consumers that read it. Consider deriving [params] lazily
            from [params_il] and dropping the field. *)
    effects : Effects.t;
  }
  (** * The 'params' act like an universal quantifier, we need them to later *
      instantiate the accompanying signature. *)

  val equal : t -> t -> bool

  val equal_with_guards : t -> t -> bool
  (** Like [equal] but a difference only in a guard counts as a difference
      ([Effects.equal_with_guards]). For the dataflow fixpoint's stability
      test, via [Shape.equal_cell_with_guards] on [Fun] shapes. *)

  val compare : t -> t -> int

  val equal_params_il : IL.param list -> IL.param list -> bool
  (** Whether two parameter lists bind the same IL names, in order. *)

  val of_IL_params : IL.param list -> params
  val show_params : params -> string
  val show : ?truncate_guards:bool -> t -> string
end = struct
  (*************************************)
  (* Param(eter)s *)
  (*************************************)

  (* TODO: Now with HOFs we run the risk of shadowing... *)
  type param =
    | P of string
    | POpt of string (* a parameter that has a default *)
    | PRest of string
    | PKwd of string (* takes a named argument only: Ruby 'sep:' *)
    | PContext of string (* takes a context argument only (IL.ParamContext) *)
    | Other [@@deriving eq, ord, show]
  type params = param list

  let show_param = function
    | P s -> s
    | POpt s -> s ^ "=_"
    | PRest s -> "*" ^ s (* Python syntax for "rest" params *)
    | PKwd s -> s ^ ":"
    | PContext s -> "using " ^ s
    | Other -> "_?"

  let equal_params params1 params2 = List.equal equal_param params1 params2

  let equal_params_il (params_il1 : IL.param list)
      (params_il2 : IL.param list) : bool =
    List.equal
      (fun (param1 : IL.param) (param2 : IL.param) ->
        match
          (IL_helpers.pname_of_param param1, IL_helpers.pname_of_param param2)
        with
        | None, None -> true
        | Some name1, Some name2 -> IL.equal_name name1 name2
        | _ -> false)
      params_il1 params_il2

  let compare_params params1 params2 =
    List.compare compare_param params1 params2

  let show_params params = params |> List_.map show_param |> String.concat ", "

  let of_IL_params il_params =
    il_params
    |> List.filter (function
         | IL.ParamReceiver _ -> false
         | _ -> true)
    |> List_.map (function
         | IL.Param { pname = { ident = s, _; _ }; pdefault = Some _ } -> POpt s
         | IL.Param { pname = { ident = s, _; _ }; pdefault = None } -> P s
         (* function signatures don't look into the shape of the argument. *)
         | IL.ParamRest { pname = { ident = s, _; _ }; _ } -> PRest s
         | IL.ParamKwd { pname = { ident = s, _; _ }; _ } -> PKwd s
         | IL.ParamContext { pname = { ident = s, _; _ }; _ } -> PContext s
         | IL.ParamPattern ({ pname = { ident = s, _; _ }; _ }, pat) -> (
             match pat with
             | AST_generic.PatId (name, _) -> P (fst name)
             | AST_generic.PatTyped (AST_generic.PatId (name, _), _) ->
                 P (fst name)
             | _ -> P s)
         | IL.ParamReceiver _ -> Other (* filtered above *)
         | IL.ParamFixme -> Other)

  (*************************************)
  (* Signatures *)
  (*************************************)

  type t = {
    params : params;
    params_il : IL.param list;
    effects : Effects.t;
  }

  (* [params_il] is instantiation metadata; identity is determined by
     [params] and [effects] alone. *)
  let equal { params = params1; params_il = _; effects = effects1 }
      { params = params2; params_il = _; effects = effects2 } =
    equal_params params1 params2 && Effects.equal effects1 effects2

  let equal_with_guards { params = params1; params_il = _; effects = effects1 }
      { params = params2; params_il = _; effects = effects2 } =
    equal_params params1 params2
    && Effects.equal_with_guards effects1 effects2

  let compare { params = params1; params_il = _; effects = effects1 }
      { params = params2; params_il = _; effects = effects2 } =
    match compare_params params1 params2 with
    | 0 -> Effects.compare effects1 effects2
    | other -> other

  let show ?(truncate_guards = true) { params; params_il = _; effects } =
    spf "%s => {%s}" (show_params params)
      (Effects.show ~truncate_guards effects)
end

(*****************************************************************************)
(* Signature Database *)
(*****************************************************************************)

(* Function key for the signature database - uses just the function name (last element of fn_id).
   This matches the graph vertex type in Call_graph.ml. *)
type func_key = Function_id.t

module FunctionMap = Map.Make (Function_id)

(** Arity tag for disambiguating multi-arity function signatures.
    [Arity_exact n] matches call sites with exactly [n] arguments.
    [Arity_at_least n] matches call sites with >= [n] arguments (rest params). *)
type sig_arity = Arity_exact of int | Arity_at_least of int
[@@deriving show, eq, ord]

type extended_sig = {
  sig_ : Signature.t;
      [@printer
        fun fmt s ->
          Format.fprintf fmt "%s" (Signature.show ~truncate_guards:false s)]
  arity : sig_arity;
}
[@@deriving show]

module SignatureSet = struct
  include Set.Make (struct
    type t = extended_sig

    let compare = fun x y ->
      let sig_cmp = Signature.compare x.sig_ y.sig_ in
      if sig_cmp <> 0 then sig_cmp
      else compare_sig_arity x.arity y.arity
  end)

  (* [equal] pairs identity-equal elements positionally (both element lists
     are sorted by the guard-blind compare), so a parallel walk checks each
     signature against its counterpart. Fixpoint stability tests must use
     this: plain [equal] declares convergence while guards still refine,
     freezing whichever member last saw the narrower guard. *)
  let equal_with_guards s1 s2 =
    equal s1 s2
    && List.for_all2
         (fun (x : extended_sig) (y : extended_sig) ->
           Signature.equal_with_guards x.sig_ y.sig_)
         (elements s1) (elements s2)
end

type signature_database = {
  signatures : SignatureSet.t FunctionMap.t;
}

(* The kind of a builtin model. A receiver read is a method whose result is
   the receiver's taint, as the collection read [list.get(i)]; a receiver
   read with a default also returns one argument, as [d.get(k, default)].
   Any other model is a [Builtin_other]: a function, a method that takes a
   function, a method that writes its receiver. *)
type builtin_kind =
  | Builtin_other
  | Builtin_receiver_read
  | Builtin_receiver_read_with_default
[@@deriving ord, show]

(** Separate database for builtin function signatures.
    This is for builtin stdlib functions that aren't in the call graph. *)
module BuiltinMap = Map.Make(struct
  type t = builtin_kind * string [@@deriving ord]
end)

type builtin_signature_database = SignatureSet.t BuiltinMap.t

let empty_builtin_signature_database () : builtin_signature_database =
  BuiltinMap.empty

let add_builtin_signature (db : builtin_signature_database)
    (kind : builtin_kind) (func_name : string) (signature : extended_sig) :
    builtin_signature_database =
  BuiltinMap.update (kind, func_name)
    (fun existing_sigs ->
      match existing_sigs with
      | Some sigs -> Some (SignatureSet.add signature sigs)
      | None -> Some (SignatureSet.singleton signature))
    db

(** Extract the concrete arity from a [sig_arity] for comparison purposes. *)
let int_of_sig_arity : sig_arity -> int = function
  | Arity_exact n | Arity_at_least n -> n

(** Given a non-empty set of signatures, find the best match for [arity].
    Returns the unique sig if only one exists, then tries [Arity_exact arity],
    then falls back to the most specific [Arity_at_least n] where [n <= arity]. *)
let find_by_arity (sigs : SignatureSet.t) (arity : int) : Signature.t option =
  if Int.equal (SignatureSet.cardinal sigs) 1 then
    Some (SignatureSet.choose sigs).sig_
  else
    let exact =
      SignatureSet.filter
        (fun (x : extended_sig) -> equal_sig_arity x.arity (Arity_exact arity))
        sigs
    in
    if Int.equal (SignatureSet.cardinal exact) 1 then
      Some (SignatureSet.choose exact).sig_
    else
      (* Find the best Arity_at_least match: the largest n where n <= arity.
         In practice at most one variadic arity exists per function (Clojure,
         Python), so this fold typically finds zero or one match. *)
      SignatureSet.fold
        (fun (x : extended_sig) acc ->
          match x.arity with
          | Arity_at_least n when n <= arity -> (
              match acc with
              | None -> Some x
              | Some prev ->
                  if n > int_of_sig_arity prev.arity then Some x else acc)
          | Arity_at_least _ | Arity_exact _ -> acc)
        sigs None
      |> Option.map (fun (x : extended_sig) -> x.sig_)

let lookup_builtin_signature (db : builtin_signature_database)
    (kind : builtin_kind) (func_name : string) (arity : int) :
    Signature.t option =
  match BuiltinMap.find_opt (kind, func_name) db with
  | Some sigs when not (SignatureSet.is_empty sigs) ->
    (* NOTE: We do not use [find_by_arity sigs arity] because for built-ins we require an exact
       arity match. *)
      let filtered_sigs =
        SignatureSet.filter (fun x -> equal_sig_arity x.arity (Arity_exact arity)) sigs
      in
      let signatures_card = SignatureSet.cardinal filtered_sigs in
      if Int.equal signatures_card 1 then
        Some (SignatureSet.choose filtered_sigs).sig_
      else None
  | _ -> None

let show_name (name_opt : IL.name option) =
  match name_opt with
  | Some name -> IL.show_ident name.ident
  | None -> ""

let empty_signature_database () : signature_database =
  { signatures = FunctionMap.empty }

let lookup_signature (db : signature_database) (name : Function_id.t)
    (arity : int) : Signature.t option =
  match FunctionMap.find_opt name db.signatures with
  | Some sigs when not (SignatureSet.is_empty sigs) ->
      find_by_arity sigs arity
  | _ -> None

let lookup_all_signatures (db : signature_database) (name : Function_id.t)
    : extended_sig list =
  match FunctionMap.find_opt name db.signatures with
  | Some sigs -> SignatureSet.elements sigs
  | None -> []

let add_signature (db : signature_database) (name : Function_id.t)
    (signature : extended_sig) : signature_database =
  let signatures =
    FunctionMap.update name
      (fun existing_sigs ->
        match existing_sigs with
        | Some sigs -> Some (SignatureSet.add signature sigs)
        | None -> Some (SignatureSet.singleton signature))
      db.signatures
  in
  { signatures }

(* Unlike add_signature, discards any prior entries for [name]. *)
let replace_signature (db : signature_database) (name : Function_id.t)
    (signature : extended_sig) : signature_database =
  let signatures =
    FunctionMap.add name (SignatureSet.singleton signature) db.signatures
  in
  { signatures }

let show_func_key (key : func_key) : string =
  Function_id.show_debug key

let show_signature_database (db : signature_database) : string =
  FunctionMap.fold
    (fun key signature acc ->
      let name_str = show_func_key key in
      let sig_str =
        String.concat ",\n---\n"
        @@ List.map show_extended_sig (SignatureSet.elements signature)
      in
      acc ^ Printf.sprintf "%s: %s\n" name_str sig_str)
    db.signatures ""
