(* Iago Abal
 *
 * Copyright (C) 2022-2024 Semgrep Inc.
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

(* TODO: This needs some clean up, maybe we shouldn't expect clients of this module
 * to ensure that lvals satisfy IL_helpers.lval_is_var_and_dots, but rather handle
 * that internally. *)

open Common
module Log = Log_tainting.Log
module T = Taint
module Taints = T.Taint_set
module H = IL_helpers
module Var_env = Dataflow_var_env
module VarMap = Var_env.VarMap
module NameMap = IL.NameMap
open Shape_and_sig.Shape
module Shape = Taint_shape

let limits_tags = Logs_.create_tags [ "bad"; "limits" ]

type taints_to_propagate = T.taints VarMap.t
type pending_propagation_dests = IL.lval VarMap.t

type t = {
  tainted : cell NameMap.t;
      (** Lvalues that are tainted, it is only meant to track l-values of the form x.a_1. ... . a_N. *)
  control : T.taints;
      (** Taints propagated via the flow of control (rather than the flow of data). *)
  taints_to_propagate : taints_to_propagate;
      (** Taint that is propagated via taint propagators (internally represented by
    unique propagator variables), this is the taint going into the 'from's.. *)
  pending_propagation_dests : pending_propagation_dests;
      (** By-side-effect propagators waiting for taint to be propagated through
    an l-value. The `$TO` of a propagator can be checked before its `$FROM`:
    arguments are checked left-to-right, as in `foobar($TO, $FROM)`, and the
    `$FROM` can also be in a later statement. We record the `$TO` here, and we
    propagate the taint by side-effect once we process the `$FROM`.

    THINK: A more general solution could be to use a "taint variable" as we do for
      the arguments of the function under analysis.
    *)
  active_guards : Effect_guard.Set.t;
      (** Guards that hold at the current program point. Propagated forward
          through the transfer: a [TrueNode] of a recognised arity-check adds
          its guard; an unrelated [FalseNode] leaves the set alone (we do not
          represent negation). At a Join this set is merged by INTERSECTION —
          only guards that held on every incoming path survive — so post-join
          code carries no guard specific to one branch. Effects recorded while
          the set is non-empty are stamped with it, and at signature
          instantiation those guards are evaluated against the caller. *)
  dead : bool;
      (** [true] iff the current program point is unreachable. Set when
          a branch's condition folds to a constant that contradicts the
          branch direction. When dead, source matching, effect emission,
          and exit-time emission are all suppressed; at a Join the live
          side wins (see [union]) — so [dead = false] in the result of
          any Join where at least one predecessor is live. *)
  reassigned_vars : IL.NameSet.t;
      (** Variables written by an assignment on the path to the current
          program point. A guard in [active_guards] whose condition reads
          one of these is unreliable: the IL is non-SSA, so the name now
          denotes a value that may differ from the one tested at the
          branch where the guard was established. Such guards are dropped
          when stamping effects (see [live_guards]). Merged by UNION at a
          Join — a variable reassigned on any incoming path counts. *)
}

type env = t

let empty =
  {
    tainted = NameMap.empty;
    control = Taints.empty;
    taints_to_propagate = VarMap.empty;
    pending_propagation_dests = VarMap.empty;
    active_guards = Effect_guard.Set.empty;
    dead = false;
    reassigned_vars = IL.NameSet.empty;
  }

let empty_inout = { Dataflow_core.in_env = empty; out_env = empty }

let union ~lang le1 le2 =
  match (le1.dead, le2.dead) with
  (* Both dead: result stays dead. Return a clean empty env with the
   * flag set, so a debugger inspecting post-Join state sees just the
   * unreachability marker, not stale state from either side. *)
  | true, true -> { empty with dead = true }
  (* Live wins over dead: the dead side contributes nothing. *)
  | true, false -> le2
  | false, true -> le1
  | false, false ->
      (* A join whose operands share a map or a set returns it. Otherwise
       * the bindings of [le2] are added to the map of [le1], which keeps
       * the nodes of [le1] that the bindings leave unchanged: the joins of
       * environments that differ in a few variables share the rest. *)
      let tainted =
        if phys_equal le1.tainted le2.tainted then le1.tainted
        else
          NameMap.fold
            (fun (var : IL.name) (cell2 : cell) (acc : cell NameMap.t) ->
              match NameMap.find_opt var le1.tainted with
              | None -> NameMap.add var cell2 acc
              | Some cell1 when phys_equal cell1 cell2 -> acc
              | Some cell1 ->
                  NameMap.add var (Shape.unify_cell ~lang cell1 cell2) acc)
            le2.tainted le1.tainted
      in
      {
        tainted;
        control =
          (if phys_equal le1.control le2.control then le1.control
           else Taints.union le1.control le2.control);
        taints_to_propagate =
          (if phys_equal le1.taints_to_propagate le2.taints_to_propagate then
             le1.taints_to_propagate
           else
             Var_env.varmap_union Taints.union le1.taints_to_propagate
               le2.taints_to_propagate);
        pending_propagation_dests =
          (* A JOIN drops the pending destinations, so a 'to' before a
           * branch does not receive taint from a 'from' after it. The head
           * of a loop is a JOIN too, so a 'to' before a loop does not
           * receive taint from a 'from' in the body of the loop. *)
          VarMap.empty;
        active_guards =
          (* INTERSECTION, not union: a guard survives a Join only if it
           * held on every incoming path. Post-join code therefore carries
           * no guard that was specific to a single branch. *)
          (if phys_equal le1.active_guards le2.active_guards then le1.active_guards
           else Effect_guard.Set.inter le1.active_guards le2.active_guards);
        dead = false;
        reassigned_vars =
          (* UNION: a variable reassigned on either incoming path may carry
           * a value that invalidates a guard reaching this point. *)
          (if phys_equal le1.reassigned_vars le2.reassigned_vars then
             le1.reassigned_vars
           else IL.NameSet.union le1.reassigned_vars le2.reassigned_vars);
      }

let remove_var (var : IL.name) (lval_env : t) : t =
  let tainted = NameMap.remove var lval_env.tainted in
  if phys_equal tainted lval_env.tainted then lval_env else { lval_env with tainted }

let union_list ~lang ?(default = empty) les =
  List.fold_left (union ~lang) default les

(* Reduces an l-value into the form x.a_1. ... . a_N, the resulting l-value may
 * not represent the exact same object as the original l-value, but an
 * overapproximation. For example, the normalized l-value of `x[i]` will be `x`,
 * so the taints of any element of an array are tracked via the array itself. *)
let normalize_lval lang lval =
  let open Common in
  let { IL.base; rev_offset } = lval in
  let* base, rev_offset =
    match base with
    (* explicit dereference of `ptr` e.g. `ptr->x` *)
    | Mem { e = Fetch { base = Var x; rev_offset = [] }; _ } ->
        Some (x, rev_offset)
    | Var name -> (
        match rev_offset with
        (* Static class field, `C.x`, we normalize it to just `x` since `x` is
           a unique global.
           TODO: C.x.y ? *)
        | [ { o = IL.Dot var; _ } ]
          when H.is_class_name name || IdFlags.is_static !(var.id_info.id_flags) ->
            Some (var, [])
        | __else__ -> Some (name, rev_offset))
    (* explicit dereference of `this` e.g. `this->x` *)
    | Mem { e = Fetch { base = VarSpecial (This, _); rev_offset = [] }; _ }
    | VarSpecial _ -> (
        match List_.init_and_last_opt rev_offset with
        (* this.x o_1 ... o_N becomes x o_1 ... o_N *)
        | Some (offset, { o = IL.Dot var; _ }) -> Some (var, offset)
        (* we do not handle any other case *)
        | None
        | Some (_, { o = IL.Index _ | IL.Slice _ | IL.Append; _ }) ->
            None)
    | Mem _ -> None
  in
  let offset = T.offset_of_rev_IL_offset lang ~rev_offset in
  Some (base, offset)

(* TODO: This is an experiment, try to raise taint_MAX_TAINTED_LVALS and run
 * some benchmarks, if we can e.g. double the limit without affecting perf then
 * just remove this. We could try something clever based e.g. on live-variable
 * analysis, but there is a high risk that the "solution" may introduce perf
 * problems of its own... *)
let remove_some_lval_from_tainted_set tainted =
  (* Try to make space for a new l-value by removing an auxiliary _tmp one first.
   * By using `find_first_opt` we try to find the one with the lowest sid,
   * which hopefully isn't needed anymore... (unless it's inside a loop...).
   * This could perhaps (?) break monotonicity and cause divergence of the fixpoint,
   * which stops at Limits_semgrep.taint_MAX_VISITS_PER_NODE. *)
  tainted
  (* auxiliary _tmp variables get fake tokens *)
  |> NameMap.find_first_opt (fun var -> Tok.is_fake (snd var.ident))
  |> Option.map (function var, _ -> var, NameMap.remove var tainted)

let check_tainted_lvals_limit tainted new_var =
  if
    (not (NameMap.mem new_var tainted))
    && !Flag_semgrep.max_tainted_vars > 0
    && NameMap.cardinal tainted > !Flag_semgrep.max_tainted_vars
  then (
    match remove_some_lval_from_tainted_set tainted with
    | Some (dropped_var, tainted) ->
        Log.debug (fun m ->
            m ~tags:limits_tags
              "Already tracking too many tainted l-values, dropped %s in order \
               to track %s"
              (IL.str_of_name dropped_var)
              (IL.str_of_name new_var));
        Some tainted
    | None ->
        Log.debug (fun m ->
            m ~tags:limits_tags
              "Already tracking too many tainted l-values, will not track %s"
              (IL.str_of_name new_var));
        None)
  else Some tainted

(* [step] records [var] in the path of each taint that reaches it *)
let add_shape_with_step
    ~(step : Tok.t -> Taint_trace.tainted_tokens -> Taint_trace.tainted_tokens)
    (lang : Lang.t) (var : IL.name) (offset : T.offset list)
    (new_taints : Taints.t) (new_shape : shape) (lval_env : t) : t =
  match check_tainted_lvals_limit lval_env.tainted var with
  | None -> lval_env
  | Some tainted ->
      let new_taints =
        let var_tok = snd var.ident in
        if Tok.is_fake var_tok then new_taints
        else
          new_taints
          |> Taints.map_taint (fun (t : T.taint) ->
                 { t with tokens = step var_tok t.tokens })
      in
      {
        lval_env with
        tainted =
          NameMap.update var
            (fun opt_var_ref ->
              Shape.update_offset_and_unify ~lang new_taints new_shape offset
                opt_var_ref)
            tainted;
      }

let variable_step (tok : Tok.t) (path : Taint_trace.tainted_tokens) :
    Taint_trace.tainted_tokens =
  Taint_trace.Variable (tok, path)

let parameter_step (tok : Tok.t) (path : Taint_trace.tainted_tokens) :
    Taint_trace.tainted_tokens =
  Taint_trace.Parameter (tok, path)

let add_shape (lang : Lang.t) (var : IL.name) (offset : T.offset list)
    (new_taints : Taints.t) (new_shape : shape) (lval_env : t) : t =
  add_shape_with_step ~step:variable_step lang var offset new_taints new_shape
    lval_env

let add_lval_shape_with_step
    ~(step : Tok.t -> Taint_trace.tainted_tokens -> Taint_trace.tainted_tokens)
    (lang : Lang.t) (lval : IL.lval) (new_taints : Taints.t) (new_shape : shape)
    (lval_env : t) : t =
  match normalize_lval lang lval with
  | None ->
      (* Cannot track taint for this l-value; e.g. because the base is not a simple
         variable. We just return the same environment untouched. *)
      lval_env
  | Some (var, offset) ->
      add_shape_with_step ~step lang var offset new_taints new_shape lval_env

let add_lval_shape (lang : Lang.t) (lval : IL.lval) (new_taints : Taints.t)
    (new_shape : shape) (lval_env : t) : t =
  add_lval_shape_with_step ~step:variable_step lang lval new_taints new_shape
    lval_env

let add_param_lval_shape (lang : Lang.t) (lval : IL.lval)
    (new_taints : Taints.t) (new_shape : shape) (lval_env : t) : t =
  add_lval_shape_with_step ~step:parameter_step lang lval new_taints new_shape
    lval_env

let add lang var offset new_taints lval_env =
  add_shape lang var offset new_taints Bot lval_env

let add_lval lang lval new_taints lval_env =
  add_lval_shape lang lval new_taints Bot lval_env

let propagate_to lang prop_var taints env =
  (* THINK: Should we record empty propagations anyways so that we can always
   *   match 'from' and 'to' ? We may be keeping around "pending" propagations
   *   that will never take place. *)
  if Taints.is_empty taints then env
  else
    let env =
      {
        env with
        taints_to_propagate = VarMap.add prop_var taints env.taints_to_propagate;
      }
    in
    (* If the 'to' was visited before this 'from' (e.g. 'to' is the first
     * argument of a call, as in strcpy($DST, $SRC)), it was queued as a
     * pending destination. Flush it now by side-effect: subsequent uses
     * of the destination l-value see the propagated taints. *)
    match VarMap.find_opt prop_var env.pending_propagation_dests with
    | Some lval ->
        let env =
          {
            env with
            taints_to_propagate = VarMap.remove prop_var env.taints_to_propagate;
            pending_propagation_dests =
              VarMap.remove prop_var env.pending_propagation_dests;
          }
        in
        add_lval lang lval taints env
    | None -> env

let find_var { tainted; _ } var = NameMap.find_opt var tainted

let find_lval lang { tainted; _ } lval =
  let* var, offsets = normalize_lval lang lval in
  let* var_ref = NameMap.find_opt var tainted in
  match Shape.find_in_cell ~lang offsets var_ref with
  | `Clean
  | `Not_found _ ->
      None
  | `Found cell -> Some cell

let find_poly ~lang { tainted; _ } var offsets =
  let* var_ref = NameMap.find_opt var tainted in
  Shape.find_in_cell_poly ~lang offsets var_ref

let find_lval_poly lang lval_env lval =
  let* var, offsets = normalize_lval lang lval in
  find_poly ~lang lval_env var offsets

let find_lval_xtaint lang env lval =
  match find_lval lang env lval with
  | None -> `None
  | Some (Cell (xtaints, _shape)) -> xtaints

let propagate_from prop_var env =
  let opt_taints = VarMap.find_opt prop_var env.taints_to_propagate in
  let env =
    if Option.is_some opt_taints then
      {
        env with
        taints_to_propagate = VarMap.remove prop_var env.taints_to_propagate;
      }
    else env
  in
  (opt_taints, env)

let pending_propagation prop_var lval env =
  {
    env with
    pending_propagation_dests =
      VarMap.add prop_var lval env.pending_propagation_dests;
  }

let clean lang lval_env lval =
  let writes_new_element =
    List.exists
      (fun (o : IL.offset) ->
        match o.o with
        | IL.Append -> true
        | IL.Dot _
        | IL.Index _
        | IL.Slice _ ->
            false)
      lval.IL.rev_offset
  in
  match normalize_lval lang lval with
  | _ when writes_new_element ->
      (* A write to an element that did not exist cleans no element that did. *)
      lval_env
  | None ->
      (* Cannot track taint for this l-value; e.g. because the base is not a simple
         variable. We just return the same environment untouched. *)
      lval_env
  | Some (var, offsets) ->
      (* An assignment to the `$TO` of a propagator does not cancel the
         propagation: a propagator declares that `$TO` is tainted once both
         ends have run, whatever the `...` between them holds. So
         taints_to_propagate / pending_propagation_dests flow through
         [with] unchanged below. *)
      {
        lval_env with
        tainted =
          NameMap.update var
            (function
              | None -> None
              | Some var_ref -> Some (Shape.clean_cell offsets var_ref))
            lval_env.tainted;
      }

let filter_tainted pred ({ tainted; _ } as lval_env) =
  let tainted = tainted |> NameMap.filter (fun var _cell -> pred var) in
  { lval_env with tainted }

let add_control_taints lval_env taints =
  if Taints.is_empty taints then lval_env
  else { lval_env with control = Taints.union taints lval_env.control }

let get_control_taints { control; _ } = control

let active_guards { active_guards; _ } = active_guards

let add_active_guard g env =
  { env with active_guards = Effect_guard.Set.add g env.active_guards }

let clear_active_guards env =
  { env with active_guards = Effect_guard.Set.empty }

let mark_reassigned name env =
  { env with reassigned_vars = IL.NameSet.add name env.reassigned_vars }

(* [active_guards] minus any guard whose condition reads a reassigned
 * variable. Stamping uses this rather than [active_guards] directly, so a
 * guard established before its variable was reassigned — or one re-anchored
 * on a parameter that has since been reassigned — is not evaluated against
 * a stale value at the caller. *)
let live_guards env =
  if IL.NameSet.is_empty env.reassigned_vars then env.active_guards
  else
    Effect_guard.Set.filter
      (fun g ->
        not
          (Effect_guard.cond_vars g
          |> List.exists (fun n -> IL.NameSet.mem n env.reassigned_vars)))
      env.active_guards

let is_dead env = env.dead
let mark_dead env = { env with dead = true }

let equal
    {
      tainted = tainted1;
      control = control1;
      taints_to_propagate = taints_to_propagate1;
      pending_propagation_dests = pending_propagation_dests1;
      active_guards = guards1;
      dead = dead1;
      reassigned_vars = reassigned1;
    }
    {
      tainted = tainted2;
      control = control2;
      taints_to_propagate = taints_to_propagate2;
      pending_propagation_dests = pending_propagation_dests2;
      active_guards = guards2;
      dead = dead2;
      reassigned_vars = reassigned2;
    } =
  Bool.equal dead1 dead2
  (* Guard-aware equality: this function is the fixpoint's [eq_env], and a
   * difference only in a taint's guard must count as a change — declaring
   * the env stable while a guard is still widening lets the narrower
   * guard reach the sink recording (a lost finding at any call site the
   * wider guard would have kept). *)
  && NameMap.equal equal_cell_with_guards tainted1 tainted2
  (* The state of the propagators is part of the equality: the 'from' and
   * the 'to' of a propagator can be in different nodes, and the fixpoint
   * stores the output of a node only when it differs from the stored one.
   * An output that differs only in this state must reach the next node. *)
  && (phys_equal taints_to_propagate1 taints_to_propagate2
     || VarMap.equal Taints.equal_with_guards taints_to_propagate1
          taints_to_propagate2)
  && (phys_equal pending_propagation_dests1 pending_propagation_dests2
     || VarMap.equal H.equal_lval pending_propagation_dests1
          pending_propagation_dests2)
  && Taints.equal_with_guards control1 control2
  && Effect_guard.Set.equal guards1 guards2
  && IL.NameSet.equal reassigned1 reassigned2

let equal_by_lval lang { tainted = tainted1; _ } { tainted = tainted2; _ } lval
    =
  match normalize_lval lang lval with
  | None ->
      (* Cannot track taint for this l-value; e.g. because the base is not a simple
         variable. We just return the same environment untouched. *)
      false
  | Some (var, _offsets) ->
      Option.equal equal_cell (NameMap.find_opt var tainted1) (NameMap.find_opt var tainted2)

let to_string
    { tainted; control; taints_to_propagate; pending_propagation_dests; _ } =
  (* FIXME: lval_to_str *)
  (if NameMap.is_empty tainted then ""
   else
     NameMap.fold
       (fun dn v s -> s ^ IL.str_of_name dn ^ ":" ^ show_cell v ^ " ")
       tainted "[TAINTED]")
  ^ (if Taints.is_empty control then ""
     else "[CONTROL] " ^ T.show_taints control)
  ^ (if VarMap.is_empty taints_to_propagate then ""
     else
       VarMap.fold
         (fun dn v s -> s ^ dn ^ "<-" ^ T.show_taints v ^ " ")
         taints_to_propagate "[TAINT TO BE PROPAGATED]")
  ^
  if VarMap.is_empty pending_propagation_dests then ""
  else
    VarMap.fold
      (fun dn v s -> s ^ dn ^ "->" ^ Display_IL.string_of_lval v ^ " ")
      pending_propagation_dests "[PENDING PROPAGATION DESTS]"

let seq_of_tainted env = NameMap.to_seq env.tainted
