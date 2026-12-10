(* The compiler temporaries of an IL CFG that no later node can read.
 *
 * The variables are the temporaries, the variables that AST_to_IL creates
 * fresh, whose sid is [AST_generic.SId.Temp]: no source code refers to
 * them, so no other function, no global, no field and no reference,
 * pointer or alias refers to them, and a function or a lambda that the
 * source code defines refers to one only through the IL of its definition.
 * A temporary is therefore read only at the nodes of the CFG whose IL
 * mentions it, and at the nodes that run a lambda whose IL mentions it. A
 * temporary that the IL of a lambda mentions is never dead, as the lambda
 * can run at any node that its value reaches; neither is one that
 * [excluded] holds of, such as a parameter of the function, whose value the
 * caller observes at the exit, or, in a lambda, a temporary of an enclosing
 * function (see [of_fun_cfg_within]).
 *
 * Every mention of a temporary counts as a read, its assignments too: an
 * analysis may join the value assigned with the previous one (a weak
 * update), so an assignment does not end the liveness of the previous
 * value. Without kills, a temporary is live after a node exactly when a
 * node reachable from a successor mentions it.
 *
 * The rank of a node is the position of its strongly connected component in
 * a topological order of the components (Dataflow_core's weak topological
 * order), so a node reaches only nodes of a rank at least its own. With
 * [last] the greatest rank of a node that mentions a temporary, the
 * temporary is dead after every node of a rank greater than [last]. It is
 * reported at a node of rank [r] whose reachable predecessors have the least
 * rank [p] when [p <= last < r]: every path from a mention to a node of a
 * rank greater than [last] goes through such a node, so an analysis that
 * removes at each node the temporaries reported there has none of them in
 * the environment of a node of a rank greater than its [last], whether it
 * entered the environment by an assignment, by a mention or at the entry.
 * The computation is one pass over the nodes and their IL, and a sort of the
 * temporaries. *)

module G = AST_generic

module DataflowX = Dataflow_core.Make (struct
  type node = IL.node
  type edge = IL.edge
  type flow = (node, edge) CFG.t

  let short_string_of_node (n : node) =
    Display_IL.short_string_of_node_kind n.IL.n
end)

type t = IL.liveness

(* Applies [f] to each name that the IL visited mentions, with whether the
   mention is in the definition of a lambda *)
class ['self] mentions_visitor =
  object (_self : 'self)
    inherit [_] IL.iter as super

    method! visit_name ((in_lambda, f) : bool * (bool -> IL.name -> unit))
        (name : IL.name) =
      f in_lambda name

    method! visit_Lambda ((_, f) : bool * (bool -> IL.name -> unit))
        (fdef : IL.function_definition) =
      super#visit_Lambda (true, f) fdef
  end

let mentions = new mentions_visitor

(* The ranks of the nodes of the elements of [wto] *)
let rank_nodes (rank : int array) (wto : DataflowX.wto_element list) : unit =
  let rec assign (r : int) (element : DataflowX.wto_element) : unit =
    match element with
    | Vertex ni -> rank.(ni) <- r
    | Component (head, body) ->
        rank.(head) <- r;
        List.iter (assign r) body
  in
  List.iteri assign wto

(* The liveness of [cfg], and the greatest rank of a node that mentions each
   temporary for which [excluded] does not hold, outside the definitions of
   lambdas *)
let liveness_and_last_ranks ~(excluded : IL.name -> bool) (cfg : IL.cfg) :
    t * int IL.NameMap.t =
  let rank = DataflowX.new_node_array cfg (-1) in
  rank_nodes rank (DataflowX.forward_weak_topological_order cfg);
  let last, captured =
    CFG.NodeiSet.fold
      (fun (ni : IL.nodei) ((last, captured) : int IL.NameMap.t * IL.NameSet.t) ->
        let acc = ref (last, captured) in
        mentions#visit_node
          ( false,
            fun (in_lambda : bool) (name : IL.name) ->
              let last, captured = !acc in
              if in_lambda then acc := (last, IL.NameSet.add name captured)
              else if G.SId.is_temp name.sid && not (excluded name) then
                acc :=
                  ( IL.NameMap.update name
                      (fun (r : int option) ->
                        Some (Int.max rank.(ni) (Option.value r ~default:(-1))))
                      last,
                    captured ) )
          (cfg.graph#nodes#assoc ni);
        !acc)
      cfg.reachable
      (IL.NameMap.empty, IL.NameSet.empty)
  in
  let sorted =
    IL.NameMap.bindings last
    |> List.filter (fun ((name, _) : IL.name * int) ->
           not (IL.NameSet.mem name captured))
    |> List.stable_sort (fun ((_, r1) : IL.name * int) ((_, r2) : IL.name * int) ->
           Int.compare r1 r2)
    |> Array.of_list
  in
  let least_predecessor_ranks =
    Array.mapi
      (fun (ni : IL.nodei) (r : int) ->
        if r < 0 then r
        else
          List.fold_left
            (fun (least : int) ((pi, _) : IL.nodei * IL.edge) ->
              Int.min least rank.(pi))
            r (CFG.predecessors cfg ni))
      rank
  in
  ( {
      IL.ranks = rank;
      least_predecessor_ranks;
      temporaries = Array.map fst sorted;
      last_ranks = Array.map snd sorted;
    },
    last )

let of_cfg ~(excluded : IL.name -> bool) (cfg : IL.cfg) : t =
  fst (liveness_and_last_ranks ~excluded cfg)

(* The least index of [last_ranks] whose rank is at least [r] *)
let lower_bound (last_ranks : int array) (r : int) : int =
  let rec search (lo : int) (hi : int) : int =
    if lo >= hi then lo
    else
      let mid = lo + ((hi - lo) / 2) in
      if last_ranks.(mid) < r then search (mid + 1) hi else search lo mid
  in
  search 0 (Array.length last_ranks)

let fold_dead_after (t : t) (ni : IL.nodei) (f : 'a -> IL.name -> 'a)
    (acc : 'a) : 'a =
  let r = t.ranks.(ni) in
  let rec from (i : int) (acc : 'a) : 'a =
    if i < Array.length t.last_ranks && t.last_ranks.(i) < r then
      from (i + 1) (f acc t.temporaries.(i))
    else acc
  in
  if r < 0 then acc
  else from (lower_bound t.last_ranks t.least_predecessor_ranks.(ni)) acc

(* The liveness of the temporaries other than the parameters, whose values
   the caller observes at the exit, and other than [enclosing], the
   parameters of the functions that enclose a lambda and the temporaries
   that their nodes mention outside lambdas: the lambda reads and writes
   those in the environment of the function that runs it, which observes
   them when the lambda returns. *)
let rec of_fun_cfg_within (enclosing : IL.NameSet.t) (fun_cfg : IL.fun_cfg) :
    IL.fun_cfg =
  let excluded_names =
    List.fold_left
      (fun (names : IL.NameSet.t) (param : IL.name) ->
        IL.NameSet.add param names)
      enclosing
      (List.filter_map IL_helpers.pname_of_param fun_cfg.params)
  in
  let liveness, last_ranks =
    liveness_and_last_ranks
      ~excluded:(fun (name : IL.name) -> IL.NameSet.mem name excluded_names)
      fun_cfg.cfg
  in
  let lambdas =
    if IL.NameMap.is_empty fun_cfg.lambdas then fun_cfg.lambdas
    else
      let lambdas_enclosing =
        IL.NameMap.fold
          (fun (name : IL.name) (_ : int) (names : IL.NameSet.t) ->
            IL.NameSet.add name names)
          last_ranks excluded_names
      in
      IL.NameMap.map (of_fun_cfg_within lambdas_enclosing) fun_cfg.lambdas
  in
  { fun_cfg with lambdas; liveness = Some liveness }

let of_fun_cfg (fun_cfg : IL.fun_cfg) : IL.fun_cfg =
  of_fun_cfg_within IL.NameSet.empty fun_cfg

let dead_after (t : t) (ni : IL.nodei) : IL.name list =
  fold_dead_after t ni (fun (acc : IL.name list) (name : IL.name) -> name :: acc) []
  |> List.rev
