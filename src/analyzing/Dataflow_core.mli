type nodei = int

(* A set of nodes (via their indices),
 * used for example in the reaching analysis.
 *)
module NodeiSet : Set.S with type elt = Int.t

(* Return value of a dataflow analysis.
 * The array is indexed by nodei.
 *)
type 'env mapping = 'env inout array
and 'env inout = { in_env : 'env; out_env : 'env }

(* The transition/transfer function. It is usually made from the
 * gens and kills.
 *
 * todo? having only a transfer function is enough ? do we need to pass
 * extra information to it ? maybe only the mapping is not enough. For
 * instance if in the code there is $x = &$g, a reference, then
 * we may want later to have access to this information. Maybe we
 * should pass an extra env argument ? Or maybe can encode this
 * sharing of reference in the 'a, so that when one update the
 * value associated to a var, its reference variable get also
 * the update.
 *)
type 'env transfn = 'env mapping -> nodei -> 'env inout

(* helpers *)
val ns_to_str : NodeiSet.t -> string

(* we use now a functor so we can reuse the same code for dataflow on
 * the IL (IL.cfg) or generic AST (Controlflow.flow)
 *)
module type Flow = sig
  type node
  type edge
  type flow = (node, edge) CFG.t

  val short_string_of_node : node -> string
end

(** The order in which the fixpoint computes the nodes. *)
type iteration =
  | Weak_topological_order
      (** Bourdoncle's recursive strategy over the weak topological order: a
          node is computed after its predecessors outside the cycles it is
          in, and a cycle's head bounds the rounds of the cycle. Forward
          only: [fixpoint] raises [Invalid_argument] with [~forward:false]. *)
  | Worklist
      (** The least pending node first, each node visited at most
          [Limits_semgrep.taint_MAX_VISITS_PER_NODE] times; it builds no
          order, so a fixpoint over a small graph allocates little. *)

module Make (F : Flow) : sig
  (* main entry point *)
  val fixpoint :
    iteration:iteration ->
    eq_env:('env -> 'env -> bool) ->
    init:'env mapping ->
    trans:'env transfn ->
    flow:F.flow ->
    forward:bool ->
    'env mapping * [ `Ok | `Not_converged ]

  val new_node_array : F.flow -> 'a -> 'a array

  (** An element of a weak topological order: a node, or a component (a
      cycle) with its head and the order of its body. *)
  type wto_element = Vertex of nodei | Component of nodei * wto_element list

  (** The weak topological order (Bourdoncle) of the nodes reachable from
      the entry, the order of [Weak_topological_order]. Its elements are a
      topological order of the strongly connected components of the graph:
      an edge between two of them goes from an earlier element to a later
      one. *)
  val forward_weak_topological_order : F.flow -> wto_element list

  (* debugging output *)
  val display_mapping : F.flow -> 'env mapping -> ('env -> string) -> unit
end
