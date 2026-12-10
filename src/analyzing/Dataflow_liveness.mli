(* The compiler temporaries of an IL CFG that no later node can read. See
   Dataflow_liveness.ml for the class of variables and the argument. *)

type t = IL.liveness

(* The liveness of the temporaries of [cfg], except those for which
   [excluded] holds *)
val of_cfg : excluded:(IL.name -> bool) -> IL.cfg -> t

(* [fun_cfg] and the CFGs of its lambdas with the liveness of their
   temporaries other than their parameters and, in a lambda, the parameters
   of the functions that enclose it and the temporaries that those mention
   outside lambdas. The taint analysis computes it once for each
   [IL.fun_cfg] it builds. *)
val of_fun_cfg : IL.fun_cfg -> IL.fun_cfg

(* [fold_dead_after liveness ni f acc] folds [f] over temporaries that no
   node reachable from the successors of [ni] mentions. Removing at each
   node the temporaries it gives removes every temporary that is dead (see
   Dataflow_liveness.ml). *)
val fold_dead_after : t -> IL.nodei -> ('a -> IL.name -> 'a) -> 'a -> 'a

(* The temporaries [fold_dead_after] gives at [ni], in increasing order of
   the rank of their last mention *)
val dead_after : t -> IL.nodei -> IL.name list
