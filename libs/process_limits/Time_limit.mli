(*
   Launch the specified computation and abort if it takes longer than the
   time limit specified (in seconds).

   One timer thread per domain serves the calls running on that domain. A
   call starts it when it is not running, and it ends when no call is left.
   It sleeps at most 0.1 s between two checks of the deadlines, and a
   computation is stopped at its first sampled allocation after its deadline
   is seen to have passed.
*)
val set_timeout :
  < Cap.time_limit > ->
  name:string ->
  float ->
  (unit -> 'a) ->
  'a option

(*
   Only set a timer if a time limit is specified. Uses 'set_timeout'.
*)
val set_timeout_opt :
  name:string ->
  (float * < Cap.time_limit >) option ->
  (unit -> 'a) ->
  'a option

(*
   A time limit shared by several computations, possibly on different
   domains: the length of the union of their running intervals, the time
   during which at least one of them runs.
*)
type shared_limit

(* A shared limit of the given number of seconds. *)
val create_shared_limit : float -> shared_limit

(*
   Runs the computation under 'set_timeout' of the time the shared limit has
   left when it starts. Returns None when that time runs out, and does not run
   the computation when none is left.
*)
val with_shared_limit :
  < Cap.time_limit > ->
  name:string ->
  shared_limit ->
  (unit -> 'a) ->
  'a option
