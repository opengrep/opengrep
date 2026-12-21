(** Elapsed wall-clock time summed across calls and domains, under a label. *)
type t

(** [create label] is an accumulator at zero, reported under [label]. *)
val create : string -> t

(** [time accumulator f] runs [f] and adds its elapsed time to
    [accumulator]. *)
val time : t -> (unit -> 'a) -> 'a

(** The label and total seconds of each accumulator, largest first. *)
val report : t list -> (string * float) list
