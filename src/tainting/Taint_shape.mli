(** Operations on taint shapes (shape types are defined in 'Taint_types'). *)

open Shape_and_sig.Shape

val taints_and_shape_are_relevant : Taint.taints -> shape -> bool
(** [true] iff the union of [taints] and [gather_all_taints_in_shape shape]
 * is non-empty, or if [shape] contains a cleaned offset. *)

val max_poly_offset : Lang.t -> int
(** Poly-taint offset length bound; longer only where a language's
    destructuring needs it to stay field-sensitive (see
    [Limits_semgrep.taint_MAX_POLY_OFFSET]). *)

val compose_offset :
  ?max:int ->
  lang:Lang.t -> Taint.offset list -> Taint.offset list -> Taint.offset list
(** [compose_offset ~lang base offset] appends [offset]'s segments to [base]
    one at a time, stopping at the first segment already present (cycle
    guard) or at [max_poly_offset lang] segments total, [max] when given.
    [base] is kept as-is; only extensions are guarded. *)

val fix_poly_taint_with_offset :
  ?max:int -> lang:Lang.t -> Taint.offset list -> Taint.taints -> Taint.taints
(** Fix taints with an offset. It just attaches the offset to each polymorphic
    taint variable (see 'Taint.Var') in the set, and drops a 'Shape_var' that
    excludes the field read.

    FEATURE(field-sensitivity) *)

val taints_of_missed_read :
  ?max:int ->
  lang:Lang.t ->
  shape:shape ->
  Taint.offset list ->
  Taint.taints ->
  Taint.taints
(** The taint of a read of an offset that finds no cell in [shape], on a
    value that carries the given taints. On 'Bot', the taints and the
    'Shape_var' of each 'Var' taint whose l-value has none among them. On
    another shape, each 'Var' taint with its 'Shape_var' beside it, which a
    value derived from that l-value carries, kept as it is, and the other
    polymorphic taints extended by the offset. No taint for a method
    offset. *)

val is_derived : Taint.taints -> bool
(** Whether a value that carries the taints is derived from an l-value, as
    the result of an unknown call on it: it carries a 'Shape_var'. *)

val shape_of_missed_read :
  shape -> read_taints:Taint.taints -> Taint.taints -> shape
(** The shape of the value that such a read returns, given the taints of the
    value read and the taints it carries: 'Arg' at their paths when every
    'Var' taint refers to one base, [shape] is not 'Bot' and no taint
    of the value read is a 'Shape_var', else 'Bot'. *)

val tuple_like_obj : (Taint.taints * shape) list -> shape
(** Constructs a 0-indexed tuple-like 'obj' from a list of pairs, taints and shape,
 * for each element in the tuple.  *)

(* THINK: Replace polymorphic variant with a parameterized IL.field_or_entry ? *)
val record_or_dict_like_obj :
  lang:Lang.t ->
  [< `Entry of IL.exp * Taint.taints * shape
  | `Field of IL.name * Taint.taints * shape
  | `Spread of Taint.taints * shape ]
  list
  (** see 'IL.field_or_entry' *) ->
  shape
(** Constructs an 'Obj' shape from a list of taints and shapes associated with
    a record/dict expression. *)

val unify_cell : lang:Lang.t -> cell -> cell -> cell
(** Unify two 'cell's into one. *)

val unify_shape : lang:Lang.t -> shape -> shape -> shape
(** Unify two 'shapes's into one. *)

val gather_all_taints_in_cell : cell -> Taint.taints
(** Gather and union all taints reachable through a cell. *)

val gather_all_taints_in_shape : shape -> Taint.taints
(** Gather and union all taints reachable through a shape. *)

val gather_all_taints_in_args_taints :
  (Taint.taints * shape) IL.argument list -> Taint.taints
(** The taints reachable from the arguments of a call: those in their
    shapes, and for each 'Var' taint of an argument that no cell of its shape
    holds, the 'Shape_var' of that l-value except the fields the shape holds
    clean. *)

val gather_reachable_taints :
  excluded:Taint.offset list list -> Taint.taints -> shape -> Taint.taints
(** The taints reachable from a value that carries the given taints under the
    given shape, except those under the offsets [excluded]: those in the
    shape with [excluded] cleaned, and the 'Shape_var' of each 'Var' taint,
    which stands for the fields of that l-value the shape does not track,
    except those clean in the shape or in [excluded]. *)

val find_in_cell :
  ?max:int ->
  lang:Lang.t ->
  Taint.offset list ->
  cell ->
  [ `Found of cell
  | `Clean
  | `Not_found of Taint.taints * shape * Taint.offset list ]
(** Find an offset in a cell.

    This is a somewhat "low-level" version.

    If the offset could not be found in the cell, then it returns `Not_found
    with the base taints and shape for the offset prefix that was found, and
    the offset suffix that was not.

    For example, given this shape:

        Cell(`None, Obj {
                .a -> Cell({"taint"}, Obj {
                        .u -> Cell(`Clean, _|_)
                        })
                })

    with the offset .a we get:

        `Found (Cell({"taint"}, Obj { .u -> Cell(`Clean, _|_) }))

    with the offset .a.u we get:

        `Clean

    and with the offset .a.v we get:

        `Not_found({"taint"}, Obj { .u -> Cell(`Clean, _|_) }, .v)
  *)

val find_in_cell_poly :
  ?max:int ->
  lang:Lang.t ->
  Taint.offset list ->
  cell ->
  (Taint.taints * shape) option
(** Find an offset in a cell, BUT if the full offset cannot be found, then
    it returns the taints of the offset prefix that was found; and if those
    taints are polymorphic, then it adds to them the remaining offset.

    For example, if `x` is tainted but `x.a` is not being tracked, it just
    assigns to `x.a` the same taints as `x`. If `x` had polymorphic taint
    (see 'Taint.Var'), then it would attach the offset `.a` to it.

    TODO: We need to fix polymorphic shapes too instad of just returning 'Bot'.

    FEATURE(field-sensitivity) *)

val find_in_shape_poly :
  ?max:int ->
  lang:Lang.t ->
  taints:Taint.taints ->
  Taint.offset list ->
  shape ->
  (Taint.taints * shape) option
(** Like 'find_in_cell_poly' but to find an offset in a shape, the 'taints'
    are the "base taints" in case the offset cannot be found. *)

val update_offset_in_cell :
  f:(Xtaint.t -> shape -> Xtaint.t * shape) ->
  Taint.offset list ->
  cell ->
  cell option

val update_offset_and_unify :
  lang:Lang.t ->
  Taint.taints ->
  shape ->
  Taint.offset list ->
  cell option ->
  cell option
(** Given a 'cell' and an 'offset', it finds the corresponding sub-'cell'
 * for that 'offset', and it updates its 'taints' and 'shape'. If no 'cell'
 * is given (i.e. 'None'), it creates a fresh one. If 'taints' are empty
 * and 'shape' is 'Bot', it just returns the given 'cell' (or 'None'). *)

val clean_cell : Taint.offset list -> cell -> cell
(** [clean_cell offset cell] marks the 'offset' in 'cell' as clean.  *)

val truncate_shape : max_depth:int -> shape -> shape
(** Widen a shape to at most [max_depth] levels of ['Obj'] nesting. Subtrees
 * below the cutoff collapse into the cutoff cell's taints (so their taints
 * remain reachable, with less offset precision); ['Clean] markers below the
 * cutoff are dropped; ['Fun'] shapes are left untouched. Bounds the
 * ascending shape chain of self-recursive tree-builders, which have no
 * fixpoint in the shape domain. *)

val truncate_effect :
  max_depth:int -> Shape_and_sig.Effect.t -> Shape_and_sig.Effect.t
(** [truncate_shape] applied to every shape in one effect (a ['ToReturn']
 * data shape, or ['ToSinkInCall'] argument shapes). *)

val truncate_signature :
  max_depth:int -> Shape_and_sig.Signature.t -> Shape_and_sig.Signature.t
(** [truncate_effect] applied to every effect of a signature. *)

val enum_in_cell : cell -> (Taint.offset list * Taint.taints) Seq.t
(**
 * Enumerate all offsets in a cell and their taint.
 *
 * For example,
 *
 *     enum_in_cell (cell<0>( obj {| a: cell<{"tainted"}>(_|_) |} ))
 *
 * would return a sequence with the pair (.a, "tainted").
 *)
