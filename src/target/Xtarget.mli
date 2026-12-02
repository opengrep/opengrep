(** eXtended target.

   This type is mostly used in the engine to pass around extra information
   (e.g., contents, the AST) associated with each {{!Target.regular}target}.
 *)

type t = {
  path : Target.path;
  xlang : Xlang.t;  (** The analyzer to use when scanning this target. *)
  lazy_content : string lazy_t;
  lazy_ast_and_errors : (AST_generic.program * Parsing_error.skipped list) lazy_t;
      (** This is valid only for xlang = Xlang.L ..., not for LRegex|LGeneric *)
  lazy_linecol : Pos.bytepos_linecol_converters lazy_t;
      (** The line and column of each byte offset of the content, built on
          first use and dropped with the target. *)
  project_root : Fpath.t option;
      (** Absolute filesystem path to the project root, threaded from
          [Find_targets].  Used by the interfile taint engine. *)
}

val resolve :
  (Language.t -> Fpath.t -> AST_generic.program * Parsing_error.skipped list) ->
  Target.regular ->
  t
(** [resolve parser target] is the extended version of [target], comprising
    also the contents and parsed version thereof. *)

(* Instead of a parser (like with resolve), pass a lazy AST. This allows for the
 * easy construction of Xtargets in contexts where the client has already parsed
 * the file in question. *)
val resolve_with_ast :
  (AST_generic.program * Parsing_error.skipped list) Lazy.t -> Target.regular -> t
