(* Works by side effect on the generic AST by modifying its refs.
 * We pass the lang because some name resolution algorithm may be
 * specific to a language.
 *)
(* [mark_types_and_modules]: whether a use that refers to a type or a module
 * is marked with IdFlags.is_type_or_module, which only the taint engine
 * reads. *)
val resolve :
  mark_types_and_modules:bool -> Lang.t -> AST_generic.program -> unit

(* The namespaces of a language and its rules of name resolution. *)
val namespaces_of_lang : Lang.t -> (module Lang_namespaces.NAMESPACES)
