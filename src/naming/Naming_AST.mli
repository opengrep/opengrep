(* Works by side effect on the generic AST by modifying its refs.
 * We pass the lang because some name resolution algorithm may be
 * specific to a language.
 *)
val resolve : Lang.t -> AST_generic.program -> unit

(* The namespaces of a language and its rules of name resolution. *)
val namespaces_of_lang : Lang.t -> (module Lang_namespaces.NAMESPACES)
