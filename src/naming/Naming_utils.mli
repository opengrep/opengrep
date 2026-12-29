(* We expose these language-specific functions here because they are needed in
 * Semgrep Pro.
 *
 * This lets us avoid having to duplicate the logic of these functions. *)
val is_js_angular_decorator : string -> bool
val go_package_alias : string -> string

(* The module that an import of the string refers to, as the identifiers by
   which name resolution qualifies the identifiers that the import binds. *)
val module_of_import_string :
  drop_extension:bool ->
  Lang.t ->
  string AST_generic.wrap ->
  AST_generic.ident list

(* The module that a CommonJS [require] call refers to, keeping non-built-in
   specifiers as written. *)
val module_of_require_string :
  string AST_generic.wrap -> AST_generic.ident list
