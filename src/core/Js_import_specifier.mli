(* The string of an import in JavaScript and TypeScript: the module specifier
   of an [import] declaration and the argument of a CommonJS [require],
   classified by the module resolution of Node, and of Deno for [npm:]. *)
type t =
  (* A built-in module of Node: [node:X] ([explicit_scheme = true]) or an
     unprefixed built-in specifier such as [child_process] or [fs/promises]
     ([explicit_scheme = false]). [unprefixed_alias] is true when Node also
     loads the module without [node:] (i.e. [path] is in
     [module.builtinModules]); scheme-only modules such as [node:sqlite] and
     [node:test] have [unprefixed_alias = false]. *)
  | Builtin of {
      explicit_scheme : bool;
      unprefixed_alias : bool;
      path : string;
    }
  (* [./x], [../x], [/x], [.], [..]: a file, relative to the importing file
     or to the root of the file system. *)
  | Relative of string
  (* [x], [x/sub], [@scope/x/sub]: a package; also Deno's
     [npm:x@version/sub], which carries [x/sub]. *)
  | Package of string
  (* An absolute URL of any other scheme, such as [https:], [jsr:], [file:]
     or [data:]: a module that is neither a package of npm nor a module of
     Node. *)
  | Url of string

val of_string : string -> t

(* The module that an [import] declaration refers to, as the identifier by
   which name resolution qualifies bound identifiers: the last normalised
   segment (without a trailing [.<ext>] suffix when [drop_extension] is
   true); the whole string for a scheme-only built-in ([node:sqlite]).
   [node:X] and [X] give the same module when [X] is in
   [module.builtinModules]. *)
val module_name : drop_extension:bool -> t -> string list

(* The module that a CommonJS [require] call refers to: keeps the specifier
   as written, except that [node:X] maps to [X] when [X] is in
   [module.builtinModules]. *)
val require_module_name : string -> string list

(* A default import binds the module itself, and not its export [default],
   for a module of Node, whose default export is its [module.exports]. *)
val default_import_binds_module : t -> bool
