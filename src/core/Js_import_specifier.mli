(* The string of an import in JavaScript and TypeScript: the module specifier
   of an [import] declaration and the argument of a CommonJS [require],
   classified by the module resolution of Node, and of Deno for [npm:]. *)
type t =
  (* A built-in module of Node: [node:X] ([explicit_scheme = true]) or an
     unprefixed built-in specifier such as [child_process] or [fs/promises]
     ([explicit_scheme = false]). Carries X. *)
  | Builtin of { explicit_scheme : bool; path : string }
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

(* The module that an import of the string refers to, as the identifiers by
   which name resolution qualifies the identifiers that the import binds: the
   name of a package followed by its subpath, or the path of a relative
   import, each segment split at '.' as a pattern writes it, and without the
   JavaScript or TypeScript extension of a file; the whole string for a URL.
   [node:X] and [X] give the same module. *)
val module_name : t -> string list

(* A default import binds the module itself, and not its export [default],
   for a module of Node, whose default export is its [module.exports]. *)
val default_import_binds_module : t -> bool
