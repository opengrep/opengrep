(* The string of an import (a module specifier, an include, an import path),
   split at the separators that its language defines; these are the same on
   every host, unlike the separators of a file path. *)

(* The separators of the import strings of most languages. *)
val slash : char list

val segments : separators:char list -> string -> string list

(* The segments that are neither empty nor ".". *)
val path_segments : separators:char list -> string -> string list

(* The [path_segments] with each ".." cancelling the preceding non-".."
   segment; leading ".." segments are kept. *)
val normalised_segments : separators:char list -> string -> string list

(* The last of the [path_segments], or the whole string when there is
   none. *)
val last_segment : separators:char list -> string -> string

(* The string without the first of [extensions] that it ends with, provided
   the string is strictly longer than the extension. *)
val without_extension : extensions:string list -> string -> string

(* The lowercased URL scheme (RFC 3986, section 3.1) and the raw text after
   its colon, when the string begins with a valid scheme and ":". *)
val scheme_and_reference : string -> (string * string) option

(* True when the segment is a two-character Windows drive prefix such as
   "C:". *)
val is_windows_drive : string -> bool
