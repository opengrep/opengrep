(* ??? *)
val unit_str : ?pad:bool -> int -> string -> string

val search : term:string -> string -> int option
(** [contains_opt term str] is a {b naive} implementation which tries to
    find [term] into the given [str]. It returns the position where it find
    the {b first} occurrence of [term]. Otherwise, it returns [None]. *)

(* [contains term str] returns true if [term] is inside [str] *)
val contains : term:string -> string -> bool
val empty : string -> bool
val split : sep:string (* regexp *) -> string -> string list

(* Like 'String.sub', extract a substring from a string by specifying
   the start index and the length of the substring.

   This function won't raise out-of-range exceptions:
   - Requesting a substring of negative length is the same as requesting an
     empty substring.
   - The result is the overlap between the string's range and the substring's
     imaginary range.

   For example, 'safe_sub "abc" (-1) 3' is '"ab"'.
*)
val safe_sub : string -> int -> int -> string

(*
   Print an escaped and quoted string, truncating it to show at most max_len
   bytes. The length in bytes is printed if the string has to be truncated.
   The default value for max_len is 200.
   This function is intended for logs.
*)
val show : ?max_len:int -> string -> string

(* Removes a trailing carriage return ('\r') from the given string. For use when
 * reading an input line from an input stream or when splitting a string by the
 * line feed character ('\n'). *)
val trim_cr : string -> string

(* [strip_wrapping_char c s] removes runs of [c] from both ends of [s],
 * trimming ASCII whitespace around each step. Useful for normalising
 * map-pair keys that carry language-specific delimiters such as
 * Clojure's [:body] / [::body] atoms and Elixir's ["body: "] keyword
 * form onto the bare name. *)
val strip_wrapping_char : char -> string -> string

(* [lstrip_while drop s] removes the leading characters of [s] for which
 * [drop] holds, as Python's str.lstrip does with a set of characters. *)
val lstrip_while : (char -> bool) -> string -> string

(* [s] without the leading tabs of the lines that follow its newlines, and
 * of its first line when [first_line], as a shell here-document '<<-'. *)
val lstrip_tabs_of_lines : first_line:bool -> string -> string

(* Whether the character is a space, a tab, a CR or a LF. *)
val is_space : char -> bool

(* Remove the trailing whitespace (spaces, tabs, CR, LF), as Python's
 * str.rstrip does; the leading whitespace is kept, unlike String.trim. *)
val rstrip : string -> string

(* Returns the entirety of all of the lines in the given string that are
 * included in the given range. Strips trailing newline characters from each
 * line. See unit tests for examples. *)
val lines_of_range : int * int -> string -> string list
val is_capitalized : string -> bool
