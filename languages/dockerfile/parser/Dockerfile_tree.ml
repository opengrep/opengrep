(* The instructions of a Dockerfile as docker build reads them, with the
   position of each of their parts. See README.md in this directory. *)

(* [Upstream] reads exactly what docker build reads, with its errors;
   [Lenient] reads the same and recovers from the errors (see README.md). *)
type strictness = Upstream | Lenient

(* The bytes [start, end_) of the text of a logical line. *)
type span = { start : int; end_ : int }

(* A logical line: the physical lines of an instruction joined without their
   continuations. [text] is the concatenation of [segments], the ranges of
   the source which remain once the continuations and the comment and empty
   lines between the physical lines are removed; [starts] holds the offset
   in [text] of each segment. An empty logical line has no segment, and its
   position in the source is [anchor]. *)
type logical_line = {
  text : string;
  segments : Bash_source.segment array;
  starts : int array;
  anchor : int;
  first_line : int;
  last_line : int;
}

(* A word of the logical line and its value. *)
type word = { span : span; value : string }

(* A flag: its word, its text without quotes and escape characters, and for
   each byte of the text the offset in the logical line of the byte it comes
   from. *)
type flag = { span : span; value : string; origins : int array }

type json_element =
  (* a JSON string: its span covers the quotes; [value] is decoded *)
  | Json_string of word
  (* the pattern constructs '...' and '$X' *)
  | Json_ellipsis of span
  | Json_metavar of word

(* A JSON array: the offsets of its brackets and its elements. *)
type json_array = { open_ : int; elements : json_element list; close : int }

(* A pair of ENV or LABEL: [key=value], where [equal] is the offset of the
   '=', or the old form [key value]. *)
type pair = { key : word; equal : int option; value : word }

type pair_or_ellipsis =
  | Pair of pair
  (* the pattern construct '...' *)
  | Pair_ellipsis of span

type here_document = {
  (* the marker word in the logical line *)
  marker : span;
  name : string;
  (* the digits of the file descriptor before '<<', possibly none *)
  descriptor : string;
  expands : bool;
  chomp : bool;
  (* the lines of the body in the source, with their line endings *)
  body : Bash_source.segment;
  (* the terminator line in the source, without its line ending; [None]
     for a body that runs to the end of the input ([Lenient]) *)
  terminator : Bash_source.segment option;
}

type arguments =
  (* an argument text that is empty *)
  | No_arguments
  (* the JSON form *)
  | Json of json_array
  (* the string form: the argument text *)
  | Text of word
  (* the list form, split at runs of ASCII blanks, or the names *)
  | Words of word list
  (* the pairs of ENV and LABEL *)
  | Pairs of pair_or_ellipsis list
  (* HEALTHCHECK: the type and the command *)
  | Health_check of word * arguments
  | Nested of instruction
  (* a keyword that is not an instruction *)
  | Unknown

and instruction = {
  line : logical_line;
  (* the text of the instruction in [line.text] *)
  span : span;
  keyword : word;
  flags : flag list;
  (* the start of the argument text after the flags *)
  arguments_start : int;
  arguments : arguments;
  here_documents : here_document list;
  (* the physical lines; 0 for a nested instruction *)
  first_line : int;
  last_line : int;
}

(* The cause of an error in the rest of a here-document marker *)
type marker_rest_error =
  | Missing_closing_brace
  | Unclosed_single_quote
  | Unclosed_double_quote
[@@deriving eq]

(* The errors that docker build reports, each with the parts of the source
   that it carries *)
type error_kind =
  (* the maximum length of a line, in bytes *)
  | Line_too_long of int
  | No_instructions
  (* the name of the directive *)
  | Repeated_directive of string
  (* the value of the escape directive *)
  | Invalid_escape of string
  | Unterminated_here_document
  | Json_element_not_string
  (* the keyword, ENV or LABEL, of a key without a value *)
  | Key_without_value of string
  (* a word without '=' among the pairs of ENV or LABEL *)
  | Pair_without_equal of string
  (* the rest of a marker in the text of an expansion *)
  | Marker_rest of string * marker_rest_error
[@@deriving eq]

type error = {
  kind : error_kind;
  (* the line numbers that docker build reports *)
  error_lines : int * int;
  (* the bytes of the source that the error concerns *)
  range : Bash_source.segment;
}

(* An empty line inside a continuation, with the text of the logical line *)
type warning = Empty_continuation_line of string [@@deriving eq]

type result = {
  escape : char;
  instructions : instruction list;
  warnings : warning list;
  (* with [Upstream], at most one *)
  errors : error list;
}

let message_of_marker_rest_error (cause : marker_rest_error) : string =
  match cause with
  | Missing_closing_brace -> "an expansion has no closing '}'"
  | Unclosed_single_quote -> "a single quote is not closed"
  | Unclosed_double_quote -> "a double quote is not closed"

let message_of_error_kind (kind : error_kind) : string =
  match kind with
  | Line_too_long max ->
      Printf.sprintf
        "a line is longer than %d bytes, the maximum that docker build reads"
        max
  | No_instructions -> "the file has no instructions"
  | Repeated_directive name ->
      Printf.sprintf
        "the parser directive '%s' appears a second time; only its first \
         occurrence applies"
        name
  | Invalid_escape value ->
      Printf.sprintf
        "the escape directive has the value '%s'; its value must be a \
         backslash or a backquote"
        value
  | Unterminated_here_document ->
      "the here-document has no terminator: add a line with its delimiter"
  | Json_element_not_string ->
      "an element of the JSON array is not a string; the arguments of the \
       JSON form must be strings"
  | Key_without_value keyword ->
      Printf.sprintf "%s has a key without a value" keyword
  | Pair_without_equal word ->
      Printf.sprintf
        "the argument '%s' has no '='; the arguments must be of the form \
         name=value"
        word
  | Marker_rest (rest, cause) ->
      Printf.sprintf "the here-document delimiter '%s' does not parse: %s"
        rest
        (message_of_marker_rest_error cause)
