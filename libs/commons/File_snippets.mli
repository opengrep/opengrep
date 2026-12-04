(* Snippets of files, cut out of each file in one read of it.

   An output step that needs pieces of files (the text of the locations of
   dataflow traces, the lines of matches) first lists the pieces it needs,
   then [collect] reads each file once and cuts its pieces out of it, and
   the step builds its output from the snippets with [find]. At most one
   file is read at a time, and [read_bytes] and [read_lines] keep of a file
   only the pieces that are requested.
*)

(* A piece of a file: the file and a range, a pair of byte offsets or of
   line numbers, as the [cut] of [collect] interprets it. *)
type request = Fpath.t * (int * int)

type 'snippet t

(* [collect ~read ~cut requests] reads each file of [requests] once with
   [read], which is passed the ranges requested in the file, the files in
   the order of their first request, and cuts each of the ranges out of
   what [read] returns with [cut]. A file is no longer used once its ranges
   are cut, before the next file is read. A failure of [read] or [cut] to
   read or cut (Sys_error, Unix_error, Invalid_argument,
   Common.ErrorOnFile) is not raised here but by [find] of each snippet it
   concerns; any other exception is raised at once. *)
val collect :
  read:(Fpath.t -> (int * int) list -> 'file) ->
  cut:(Fpath.t -> 'file -> int * int -> 'snippet) ->
  request list ->
  'snippet t

(* [find snippets path range] is the snippet of [range] in [path], or
   raises the exception that [read] or [cut] raised for it. The pair must
   have been requested. *)
val find : 'snippet t -> Fpath.t -> int * int -> 'snippet

(* The pieces of a file that [read_bytes] or [read_lines] read. *)
type pieces

(* [read_bytes path ranges] reads the bytes of each range of [path], from
   its start offset included to its end offset excluded, that lies within
   the file. The file is opened as UFile.read_file opens it. *)
val read_bytes : Fpath.t -> (int * int) list -> pieces

(* How [read_lines] opens a file: as UFile.read_file or as UFile.cat opens
   it, so that a file that cannot be opened or read fails as it fails for
   that function. *)
type opening = As_read_file | As_cat

(* [read_lines ~opening path ranges] reads the lines of each range of
   [path], from its start line to its end line included, counted from 1, as
   input_line returns them, with a final '\r', when the file has them. *)
val read_lines : opening:opening -> Fpath.t -> (int * int) list -> pieces

(* The bytes of a range, if [read_bytes] read them. *)
val bytes_of : pieces -> int * int -> string option

(* The lines of a range, if [read_lines] read them. *)
val lines_of : pieces -> int * int -> string list option

(* The contents of the file, read by UFile.read_file when forced, for a
   range that is not among the pieces: a range outside the file, an empty
   range, or any range of a file whose length is not known, such as a pipe.
   Such a range reads the file once more. *)
val contents : pieces -> string Lazy.t
