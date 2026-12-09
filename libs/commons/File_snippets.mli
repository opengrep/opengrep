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

(* What [find] returns for a request: its snippet; or that the range is not
   in the file, as [cut] decided; or that the file could not be read, with
   the failure of the read, which the caller raises where its output needs
   the snippet. *)
type 'snippet lookup =
  | Snippet of 'snippet
  | Range_not_in_file
  | Unreadable of Exception.t

type 'snippet t

(* [collect ~read ~cut requests] reads each file of [requests] once with
   [read], which is passed the ranges requested in the file, the files in
   the order of their first request, and cuts each of the ranges out of
   what [read] returns with [cut], which returns None for a range that is
   not in the file. A file is no longer used once its ranges are cut,
   before the next file is read. The failures of [read] to open or read a
   file, Sys_error and Unix_error, as UFile.read_file and UFile.cat raise
   them, are kept for [find]; any other exception is raised at once. *)
val collect :
  read:(Fpath.t -> (int * int) list -> 'file) ->
  cut:(Fpath.t -> 'file -> int * int -> 'snippet option) ->
  request list ->
  'snippet t

(* [find snippets path range] is what [collect] found for [range] in
   [path], which must have been requested. *)
val find : 'snippet t -> Fpath.t -> int * int -> 'snippet lookup

(* The pieces of a file that [read_bytes] or [read_lines] read. *)
type pieces

(* [read_bytes path ranges] reads the bytes of each range of [path], from
   its start offset included to its end offset excluded, that lies within
   the file. A regular file is read in pieces, at the offsets of the
   ranges; any other file (a pipe, /dev/fd/N, a device) is read whole, as
   its reported length can differ from that of its contents. The file is
   opened as UFile.read_file opens it. *)
val read_bytes : Fpath.t -> (int * int) list -> pieces

(* How [read_lines] opens a file: as UFile.read_file or as UFile.cat opens
   it, so that a file that cannot be opened or read fails as it fails for
   that function. *)
type opening = As_read_file | As_cat

(* [read_lines ~opening path ranges] reads the lines of each range of
   [path], counted from 1, as input_line returns them, with a final '\r',
   when the file has them, and the lines of the file up to the last end
   line of the ranges, so that whether a range is in the file is known. *)
val read_lines : opening:opening -> Fpath.t -> (int * int) list -> pieces

(* The bytes of a range, None if they are not in the file: String.sub of
   the contents of the file on the range. *)
val bytes_of : pieces -> int * int -> string option

(* The lines of a range of lines, from its start line to its end line
   included, None if they are not in the file: Array.sub of the contents of
   the file split at each '\n', from the start line minus one, of the
   number of lines of the range. *)
val lines_of : pieces -> int * int -> string list option

(* The lines of a range of lines as UFile.lines_of_array_exn returns them
   from UFile.cat_array, before the removal of a final '\r': the range ends
   at the last line of the file, and line 0 is the empty line before the
   first. None for a range that starts before line 0. *)
val clamped_lines_of : pieces -> int * int -> string list option
