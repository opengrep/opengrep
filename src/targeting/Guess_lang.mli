(*
   Guess whether a given file is indeed written in the specified
   programming language.

   - uses file name, permissions, file contents
   - this is used to filter candidates for a given language
   - a given file may be in multiple languages

   No extension is set apart here: a '.min.js' is JavaScript and a '.d.ts'
   is TypeScript. It is targeting that reports a '.min.js' as always
   skipped, unless an '--include' pattern names it; every other extension,
   '.d.ts' included, is a target of its language.
*)
(* [extra_exts] adds, for a language, file extensions that make a file a
   target of it, beyond the language's own extensions. *)
val inspect_file_p : extra_exts:Lang.extra_exts -> Lang.t -> Fpath.t -> bool

val inspect_file :
  extra_exts:Lang.extra_exts ->
  Lang.t ->
  Fpath.t ->
  (Fpath.t, Semgrep_output_v1_t.skipped_target) result

(*
   Split selected files (left) from excluded files (right).
*)
val inspect_files :
  extra_exts:Lang.extra_exts ->
  Lang.t ->
  Fpath.t list ->
  Fpath.t list * Semgrep_output_v1_t.skipped_target list

(* The extensions added for a language with --lang-ext, across every entry. *)
val exts_for_lang : extra_exts:Lang.extra_exts -> Lang.t -> string list

(* The first language of the file name, or the first one an added extension
   (--lang-ext) selects it for; by extension only, not by contents. *)
val lang_of_filename : extra_exts:Lang.extra_exts -> Fpath.t -> Lang.t option

(*
   Get the first 'block_size' bytes of the file, which is ideally obtained
   from a single filesystem block. 'block_size' defaults to 4096.

   This is intended for peeking into target file contents and finding out
   if it looks like it's in the desired format.
*)
val get_first_block : ?block_size:int -> Fpath.t -> string
