(* Martin Jambon
 *
 * Copyright (C) 2023-2024 Semgrep Inc.
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Lesser General Public License
 * version 2.1 as published by the Free Software Foundation, with the
 * special exception on linking described in file LICENSE.
 *
 * This library is distributed in the hope that it will be useful, but
 * WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the file
 * LICENSE for more details.
 *)
open Common
open Fpath_.Operators
module Log = Log_commons.Log

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(*
   Operations on files in the general sense (regular file, folder, etc.).

   For now, this is a thin layer on top of UCommon. Eventually, we want
   to get rid of the interface exposed by UCommon.

   related libraries:
    - Bos.OS.File, Bos.OS.Dir, Bos.OS.Path, which we should probably use
     (ex: https://erratique.ch/software/bos/doc/Bos/OS/Dir/index.html )
*)

(*****************************************************************************)
(* Globals and constants *)
(*****************************************************************************)

let follow_symlinks = ref false

let vcs_re =
  "(^((\\.hg)|(CVS)|(\\.git)|(_darcs)|(\\.svn))$)|(.*\\.git_annot$)|(.*\\.marshall$)"
  |> Re.Posix.re |> Re.compile

(*****************************************************************************)
(* Legacy API using 'string' for filenames *)
(*****************************************************************************)

module Legacy = struct
  let cat file =
    let acc = ref [] in
    let chan = UStdlib.open_in_bin file in
    try
      while true do
        acc := Common.input_text_line chan :: !acc
      done;
      assert false
    with
    | End_of_file ->
        close_in chan;
        List.rev !acc

  (* Reads at most [max_len] bytes, chunk by chunk, so that reading the head
     of a target does not load the whole file into memory. *)
  let input_at_most (chan : in_channel) (max_len : int) : string =
    let chunk_len = 4096 in
    let buf = Bytes.create (min max_len chunk_len) in
    let extbuf = Buffer.create (min max_len chunk_len) in
    let rec loop () =
      let remaining = max_len - Buffer.length extbuf in
      if remaining <= 0 then Buffer.contents extbuf
      else
        match input chan buf 0 (min remaining (Bytes.length buf)) with
        | 0 -> Buffer.contents extbuf
        | num_bytes ->
            Buffer.add_subbytes extbuf buf 0 num_bytes;
            loop ()
    in
    loop ()

  (*
   This implementation works even with Linux files like /dev/fd/63
   created by bash's process substitution e.g.

     my-ocaml-program <(echo contents)

   See https://www.gnu.org/software/bash/manual/html_node/Process-Substitution.html

   In bash, '<(echo contents)' is replaced by something like
   '/dev/fd/63' which is a special file of apparent size 0 (as
   reported by `Unix.stat`) but contains data (here,
   "contents\n"). So we can't use 'Unix.stat' or 'in_channel_length'
   to obtain the length of the file contents. Instead, we read the file
   chunk by chunk until there's nothing left to read.

   Why such a function is not provided by the ocaml standard library is
   unclear.
*)
  (* Opening a named pipe waits for a writer to open the other end. A
     signal delivered during that wait, such as the end of a child
     process (SIGCHLD), interrupts the open instead of resuming it, so
     the open is retried here. The reads below go through a channel,
     which resumes an interrupted read on its own. The descriptor is
     opened close-on-exec, as opening a channel by name does, so that a
     child process does not inherit it. *)
  let with_open_for_reading (path : string) (f : in_channel -> 'a) : 'a =
    let rec open_retrying_on_interrupt () : in_channel =
      match UUnix.openfile path [ UUnix.O_RDONLY; UUnix.O_CLOEXEC ] 0 with
      | fd -> UUnix.in_channel_of_descr fd
      | exception UUnix.Unix_error (UUnix.EINTR, _, _) ->
          open_retrying_on_interrupt ()
    in
    let chan = open_retrying_on_interrupt () in
    Common.protect ~finally:(fun () -> close_in chan) (fun () -> f chan)

  let read_file ?(max_len : int = max_int) (path : string) : string =
    with_open_for_reading path (fun (chan : in_channel) ->
        if max_len >= max_int then In_channel.input_all chan
        else if max_len <= 0 then ""
        else input_at_most chan max_len)

  let write_file ~file s =
    let chan = UStdlib.open_out_bin file in
    output_string chan s;
    close_out chan

  (* emacs/lisp inspiration (eric cooper and yaron minsky use that too) *)
  let (with_open_outfile :
        string (* filename *) -> ((string -> unit) * out_channel -> 'a) -> 'a) =
   fun file f ->
    let chan = UStdlib.open_out_bin file in
    let xpr s = output_string chan s in
    unwind_protect
      (fun () ->
        let res = f (xpr, chan) in
        close_out chan;
        res)
      (fun _e -> close_out chan)

  let (with_open_infile : string (* filename *) -> (in_channel -> 'a) -> 'a) =
   fun file f ->
    let chan = UStdlib.open_in_bin file in
    unwind_protect
      (fun () ->
        let res = f chan in
        close_in chan;
        res)
      (fun _e ->
        (* TODO? use close_in_noerr? *)
        close_in chan)

  (* Directories *)

  (** [dir_contents] returns the paths of all regular files that are
 * contained in [dir]. Each file is a path starting with [dir].
  *)
  let dir_contents dir =
    let rec loop result = function
      | f :: fs -> (
          match f with
          | f when not (USys.file_exists f) ->
              Log.warn (fun m -> m "%s does not exist anymore" f);
              loop result fs
          | f when USys.is_directory f ->
              USys.readdir f |> Array.to_list
              |> List_.map (Filename.concat f)
              |> List.append fs |> loop result
          | f -> loop (f :: result) fs)
      | [] -> result
    in
    loop [] [ dir ]

  let files_of_dirs_or_files_no_vcs_nofilter xs =
    xs
    |> List_.map (fun x ->
           if USys.is_directory x then
             let files = dir_contents x in
             List.filter (fun x -> not (Re.execp vcs_re x)) files
           else [ x ])
    |> List_.flatten
end

(*****************************************************************************)
(* Using Fpath.t *)
(*****************************************************************************)

let file_kind_to_yojson (kind : Unix.file_kind) =
  let kind_str =
    match kind with
    | S_REG -> "S_REG"
    | S_DIR -> "S_DIR"
    | S_CHR -> "S_CHR"
    | S_BLK -> "S_BLK"
    | S_LNK -> "S_LNK"
    | S_FIFO -> "S_FIFO"
    | S_SOCK -> "S_SOCK"
  in
  `String kind_str

let file_kind_of_yojson (yojson : Yojson.Safe.t) =
  match yojson with
  | `String "S_REG" -> Ok Unix.S_REG
  | `String "S_DIR" -> Ok Unix.S_DIR
  | `String "S_CHR" -> Ok Unix.S_CHR
  | `String "S_BLK" -> Ok Unix.S_BLK
  | `String "S_LNK" -> Ok Unix.S_LNK
  | `String "S_FIFO" -> Ok Unix.S_FIFO
  | `String "S_SOCK" -> Ok Unix.S_SOCK
  | json ->
      Error
        (Printf.sprintf
           "Could not convert to Unix.file_kind expected `String, received %s"
           Yojson.Safe.(to_string json))

let files_of_dirs_or_files_no_vcs_nofilter xs =
  xs |> Fpath_.to_strings |> Legacy.files_of_dirs_or_files_no_vcs_nofilter
  |> Fpath_.of_strings

let cat path = Legacy.cat !!path
let write_file ~file data = Legacy.write_file ~file:!!file data
let read_file ?max_len path = Legacy.read_file ?max_len !!path

let with_open_for_reading (path : Fpath.t) (f : in_channel -> 'a) : 'a =
  Legacy.with_open_for_reading !!path f

(* The lines of [contents] as [cat] reads them, after an empty line 0: each
   line without its '\n' and '\r', and no line after a final newline *)
let lines_of_contents (contents : string) : string array =
  let lines =
    match List.rev (String.split_on_char '\n' contents) with
    | "" :: rest -> List.rev rest
    | rev_lines -> List.rev rev_lines
  in
  "" :: List_.map String_.trim_cr lines |> Array.of_list

let cat_array (file : Fpath.t) : string array = "" :: cat file |> Array.of_list

let with_open_out path func = Legacy.with_open_outfile !!path func
let with_open_in path func = Legacy.with_open_infile !!path func

let filesize file =
  (UUnix.stat !!file).st_size

let filemtime file =
  (UUnix.stat !!file).st_mtime

let is_dir ~follow_symlinks path =
  let stat = if follow_symlinks then UUnix.stat else UUnix.lstat in
  match (stat !!path).st_kind with
  | S_DIR -> true
  | _ -> false
  | exception UUnix.Unix_error _ -> false

let is_reg ~follow_symlinks path =
  let stat = if follow_symlinks then UUnix.stat else UUnix.lstat in
  match (stat !!path).st_kind with
  | S_REG -> true
  | _ -> false
  | exception UUnix.Unix_error _ -> false

let is_dir_or_reg ~follow_symlinks path =
  let stat = if follow_symlinks then UUnix.stat else UUnix.lstat in
  match (stat !!path).st_kind with
  | S_DIR
  | S_REG ->
      true
  | _ -> false
  | exception UUnix.Unix_error _ -> false

let is_lnk path =
  match (UUnix.lstat !!path).st_kind with
  | S_LNK -> true
  | _ -> false
  | exception UUnix.Unix_error _ -> false

let is_lnk_or_reg path =
  match (UUnix.lstat !!path).st_kind with
  | S_LNK
  | S_REG ->
      true
  | _ -> false
  | exception UUnix.Unix_error _ -> false

type reg = { links : int; dev : int; ino : int }
type entry = Absent | Unreadable | Link | Dir | Reg of reg | Special

let entry (path : Fpath.t) : entry =
  match UUnix.lstat !!path with
  | { st_kind = S_LNK; _ } -> Link
  | { st_kind = S_DIR; _ } -> Dir
  | { st_kind = S_REG; st_nlink; st_dev; st_ino; _ } ->
      Reg { links = st_nlink; dev = st_dev; ino = st_ino }
  | _ -> Special
  | exception UUnix.Unix_error ((ENOENT | ENOTDIR), _, _) -> Absent
  | exception UUnix.Unix_error _ -> Unreadable

(* Unix.openfile has no flag against following a symbolic link, so the open
   descriptor is checked to be the file of [expected], by device and inode,
   with one directory entry, before the file is truncated. An entry that is
   not there is created with O_EXCL. *)
let write_single_entry ~(file : Fpath.t) ~(expected : entry) (data : string) :
    bool =
  let write (fd : UUnix.file_descr) : unit =
    UUnix.ftruncate fd 0;
    let (_written : int) =
      UUnix.write_substring fd data 0 (String.length data)
    in
    ()
  in
  match expected with
  | Absent ->
      let fd =
        UUnix.openfile !!file [ O_WRONLY; O_CREAT; O_EXCL; O_CLOEXEC ] 0o666
      in
      Common.protect
        ~finally:(fun () -> UUnix.close fd)
        (fun () ->
          write fd;
          true)
  | Reg { links = 1; dev; ino } ->
      let fd = UUnix.openfile !!file [ O_WRONLY; O_CLOEXEC ] 0 in
      Common.protect
        ~finally:(fun () -> UUnix.close fd)
        (fun () ->
          match UUnix.fstat fd with
          | { st_kind = S_REG; st_nlink = 1; st_dev; st_ino; _ }
            when Int.equal st_dev dev && Int.equal st_ino ino ->
              write fd;
              true
          | _ -> false)
  | Reg _
  | Unreadable
  | Link
  | Dir
  | Special ->
      false

let refused_output_entry (e : entry) : bool =
  match e with
  | Link -> true
  | Reg { links; _ } -> links > 1
  | Absent
  | Unreadable
  | Dir
  | Special ->
      false

let write_output_file ~(file : Fpath.t) (data : string) : bool =
  match entry file with
  | Special
  | Dir
  | Unreadable ->
      write_file ~file data;
      true
  | expected when refused_output_entry expected -> false
  | expected -> write_single_entry ~file ~expected data

(* This function isn't very useful but we offer it for completeness. *)
let is_dir_or_lnk path =
  match (UUnix.lstat !!path).st_kind with
  | S_LNK
  | S_DIR ->
      true
  | _ -> false
  | exception UUnix.Unix_error _ -> false

let is_dir_or_lnk_or_reg path =
  match (UUnix.lstat !!path).st_kind with
  | S_DIR
  | S_LNK
  | S_REG ->
      true
  | _ -> false
  | exception UUnix.Unix_error _ -> false

let is_executable file =
  let stat = UUnix.stat !!file in
  let perms = stat.st_perm in
  stat.st_kind =*= Unix.S_REG && perms land 0o011 <> 0

let rec make_directories dir =
  (* Fpath.parent and Fpath.split_base leave a trailing empty segment on
   * their result; it is dropped so that mkdir is given the directory name
   * itself, as a name written with a trailing separator is not reported the
   * same way by every operating system *)
  let dir = Fpath.rem_empty_seg dir in
  try UUnix.mkdir !!dir 0o755 with
  (* The directory already exists *)
  | UUnix.Unix_error ((EEXIST | EISDIR), _, _)
    when is_dir ~follow_symlinks:false dir ->
      ()
  (* parent doesn't exist *)
  | UUnix.Unix_error (ENOENT, _, _) ->
      (* the last segment is dropped: Fpath.parent of "a/.." is "a/../../",
         which never reaches "a" *)
      let parent, _ = Fpath.split_base dir in
      make_directories parent;
      make_directories dir

let find_first_match_with_whole_line path ?split:(chr = '\n') =
  Bos.OS.File.with_ic path @@ fun ic term ->
  let len = in_channel_length ic in
  let res = Bytes.create len in
  really_input ic res 0 len;
  let lines = Bytes.split_on_char chr res in
  let lines = List_.map Bytes.unsafe_to_string lines in
  lines |> List.find_opt (fun str -> String_.contains ~term str)

let find_first_match_with_whole_line path ?split term =
  find_first_match_with_whole_line path ?split term
  |> Result.to_option |> Option.join

(* Note that the returned lines do not contain \n. *)
let lines_of_array_exn ((start_line, end_line) : int * int) (file : Fpath.t)
    (arr : string array) : string list =
  (* Clamp the end line to the last index: a match's end position can point
     past the file's last line when the parser inserts a synthetic token at
     EOF (e.g. a '}' closing a truncated block), and we must not read past
     the array. The [try/with] below still guards any other bad index. *)
  let end_line = min end_line (Array.length arr - 1) in
  (* This is the case of the empty file, whose only entry is the padding at
     index 0, and of a range that starts past the last line. *)
  if start_line > end_line then []
  else
    List_.enum start_line end_line
    |> List_.map (fun i ->
           try arr.(i) with
           | Invalid_argument s ->
               let exn =
                 Common.ErrorOnFile
                   (spf "lines_of_file(): %s on index %d" s i, file)
               in
               Exception.catch_and_reraise exn)

let map_with_file (read : Fpath.t -> 'c) (path_of : 'a -> Fpath.t)
    (f : 'c -> 'a -> 'b) (xs : 'a list) : 'b list =
  (* each element with its position and the number of its group, the
     groups numbered in the order of the first element of each *)
  let (_ : int Fpath.Map.t * int), rev_numbered =
    xs
    |> List.mapi (fun (i : int) (x : 'a) -> (i, x))
    |> List.fold_left
         (fun (((groups : int Fpath.Map.t), (count : int)),
               (rev_numbered : (int * Fpath.t * int * 'a) list))
              ((i, x) : int * 'a) ->
           let path = path_of x in
           match Fpath.Map.find_opt path groups with
           | Some (group : int) ->
               ((groups, count), (group, path, i, x) :: rev_numbered)
           | None ->
               ( (Fpath.Map.add path count groups, count + 1),
                 (count, path, i, x) :: rev_numbered ))
         ((Fpath.Map.empty, 0), [])
  in
  let (_ : (int * 'c) option), rev_ys =
    List.rev rev_numbered
    |> List.stable_sort
         (fun ((g, _, _, _) : int * Fpath.t * int * 'a)
              ((h, _, _, _) : int * Fpath.t * int * 'a) -> Int.compare g h)
    |> List.fold_left
         (fun ((current : (int * 'c) option), (rev_ys : (int * 'b) list))
              ((group, path, i, x) : int * Fpath.t * int * 'a) ->
           let file =
             match current with
             | Some (current_group, file) when Int.equal current_group group ->
                 file
             | Some _
             | None ->
                 read path
           in
           (Some (group, file), (i, f file x) :: rev_ys))
         (None, [])
  in
  rev_ys
  |> List.stable_sort (fun ((i, _) : int * 'b) ((j, _) : int * 'b) ->
         Int.compare i j)
  |> List_.map snd

let map_with_file_lines (path_of : 'a -> Fpath.t)
    (f : string array Lazy.t -> 'a -> 'b) (xs : 'a list) : 'b list =
  map_with_file (fun (path : Fpath.t) -> lazy (cat_array path)) path_of f xs
