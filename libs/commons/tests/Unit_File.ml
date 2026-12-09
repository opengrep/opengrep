let t = Testo.create

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* Unit tests for our UFile, and UTmp modules. *)

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

let with_string str f =
  UTmp.with_temp_file ~contents:str (fun fpath ->
      (* note that this uses open_in_bin internally *)
      UFile.with_open_in fpath (fun chan -> f chan))

(*****************************************************************************)
(* The tests *)
(*****************************************************************************)

let with_test_files f =
  let open Testutil_files in
  with_tempfiles ~chdir:true ~verbose:true
    [
      dir "dir" [];
      file "reg";
      symlink "broken-symlink" "missing";
      symlink "reg-link" "reg";
      symlink "reg-link2" "reg-link";
      symlink "dir-link" "dir";
    ]
    f

let test_is_dir () =
  with_test_files (fun _cwd ->
      Alcotest.(check bool)
        "" true
        (UFile.is_dir ~follow_symlinks:true (Fpath.v "dir"));
      Alcotest.(check bool)
        "" true
        (UFile.is_dir ~follow_symlinks:false (Fpath.v "dir"));
      Alcotest.(check bool)
        "" true
        (UFile.is_dir ~follow_symlinks:true (Fpath.v "dir-link"));
      Alcotest.(check bool)
        "" false
        (UFile.is_dir ~follow_symlinks:false (Fpath.v "dir-link"));
      Alcotest.(check bool)
        "" false
        (UFile.is_dir ~follow_symlinks:true (Fpath.v "reg"));
      Alcotest.(check bool)
        "" false
        (UFile.is_dir ~follow_symlinks:false (Fpath.v "reg"));
      Alcotest.(check bool)
        "" false
        (UFile.is_dir ~follow_symlinks:true (Fpath.v "broken-symlink"));
      Alcotest.(check bool)
        "" false
        (UFile.is_dir ~follow_symlinks:false (Fpath.v "broken-symlink"));
      Alcotest.(check bool)
        "" false
        (UFile.is_dir ~follow_symlinks:true (Fpath.v "missing"));
      Alcotest.(check bool)
        "" false
        (UFile.is_dir ~follow_symlinks:false (Fpath.v "missing")))

let test_is_reg () =
  with_test_files (fun _cwd ->
      Alcotest.(check bool)
        "" false
        (UFile.is_reg ~follow_symlinks:true (Fpath.v "dir"));
      Alcotest.(check bool)
        "" false
        (UFile.is_reg ~follow_symlinks:false (Fpath.v "dir"));
      Alcotest.(check bool)
        "" true
        (UFile.is_reg ~follow_symlinks:true (Fpath.v "reg"));
      Alcotest.(check bool)
        "" true
        (UFile.is_reg ~follow_symlinks:false (Fpath.v "reg"));
      Alcotest.(check bool)
        "" true
        (UFile.is_reg ~follow_symlinks:true (Fpath.v "reg-link"));
      Alcotest.(check bool)
        "" false
        (UFile.is_reg ~follow_symlinks:false (Fpath.v "reg-link"));
      Alcotest.(check bool)
        "" true
        (UFile.is_reg ~follow_symlinks:true (Fpath.v "reg-link2"));
      Alcotest.(check bool)
        "" false
        (UFile.is_reg ~follow_symlinks:false (Fpath.v "reg-link2"));
      Alcotest.(check bool)
        "" false
        (UFile.is_reg ~follow_symlinks:true (Fpath.v "broken-symlink"));
      Alcotest.(check bool)
        "" false
        (UFile.is_reg ~follow_symlinks:false (Fpath.v "broken-symlink"));
      Alcotest.(check bool)
        "" false
        (UFile.is_reg ~follow_symlinks:true (Fpath.v "missing"));
      Alcotest.(check bool)
        "" false
        (UFile.is_reg ~follow_symlinks:false (Fpath.v "missing")))

let test_is_dir_or_reg () =
  with_test_files (fun _cwd ->
      Alcotest.(check bool)
        "" true
        (UFile.is_dir_or_reg ~follow_symlinks:true (Fpath.v "dir"));
      Alcotest.(check bool)
        "" true
        (UFile.is_dir_or_reg ~follow_symlinks:false (Fpath.v "dir"));
      Alcotest.(check bool)
        "" true
        (UFile.is_dir ~follow_symlinks:true (Fpath.v "dir-link"));
      Alcotest.(check bool)
        "" false
        (UFile.is_dir ~follow_symlinks:false (Fpath.v "dir-link"));
      Alcotest.(check bool)
        "" true
        (UFile.is_dir_or_reg ~follow_symlinks:true (Fpath.v "reg"));
      Alcotest.(check bool)
        "" true
        (UFile.is_dir_or_reg ~follow_symlinks:false (Fpath.v "reg"));
      Alcotest.(check bool)
        "" true
        (UFile.is_dir_or_reg ~follow_symlinks:true (Fpath.v "reg-link"));
      Alcotest.(check bool)
        "" false
        (UFile.is_dir_or_reg ~follow_symlinks:false (Fpath.v "reg-link"));
      Alcotest.(check bool)
        "" true
        (UFile.is_dir_or_reg ~follow_symlinks:true (Fpath.v "reg-link2"));
      Alcotest.(check bool)
        "" false
        (UFile.is_dir_or_reg ~follow_symlinks:false (Fpath.v "reg-link2"));
      Alcotest.(check bool)
        "" false
        (UFile.is_dir_or_reg ~follow_symlinks:true (Fpath.v "broken-symlink"));
      Alcotest.(check bool)
        "" false
        (UFile.is_dir_or_reg ~follow_symlinks:false (Fpath.v "broken-symlink"));
      Alcotest.(check bool)
        "" false
        (UFile.is_dir_or_reg ~follow_symlinks:true (Fpath.v "missing"));
      Alcotest.(check bool)
        "" false
        (UFile.is_dir_or_reg ~follow_symlinks:false (Fpath.v "missing")))

let test_is_lnk () =
  with_test_files (fun _cwd ->
      Alcotest.(check bool) "" false (UFile.is_lnk (Fpath.v "dir"));
      Alcotest.(check bool) "" false (UFile.is_lnk (Fpath.v "reg"));
      Alcotest.(check bool) "" true (UFile.is_lnk (Fpath.v "dir-link"));
      Alcotest.(check bool) "" true (UFile.is_lnk (Fpath.v "reg-link"));
      Alcotest.(check bool) "" true (UFile.is_lnk (Fpath.v "reg-link2"));
      Alcotest.(check bool) "" true (UFile.is_lnk (Fpath.v "broken-symlink"));
      Alcotest.(check bool) "" false (UFile.is_lnk (Fpath.v "missing")))

let test_is_dir_or_lnk () =
  with_test_files (fun _cwd ->
      Alcotest.(check bool) "" true (UFile.is_dir_or_lnk (Fpath.v "dir"));
      Alcotest.(check bool) "" false (UFile.is_dir_or_lnk (Fpath.v "reg"));
      Alcotest.(check bool) "" true (UFile.is_dir_or_lnk (Fpath.v "dir-link"));
      Alcotest.(check bool) "" true (UFile.is_dir_or_lnk (Fpath.v "reg-link"));
      Alcotest.(check bool) "" true (UFile.is_dir_or_lnk (Fpath.v "reg-link2"));
      Alcotest.(check bool)
        "" true
        (UFile.is_dir_or_lnk (Fpath.v "broken-symlink"));
      Alcotest.(check bool) "" false (UFile.is_dir_or_lnk (Fpath.v "missing")))

let test_is_lnk_or_reg () =
  with_test_files (fun _cwd ->
      Alcotest.(check bool) "" false (UFile.is_lnk_or_reg (Fpath.v "dir"));
      Alcotest.(check bool) "" true (UFile.is_lnk_or_reg (Fpath.v "reg"));
      Alcotest.(check bool) "" true (UFile.is_lnk_or_reg (Fpath.v "dir-link"));
      Alcotest.(check bool) "" true (UFile.is_lnk_or_reg (Fpath.v "reg-link"));
      Alcotest.(check bool) "" true (UFile.is_lnk_or_reg (Fpath.v "reg-link2"));
      Alcotest.(check bool)
        "" true
        (UFile.is_lnk_or_reg (Fpath.v "broken-symlink"));
      Alcotest.(check bool) "" false (UFile.is_lnk_or_reg (Fpath.v "missing")))

let test_is_dir_or_lnk_or_reg () =
  with_test_files (fun _cwd ->
      Alcotest.(check bool) "" true (UFile.is_dir_or_lnk_or_reg (Fpath.v "dir"));
      Alcotest.(check bool) "" true (UFile.is_dir_or_lnk_or_reg (Fpath.v "reg"));
      Alcotest.(check bool)
        "" true
        (UFile.is_dir_or_lnk_or_reg (Fpath.v "dir-link"));
      Alcotest.(check bool)
        "" true
        (UFile.is_dir_or_lnk_or_reg (Fpath.v "reg-link"));
      Alcotest.(check bool)
        "" true
        (UFile.is_dir_or_lnk_or_reg (Fpath.v "reg-link2"));
      Alcotest.(check bool)
        "" true
        (UFile.is_dir_or_lnk_or_reg (Fpath.v "broken-symlink"));
      Alcotest.(check bool)
        "" false
        (UFile.is_dir_or_lnk_or_reg (Fpath.v "missing")))

(* A tree written with entries the process is not allowed to read comes back
   with the constructors that say so, rather than raising. *)
let test_read_unreadable () =
  let open Testutil_files in
  with_tempfiles ~chdir:true
    [
      File ("readable", "hello");
      Unreadable ("secret", "hidden");
      Unreadable_dir ("closed", [ File ("inside", "hidden") ]);
    ]
    (fun (cwd : Fpath.t) ->
      Alcotest.(check bool)
        "the tree is read back" true
        (match sort (read cwd) with
        | [
         Unreadable_dir ("closed", []);
         File ("readable", "hello");
         Unreadable ("secret", "");
        ] ->
            true
        | _ -> false))

(* A directory is not created where a regular file already stands: the
   attempt fails with EEXIST, including when the path comes from
   Fpath.parent and so carries a trailing empty segment. *)
let test_make_directories_over_a_file () =
  let open Testutil_files in
  with_tempfiles ~chdir:true [ file "a.txt" ] (fun (cwd : Fpath.t) ->
      Alcotest.(check bool)
        "the file is not turned into a directory" true
        (match
           UFile.make_directories (Fpath.parent Fpath.(cwd / "a.txt" / "b"))
         with
        | () -> false
        | exception Unix.Unix_error (Unix.EEXIST, _, _) -> true))

(* The reads of the mapping functions: [read] returns the path as a string
   and records it, so that a test sees which files are read, how many times
   and in which order. *)
let with_counted_reads (f : (Fpath.t -> string) -> 'a) : 'a * string list =
  let reads = ref [] in
  let read (path : Fpath.t) : string =
    reads := Fpath.to_string path :: !reads;
    Fpath.to_string path
  in
  let result = f read in
  (result, List.rev !reads)

(* elements carry their file and their position in the input *)
let interleaved : (Fpath.t * int) list =
  [ (Fpath.v "b", 1); (Fpath.v "a", 2); (Fpath.v "b", 3); (Fpath.v "c", 4);
    (Fpath.v "a", 5) ]

let file_of_element ((path, _) : Fpath.t * int) : Fpath.t = path

(* Each file is read once, the groups are taken in the order of their first
   element, and the results come in the order of the input. *)
let test_map_with_file () =
  let applied = ref [] in
  let results, reads =
    with_counted_reads (fun (read : Fpath.t -> string) ->
        interleaved
        |> UFile.map_with_file read file_of_element
             (fun (file : string) ((_, i) : Fpath.t * int) ->
               applied := i :: !applied;
               (i, file)))
  in
  Alcotest.(check (list (pair int string)))
    "results in input order"
    [ (1, "b"); (2, "a"); (3, "b"); (4, "c"); (5, "a") ]
    results;
  Alcotest.(check (list string)) "one read per file" [ "b"; "a"; "c" ] reads;
  Alcotest.(check (list int))
    "groups in first-appearance order" [ 1; 3; 2; 5; 4 ] (List.rev !applied)

(* What File_snippets.collect does, in order: a read of a file, or a cut of
   a range out of a file. *)
type snippet_event = Read of string | Cut of string * (int * int)

let string_of_snippet_event (event : snippet_event) : string =
  match event with
  | Read path -> "read " ^ path
  | Cut (path, (start, end_)) -> Printf.sprintf "cut %s %d-%d" path start end_

let string_of_lookup (lookup : string File_snippets.lookup) : string =
  match lookup with
  | File_snippets.Snippet (snippet : string) -> "snippet " ^ snippet
  | File_snippets.Range_not_in_file -> "range not in file"
  | File_snippets.Unreadable (error : Exception.t) ->
      "unreadable: " ^ Printexc.to_string (Exception.get_exn error)

(* The requests of a step whose traces interleave files: [read] and [cut]
   record what they do, the snippet of a range is the path and the range,
   [read] fails on the files of [unreadable], and [cut] finds the ranges of
   [not_in_file] not in the file. *)
let collect_snippets ?(unreadable : string list = [])
    ?(not_in_file : (int * int) list = [])
    (requests : File_snippets.request list) :
    string File_snippets.t * snippet_event list =
  let events = ref [] in
  let read (path : Fpath.t) (_ : (int * int) list) : string =
    events := Read (Fpath.to_string path) :: !events;
    if List.exists (String.equal (Fpath.to_string path)) unreadable then
      raise (Sys_error (Fpath.to_string path ^ ": unreadable"))
    else Fpath.to_string path
  in
  let cut (_ : Fpath.t) (file : string) ((start, end_) : int * int) :
      string option =
    events := Cut (file, (start, end_)) :: !events;
    if
      List.exists
        (fun ((s, e) : int * int) -> Int.equal s start && Int.equal e end_)
        not_in_file
    then None
    else Some (Printf.sprintf "%s %d-%d" file start end_)
  in
  let snippets = File_snippets.collect ~read ~cut requests in
  (snippets, List.rev !events)

let interleaved_requests : File_snippets.request list =
  [ ("a", (1, 2)); ("x", (5, 6)); ("y", (1, 1)); ("x", (7, 9)); ("b", (3, 3));
    ("x", (5, 6)); ("a", (4, 4)); ("y", (2, 2)) ]
  |> List_.map (fun ((path, range) : string * (int * int)) ->
         (Fpath.v path, range))

(* Each file is read once, in the order of its first request, and all its
   ranges are cut out of it before the next file is read: no file is held
   when another one is read. *)
let test_snippets_one_read_per_file () =
  let snippets, events = collect_snippets interleaved_requests in
  Alcotest.(check (list string))
    "reads and cuts"
    [ "read a"; "cut a 1-2"; "cut a 4-4"; "read x"; "cut x 5-6"; "cut x 7-9";
      "read y"; "cut y 1-1"; "cut y 2-2"; "read b"; "cut b 3-3" ]
    (List_.map string_of_snippet_event events);
  interleaved_requests
  |> List.iter (fun ((path, (start, end_)) : File_snippets.request) ->
         Alcotest.(check string)
           "the snippet of the request"
           (Printf.sprintf "snippet %s %d-%d" (Fpath.to_string path) start end_)
           (string_of_lookup (File_snippets.find snippets path (start, end_))))

(* A failed read gives the failure for each range of the file, a range
   that the cut does not find in the file gives "range not in file", and
   the other files are still read. *)
let test_snippets_errors () =
  let snippets, events =
    collect_snippets ~unreadable:[ "x" ] ~not_in_file:[ (4, 4) ]
      interleaved_requests
  in
  Alcotest.(check (list string))
    "reads"
    [ "read a"; "read x"; "read y"; "read b" ]
    (events
    |> List.filter_map (fun (event : snippet_event) ->
           match event with
           | Read path -> Some ("read " ^ path)
           | Cut _ -> None));
  let lookup (path : string) (range : int * int) : string =
    string_of_lookup (File_snippets.find snippets (Fpath.v path) range)
  in
  Alcotest.(check string)
    "a readable range" "snippet a 1-2" (lookup "a" (1, 2));
  Alcotest.(check string)
    "the failed read" "unreadable: Sys_error(\"x: unreadable\")"
    (lookup "x" (7, 9));
  Alcotest.(check string)
    "a range not in the file" "range not in file" (lookup "a" (4, 4))

exception Interrupted

(* An exception that is not a failure to read a file, here raised by the
   read of x (an exception of the test, or Invalid_argument), or by the cut
   of a range of a, propagates out of collect at once, and no later file is
   read. *)
let test_snippets_other_exceptions () =
  let reads_until_raised ~(read_raises : string) ~(raised : exn)
      ~(cut_raises : string) : string list =
    let reads = ref [] in
    let read (path : Fpath.t) (_ : (int * int) list) : string =
      reads := Fpath.to_string path :: !reads;
      if String.equal (Fpath.to_string path) read_raises then raise raised
      else Fpath.to_string path
    in
    let cut (_ : Fpath.t) (file : string) (_ : int * int) : string option =
      if String.equal file cut_raises then raise Not_found else Some file
    in
    (match File_snippets.collect ~read ~cut interleaved_requests with
    | (_ : string File_snippets.t) -> Alcotest.fail "nothing was raised"
    | exception (Interrupted | Invalid_argument _ | Not_found) -> ());
    List.rev !reads
  in
  Alcotest.(check (list string))
    "an exception of read" [ "a"; "x" ]
    (reads_until_raised ~read_raises:"x" ~raised:Interrupted ~cut_raises:"");
  Alcotest.(check (list string))
    "Invalid_argument from read" [ "a"; "x" ]
    (reads_until_raised ~read_raises:"x" ~raised:(Invalid_argument "read")
       ~cut_raises:"");
  Alcotest.(check (list string))
    "an exception of cut" [ "a" ]
    (reads_until_raised ~read_raises:"" ~raised:Interrupted ~cut_raises:"a")

let piece_contents : string list =
  [ ""; "\n"; "ab"; "ab\n"; "a\r\nbc\r\n"; "a\nb\n\nc"; "a\rb\n" ]

(* read_bytes reads the ranges within the file, which are those of
   String.sub on its contents, and no other range. *)
let test_read_bytes () =
  piece_contents
  |> List.iter (fun (contents : string) ->
         let length = String.length contents in
         let ranges =
           List.concat_map
             (fun (start : int) ->
               List_.map
                 (fun (end_ : int) -> (start, end_))
                 [ -1; 0; 1; 3; length; length + 1 ])
             [ -1; 0; 1; 2; length; length + 1 ]
         in
         UTmp.with_temp_file ~contents (fun (path : Fpath.t) ->
             let pieces = File_snippets.read_bytes path ranges in
             ranges
             |> List.iter (fun ((start, end_) : int * int) ->
                    let expected =
                      match String.sub contents start (end_ - start) with
                      | (piece : string) -> Some piece
                      | exception Invalid_argument _ -> None
                    in
                    Alcotest.(check (option string))
                      (Printf.sprintf "%S %d-%d" contents start end_)
                      expected
                      (File_snippets.bytes_of pieces (start, end_)))))

(* read_lines reads the lines of a range that input_line returns, which are
   those of the contents split at each '\n', and no other range. *)
let test_read_lines () =
  piece_contents
  |> List.iter (fun (contents : string) ->
         let split = String.split_on_char '\n' contents |> Array.of_list in
         let ranges =
           List.concat_map
             (fun (start : int) ->
               List_.map
                 (fun (end_ : int) -> (start, end_))
                 [ -2; -1; 0; 1; 2; 3; 4; 5; 6 ])
             [ -1; 0; 1; 2; 3; 4; 5; 6 ]
         in
         let check (path : Fpath.t) (opening : File_snippets.opening) : unit =
           let pieces = File_snippets.read_lines ~opening path ranges in
           let cat_lines = UFile.cat_array path in
           ranges
           |> List.iter (fun ((start, end_) : int * int) ->
                  let name = Printf.sprintf "%S %d-%d" contents start end_ in
                  let expected =
                    match
                      Array.sub split (start - 1) (end_ - start + 1)
                    with
                    | (lines : string array) -> Some (Array.to_list lines)
                    | exception Invalid_argument _ -> None
                  in
                  Alcotest.(check (option (list string)))
                    name expected
                    (File_snippets.lines_of pieces (start, end_));
                  (* the lines of UFile.lines_of_array_exn from cat_array,
                     for a range that does not start before line 0 *)
                  if start >= 0 then
                    Alcotest.(check (option (list string)))
                      ("clamped " ^ name)
                      (Some
                         (UFile.lines_of_array_exn (start, end_) path
                            cat_lines))
                      (File_snippets.clamped_lines_of pieces (start, end_)
                      |> Option.map (List_.map String_.trim_cr)))
         in
         UTmp.with_temp_file ~contents (fun (path : Fpath.t) ->
             List.iter (check path)
               [ File_snippets.As_read_file; File_snippets.As_cat ]))

(* [read] of a FIFO to which a process writes [contents]. [read] must
   read the pipe to its end, so that the writer exits; the test fails when
   the writer does not exit with status 0. *)
let read_from_a_pipe (contents : string) (read : Fpath.t -> 'a) : 'a =
  UTmp.with_temp_file (fun (path : Fpath.t) ->
      Sys.remove (Fpath.to_string path);
      Unix.mkfifo (Fpath.to_string path) 0o600;
      let writer =
        Unix.open_process_out
          (Printf.sprintf "printf %%s %s > %s" (Filename.quote contents)
             (Filename.quote (Fpath.to_string path)))
      in
      let result =
        match read path with
        | (result : 'a) -> result
        | exception exn ->
            let error = Exception.catch exn in
            ignore (Unix.close_process_out writer);
            Exception.reraise error
      in
      (match Unix.close_process_out writer with
      | Unix.WEXITED 0 -> ()
      | Unix.WEXITED (_ : int)
      | Unix.WSIGNALED (_ : int)
      | Unix.WSTOPPED (_ : int) ->
          Alcotest.fail "the process that writes to the pipe failed");
      result)

(* A file that is not a regular file is read whole: here a FIFO, whose
   reported length (0) is not that of its contents. *)
let test_read_bytes_of_a_pipe () =
  let pieces =
    read_from_a_pipe "abcdef" (fun (path : Fpath.t) ->
        File_snippets.read_bytes path [ (1, 3); (4, 6); (5, 9) ])
  in
  Alcotest.(check (list (option string)))
    "the ranges within the contents"
    [ Some "bc"; Some "ef"; None ]
    (List_.map (File_snippets.bytes_of pieces) [ (1, 3); (4, 6); (5, 9) ])

(* read_lines finds in a FIFO the lines it finds in a regular file
   with the same contents, with both openings. Whether a line ends with '\n'
   is decided from the position of the channel, which counts the bytes read
   on a file that cannot seek. *)
let test_read_lines_of_a_pipe () =
  piece_contents
  |> List.iter (fun (contents : string) ->
         (* the last range ends past the last line, so that the pipe is read
            to its end *)
         let ranges =
           List.concat_map
             (fun (start : int) ->
               List_.map
                 (fun (end_ : int) -> (start, end_))
                 [ 0; 1; 2; 3; 4; 5 ])
             [ 0; 1; 2; 3; 4; 5 ]
         in
         [ File_snippets.As_read_file; File_snippets.As_cat ]
         |> List.iter (fun (opening : File_snippets.opening) ->
                let read (path : Fpath.t) : File_snippets.pieces =
                  File_snippets.read_lines ~opening path ranges
                in
                let of_file = UTmp.with_temp_file ~contents read in
                let of_pipe = read_from_a_pipe contents read in
                ranges
                |> List.iter (fun ((start, end_) as range : int * int) ->
                       let name =
                         Printf.sprintf "%S %d-%d" contents start end_
                       in
                       Alcotest.(check (option (list string)))
                         name
                         (File_snippets.lines_of of_file range)
                         (File_snippets.lines_of of_pipe range);
                       Alcotest.(check (option (list string)))
                         ("clamped " ^ name)
                         (File_snippets.clamped_lines_of of_file range)
                         (File_snippets.clamped_lines_of of_pipe range))))

(* A file that cannot be read fails in read_lines as it fails in the
   function whose opening it uses, and in read_bytes as in read_file: a
   missing file, and a directory. *)
let test_read_failures () =
  let failure : 'a. (unit -> 'a) -> string =
   fun (type a) (f : unit -> a) ->
    match f () with
    | (_ : a) -> "no failure"
    | exception exn -> Printexc.to_string exn
  in
  let open Testutil_files in
  with_tempfiles ~chdir:true [ dir "dir" [] ] (fun (_cwd : Fpath.t) ->
      [ Fpath.v "missing.py"; Fpath.v "dir" ]
      |> List.iter (fun (path : Fpath.t) ->
             let read_file = failure (fun () -> UFile.read_file path) in
             Alcotest.(check string)
               "as cat" (failure (fun () -> UFile.cat path))
               (failure (fun () ->
                    File_snippets.read_lines ~opening:File_snippets.As_cat path
                      [ (1, 1) ]));
             Alcotest.(check string)
               "as read_file" read_file
               (failure (fun () ->
                    File_snippets.read_lines
                      ~opening:File_snippets.As_read_file path [ (1, 1) ]));
             Alcotest.(check string)
               "bytes as read_file" read_file
               (failure (fun () -> File_snippets.read_bytes path [ (0, 1) ]))))

(* The lines of a file are read once: after the first element of a file has
   forced them, the file is removed, and the next elements of the file still
   get them. *)
let test_map_with_file_lines () =
  let open Testutil_files in
  with_tempfiles ~chdir:true
    [ File ("a.py", "a1\na2\n"); File ("b.py", "b1\n") ]
    (fun (_cwd : Fpath.t) ->
      let results =
        [ (Fpath.v "a.py", 1); (Fpath.v "b.py", 1); (Fpath.v "a.py", 2) ]
        |> UFile.map_with_file_lines file_of_element
             (fun (lines : string array Lazy.t) ((path, i) : Fpath.t * int) ->
               let line = (Lazy.force lines).(i) in
               if Sys.file_exists (Fpath.to_string path) then
                 Sys.remove (Fpath.to_string path);
               line)
      in
      Alcotest.(check (list string))
        "the lines of each element's file" [ "a1"; "b1"; "a2" ] results)

(* lines_of_contents splits the contents as cat_array reads the lines *)
let test_lines_of_contents_is_cat_array () =
  [ ""; "\n"; "a"; "a\n"; "a\n\n"; "a\r\nb\r\n"; "a\rb"; "\r"; "a\r\r\n" ]
  |> List.iter (fun (contents : string) ->
         UTmp.with_temp_file ~contents (fun (path : Fpath.t) ->
             Alcotest.(check (array string))
               (String.escaped contents)
               (UFile.cat_array path)
               (UFile.lines_of_contents contents)))

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)

let tests =
  Testo.categorize "File"
    [
      t "map_with_file: one read per file, groups by first appearance"
        test_map_with_file;
      t "File_snippets: one read per file, one file at a time"
        test_snippets_one_read_per_file;
      t "File_snippets: errors raised by the lookup" test_snippets_errors;
      t "File_snippets: other exceptions raised at once"
        test_snippets_other_exceptions;
      t "File_snippets: read_bytes, the ranges within the file"
        test_read_bytes;
      t "File_snippets: read_lines, the lines input_line returns"
        test_read_lines;
      t "File_snippets: failures to read as UFile.cat and UFile.read_file"
        test_read_failures;
      t "File_snippets: read_bytes reads a file that is not regular whole"
        test_read_bytes_of_a_pipe;
      t "File_snippets: read_lines finds the lines of a pipe"
        test_read_lines_of_a_pipe;
      t "map_with_file_lines: one read per file" test_map_with_file_lines;
      t "lines_of_contents: the lines of cat_array"
        test_lines_of_contents_is_cat_array;
      t "input_line LF" (fun () ->
          with_string "foo\nbar\n" (fun chan ->
              let str1 = input_line chan in
              let str2 = input_line chan in
              Alcotest.(check (list string))
                __LOC__ [ "foo"; "bar" ] [ str1; str2 ]));
      t "input_line CRLF" (fun () ->
          with_string "foo\r\nbar\r\n" (fun chan ->
              let str1 = input_line chan in
              let str2 = input_line chan in
              (* when using open_in_bin, there is no translation so we
               * still get those \r
               *)
              Alcotest.(check (list string))
                __LOC__ [ "foo\r"; "bar\r" ] [ str1; str2 ]));
      (* this is used sometimes in Windows and it's ugly *)
      t "input_line CR" (fun () ->
          with_string "foo\rbar\r" (fun chan ->
              (* OCaml input_line does not recognize those a CR as a newline *)
              let str1 = input_line chan in
              Alcotest.(check (list string)) __LOC__ [ "foo\rbar\r" ] [ str1 ]));
      t "Common.input_text_line CRLF" (fun () ->
          with_string "foo\r\nbar\r\n" (fun chan ->
              (* Common.input_text_line will perform some translation
               * and remove \r regardless of how the file was opened
               * (via open_in_bin or open_in)
               *)
              let str1 = Common.input_text_line chan in
              let str2 = Common.input_text_line chan in
              Alcotest.(check (list string))
                __LOC__ [ "foo"; "bar" ] [ str1; str2 ]));
      t "is_dir" test_is_dir;
      t "is_reg" test_is_reg;
      t "is_dir_or_reg" test_is_dir_or_reg;
      t "is_lnk" test_is_lnk;
      t "is_dir_or_lnk" test_is_dir_or_lnk;
      t "is_lnk_or_reg" test_is_lnk_or_reg;
      t "is_dir_or_lnk_or_reg" test_is_dir_or_lnk_or_reg;
      t "make_directories on a parent that is a file"
        test_make_directories_over_a_file;
      t "read a tree with unreadable entries"
        ?skipped:
          (* nothing is unreadable to root *)
          (if Int.equal (Unix.geteuid ()) 0 then Some "root reads every file"
           else None)
        test_read_unreadable;
    ]
