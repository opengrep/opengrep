(* Opengrep authors
 *
 * Copyright (C) 2026 Opengrep authors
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

type request = Fpath.t * (int * int)

let compare_range ((start1, end1) : int * int) ((start2, end2) : int * int) :
    int =
  match Int.compare start1 start2 with
  | 0 -> Int.compare end1 end2
  | c -> c

module Request_map = Map.Make (struct
  type t = request

  let compare ((path1, range1) : t) ((path2, range2) : t) : int =
    match Fpath.compare path1 path2 with
    | 0 -> compare_range range1 range2
    | c -> c
end)

module Range_map = Map.Make (struct
  type t = int * int

  let compare = compare_range
end)

type 'snippet t = ('snippet, Exception.t) result Request_map.t

(* The files of [requests], in the order of their first request, each with
   its distinct ranges. *)
let ranges_by_file (requests : request list) : (Fpath.t * (int * int) list) list
    =
  let rev_paths, ranges =
    List.fold_left
      (fun ((rev_paths : Fpath.t list),
            (ranges : (int * int) list Fpath.Map.t))
           ((path, range) : request) ->
        match Fpath.Map.find path ranges with
        | Some (rev_ranges : (int * int) list) ->
            (rev_paths, Fpath.Map.add path (range :: rev_ranges) ranges)
        | None -> (path :: rev_paths, Fpath.Map.add path [ range ] ranges))
      ([], Fpath.Map.empty) requests
  in
  List.rev rev_paths
  |> List_.map (fun (path : Fpath.t) ->
         ( path,
           Fpath.Map.get path ranges
           |> List.sort_uniq compare_range ))

(* The failures of reading a file and of cutting a range out of it, as the
   reads of UFile.read_file and UFile.cat and String.sub, Array.sub and
   UFile.lines_of_array_exn raise them. Any other exception is raised at
   once. *)
let is_read_failure (exn : exn) : bool =
  match exn with
  | Sys_error _
  | UUnix.Unix_error _
  | Invalid_argument _
  | Common.ErrorOnFile _ ->
      true
  | _ -> false

let collect ~(read : Fpath.t -> (int * int) list -> 'file)
    ~(cut : Fpath.t -> 'file -> int * int -> 'snippet)
    (requests : request list) : 'snippet t =
  ranges_by_file requests
  |> List.fold_left
       (fun (snippets : 'snippet t)
            ((path, ranges) : Fpath.t * (int * int) list) ->
         let snippet_of : int * int -> ('snippet, Exception.t) result =
           match read path ranges with
           | file -> (
               fun (range : int * int) ->
                 match cut path file range with
                 | snippet -> Ok snippet
                 | exception exn when is_read_failure exn ->
                     Error (Exception.catch exn))
           | exception exn when is_read_failure exn ->
               let error = Exception.catch exn in
               fun (_ : int * int) -> Error error
         in
         List.fold_left
           (fun (snippets : 'snippet t) (range : int * int) ->
             Request_map.add (path, range) (snippet_of range) snippets)
           snippets ranges)
       Request_map.empty

let find (snippets : 'snippet t) (path : Fpath.t) ((start, end_) : int * int) :
    'snippet =
  match Request_map.find_opt (path, (start, end_)) snippets with
  | Some (Ok snippet) -> snippet
  | Some (Error error) -> Exception.reraise error
  | None ->
      failwith
        (Printf.sprintf "no snippet was collected for %s at %d-%d"
           (Fpath.to_string path) start end_)

(*****************************************************************************)
(* Reading only the requested pieces of a file *)
(*****************************************************************************)

module Int_map = Map.Make (Int)
module Int_set = Set.Make (Int)

type pieces = {
  bytes : string Range_map.t;
  (* the lines read, by their number, counted from 1 *)
  lines : string Int_map.t;
  contents : string Lazy.t;
}

let no_pieces (path : Fpath.t) : pieces =
  {
    bytes = Range_map.empty;
    lines = Int_map.empty;
    contents = lazy (UFile.read_file path);
  }

let read_bytes (path : Fpath.t) (ranges : (int * int) list) : pieces =
  UFile.with_open_for_reading path (fun (chan : in_channel) ->
      (* a file whose length is not known, such as a pipe, is read whole
         when a range is cut out of it *)
      match in_channel_length chan with
      | exception Sys_error _ -> no_pieces path
      | (length : int) ->
          let bytes =
            ranges
            |> List.fold_left
                 (fun (bytes : string Range_map.t)
                      ((start, end_) : int * int) ->
                   if 0 <= start && start <= end_ && end_ <= length then (
                     seek_in chan start;
                     (* the file can have become shorter since its length
                        was taken *)
                     match really_input_string chan (end_ - start) with
                     | (piece : string) ->
                         Range_map.add (start, end_) piece bytes
                     | exception End_of_file -> bytes)
                   else bytes)
                 Range_map.empty
          in
          { (no_pieces path) with bytes })

type opening = As_read_file | As_cat

let read_lines ~(opening : opening) (path : Fpath.t) (ranges : (int * int) list)
    : pieces =
  let wanted : (int * int) list =
    List.filter
      (fun ((start_line, end_line) : int * int) ->
        1 <= start_line && start_line <= end_line)
      ranges
  in
  let last_line =
    List.fold_left
      (fun (last : int) ((_, end_line) : int * int) -> Int.max last end_line)
      0 wanted
  in
  (* the numbers of the lines of the ranges *)
  let lines_of_ranges : Int_set.t =
    List.fold_left
      (fun (lines : Int_set.t) ((start_line, end_line) : int * int) ->
        List.fold_left
          (fun (lines : Int_set.t) (line : int) -> Int_set.add line lines)
          lines
          (List_.enum start_line end_line))
      Int_set.empty wanted
  in
  let with_open : Fpath.t -> (in_channel -> pieces) -> pieces =
    match opening with
    | As_read_file -> UFile.with_open_for_reading
    | As_cat -> UFile.with_open_in
  in
  with_open path (fun (chan : in_channel) ->
      let rec read (number : int) (lines : string Int_map.t) :
          string Int_map.t =
        if number > last_line then lines
        else
          match input_line chan with
          | exception End_of_file -> lines
          | (line : string) ->
              read (number + 1)
                (if Int_set.mem number lines_of_ranges then
                   Int_map.add number line lines
                 else lines)
      in
      { (no_pieces path) with lines = read 1 Int_map.empty })

let bytes_of (pieces : pieces) (range : int * int) : string option =
  Range_map.find_opt range pieces.bytes

let lines_of (pieces : pieces) ((start_line, end_line) : int * int) :
    string list option =
  if 1 <= start_line && start_line <= end_line then
    List_.enum start_line end_line
    |> List.fold_left
         (fun (acc : string list option) (number : int) ->
           match (acc, Int_map.find_opt number pieces.lines) with
           | Some (rev_lines : string list), Some (line : string) ->
               Some (line :: rev_lines)
           | _ -> None)
         (Some [])
    |> Option.map List.rev
  else None

let contents (pieces : pieces) : string Lazy.t = pieces.contents
