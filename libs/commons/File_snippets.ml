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

type 'snippet lookup =
  | Snippet of 'snippet
  | Range_not_in_file
  | Unreadable of Exception.t

type 'snippet t = 'snippet lookup Request_map.t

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
         (path, Fpath.Map.get path ranges |> List.sort_uniq compare_range))

let collect ~(read : Fpath.t -> (int * int) list -> 'file)
    ~(cut : Fpath.t -> 'file -> int * int -> 'snippet option)
    (requests : request list) : 'snippet t =
  ranges_by_file requests
  |> List.fold_left
       (fun (snippets : 'snippet t)
            ((path, ranges) : Fpath.t * (int * int) list) ->
         let lookup_of : int * int -> 'snippet lookup =
           match read path ranges with
           | file -> (
               fun (range : int * int) ->
                 match cut path file range with
                 | Some snippet -> Snippet snippet
                 | None -> Range_not_in_file)
           (* the failures of opening and reading a file, as the reads of
              UFile.read_file and UFile.cat raise them *)
           | exception ((Sys_error _ | UUnix.Unix_error _) as exn) ->
               let error = Exception.catch exn in
               fun (_ : int * int) -> Unreadable error
         in
         List.fold_left
           (fun (snippets : 'snippet t) (range : int * int) ->
             Request_map.add (path, range) (lookup_of range) snippets)
           snippets ranges)
       Request_map.empty

let find (snippets : 'snippet t) (path : Fpath.t) (range : int * int) :
    'snippet lookup =
  match Request_map.find_opt (path, range) snippets with
  | Some (lookup : 'snippet lookup) -> lookup
  | None -> raise Common.Impossible

(*****************************************************************************)
(* Reading only the requested pieces of a file *)
(*****************************************************************************)

module Int_map = Map.Make (Int)
module Int_set = Set.Make (Int)

(* The numbers from [first] to [last] included, none when [first] is after
   [last]. *)
let numbers (first : int) (last : int) : int list =
  if first > last then [] else List_.enum first last

type pieces = {
  bytes : string Range_map.t;
  (* the lines read, by their number, counted from 1 *)
  lines : string Int_map.t;
  (* when the end of the file was reached: its number of lines, as
     input_line returns them, and whether its last line ends with '\n' *)
  end_of_file : (int * bool) option;
}

let no_pieces : pieces =
  { bytes = Range_map.empty; lines = Int_map.empty; end_of_file = None }

(* The ranges of [ranges] that lie within [length] bytes. *)
let ranges_within (length : int) (ranges : (int * int) list) : (int * int) list
    =
  List.filter
    (fun ((start, end_) : int * int) ->
      0 <= start && start <= end_ && end_ <= length)
    ranges

let read_bytes (path : Fpath.t) (ranges : (int * int) list) : pieces =
  UFile.with_open_for_reading path (fun (chan : in_channel) ->
      let bytes =
        match UUnix.fstat (UUnix.descr_of_in_channel chan) with
        | { st_kind = S_REG; st_size; _ } ->
            ranges_within st_size ranges
            |> List.fold_left
                 (fun (bytes : string Range_map.t)
                      ((start, end_) : int * int) ->
                   seek_in chan start;
                   (* the file can have become shorter since its length
                      was taken *)
                   match really_input_string chan (end_ - start) with
                   | (piece : string) -> Range_map.add (start, end_) piece bytes
                   | exception End_of_file -> bytes)
                 Range_map.empty
        (* a file that is not a regular file can report a length that is
           not that of its contents, so it is read whole *)
        | { st_kind = S_DIR | S_CHR | S_BLK | S_LNK | S_FIFO | S_SOCK; _ } ->
            let contents = In_channel.input_all chan in
            ranges_within (String.length contents) ranges
            |> List.fold_left
                 (fun (bytes : string Range_map.t)
                      ((start, end_) : int * int) ->
                   Range_map.add (start, end_)
                     (String.sub contents start (end_ - start))
                     bytes)
                 Range_map.empty
      in
      { no_pieces with bytes })

type opening = As_read_file | As_cat

let read_lines ~(opening : opening) (path : Fpath.t) (ranges : (int * int) list)
    : pieces =
  (* the lines up to the last end line are read, so that whether a range is
     in the file is known *)
  let last_line =
    List.fold_left
      (fun (last : int) ((_, end_line) : int * int) -> Int.max last end_line)
      0 ranges
  in
  (* the numbers of the lines of the ranges *)
  let lines_of_ranges : Int_set.t =
    List.fold_left
      (fun (lines : Int_set.t) ((start_line, end_line) : int * int) ->
        List.fold_left
          (fun (lines : Int_set.t) (line : int) -> Int_set.add line lines)
          lines
          (numbers (Int.max start_line 1) end_line))
      Int_set.empty ranges
  in
  let with_open : Fpath.t -> (in_channel -> pieces) -> pieces =
    match opening with
    | As_read_file -> UFile.with_open_for_reading
    | As_cat -> UFile.with_open_in
  in
  with_open path (fun (chan : in_channel) ->
      (* [terminated] is whether line [number - 1] ends with '\n'; the
         empty file counts as a file whose last line ends with '\n', as
         its contents split at each '\n' are one empty line *)
      let rec read (number : int) (terminated : bool)
          (lines : string Int_map.t) : pieces =
        if number > last_line then { no_pieces with lines }
        else
          let start = pos_in chan in
          match input_line chan with
          | exception End_of_file ->
              {
                no_pieces with
                lines;
                end_of_file = Some (number - 1, terminated);
              }
          | (line : string) ->
              let terminated =
                pos_in chan - start > String.length line
              in
              read (number + 1) terminated
                (if Int_set.mem number lines_of_ranges then
                   Int_map.add number line lines
                 else lines)
      in
      read 1 true Int_map.empty)

let bytes_of (pieces : pieces) (range : int * int) : string option =
  Range_map.find_opt range pieces.bytes

(* The line [number] as it was read; a line that was not requested is not
   among the pieces. *)
let line_of (pieces : pieces) (number : int) : string option =
  Int_map.find_opt number pieces.lines

let lines_between (pieces : pieces) (first : int) (last : int) :
    string list option =
  numbers first last
  |> List.fold_left
       (fun (acc : string list option) (number : int) ->
         match (acc, line_of pieces number) with
         | Some (rev_lines : string list), Some (line : string) ->
             Some (line :: rev_lines)
         | _ -> None)
       (Some [])
  |> Option.map List.rev

let lines_of (pieces : pieces) ((start_line, end_line) : int * int) :
    string list option =
  (* the lines of the contents split at each '\n' are those that
     input_line returns, and an empty line after a final '\n' *)
  let split_lines : int option =
    Option.map
      (fun ((count, terminated) : int * bool) ->
        if terminated then count + 1 else count)
      pieces.end_of_file
  in
  let within =
    1 <= start_line && start_line - 1 <= end_line
    &&
    match split_lines with
    | Some (count : int) -> end_line <= count
    | None -> true
  in
  if not within then None
  else
    match pieces.end_of_file with
    | Some (count, true)
      when Int.equal end_line (count + 1) && start_line <= end_line ->
        Option.map
          (fun (lines : string list) -> lines @ [ "" ])
          (lines_between pieces start_line count)
    | Some _
    | None ->
        lines_between pieces start_line end_line

let clamped_lines_of (pieces : pieces) ((start_line, end_line) : int * int) :
    string list option =
  if start_line < 0 then None
  else
    let last =
      match pieces.end_of_file with
      | Some ((count : int), (_ : bool)) -> Int.min end_line count
      | None -> end_line
    in
    if start_line > last then Some []
    else if Int.equal start_line 0 then
      Option.map
        (fun (lines : string list) -> "" :: lines)
        (lines_between pieces 1 last)
    else lines_between pieces start_line last
