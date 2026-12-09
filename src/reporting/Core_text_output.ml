(* Yoann Padioleau
 *
 * Copyright (C) 2013 Facebook
 * Copyright (C) 2020-2024 Semgrep Inc.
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
module Out = Semgrep_output_v1_j

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* This file is mostly deprecated. You should use osemgrep text output instead
 * and stop using directly semgrep-core.
 *
 * it is unfortunately still useful to use the text output of semgrep-core,
 * even when combined with the -rules and -targets passed from pysemgrep,
 * to better see what is going on when debugging.
 *)

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

(* When we print in the OneLine format we want to normalize the matched
 * expression or code and so only print the tokens in the AST (and not
 * the extra whitespace, newlines or comments). It's not enough though
 * to just List.map str_of_info because some PHP expressions such as
 * '$x = print FOO' would then be transformed into $x=printFOO, hence
 * this function
 *)
let rec join_with_space_if_needed xs =
  match xs with
  | [] -> ""
  | [ x ] -> x
  | x :: y :: xs ->
      if x =~ ".*[a-zA-Z0-9_]$" && y =~ "^[a-zA-Z0-9_]" then
        x ^ " " ^ join_with_space_if_needed (y :: xs)
      else x ^ join_with_space_if_needed (y :: xs)

(*****************************************************************************)
(* Print_aux *)
(*****************************************************************************)

(* The output is a sequence of items, so that the lines of files that it
   prints can be collected before it is printed. *)
type item =
  (* a line printed as it is *)
  | Text of string
  (* the line [prefix], then the lines [range] of [file], each after
     [indent] *)
  | Lines of {
      prefix : string;
      indent : string;
      file : Fpath.t;
      range : int * int;
    }

let match_lines_items ?(str = "") ?(spaces = 0) (file : Fpath.t)
    (start_line : int) (end_line : int) : item list =
  let prefix = spf "%s:%d" !!file start_line in
  let prefix = if str = "" then prefix else prefix ^ " " ^ str in
  let spaces_string = String.init spaces (fun _ -> ' ') in
  (* todo? some context too ? *)
  [
    Lines
      {
        prefix = spaces_string ^ prefix;
        indent = spaces_string ^ " ";
        file;
        range = (start_line, end_line);
      };
  ]

let intermediate_vars_items ~(spaces : int) (steps : Out.match_dataflow_trace)
    : item list =
  let spaces_string = String.init spaces (fun _ -> ' ') in
  let text (str : string) : item = Text (spaces_string ^ str) in
  let rec loop_items (curr_file : Fpath.t option) :
      Out.match_dataflow_trace -> item list = function
    | [] -> []
    | (step : Out.match_dataflow_step) :: steps ->
        (if not (Option.equal Fpath.equal (Some step.location.path) curr_file)
         then [ text !!(step.location.path) ]
         else [])
        @ (text (spf "- %s @l.%d" step.content step.location.start.line)
          :: loop_items (Some step.location.path) steps)
  in
  loop_items None (Semgrep_output_utils.flat_dataflow_steps steps)

(* [leads_to_end] holds for the step under a call that leads to the source
   or to the sink *)
let rec taint_call_trace_items ~(spaces : int)
    ~(leads_to_end : Out.match_dataflow_step -> bool)
    (step : Out.match_dataflow_step) : item list =
  let loc = step.location in
  match step.kind with
  | Out.SourceInCall
  | Out.SinkInCall ->
      let call_trace, intermediate_vars =
        List.partition leads_to_end step.children
      in
      let spaces_string = String.init spaces (fun _ -> ' ') in
      (Text (spaces_string ^ "call to")
       :: match_lines_items ~spaces loc.path loc.start.line loc.end_.line)
      @ (if not (List_.null intermediate_vars) then
           Text (spf "%sthese intermediate values are tainted:" spaces_string)
           :: intermediate_vars_items ~spaces:(spaces + 2) intermediate_vars
         else [])
      @ (Text (spaces_string ^ "then")
        :: List.concat_map
             (taint_call_trace_items ~spaces:(spaces + 2) ~leads_to_end)
             call_trace)
  | Out.Source
  | Out.Through
  | Out.ThroughCall
  | Out.Parameter
  | Out.Return
  | Out.Sink ->
      match_lines_items ~spaces loc.path loc.start.line loc.end_.line

let taint_trace_items (taint_trace : Out.match_dataflow_trace) : item list =
  let to_source, rest =
    List.partition Semgrep_output_utils.leads_to_source taint_trace
  in
  let to_sink, intermediate_vars =
    List.partition Semgrep_output_utils.leads_to_sink rest
  in
  (Text "  * Taint may come from this source:"
   :: List.concat_map
        (taint_call_trace_items ~spaces:4
           ~leads_to_end:Semgrep_output_utils.leads_to_source)
        to_source)
  @ (if not (List_.null intermediate_vars) then
       Text "  * These intermediate values are tainted:"
       :: intermediate_vars_items ~spaces:4 intermediate_vars
     else [])
  @ (Text "  * This is how taint reaches the sink:"
    :: List.concat_map
         (taint_call_trace_items ~spaces:4
            ~leads_to_end:Semgrep_output_utils.leads_to_sink)
         to_sink)

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)

let match_items (match_ : Out.core_match) : item list =
  let str = spf "with rule %s" (Rule_ID.to_string match_.check_id) in
  let file = match_.path in
  let start_line = match_.start.line in
  let end_line = match_.end_.line in
  match_lines_items ~str file start_line end_line
  @ (match_.extra.dataflow_trace |> Option.to_list
    |> List.concat_map taint_trace_items)

(* The lines of a file are taken from the snippets as UFile.cat_array
   returns them: the lines of each file are cut out of one read of it. *)
let print_item (caps : < Cap.stdout >) (lines : string list File_snippets.t)
    (item : item) : unit =
  let print = CapConsole.print caps#stdout in
  match item with
  | Text str -> print str
  | Lines { prefix; indent; file; range = (start_line, end_line) as range } ->
      let lines_str =
        match File_snippets.find lines file range with
        | File_snippets.Snippet (lines_str : string list) -> lines_str
        | File_snippets.Unreadable (error : Exception.t) ->
            Exception.reraise error
        (* a range that starts before line 0 *)
        | File_snippets.Range_not_in_file ->
            raise
              (Common.ErrorOnFile
                 ( spf "The lines %d to %d are not lines of the file."
                     start_line end_line,
                   file ))
      in
      print prefix;
      lines_str |> List.iter (fun s -> print (indent ^ s))

let print_matches (caps : < Cap.stdout >) (matches : Out.core_match list) :
    unit =
  let items = List.concat_map match_items matches in
  let lines =
    items
    |> List.filter_map (fun (item : item) ->
           match item with
           | Lines { file; range; _ } -> Some (file, range)
           | Text _ -> None)
    |> File_snippets.collect
         ~read:(File_snippets.read_lines ~opening:File_snippets.As_cat)
         ~cut:(fun (_ : Fpath.t) (pieces : File_snippets.pieces)
                   (range : int * int) ->
           File_snippets.clamped_lines_of pieces range
           |> Option.map (List_.map String_.trim_cr))
  in
  items |> List.iter (print_item caps lines)
