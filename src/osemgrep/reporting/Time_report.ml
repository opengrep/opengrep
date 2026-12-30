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
open Common
module Out = Semgrep_output_v1_t

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* The --time summary of the text output: the times of the command and of
 * the engine, the slowest files and rules, the files analysed per language
 * and the files with errors. Same data as the "time" field of the JSON
 * output.
 *
 * python: formatter/text.py print_time_summary()
 *)

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

(* python: print_time_summary(): the number of slowest files and rules
   listed, and the width at which their names are truncated *)
let items_to_show = 5
let col_lim = 50

(* python: util.format_bytes *)
let format_bytes (num : int) : string =
  let rec go (num : float) (units : string list) : string =
    match units with
    | [] -> spf "%.1fYB" num
    | unit :: rest ->
        if Float.abs num < 1024.0 then spf "%3d%sB" (int_of_float num) unit
        else go (num /. 1024.0) rest
  in
  go (float_of_int num) [ ""; "K"; "M"; "G"; "T"; "P"; "E"; "Z" ]

(* python: util.truncate, keeps the end of the name. The wrapper counted
   the characters of the name, so a name is cut between code points and
   never inside a UTF-8 sequence. *)
let truncate (name : string) : string =
  let offsets = Utf8.code_point_offsets name in
  let len = Array.length offsets - 1 in
  if len > col_lim then
    let prefix = "..." in
    prefix ^ Str.string_after name offsets.(len - col_lim + String.length prefix)
  else name

(* python: the '<' of a format spec, which pads a name to a number of
   characters, not of bytes *)
let pad_right (width : int) (s : string) : string =
  let len = Utf8.length s in
  if len >= width then s else s ^ String.make (width - len) ' '

(* The language that labels a target in the timing report: the file name's
   language, or the one an added extension (--lang-ext) selected it for, so the
   label matches what was scanned. A file name can belong to more than one
   language; the first is used. *)
let lang_of_path ~(extra_exts : Lang.extra_exts) (path : Fpath.t) : string =
  match Guess_lang.lang_of_filename ~extra_exts path with
  | Some lang -> Lang.to_lowercase_alnum lang
  | None -> "generic"

let sum (xs : float list) : float = List.fold_left ( +. ) 0.0 xs

(* python: the two columns the console added to every line it printed *)
let console_indent = "  "
let pp_line ppf (line : string) : unit = Fmt.pf ppf "%s%s@." console_indent line

let profiling_time (time : Out.profile) (name : string) : float =
  List.assoc_opt name time.profiling_times |> Option.value ~default:0.0

(* the items_to_show first items in the order [compare_key] gives *)
let top_by (compare_key : 'k -> 'k -> int) (by_key : ('a * 'k) list) :
    ('a * 'k) list =
  by_key
  |> List.stable_sort (fun (_, (a : 'k)) (_, (b : 'k)) -> compare_key a b)
  |> List_.take_safe items_to_show

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)

let pp_time_summary ~(lang_extra_exts : Lang.extra_exts) ppf
    (time : Out.profile) (errors : Out.cli_error list) : unit =
  let targets = time.targets in
  (* match_times only lists the rules that ran on a target *)
  let rule_match_times : (Rule_ID.t * float) list =
    time.rules
    |> List_.map (fun (rule_id : Rule_ID.t) ->
           ( rule_id,
             targets
             |> List.concat_map (fun (target : Out.target_times) ->
                    target.match_times
                    |> List_.filter_map (fun ((id : Rule_ID.t), (t : float)) ->
                           if Rule_ID.equal id rule_id then Some t else None))
             |> sum ))
  in
  (* python: file_timings, where a target that was not parsed counts as
     parsed in no time *)
  let file_timings : (Out.target_times * (float * float)) list =
    targets
    |> List_.map (fun (t : Out.target_times) ->
           (t, (Float.max 0.0 t.parse_time, t.run_time)))
  in
  let file_parsing_time =
    file_timings |> List_.map (fun (_, (parse_time, _)) -> parse_time) |> sum
  in
  let total_engine_time =
    (targets |> List_.map (fun (t : Out.target_times) -> t.run_time) |> sum)
    +. time.rules_parse_time
  in
  let total_matching_time = rule_match_times |> List_.map snd |> sum in
  pp_line ppf "============================[ summary ]============================";
  pp_line ppf
    (spf "Total time: %.4fs Config time: %.4fs Core time: %.4fs"
       (profiling_time time "total_time")
       (profiling_time time "config_time")
       (profiling_time time "core_time"));
  Fmt.pf ppf "@.";
  pp_line ppf "Engine time:";
  pp_line ppf
    (spf
       "Total CPU time: %.4fs  File parse time: %.4fs  Rule parse time: \
        %.4fs  Match time: %.4fs"
       total_engine_time file_parsing_time time.rules_parse_time
       total_matching_time);
  pp_line ppf
    (spf "Slowest %d/%d files" items_to_show (List.length file_timings));
  (* python: the slowest by parse time, then by run time *)
  file_timings
  |> top_by (fun ((a_parse : float), (a_run : float)) (b_parse, b_run) ->
         match Float.compare b_parse a_parse with
         | 0 -> Float.compare b_run a_run
         | cmp -> cmp)
  |> List.iter
       (fun ((t : Out.target_times), ((parse_time : float), (run_time : float)))
       ->
         Fmt.pf ppf "%s%a %-8s %.3fs (%.3fs to parse)@." console_indent
           Fmt.(styled (`Fg `Green) string)
           (pad_right 50 (truncate (Fpath.to_string t.path)))
           (spf "(%s):" (format_bytes t.num_bytes))
           run_time parse_time);
  pp_line ppf (spf "Slowest %d rules to match" items_to_show);
  rule_match_times
  |> top_by (fun (a : float) (b : float) -> Float.compare b a)
  |> List.iter (fun ((rule_id : Rule_ID.t), (match_time : float)) ->
         Fmt.pf ppf "%s%a %.3fs@." console_indent
           Fmt.(styled (`Fg `Yellow) string)
           (pad_right 59 (truncate (Rule_ID.to_string rule_id) ^ ":"))
           match_time);
  (* the files analysed, per language *)
  let by_lang : (string * Out.target_times list) list =
    targets
    |> Assoc.group_by (fun (t : Out.target_times) ->
           lang_of_path ~extra_exts:lang_extra_exts t.path)
    |> List.sort (fun ((a : string), _) ((b : string), _) -> String.compare a b)
  in
  let heading_width = String.length "Analyzed: " in
  let pp_headed (heading : string) (lines : string list) : unit =
    lines
    |> List.iteri (fun (i : int) (line : string) ->
           pp_line ppf
             (spf "%-*s%s" heading_width
                (if Int.equal i 0 then heading else "")
                line))
  in
  pp_headed "Analyzed:"
    (by_lang
    |> List_.map (fun ((lang : string), (ts : Out.target_times list)) ->
           spf "%d %s files (%s in %.3f seconds)" (List.length ts) lang
             (format_bytes
                (ts |> List_.map (fun (t : Out.target_times) -> t.num_bytes)
               |> List.fold_left ( + ) 0))
             (ts |> List_.map (fun (t : Out.target_times) -> t.run_time) |> sum)));
  (* the files with errors, per error type; an error with no path is not
     an error of a file *)
  let file_errors : (Fpath.t * string) list =
    errors
    |> List_.filter_map (fun (e : Out.cli_error) ->
           Option.map
             (fun (path : Fpath.t) -> (path, Error.string_of_error_type e.type_))
             e.path)
    |> List.sort_uniq compare
  in
  let num_errors = List.length file_errors in
  let see_more =
    if Int.equal num_errors 0 then ""
    else ", see output before the results for details or run with --strict"
  in
  pp_headed "Errors:"
    (spf "%d files with errors%s" num_errors see_more
    :: (file_errors
       |> Assoc.group_by snd
       |> List.sort (fun ((a : string), _) ((b : string), _) ->
              String.compare a b)
       |> List_.map (fun ((error_type : string), (files : (Fpath.t * string) list)) ->
              spf "%s (%d files)" error_type (List.length files))));
  Fmt.pf ppf "@."
