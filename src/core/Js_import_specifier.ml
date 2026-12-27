type t =
  | Builtin of { explicit_scheme : bool; path : string }
  | Relative of string
  | Package of string
  | Url of string

let separators : char list = Import_string.slash

(* Built-in modules that Node loads without the [node:] scheme
   ([module.builtinModules]). Modules that require [node:] (such as
   [node:test]) are not in this set. *)
let builtin_modules : Common.SSet.t =
  Common.SSet.of_list
    [
      "_http_agent";
      "_http_client";
      "_http_common";
      "_http_incoming";
      "_http_outgoing";
      "_http_server";
      "_stream_duplex";
      "_stream_passthrough";
      "_stream_readable";
      "_stream_transform";
      "_stream_wrap";
      "_stream_writable";
      "_tls_common";
      "_tls_wrap";
      "assert";
      "assert/strict";
      "async_hooks";
      "buffer";
      "child_process";
      "cluster";
      "console";
      "constants";
      "crypto";
      "dgram";
      "diagnostics_channel";
      "dns";
      "dns/promises";
      "domain";
      "events";
      "fs";
      "fs/promises";
      "http";
      "http2";
      "https";
      "inspector";
      "inspector/promises";
      "module";
      "net";
      "os";
      "path";
      "path/posix";
      "path/win32";
      "perf_hooks";
      "process";
      "punycode";
      "querystring";
      "readline";
      "readline/promises";
      "repl";
      "stream";
      "stream/consumers";
      "stream/promises";
      "stream/web";
      "string_decoder";
      "sys";
      "timers";
      "timers/promises";
      "tls";
      "trace_events";
      "tty";
      "url";
      "util";
      "util/types";
      "v8";
      "vm";
      "wasi";
      "worker_threads";
      "zlib";
    ]

(* Node tests these prefixes before it parses the string as a URL. *)
let is_relative (str : string) : bool =
  String.equal str "." || String.equal str ".."
  || List.exists
       (fun (prefix : string) -> String.starts_with ~prefix str)
       [ "/"; "./"; "../" ]

(* The segments of the name of a package: two for a scoped package. *)
let package_name_length (segments : string list) : int =
  match segments with
  | first :: _ when String.starts_with ~prefix:"@" first -> 2
  | _ -> 1

(* Deno's [npm:name@version/subpath] without its [@version]. *)
let without_npm_version (package : string) : string =
  let segments = String.split_on_char '/' package in
  let last_name_segment = package_name_length segments - 1 in
  segments
  |> List.mapi (fun (index : int) (segment : string) ->
         if Int.equal index last_name_segment && String.length segment > 1 then
           match String.index_from_opt segment 1 '@' with
           | Some (at : int) -> String.sub segment 0 at
           | None -> segment
         else segment)
  |> String.concat "/"

let of_string (str : string) : t =
  if is_relative str then Relative str
  else
    match Import_string.scheme_and_reference str with
    | Some (_, "") -> Url str
    | Some ("node", after_scheme) ->
        Builtin { explicit_scheme = true; path = after_scheme }
    | Some ("npm", after_scheme) -> Package (without_npm_version after_scheme)
    | Some (_, _) -> Url str
    | None ->
        if Common.SSet.mem str builtin_modules then
          Builtin { explicit_scheme = false; path = str }
        else Package str

let without_source_extension (file : string) : string =
  Import_string.without_extension
    ~extensions:(Lang.ext_of_lang Lang.Js @ Lang.ext_of_lang Lang.Ts)
    file

(* The last segment of a path that refers to a file loses its source
   extension. *)
let path_identifiers ~(is_file : bool) (segments : string list) :
    string list =
  let identifiers (segment : string) : string list =
    if String.equal segment ".." then [ segment ]
    else
      List.filter
        (fun (part : string) -> not (String.equal part ""))
        (String.split_on_char '.' segment)
  in
  match List_.init_and_last_opt segments with
  | None -> []
  | Some ((init : string list), (last : string)) ->
      List.concat_map identifiers init
      @ identifiers (if is_file then without_source_extension last else last)

let module_name (specifier : t) : string list =
  let or_whole (str : string) (identifiers : string list) : string list =
    match identifiers with
    | [] -> [ str ]
    | _ :: _ -> identifiers
  in
  match specifier with
  | Builtin { path; _ }
  | Package path ->
      let segments = Import_string.normalised_segments ~separators path in
      path_identifiers
        ~is_file:(List.length segments > package_name_length segments)
        segments
      |> or_whole path
  | Relative path ->
      path_identifiers ~is_file:true
        (Import_string.normalised_segments ~separators path)
      |> or_whole path
  | Url url -> [ url ]

let default_import_binds_module (specifier : t) : bool =
  match specifier with
  | Builtin _ -> true
  | Relative _
  | Package _
  | Url _ ->
      false
