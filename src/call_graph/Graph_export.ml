(* Exports of a call graph in standard graph formats (see the interface).

   The printers of ocamlgraph write names and paths without escaping them, so
   that a name such as [<top_level>] makes invalid XML; GraphML is written
   with xmlm and the JSON format with yojson, and DOT and CSV quote their
   strings here, by the rules of each format. *)

module G = Call_graph.G

type format =
  | Dot
  | Graphml
  | Networkx
  | Csv
[@@deriving show]

let formats : (string * format) list =
  [
    ("dot", Dot);
    ("graphml", Graphml);
    ("networkx", Networkx);
    ("csv", Csv);
  ]

type output = Document of string | Tables of { nodes : string; edges : string }

type node_kind =
  | Function
  | Method
  | Class of AST_generic.class_kind
  | Module
  | External
  | Unresolved

type edge_kind =
  | Call
  | Dispatch
  | Contains
  | Inherits
  | Superclass_constraint
  | Imports
  | Unresolved_call
[@@deriving ord]

(* an edge of the call graph: callee, caller, kind and call site *)
type call_edge = Function_id.t * Function_id.t * edge_kind * Pos.t option

let string_of_node_kind (kind : node_kind) : string =
  match kind with
  | Function -> "function"
  | Method -> "method"
  | Class AST_generic.Class -> "class"
  | Class AST_generic.Interface -> "interface"
  | Class AST_generic.Trait -> "trait"
  | Class AST_generic.Object -> "object"
  | Module -> "module"
  | External -> "external"
  | Unresolved -> "unresolved"

let string_of_edge_kind (kind : edge_kind) : string =
  match kind with
  | Call -> "call"
  | Dispatch -> "dispatch"
  | Contains -> "contains"
  | Inherits -> "inherits"
  | Superclass_constraint -> "superclass_constraint"
  | Imports -> "imports"
  | Unresolved_call -> "unresolved_call"

(*****************************************************************************)
(* The structure of a program, besides its calls *)
(*****************************************************************************)

type node_ref =
  | Function_node of Function_id.t
  | Class_node of Function_id.t
  | Module_node of Fpath.t
  | External_node of string

type class_def = {
  class_id : Function_id.t;
  class_name : string;
  class_kind : AST_generic.class_kind;
}

type module_def = { module_file : Fpath.t; module_name : string }
type import_def = {
  importer : Fpath.t;
  target : node_ref;
  import_site : Pos.t option;
}

type unresolved_call = {
  caller : Function_id.t;
  call_site : Pos.t;
  callee : string;
}

module Function_set = Set.Make (Function_id)

type structure = {
  modules : module_def list;
  classes : class_def list;
  methods : Function_set.t;
  contains : (node_ref * node_ref) list;
  inherits : (Function_id.t * Function_id.t) list;
  superclass_constraints : (Function_id.t * Function_id.t) list;
  imports : import_def list;
  unresolved : unresolved_call list;
}

let no_structure : structure =
  { modules = []; classes = []; methods = Function_set.empty; contains = [];
    inherits = []; superclass_constraints = []; imports = []; unresolved = [] }

(*****************************************************************************)
(* The model every format carries *)
(*****************************************************************************)

type node = {
  id : int;
  kind : node_kind;
  name : string;
  file : Fpath.t option;
  line : int option;
  col : int option;
  byte : int option;
}

type edge = {
  source : int;
  target : int;
  (* the number of earlier edges from [source] to [target], for formats of
     multigraphs *)
  key : int;
  edge_kind : edge_kind;
  site_file : Fpath.t option;
  site_line : int option;
  site_col : int option;
  site_byte : int option;
}

module Vertex_map = Map.Make (Function_id)

let of_call_graph_kind (kind : Call_graph.edge_kind) : edge_kind =
  match kind with
  | Call_graph.Call -> Call
  | Call_graph.Dispatch -> Dispatch

(* The node of a definition, at its identifier *)
let definition_node ~(path : Fpath.t -> Fpath.t) (id : int) (kind : node_kind)
    (name : string) (definition : Function_id.t) : node =
  match Function_id.file_of definition with
  | None ->
      { id; kind; name; file = None; line = None; col = None; byte = None }
  | Some file ->
      let _, _, line, col = Function_id.key definition in
      let byte =
        match Tok.loc_of_tok (Function_id.tok definition) with
        | Ok (loc : Tok.location) -> Some loc.pos.bytepos
        | Error _ -> None
      in
      { id; kind; name; file = Some (path file); line = Some line;
        col = Some col; byte }

let plain_edge (source : int) (target : int) (edge_kind : edge_kind) : edge =
  { source; target; key = 0; edge_kind; site_file = None; site_line = None;
    site_col = None; site_byte = None }

(* an edge with [site], whose file is normalised as [Function_id] normalises
   the file of a definition *)
let site_edge ~(path : Fpath.t -> Fpath.t) (source : int) (target : int)
    (edge_kind : edge_kind) (site : Pos.t option) : edge =
  match site with
  | Some (site : Pos.t) ->
    {
      source;
      target;
      key = 0;
      edge_kind;
      site_file = Some (path (Fpath.normalize site.file));
      site_line = Some site.line;
      site_col = Some site.column;
      site_byte = Some site.bytepos;
    }
  | None -> plain_edge source target edge_kind

let compare_edges (e1 : edge) (e2 : edge) : int =
  let by =
    [
      Int.compare e1.source e2.source;
      Int.compare e1.target e2.target;
      compare_edge_kind e1.edge_kind e2.edge_kind;
      Option.compare Int.compare e1.site_byte e2.site_byte;
      Option.compare Int.compare e1.site_line e2.site_line;
    ]
  in
  Option.value ~default:0
    (List.find_opt (fun (c : int) -> not (Int.equal c 0)) by)

(* Numbers the edges between the same two nodes, in their order. *)
let with_keys (edges : edge list) : edge list =
  List.fold_left
    (fun ((acc, previous) : edge list * edge option) (e : edge) ->
      let key =
        match previous with
        | Some p when Int.equal p.source e.source && Int.equal p.target e.target
          ->
            p.key + 1
        | Some _
        | None ->
            0
      in
      let e = { e with key } in
      (e :: acc, Some e))
    ([], None) (List.sort compare_edges edges)
  |> fst |> List.rev

let model ~(path : Fpath.t -> Fpath.t) (structure : structure) (graph : G.t) :
    node list * edge list =
  let vertices =
    G.fold_vertex (fun (v : Function_id.t) (acc : Function_id.t list) -> v :: acc)
      graph []
    |> List.sort Function_id.compare
  in
  let classes =
    List.sort
      (fun (c1 : class_def) (c2 : class_def) ->
        Function_id.compare c1.class_id c2.class_id)
      structure.classes
  in
  let modules =
    List.sort_uniq
      (fun (m1 : module_def) (m2 : module_def) ->
        Fpath.compare m1.module_file m2.module_file)
      structure.modules
  in
  let externals =
    List.filter_map
      (fun (i : import_def) ->
        match i.target with
        | External_node name -> Some name
        | Function_node _ | Class_node _ | Module_node _ -> None)
      structure.imports
    |> List.sort_uniq String.compare
  in
  let unresolved_callees =
    List.map (fun (u : unresolved_call) -> u.callee) structure.unresolved
    |> List.sort_uniq String.compare
  in
  (* Node identifiers: functions, classes, modules, external modules, then
     the callees of unresolved calls, each in its order. *)
  let n_vertices = List.length vertices in
  let n_classes = List.length classes in
  let n_modules = List.length modules in
  let n_externals = List.length externals in
  let numbered (type key) (offset : int) (keys : key list) : (key * int) list =
    List.mapi (fun (i : int) (k : key) -> (k, offset + i)) keys
  in
  let function_ids = numbered 0 vertices |> List.to_seq |> Vertex_map.of_seq in
  let class_ids =
    numbered n_vertices
      (List.map (fun (c : class_def) -> c.class_id) classes)
    |> List.to_seq |> Vertex_map.of_seq
  in
  let module_ids =
    numbered (n_vertices + n_classes)
      (List.map (fun (m : module_def) -> m.module_file) modules)
    |> List.to_seq |> Fpath.Map.of_seq
  in
  let external_ids =
    numbered (n_vertices + n_classes + n_modules) externals
    |> List.to_seq |> Common.SMap.of_seq
  in
  let unresolved_ids =
    numbered (n_vertices + n_classes + n_modules + n_externals)
      unresolved_callees
    |> List.to_seq |> Common.SMap.of_seq
  in
  let id_of (ref_ : node_ref) : int option =
    match ref_ with
    | Function_node f -> Vertex_map.find_opt f function_ids
    | Class_node c -> Vertex_map.find_opt c class_ids
    | Module_node m -> Fpath.Map.find_opt m module_ids
    | External_node e -> Common.SMap.find_opt e external_ids
  in
  let nodes =
    List.map
      (fun (v : Function_id.t) ->
        let name, _, _, _ = Function_id.key v in
        let kind =
          if Function_set.mem v structure.methods then Method else Function
        in
        definition_node ~path (Vertex_map.find v function_ids) kind name v)
      vertices
    @ List.map
        (fun (c : class_def) ->
          definition_node ~path
            (Vertex_map.find c.class_id class_ids)
            (Class c.class_kind) c.class_name c.class_id)
        classes
    @ List.map
        (fun (m : module_def) ->
          { id = Fpath.Map.get m.module_file module_ids; kind = Module;
            name = m.module_name; file = Some (path m.module_file);
            line = None; col = None; byte = None })
        modules
    @ List.map
        (fun (name : string) ->
          { id = Common.SMap.find name external_ids; kind = External; name;
            file = None; line = None; col = None; byte = None })
        externals
    @ List.map
        (fun (callee : string) ->
          { id = Common.SMap.find callee unresolved_ids; kind = Unresolved;
            name = callee; file = None; line = None; col = None; byte = None })
        unresolved_callees
  in
  (* [G] holds an edge from callee to caller. Where nested functions are
     walked with their enclosing function, a call in a nested function has a
     [call] edge from each enclosing function. Those callers enclose the call
     site, in its file, and so each other: the innermost is the one whose
     definition comes last, and only its edge is kept. A [dispatch] edge, or
     a caller in another file, is kept as it is. *)
  let definition_offset (f : Function_id.t) : int =
    match Tok.loc_of_tok (Function_id.tok f) with
    | Ok (loc : Tok.location) -> loc.pos.bytepos
    | Error _ -> -1
  in
  (* whether [caller] is defined in the file of [site] *)
  let in_file_of_site (caller : Function_id.t) (site : Pos.t) : bool =
    match Function_id.file_of caller with
    | Some (file : Fpath.t) -> Fpath.equal file (Fpath.normalize site.file)
    | None -> false
  in
  let same_call
      ((callee1, _, kind1, site1) : call_edge)
      ((callee2, _, kind2, site2) : call_edge) : int =
    match Function_id.compare callee1 callee2 with
    | 0 -> (
      match compare_edge_kind kind1 kind2 with
      | 0 -> Option.compare Pos.compare site1 site2
      | by_kind -> by_kind)
    | by_callee -> by_callee
  in
  let call_edges =
    G.fold_edges_e
      (fun (e : G.E.t) (acc : call_edge list) ->
        let label = G.E.label e in
        (G.E.src e, G.E.dst e, of_call_graph_kind label.kind, label.call_site)
        :: acc)
      graph []
    |> List.sort (fun ((_, caller1, _, _) as e1 : call_edge)
                      ((_, caller2, _, _) as e2 : call_edge) ->
           match same_call e1 e2 with
           | 0 ->
             Int.compare (definition_offset caller2) (definition_offset caller1)
           | by_call -> by_call)
    |> List.fold_left
         (fun (kept : call_edge list) (e : call_edge) ->
           match (kept, e) with
           | ((_, previous_caller, _, _) as previous) :: _,
             (_, caller, Call, Some (site : Pos.t))
             when Int.equal (same_call previous e) 0
                  && in_file_of_site previous_caller site
                  && in_file_of_site caller site ->
             kept
           | _ -> e :: kept)
         []
    |> List.map
         (fun ((callee, caller, kind, site) : call_edge) ->
           site_edge ~path
             (Vertex_map.find caller function_ids)
             (Vertex_map.find callee function_ids)
             kind site)
  in
  let between (source : node_ref) (target : node_ref)
      (make : int -> int -> edge) : edge option =
    match (id_of source, id_of target) with
    | Some s, Some t -> Some (make s t)
    | _ -> None
  in
  let class_edges (kind : edge_kind)
      (pairs : (Function_id.t * Function_id.t) list) : edge list =
    List.filter_map
      (fun ((child, parent) : Function_id.t * Function_id.t) ->
        between (Class_node child) (Class_node parent)
          (fun (s : int) (t : int) -> plain_edge s t kind))
      pairs
  in
  let structure_edges =
    List.filter_map
      (fun ((container, member) : node_ref * node_ref) ->
        between container member (fun (s : int) (t : int) ->
            plain_edge s t Contains))
      structure.contains
    @ class_edges Inherits structure.inherits
    @ class_edges Superclass_constraint structure.superclass_constraints
    (* an import statement of several names that go to one target is one
       edge, and so is a call that the builder visits twice *)
    @ (List.filter_map
         (fun (i : import_def) ->
           between (Module_node i.importer) i.target (fun (s : int) (t : int) ->
               site_edge ~path s t Imports i.import_site))
         structure.imports
       @ List.filter_map
           (fun (u : unresolved_call) ->
             match
               ( Vertex_map.find_opt u.caller function_ids,
                 Common.SMap.find_opt u.callee unresolved_ids )
             with
             | Some s, Some t ->
               Some (site_edge ~path s t Unresolved_call (Some u.call_site))
             | _ -> None)
           structure.unresolved
      |> List.sort_uniq compare_edges)
  in
  (nodes, with_keys (call_edges @ structure_edges))

(*****************************************************************************)
(* The attributes every format writes *)
(*****************************************************************************)

type value = Str of string | Int of int

let escape (rules : char -> string option) (s : string) : string =
  String.to_seq s
  |> Seq.map (fun (c : char) ->
         Option.value (rules c) ~default:(String.make 1 c))
  |> List.of_seq |> String.concat ""

(* A control character (C0, DEL, C1), which a terminal takes as part of an
   escape sequence, or a noncharacter that XML forbids (U+FFFE, U+FFFF) *)
let is_unsafe_code_point (code_point : int) : bool =
  code_point < 0x20
  || (code_point >= 0x7f && code_point <= 0x9f)
  || Int.equal code_point 0xfffe
  || Int.equal code_point 0xffff

(* Source text and paths may hold bytes that are not UTF-8, which GraphML and
   JSON cannot carry, and unsafe code points: every format writes them as
   U+FFFD. *)
let text (s : string) : value =
  let s = Utf8.sanitize s in
  let offsets = Utf8.code_point_offsets s in
  List.init
    (Array.length offsets - 1)
    (fun (i : int) ->
      let start = offsets.(i) in
      let length = offsets.(i + 1) - start in
      let code_point =
        Uchar.to_int (Uchar.utf_decode_uchar (String.get_utf_8_uchar s start))
      in
      if is_unsafe_code_point code_point then "\xEF\xBF\xBD"
      else String.sub s start length)
  |> String.concat "" |> fun (written : string) -> Str written

(* the attributes of a location, each present only when known *)
let location_values (file : Fpath.t option) (line : int option)
    (col : int option) (byte : int option) : (string * value) list =
  List.filter_map Fun.id
    [
      Option.map (fun (f : Fpath.t) -> ("file", text (Fpath.to_string f))) file;
      Option.map (fun (l : int) -> ("line", Int l)) line;
      Option.map (fun (c : int) -> ("col", Int c)) col;
      Option.map (fun (b : int) -> ("byte", Int b)) byte;
    ]

(* the attributes of a node or an edge, in a fixed order *)
let node_values (n : node) : (string * value) list =
  [ ("kind", Str (string_of_node_kind n.kind)); ("name", text n.name) ]
  @ location_values n.file n.line n.col n.byte

let edge_values (e : edge) : (string * value) list =
  [ ("kind", Str (string_of_edge_kind e.edge_kind)) ]
  @ location_values e.site_file e.site_line e.site_col e.site_byte

let string_of_value (v : value) : string =
  match v with
  | Str s -> s
  | Int i -> string_of_int i

(* the attributes of nodes and of edges, with their types *)
type attribute_type = String | Integer | Long

let node_attributes : (string * attribute_type) list =
  [ ("kind", String); ("name", String); ("file", String); ("line", Integer);
    ("col", Integer); ("byte", Long) ]

let edge_attributes : (string * attribute_type) list =
  [ ("kind", String); ("file", String); ("line", Integer); ("col", Integer);
    ("byte", Long) ]

(*****************************************************************************)
(* DOT and CSV *)
(*****************************************************************************)

(* The [label] of a node, a Graphviz escString: a backslash and a double
   quote are escaped, and a newline is written as [\n]. *)
let dot_label (s : string) : string =
  "\""
  ^ escape
      (fun (c : char) ->
        match c with
        | '"' -> Some "\\\""
        | '\\' -> Some "\\\\"
        | '\n' -> Some "\\n"
        | _ -> None)
      s
  ^ "\""

(* Any other DOT quoted string. Graphviz reads a backslash before a double
   quote as an escape of the quote, and keeps every other backslash, so a
   double quote is escaped and a run of an odd number of backslashes before
   a double quote or at the end of the value is given one more backslash. *)
let dot_string (s : string) : string =
  let pieces = Str.full_split (Str.regexp "\\\\+") s in
  let rec write (pieces : Str.split_result list) : string list =
    match pieces with
    | [] -> []
    | Str.Delim run :: rest ->
        let before_quote =
          match rest with
          | [] -> true
          | Str.Text text :: _ -> String.starts_with ~prefix:"\"" text
          | Str.Delim _ :: _ -> false
        in
        let run =
          if before_quote && String.length run mod 2 = 1 then run ^ "\\"
          else run
        in
        run :: write rest
    | Str.Text text :: rest ->
        String.concat "\\\"" (String.split_on_char '"' text) :: write rest
  in
  "\"" ^ String.concat "" (write pieces) ^ "\""

let dot_attributes (values : (string * value) list) : string =
  List.map
    (fun ((attribute, v) : string * value) ->
      match v with
      | Str s when String.equal attribute "label" -> attribute ^ "=" ^ dot_label s
      | Str s -> attribute ^ "=" ^ dot_string s
      | Int i -> Printf.sprintf "%s=%d" attribute i)
    values
  |> String.concat ", "

(* Graphviz draws a node with its [label]: the node's name *)
let dot (nodes : node list) (edges : edge list) : string =
  String.concat "\n"
    ([ "digraph call_graph {" ]
    @ List.map
        (fun (n : node) ->
          Printf.sprintf "  n%d [%s];" n.id
            (dot_attributes (node_values n @ [ ("label", text n.name) ])))
        nodes
    @ List.map
        (fun (e : edge) ->
          Printf.sprintf "  n%d -> n%d [%s];" e.source e.target
            (dot_attributes (edge_values e)))
        edges
    @ [ "}"; "" ])

(* An RFC 4180 field: a field holding a comma, a double quote or a line break
   is quoted, and its double quotes are doubled. *)
let csv_field (s : string) : string =
  if String.exists (fun (c : char) -> String.contains ",\"\r\n" c) s then
    "\"" ^ (String.split_on_char '"' s |> String.concat "\"\"") ^ "\""
  else s

let csv_table (header : string list) (rows : string list list) : string =
  List.map
    (fun (row : string list) -> String.concat "," (List.map csv_field row) ^ "\r\n")
    (header :: rows)
  |> String.concat ""

(* the row of [values] under [columns]; an absent attribute is empty *)
let csv_row (columns : string list) (values : (string * value) list) :
    string list =
  List.map
    (fun (column : string) ->
      match List.assoc_opt column values with
      | Some (Str s) -> s
      | Some (Int i) -> string_of_int i
      | None -> "")
    columns

let csv (nodes : node list) (edges : edge list) : output =
  let node_columns = List.map fst node_attributes in
  let edge_columns = List.map fst edge_attributes in
  Tables
    {
      nodes =
        csv_table ("id" :: node_columns)
          (List.map
             (fun (n : node) ->
               string_of_int n.id :: csv_row node_columns (node_values n))
             nodes);
      edges =
        csv_table
          ("source" :: "target" :: edge_columns)
          (List.map
             (fun (e : edge) ->
               string_of_int e.source :: string_of_int e.target
               :: csv_row edge_columns (edge_values e))
             edges);
    }

(*****************************************************************************)
(* GraphML *)
(*****************************************************************************)

type tree = [ `El of Xmlm.tag * tree list | `Data of string ]

let xml (root : tree) : string =
  let buffer = Buffer.create 4096 in
  (* no indentation: it would add white space to the text of [data] *)
  let out = Xmlm.make_output ~nl:true ~indent:None (`Buffer buffer) in
  Xmlm.output_doc_tree (fun (t : tree) -> t) out (None, root);
  Buffer.contents buffer

let element (name : string) (attributes : (string * string) list)
    (children : tree list) : tree =
  `El
    ( ( ("", name),
        List.map
          (fun ((attribute, value) : string * string) -> (("", attribute), value))
          attributes ),
      children )

let xmlns (uri : string) : Xmlm.attribute = ((Xmlm.ns_xmlns, "xmlns"), uri)

let graphml_type (typ : attribute_type) : string =
  match typ with
  | String -> "string"
  | Integer -> "int"
  | Long -> "long"

let graphml (nodes : node list) (edges : edge list) : string =
  let key (target : string) ((name, typ) : string * attribute_type) : tree =
    element "key"
      [ ("id", target ^ "_" ^ name); ("for", target); ("attr.name", name);
        ("attr.type", graphml_type typ) ]
      []
  in
  let data (target : string) ((name, v) : string * value) : tree =
    element "data" [ ("key", target ^ "_" ^ name) ] [ `Data (string_of_value v) ]
  in
  xml
    (`El
      ( (("", "graphml"), [ xmlns "http://graphml.graphdrawing.org/xmlns" ]),
        List.map (key "node") node_attributes
        @ List.map (key "edge") edge_attributes
        @ [
            element "graph"
              [ ("id", "call_graph"); ("edgedefault", "directed") ]
              (List.map
                 (fun (n : node) ->
                   element "node"
                     [ ("id", Printf.sprintf "n%d" n.id) ]
                     (List.map (data "node") (node_values n)))
                 nodes
              @ List.mapi
                  (fun (i : int) (e : edge) ->
                    element "edge"
                      [ ("id", Printf.sprintf "e%d" i);
                        ("source", Printf.sprintf "n%d" e.source);
                        ("target", Printf.sprintf "n%d" e.target) ]
                      (List.map (data "edge") (edge_values e)))
                  edges);
          ] ))

(*****************************************************************************)
(* JSON *)
(*****************************************************************************)

(* every attribute, an absent location as [null], so that the records of a
   kind have the same fields *)
let json_fields (attributes : (string * attribute_type) list)
    (values : (string * value) list) : (string * Yojson.Basic.t) list =
  List.map
    (fun ((name, _) : string * attribute_type) ->
      ( name,
        match List.assoc_opt name values with
        | Some (Str s) -> `String s
        | Some (Int i) -> `Int i
        | None -> `Null ))
    attributes

let node_fields (n : node) : (string * Yojson.Basic.t) list =
  json_fields node_attributes (node_values n)

let edge_fields (e : edge) : (string * Yojson.Basic.t) list =
  json_fields edge_attributes (edge_values e)

let json (value : Yojson.Basic.t) : string =
  Yojson.Basic.pretty_to_string value ^ "\n"

let networkx (nodes : node list) (edges : edge list) : string =
  json
    (`Assoc
      [
        ("directed", `Bool true);
        ("multigraph", `Bool true);
        ("graph", `Assoc []);
        ( "nodes",
          `List
            (List.map
               (fun (n : node) -> `Assoc (("id", `Int n.id) :: node_fields n))
               nodes) );
        ( "links",
          `List
            (List.map
               (fun (e : edge) ->
                 `Assoc
                   ([ ("source", `Int e.source); ("target", `Int e.target);
                      ("key", `Int e.key) ]
                   @ edge_fields e))
               edges) );
      ])

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)

let export (format : format) ~(path : Fpath.t -> Fpath.t)
    ~(structure : structure) (graph : G.t) : output =
  let nodes, edges = model ~path structure graph in
  match format with
  | Dot -> Document (dot nodes edges)
  | Graphml -> Document (graphml nodes edges)
  | Networkx -> Document (networkx nodes edges)
  | Csv -> csv nodes edges
