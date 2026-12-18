(* [Function_id] hash/compare/equal ignore [Tok] bytepos, so AST- and graph-derived ids for the same def compare equal directly. *)

module Log = Log_tainting.Log
module R = Rule

type interfile_graph = Call_graph.G.t

(* AST map (abs path -> AST) carrying cross-file callee [id_resolved]. *)
type resolved_asts = (string, AST_generic.program) Hashtbl.t

type skipped_tokens = (string, Tok.location list) Hashtbl.t

(* The result is [None] on failure. The function runs once per (lang,
   project_root) per scan, since [Interfile_dispatch] puts all of a
   language's rules on one project index. The third component is the skipped
   tokens of each partially parsed file. The fourth is the files the index
   failed to process, each with its error; their functions and edges are
   missing from the graph, so the caller reports them as scan errors. *)
let load_interfile_build (caps : < Cap.fork >)
    ~(ncores : int)
    ~(targeting_conf : Find_targets.conf)
    ~(includes : string list) ~(excludes : string list)
    (lang : Lang.t) (project_root : Fpath.t)
    : (interfile_graph * resolved_asts * skipped_tokens * Core_error.t list)
      option =
  (* The graph is keyed by canonical path, whether the root is relative or
     absolute, and [Interfile_dispatch] looks targets up by canonical path. *)
  let project_root_abs =
    let abs = fst (Fpath_.absolutify ~cwd:(Fpath.v (Sys.getcwd ())) project_root) in
    match Rpath.of_fpath abs with
    | Ok r -> Rpath.to_fpath r
    | Error _ -> abs
  in
  try
    let (graph, asts, skipped_tokens, failures) =
      Opengrep_project_index.Project_index.collect_resolved caps
        ~targeting_conf
        ~lang ~project_root:project_root_abs ~ncores ~includes ~excludes ()
    in
    (* [Interfile_dispatch] looks up vertices by absolute path. *)
    Some (Call_graph.make_paths_absolute project_root_abs graph, asts,
          skipped_tokens, failures)
  with
  | (Out_of_memory | Memory_limit.ExceededMemoryLimit _) as exn ->
    Exception.catch_and_reraise exn
  | exn ->
    Log.warn (fun m ->
        m "Interfile_graph: build failed for %s under %s: %s"
          (Lang.to_string lang)
          (Fpath.to_string project_root_abs)
          (Exception.to_string (Exception.catch exn)));
    None

let load_interfile_graph (caps : < Cap.fork >)
    ~(ncores : int)
    ~(targeting_conf : Find_targets.conf)
    ~(includes : string list) ~(excludes : string list)
    (lang : Lang.t) (project_root : Fpath.t)
    : interfile_graph option =
  Option.map (fun (graph, _asts, _skipped_tokens, _failures) -> graph)
    (load_interfile_build caps ~ncores ~targeting_conf ~includes ~excludes lang
       project_root)

(* Graph uses absolute paths, so ids touching it must be absolute too. *)
let absolutify_fid (project_root : Fpath.t option) (fid : Function_id.t)
    : Function_id.t =
  match project_root with
  | Some root -> Function_id.make_absolute root fid
  | None -> fid

let files_of_graph (graph : Call_graph.G.t) : Fpath.t list =
  (* The vertex count bounds the file count. *)
  let tbl : (string, Fpath.t) Hashtbl.t =
    Hashtbl.create (Call_graph.G.nb_vertex graph)
  in
  Call_graph.G.iter_vertex (fun (vertex : Function_id.t) ->
    match Function_id.file_of vertex with
    | Some fp -> Hashtbl.replace tbl (Fpath.to_string fp) fp
    | None -> ()
  ) graph;
  Hashtbl.fold (fun _k fp acc -> fp :: acc) tbl []
  |> List.sort Fpath.compare

(*****************************************************************************)
(* The structure of the project, for the export of the graph *)
(*****************************************************************************)

module PI = Opengrep_project_index
module GE = Graph_export
module Function_tbl = Function_id.Tbl

(* The text of the tokens of [any], in source order and each once: the
   generic AST may hold a token more than once, as in the receiver of a Ruby
   call. *)
let text_of (any : AST_generic.any) : string =
  AST_generic_helpers.ii_of_any any
  |> List.filter (fun (tok : Tok.t) -> not (Tok.is_fake tok))
  |> List.sort_uniq Tok.compare_pos
  |> List.map Tok.content_of_tok |> String.concat ""

let compare_call_sites (u1 : GE.unresolved_call) (u2 : GE.unresolved_call) :
    int =
  match Pos.compare u1.call_site u2.call_site with
  | 0 -> String.compare u1.callee u2.callee
  | by_site -> by_site

module Site_set = Set.Make (struct
  type t = Fpath.t * int

  let compare ((file1, byte1) : t) ((file2, byte2) : t) : int =
    match Fpath.compare file1 file2 with
    | 0 -> Int.compare byte1 byte2
    | by_file -> by_file
end)

let site_key (site : Pos.t) : Fpath.t * int =
  (Fpath.normalize site.file, site.bytepos)

(* The calls of [calls] at a token of the source; the index records each
   unresolved call once, from its innermost caller. Where nested functions
   are walked with their enclosing function, a call that does not resolve
   in the scope of its innermost caller may resolve in the scope of an
   enclosing one: such a call is resolved. It is the call of a name, plain
   or member of a receiver, and [graph] has its edge at the token of that
   name. A call of another form, such as [g()[0](1)], shares its site with
   the call of [g] and is kept. *)
let unresolved_calls (graph : Call_graph.G.t)
    (calls : PI.Types.unresolved_call list) : GE.unresolved_call list =
  let resolved_sites : Site_set.t =
    Call_graph.G.fold_edges_e
      (fun (e : Call_graph.G.E.t) (sites : Site_set.t) ->
        match (Call_graph.G.E.label e).call_site with
        | Some (site : Pos.t) -> Site_set.add (site_key site) sites
        | None -> sites)
      graph Site_set.empty
  in
  let resolved_by_an_enclosing_caller (u : PI.Types.unresolved_call)
      (site : Pos.t) : bool =
    match u.uc_call.Graph_from_AST.callee.AST_generic.e with
    | AST_generic.N (AST_generic.Id (((_, name_tok) : AST_generic.ident), _))
    | AST_generic.DotAccess
        (_, _, AST_generic.FN (AST_generic.Id ((_, name_tok), _))) -> (
      match Call_graph.pos_of_tok name_tok with
      | Some (name_pos : Pos.t) ->
        Int.equal name_pos.bytepos site.bytepos
        && Site_set.mem (site_key site) resolved_sites
      | None -> false)
    | _ -> false
  in
  List.filter_map
    (fun (u : PI.Types.unresolved_call) ->
      Option.bind (Call_graph.pos_of_tok u.uc_call.Graph_from_AST.site)
        (fun (site : Pos.t) ->
          if resolved_by_an_enclosing_caller u site then None
          else
            Some
              { GE.caller = u.uc_caller; call_site = site;
                callee =
                  text_of (AST_generic.E u.uc_call.Graph_from_AST.callee) }))
    calls
  |> List.sort compare_call_sites

(* the values of [bindings] at each key *)
let multimap_of (bindings : (string * 'a) list) : 'a list Common.SMap.t =
  List.fold_left
    (fun (map : 'a list Common.SMap.t) ((key, value) : string * 'a) ->
      Common.SMap.update key
        (fun (values : 'a list option) ->
          Some (value :: Option.value ~default:[] values))
        map)
    Common.SMap.empty bindings

module Class_qn_map = Map.Make (Names.Class_qn)

let found_at (map : 'a list Common.SMap.t) (key : string) : 'a list =
  Option.value ~default:[] (Common.SMap.find_opt key map)

let load_interfile_structure (caps : < Cap.fork >) ~(ncores : int)
    ~(targeting_conf : Find_targets.conf) ~(includes : string list)
    ~(excludes : string list) (lang : Lang.t) (project_root : Fpath.t) :
    interfile_graph * GE.structure * Core_error.t list * Fpath.t list =
  let st =
    PI.Project_index.collect_structure caps ~targeting_conf ~lang
      ~project_root ~ncores ~includes ~excludes ()
  in
  (* A file the index failed to process is left out of the export: its
     vertices and their edges, which the graph may hold from a phase before
     the failure, and its module, classes, definitions, imports and
     re-exports. *)
  let failed_files : Fpath.Set.t =
    List.filter_map
      (fun (failure : Core_error.t) ->
        Option.map
          (fun (loc : Tok.location) -> Fpath.normalize loc.Tok.pos.file)
          failure.Core_error.loc)
      st.PI.Project_index.failures
    |> Fpath.Set.of_list
  in
  let kept (file : Fpath.t) : bool =
    not (Fpath.Set.mem (Fpath.normalize file) failed_files)
  in
  let kept_vertex (v : Function_id.t) : bool =
    Option.fold ~none:true ~some:kept (Function_id.file_of v)
  in
  let st =
    let classes =
      List.filter (fun (ci : PI.Types.class_info) -> kept ci.ci_file) st.classes
    in
    let kept_classes : unit Function_tbl.t =
      List.to_seq classes
      |> Seq.map (fun (ci : PI.Types.class_info) -> (ci.ci_id, ()))
      |> Function_tbl.of_seq
    in
    let files =
      List.filter (fun (fi : PI.Types.file_info) -> kept fi.fi_file) st.files
    in
    {
      st with
      files;
      reexport_map =
        PI.Reexports.build_reexport_map
          ~cfg:(PI.Index_lang_rules.for_lang lang) files;
      classes;
      entries =
        List.filter (fun (entry : PI.Types.entry) -> kept entry.file) st.entries;
      parents =
        List.filter
          (fun ((child, parent, _) :
                 Function_id.t * Function_id.t
                 * PI.Index_lang_rules.parent_position) ->
            Function_tbl.mem kept_classes child
            && Function_tbl.mem kept_classes parent)
          st.parents;
    }
  in
  let graph =
    let index_graph = st.PI.Project_index.graph in
    let graph = Call_graph.G.create () in
    Call_graph.G.iter_vertex
      (fun (v : Function_id.t) ->
        if kept_vertex v then Call_graph.G.add_vertex graph v)
      index_graph;
    Call_graph.G.iter_edges_e
      (fun (e : Call_graph.G.E.t) ->
        if kept_vertex (Call_graph.G.E.src e) && kept_vertex (Call_graph.G.E.dst e)
        then Call_graph.G.add_edge_e graph e)
      index_graph;
    graph
  in
  let vertices =
    Call_graph.G.fold_vertex (fun (v : Function_id.t) (acc : Function_id.t list) ->
        v :: acc)
      graph []
  in
  let classes_by_qn : Function_id.t list Common.SMap.t =
    multimap_of
      (List.map
         (fun (ci : PI.Types.class_info) ->
           (Names.Class_qn.to_string ci.ci_qn, ci.ci_id))
         st.classes)
  in
  let functions_by_qn : Function_id.t list Common.SMap.t =
    multimap_of
      (List.filter_map
         (fun (entry : PI.Types.entry) ->
           match entry.kind with
           | PI.Types.K_function | K_method ->
             Some (Names.Def_qn.to_string entry.qn, entry.id)
           | K_class | K_companion -> None)
         st.entries)
  in
  let modules_by_qn : Fpath.t list Common.SMap.t =
    multimap_of
      (List.map
         (fun (fi : PI.Types.file_info) ->
           (Names.Module_qn.to_string fi.fi_module_path, fi.fi_file))
         st.files)
  in
  let classes_by_class_qn : Function_id.t list Class_qn_map.t =
    List.fold_left
      (fun (map : Function_id.t list Class_qn_map.t)
           (ci : PI.Types.class_info) ->
        Class_qn_map.update ci.ci_qn
          (fun (ids : Function_id.t list option) ->
            Some (ci.ci_id :: Option.value ~default:[] ids))
          map)
      Class_qn_map.empty st.classes
  in
  (* The class that defines [entry]: its enclosing class, or, for a method
     declared outside its class body (Go), the class of its receiver type, by
     the qualified name the index gives it. *)
  let class_of (entry : PI.Types.entry) : Function_id.t option =
    match (entry.defining_class_id, entry.owner_class_qn) with
    | Some (class_id : Function_id.t), _ -> Some class_id
    | None, Some (owner : Names.Class_qn.t) -> (
      match Class_qn_map.find_opt owner classes_by_class_qn with
      | Some [ (class_id : Function_id.t) ] -> Some class_id
      | Some ([] | _ :: _ :: _)
      | None -> None)
    | None, None -> None
  in
  let class_by_definition : Function_id.t Function_tbl.t =
    List.filter_map
      (fun (entry : PI.Types.entry) ->
        Option.map
          (fun (class_id : Function_id.t) -> (entry.id, class_id))
          (class_of entry))
      st.entries
    |> List.to_seq |> Function_tbl.of_seq
  in
  let methods =
    List.filter_map
      (fun (entry : PI.Types.entry) ->
        match entry.kind with
        | PI.Types.K_method when Function_tbl.mem class_by_definition entry.id ->
          Some entry.id
        | K_method | K_function | K_class | K_companion -> None)
      st.entries
    |> GE.Function_set.of_list
  in
  let definitions =
    List.map (fun (v : Function_id.t) -> GE.Function_node v) vertices
    @ List.map (fun (ci : PI.Types.class_info) -> GE.Class_node ci.ci_id)
        st.classes
  in
  let id_of_definition (definition : GE.node_ref) : Function_id.t option =
    match definition with
    | GE.Function_node (id : Function_id.t)
    | GE.Class_node id -> Some id
    | GE.Module_node _
    | GE.External_node _ -> None
  in
  (* A function outside a class body is in the innermost function of its
     parent path that is a vertex; a class, in the function the index records
     for it. *)
  let function_by_definition : Function_id.t Function_tbl.t =
    let vertex_set = GE.Function_set.of_list vertices in
    let is_vertex (id : Function_id.t) : bool = GE.Function_set.mem id vertex_set in
    List.filter_map
      (fun ((vertex, ancestors) : Function_id.t * Function_id.t list) ->
        Option.map
          (fun (parent : Function_id.t) -> (vertex, parent))
          (List.find_opt
             (fun (ancestor : Function_id.t) ->
               is_vertex ancestor && not (Function_id.equal ancestor vertex))
             ancestors))
      st.file_structure.vertex_ancestors
    @ List.filter_map
        (fun (ci : PI.Types.class_info) ->
          match ci.ci_enclosing_function with
          | Some (parent : Function_id.t) when is_vertex parent ->
            Some (ci.ci_id, parent)
          | Some _
          | None -> None)
        st.classes
    |> List.to_seq |> Function_tbl.of_seq
  in
  let container_of (id : Function_id.t) : GE.node_ref option =
    match
      ( Function_tbl.find_opt class_by_definition id,
        Function_tbl.find_opt function_by_definition id )
    with
    | Some (class_id : Function_id.t), _ -> Some (GE.Class_node class_id)
    | None, Some (function_id : Function_id.t) ->
      Some (GE.Function_node function_id)
    | None, None ->
      Option.map (fun (file : Fpath.t) -> GE.Module_node file)
        (Function_id.file_of id)
  in
  let contains =
    List.filter_map
      (fun (definition : GE.node_ref) ->
        Option.map
          (fun (container : GE.node_ref) -> (container, definition))
          (Option.bind (id_of_definition definition) container_of))
      definitions
  in
  let modules_at (qn : Names.Module_qn.t) : GE.node_ref list =
    List.map
      (fun (file : Fpath.t) -> GE.Module_node file)
      (found_at modules_by_qn (Names.Module_qn.to_string qn))
  in
  (* The classes and the functions that [qn] refers to through the
     re-exports of the project ([reexport_map]), of the kind that [binds]
     admits *)
  let definitions_at (binds : PI.Types.import_binds) (qn : Names.Module_qn.t)
      : GE.node_ref list =
    let is_definition (candidate : Names.Module_qn.t) : bool =
      let key = Names.Module_qn.to_string candidate in
      Common.SMap.mem key classes_by_qn || Common.SMap.mem key functions_by_qn
    in
    match
      PI.Mro.chase_reexport ~reexport_map:st.reexport_map
        ~is_known:is_definition qn
    with
    | None -> []
    | Some (definition : Names.Module_qn.t) ->
      let key = Names.Module_qn.to_string definition in
      let classes () : GE.node_ref list =
        List.map (fun (id : Function_id.t) -> GE.Class_node id)
          (found_at classes_by_qn key)
      in
      let functions () : GE.node_ref list =
        List.map (fun (id : Function_id.t) -> GE.Function_node id)
          (found_at functions_by_qn key)
      in
      (match binds with
       | PI.Types.Binds_type -> classes ()
       | Binds_function -> functions ()
       | Binds_any -> classes () @ functions ()
       | Binds_constant
       | Binds_module -> [])
  in
  (* The nodes that [imp] binds. An import of one name binds a definition of
     its module; where it may also bind a module ([Binds_any]), a module when
     the module defines no such name, as Python's [from package import item]
     imports the submodule [item]; and otherwise a name of the module that
     is not a node, such as a constant, so that the edge goes to the module.
     What none of these finds is outside the project. *)
  let targets_of (imp : PI.Types.import) : GE.node_ref list =
    let first_found (candidates : (unit -> GE.node_ref list) list) :
        GE.node_ref list =
      List.fold_left
        (fun (found : GE.node_ref list) (next : unit -> GE.node_ref list) ->
          match found with
          | [] -> next ()
          | _ :: _ -> found)
        [] candidates
    in
    let member_module (target : Names.Module_qn.t) () : GE.node_ref list =
      match Names.Module_qn.split_last target with
      | Some ((module_qn : Names.Module_qn.t), _) -> modules_at module_qn
      | None -> []
    in
    let found =
      match PI.Imports.binding_of imp with
      | PI.Imports.Wildcard_from (target : Names.Module_qn.t) ->
        modules_at target
      | PI.Imports.Named_binding { target; _ } -> (
        match imp.im_binds with
        | PI.Types.Binds_module -> modules_at target
        | Binds_any ->
          first_found
            [ (fun () -> definitions_at imp.im_binds target);
              (fun () -> modules_at target);
              member_module target ]
        | Binds_type
        | Binds_function
        | Binds_constant ->
          first_found
            [ (fun () -> definitions_at imp.im_binds target);
              member_module target ])
    in
    match found with
    | [] -> [ GE.External_node (Names.Module_qn.to_string imp.im_target) ]
    | _ :: _ -> found
  in
  let imports =
    List.concat_map
      (fun (fi : PI.Types.file_info) ->
        List.concat_map
          (fun (imp : PI.Types.import) ->
            List.map
              (fun (target : GE.node_ref) ->
                { GE.importer = fi.fi_file; target;
                  import_site = Call_graph.pos_of_tok imp.im_tok })
              (targets_of imp))
          fi.fi_imports)
      st.files
  in
  (* every class node of the qualified name of [parent]: a class reopened
     across files, or a Rust type and its impl blocks, has several *)
  let class_qn_of_id : string Function_tbl.t =
    List.to_seq st.classes
    |> Seq.map (fun (ci : PI.Types.class_info) ->
           (ci.ci_id, Names.Class_qn.to_string ci.ci_qn))
    |> Function_tbl.of_seq
  in
  let definitions_of_class (parent : Function_id.t) : Function_id.t list =
    match Function_tbl.find_opt class_qn_of_id parent with
    | Some (qn : string) ->
        Option.value ~default:[ parent ] (Common.SMap.find_opt qn classes_by_qn)
    | None -> [ parent ]
  in
  let inherits, superclass_constraints =
    List.concat_map
      (fun ((child, parent, position) :
             Function_id.t * Function_id.t
             * PI.Index_lang_rules.parent_position) ->
        (* a class is never its own parent: the index resolves a parent
           outside the project that has the name of the child to the child *)
        List.filter_map
          (fun (definition : Function_id.t) ->
            if Function_id.equal definition child then None
            else Some (child, definition, position))
          (definitions_of_class parent))
      st.parents
    |> List.partition_map
         (fun ((child, parent, position) :
                Function_id.t * Function_id.t
                * PI.Index_lang_rules.parent_position) ->
           match position with
           | PI.Index_lang_rules.Constraint -> Either.Right (child, parent)
           | Prepended
           | Appended -> Either.Left (child, parent))
  in
  ( graph,
    {
      GE.modules =
        List.map
          (fun (fi : PI.Types.file_info) ->
            { GE.module_file = fi.fi_file;
              module_name = Names.Module_qn.to_string fi.fi_module_path })
          st.files;
      classes =
        List.map
          (fun (ci : PI.Types.class_info) ->
            { GE.class_id = ci.ci_id;
              class_name = Names.Class_qn.to_string ci.ci_qn;
              class_kind = ci.ci_class_kind })
          st.classes;
      methods;
      contains;
      inherits;
      superclass_constraints;
      imports;
      unresolved = unresolved_calls graph st.file_structure.unresolved;
    },
    st.failures,
    st.partially_parsed )
