(* Tests of Dataflow_liveness on the CFGs of the functions of programs: a
   temporary that it reports dead after a node is mentioned by no node that
   the node reaches, a lambda reports no temporary of its enclosing
   functions, and every other temporary is reported at some node. *)

module G = AST_generic

let t = Testo.create

type mentions = {
  (* the names that the IL of a node mentions *)
  mentioned : IL.NameSet.t;
  (* those that it mentions in the definition of a lambda *)
  captured : IL.NameSet.t;
  (* those that it mentions outside the definitions of lambdas *)
  outside : IL.NameSet.t;
}

class ['self] mentions_visitor =
  object (_self : 'self)
    inherit [_] IL.iter as super

    method! visit_name ((in_lambda, acc) : bool * mentions ref)
        (name : IL.name) =
      let { mentioned; captured; outside } = !acc in
      acc :=
        {
          mentioned = IL.NameSet.add name mentioned;
          captured =
            (if in_lambda then IL.NameSet.add name captured else captured);
          outside =
            (if in_lambda then outside else IL.NameSet.add name outside);
        }

    method! visit_Lambda ((_, acc) : bool * mentions ref)
        (fdef : IL.function_definition) =
      super#visit_Lambda (true, acc) fdef
  end

let mentions_of_node (node : IL.node) : mentions =
  let acc =
    ref
      {
        mentioned = IL.NameSet.empty;
        captured = IL.NameSet.empty;
        outside = IL.NameSet.empty;
      }
  in
  (new mentions_visitor)#visit_node (false, acc) node;
  !acc

(* The CFGs of the functions that [text] defines at its top level *)
let function_cfgs (parse_program : Fpath.t -> G.program) (lang : Lang.t)
    (suffix : string) (text : string) : IL.fun_cfg list =
  UTmp.with_temp_file ~contents:text ~suffix (fun (file : Fpath.t) ->
      let ast = parse_program file in
      Naming_AST.resolve ~mark_types_and_modules:true lang ast;
      List.filter_map
        (fun (st : G.stmt) ->
          match st.s with
          | G.DefStmt (_, G.FuncDef fdef) ->
              Some
                (CFG_build.cfg_of_fdef (AST_to_IL.function_definition lang fdef)
                |> Dataflow_liveness.of_fun_cfg)
          | _ -> None)
        ast)

(* The nodes reachable from the successors of [ni] *)
let reached_from_successors (cfg : IL.cfg) (ni : IL.nodei) : CFG.NodeiSet.t =
  let rec visit (seen : CFG.NodeiSet.t) (todo : IL.nodei list) :
      CFG.NodeiSet.t =
    match todo with
    | [] -> seen
    | n :: rest ->
        let next =
          CFG.successors cfg n
          |> List.filter_map (fun ((si, _) : IL.nodei * IL.edge) ->
                 if CFG.NodeiSet.mem si seen then None else Some si)
        in
        visit
          (List.fold_left
             (fun (s : CFG.NodeiSet.t) (si : IL.nodei) -> CFG.NodeiSet.add si s)
             seen next)
          (next @ rest)
  in
  visit CFG.NodeiSet.empty [ ni ]

(* Checks the liveness of the temporaries that Dataflow_liveness.of_fun_cfg
   stores in [fun_cfg] and in the CFGs of its lambdas, where [enclosing]
   holds the parameters of the functions that enclose [fun_cfg] and the
   names that they mention outside lambdas; fails with the first
   violation *)
let rec check_cfg (enclosing : IL.NameSet.t) (fun_cfg : IL.fun_cfg) : unit =
  let cfg = fun_cfg.cfg in
  let params =
    List.filter_map IL_helpers.pname_of_param fun_cfg.params
    |> IL.NameSet.of_list
  in
  let liveness =
    match fun_cfg.liveness with
    | Some (liveness : Dataflow_liveness.t) -> liveness
    | None -> failwith "a CFG without its liveness"
  in
  let nodes = CFG.NodeiSet.elements cfg.reachable in
  let mentions =
    List.map
      (fun (ni : IL.nodei) -> (ni, mentions_of_node (cfg.graph#nodes#assoc ni)))
      nodes
  in
  let mentioned_at (ni : IL.nodei) : IL.NameSet.t =
    match
      List.find_opt
        (fun ((nj, _) : IL.nodei * mentions) -> Int.equal nj ni)
        mentions
    with
    | Some ((_, { mentioned; _ }) : IL.nodei * mentions) -> mentioned
    | None -> failwith "a reachable node without its mentions"
  in
  let union_of (field : mentions -> IL.NameSet.t) (init : IL.NameSet.t) :
      IL.NameSet.t =
    List.fold_left
      (fun (acc : IL.NameSet.t) ((_, m) : IL.nodei * mentions) ->
        IL.NameSet.union (field m) acc)
      init mentions
  in
  let captured =
    union_of (fun (m : mentions) -> m.captured) IL.NameSet.empty
  in
  let lambdas_enclosing =
    union_of
      (fun (m : mentions) -> m.outside)
      (IL.NameSet.union enclosing params)
  in
  IL.NameMap.iter
    (fun _ (lambda : IL.fun_cfg) -> check_cfg lambdas_enclosing lambda)
    fun_cfg.lambdas;
  let reported =
    List.fold_left
      (fun (acc : IL.NameSet.t) (ni : IL.nodei) ->
        let reached = reached_from_successors cfg ni in
        Dataflow_liveness.dead_after liveness ni
        |> List.fold_left
             (fun (acc : IL.NameSet.t) (var : IL.name) ->
               if not (G.SId.is_temp var.sid) then
                 failwith (IL.str_of_name var ^ " is not a temporary");
               if IL.NameSet.mem var params then
                 failwith (IL.str_of_name var ^ " is excluded");
               if IL.NameSet.mem var enclosing then
                 failwith
                   (IL.str_of_name var
                   ^ " is a temporary of an enclosing function");
               if IL.NameSet.mem var captured then
                 failwith (IL.str_of_name var ^ " is mentioned in a lambda");
               CFG.NodeiSet.iter
                 (fun (si : IL.nodei) ->
                   if IL.NameSet.mem var (mentioned_at si) then
                     failwith
                       (Printf.sprintf
                          "%s is reported dead after node %d, but node %d \
                           mentions it"
                          (IL.str_of_name var) ni si))
                 reached;
               IL.NameSet.add var acc)
             acc)
      IL.NameSet.empty nodes
  in
  let temporaries =
    union_of (fun (m : mentions) -> m.mentioned) IL.NameSet.empty
    |> IL.NameSet.filter (fun (n : IL.name) -> G.SId.is_temp n.sid)
  in
  IL.NameSet.iter
    (fun (var : IL.name) ->
      if
        (not (IL.NameSet.mem var reported))
        && (not (IL.NameSet.mem var captured))
        && (not (IL.NameSet.mem var params))
        && not (IL.NameSet.mem var enclosing)
      then failwith (IL.str_of_name var ^ " is never reported dead"))
    temporaries;
  if IL.NameSet.is_empty reported then failwith "no temporary is reported dead"

let python_program =
  {|
def branches_and_loops(a, b):
    x = g(h(a), k(b))
    if p(q(x)):
        y = m(n(x))
    else:
        y = r(s(b))
    for i in t(u(y)):
        z = v(w(i))
        if c(d(z)):
            break
        e(f(z))
    while o(j(z)):
        z = l(l(z))
    return z

def closure(a):
    cb = lambda: o(c(a))
    run(cb)
    return f(g(a))

def handlers(a):
    try:
        e = d(h(a))
    except E as err:
        log(j(err))
    finally:
        done(k(a))
    return e
|}

let javascript_program =
  {|
function branches(a, b) {
  let x = g(h(a), k(b));
  switch (p(q(x))) {
    case 1: x = m(n(x)); break;
    default: x = r(s(b));
  }
  do { x = l(l(x)); } while (o(j(x)));
  const f2 = (y) => w(v(y, x));
  return f2(t(u(a)));
}
|}

let go_program =
  {|
package main

func loops(a int) int {
	x := g(h(a))
	for i := 0; i < k(m(x)); i++ {
		x = n(o(x, i))
		if p(q(x)) {
			continue
		}
		r(s(x))
	}
	return t(u(x))
}
|}

(* The block yields to the block of the method, a parameter of the method
   whose sid is a temporary *)
let ruby_program =
  {|
def each_twice(items)
  items.each { |x| yield f(g(x)) }
  h(k(items))
end
|}

(* Whether the IL of a lambda of [fun_cfg] mentions a parameter of
   [fun_cfg] whose sid is a temporary *)
let lambda_mentions_temporary_param (fun_cfg : IL.fun_cfg) : bool =
  let temporary_params =
    List.filter_map IL_helpers.pname_of_param fun_cfg.params
    |> List.filter (fun (name : IL.name) -> G.SId.is_temp name.sid)
    |> IL.NameSet.of_list
  in
  IL.NameMap.exists
    (fun _ (lambda : IL.fun_cfg) ->
      CFG.NodeiSet.exists
        (fun (ni : IL.nodei) ->
          let { mentioned; _ } =
            mentions_of_node (lambda.cfg.graph#nodes#assoc ni)
          in
          not (IL.NameSet.disjoint mentioned temporary_params))
        lambda.cfg.reachable)
    fun_cfg.lambdas

let tests (parse_program : Fpath.t -> G.program) : Testo.t list =
  let check (name : string) (lang : Lang.t) (suffix : string) (text : string) :
      Testo.t =
    t name (fun () ->
        match function_cfgs parse_program lang suffix text with
        | [] -> failwith "no function"
        | cfgs -> List.iter (check_cfg IL.NameSet.empty) cfgs)
  in
  Testo.categorize "dataflow liveness"
    [
      check "python" Lang.Python ".py" python_program;
      check "javascript" Lang.Js ".js" javascript_program;
      check "go" Lang.Go ".go" go_program;
      check "ruby" Lang.Ruby ".rb" ruby_program;
      t "a block of the ruby program mentions the block of its method"
        (fun () ->
          if
            not
              (List.exists lambda_mentions_temporary_param
                 (function_cfgs parse_program Lang.Ruby ".rb" ruby_program))
          then
            failwith "no block mentions a temporary parameter of its method");
      t "an excluded temporary is not reported" (fun () ->
          function_cfgs parse_program Lang.Python ".py" python_program
          |> List.iter (fun (fun_cfg : IL.fun_cfg) ->
                 let liveness =
                   Dataflow_liveness.of_cfg
                     ~excluded:(fun (_ : IL.name) -> true)
                     fun_cfg.cfg
                 in
                 CFG.NodeiSet.iter
                   (fun (ni : IL.nodei) ->
                     match Dataflow_liveness.dead_after liveness ni with
                     | [] -> ()
                     | _ :: _ -> failwith "an excluded temporary is reported")
                   fun_cfg.cfg.reachable));
    ]
