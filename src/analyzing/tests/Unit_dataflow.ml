open Common
open Fpath_.Operators

let t = Testo.create

(*****************************************************************************)
(* Unit tests *)
(*****************************************************************************)

let timeout_secs = 1.0

(* ran from the root of the semgrep repository *)
let tests_path = "tests"

(* The IL statements of a program, nested statements included, in the
   order of the program *)
let il_stmts (parse_program : Fpath.t -> AST_generic.program) (lang : Lang.t)
    (suffix : string) (text : string) : IL.stmt list =
  UTmp.with_temp_file ~contents:text ~suffix (fun (file : Fpath.t) ->
      let ast = parse_program file in
      Naming_AST.resolve lang ast;
      let rec flatten (ss : IL.stmt list) : IL.stmt list =
        List.concat_map
          (fun (st : IL.stmt) ->
            st
            ::
            (match st.s with
            | IL.If (_, _, ss1, ss2) -> flatten ss1 @ flatten ss2
            | IL.Loop (_, _, ss1) -> flatten ss1
            | IL.Try (ss1, catches, ss2, ss3) ->
                flatten ss1 @ flatten ss2 @ flatten ss3
                @ List.concat_map
                    (fun ((_, ss) : IL.name * IL.stmt list) -> flatten ss)
                    catches
            | _ -> []))
          ss
      in
      (* the statements of the program, and the bodies of its functions *)
      List.concat_map
        (fun (st : AST_generic.stmt) ->
          match st.s with
          | DefStmt (_, FuncDef fdef) ->
              flatten (AST_to_IL.function_definition lang fdef).fbody
          | _ -> flatten (AST_to_IL.stmt lang st))
        ast)

(* The number of IL statements of a program, those of nested statements
   included *)
let il_size (parse_program : Fpath.t -> AST_generic.program) (text : string)
    : int =
  List.length (il_stmts parse_program Lang.Bash ".bash" text)

(* The IL of a pipeline of n assignments, of n nested subshells and of n
   nested pipelines grows linearly with n: doubling n at most doubles it,
   up to a constant. *)
let subshell_tests (parse_program : Fpath.t -> AST_generic.program) :
    Testo.t list =
  let pipeline (n : int) : string =
    List.init n (fun (i : int) -> spf "v%d=$x" i) |> String.concat " |\n"
  in
  let nested (sep : string) (n : int) : string =
    String.concat "" (List.init n (fun (i : int) -> spf "( v%d=$x %s\n" i sep))
    ^ "true" ^ String.concat "" (List.init n (fun (_ : int) -> " )"))
  in
  let linear (name : string) (program : int -> string) : Testo.t =
    t name (fun () ->
        let size (n : int) : int =
          il_size parse_program ("x=$(source)\n" ^ program n ^ "\nsink \"$x\"\n")
        in
        let small = size 100 and large = size 200 in
        if large > (2 * small) + 50 then
          failwith (spf "IL size %d for n = 100, %d for n = 200" small large))
  in
  Testo.categorize "subshells"
    [
      linear "a pipeline of n assignments" pipeline;
      linear "n nested subshells" (nested ";");
      linear "n nested pipelines" (nested "|");
    ]

(* Each command of a Bash pipeline runs in one subshell, whatever its
   pipes; a Hack pipe '|>' runs no subshell *)
let pipeline_tests (parse_program : Fpath.t -> AST_generic.program) :
    Testo.t list =
  let subshells (lang : Lang.t) (suffix : string) (text : string) : int =
    il_stmts parse_program lang suffix text
    |> List.filter (fun (st : IL.stmt) ->
           match st.s with
           | IL.Label ((name, _), _) -> String.equal name "__subshell_enter"
           | _ -> false)
    |> List.length
  in
  Testo.categorize "pipelines"
    [
      t "a |& b | c has a subshell per command" (fun () ->
          let n = subshells Lang.Bash ".bash" "a |& b | c\n" in
          if not (Int.equal n 3) then failwith (spf "%d subshells" n));
      t "a Hack pipe has no subshell" (fun () ->
          let text =
            "<?hh\nfunction f($x) { $y = $x |> g($$) |> h($$); }\n"
          in
          let n = subshells Lang.Hack ".hack" text in
          if List_.null (il_stmts parse_program Lang.Hack ".hack" text) then
            failwith "no IL";
          if not (Int.equal n 0) then failwith (spf "%d subshells" n));
    ]

(* A word of n brace expansions '{a,bb}' expands to 2^n words and a
   sequence '{1..N}' to N words: their IL grows linearly with n and does not
   depend on N *)
let brace_tests (parse_program : Fpath.t -> AST_generic.program) :
    Testo.t list =
  let groups (n : int) : string =
    String.concat "" (List.init n (fun (_ : int) -> "{a,bb}"))
  in
  Testo.categorize "brace expansions"
    [
      t "the IL of n groups grows linearly" (fun () ->
          let size (n : int) : int =
            il_size parse_program ("sink " ^ groups n ^ "\n")
          in
          let small = size 1000 and large = size 2000 in
          if large > (2 * small) + 50 then
            failwith (spf "IL size %d for n = 1000, %d for n = 2000" small large));
      t "the IL of a huge sequence is small" (fun () ->
          let size = il_size parse_program "sink {1..100000000000000}\n" in
          if size > 20 then failwith (spf "IL size %d" size));
    ]

let tests (caps : < Cap.time_limit >)
    (parse_program : Fpath.t -> AST_generic.program) : Testo.t list =
  subshell_tests parse_program
  @ pipeline_tests parse_program
  @ brace_tests parse_program
  @ Testo.categorize "dataflow_python"
    [
      (* Just checking that it terminates without crashing. *)
      t "regression files" (fun () ->
          let dir = Filename.concat tests_path "dataflow/python" in
          let files = Common2.glob (spf "%s/*.py" dir) in
          files |> Fpath_.of_strings
          |> List.iter (fun file ->
                 let ast = parse_program file in
                 let lang = Lang.lang_of_filename_exn file in
                 Naming_AST.resolve ~mark_types_and_modules:true lang ast;
                 match
                   Time_limit.set_timeout caps ~name:"cst_prop" timeout_secs
                     (fun () ->
                       Constant_propagation.propagate_basic lang ast;
                       Constant_propagation.propagate_dataflow lang ast)
                 with
                 | Some res -> res
                 | None ->
                     failwith
                       (spf
                          "constant propagation should finish in less than \
                           %gs: %s"
                          timeout_secs !!file)));
    ]
