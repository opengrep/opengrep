open Common
open Fpath_.Operators

let t = Testo.create

(*****************************************************************************)
(* Unit tests *)
(*****************************************************************************)

let timeout_secs = 1.0

(* ran from the root of the semgrep repository *)
let tests_path = "tests"

(* The number of IL statements of a program, those of nested statements
   included *)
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

let il_size (parse_program : Fpath.t -> AST_generic.program) (text : string)
    : int =
  List.length (il_stmts parse_program Lang.Bash ".bash" text)

(* Each label of the IL of a program whose loops have conditions with labels
   is defined once *)
let label_tests (parse_program : Fpath.t -> AST_generic.program) :
    Testo.t list =
  let unique (name : string) (lang : Lang.t) (suffix : string) (text : string)
      : Testo.t =
    t name (fun () ->
        let labels =
          il_stmts parse_program lang suffix text
          |> List.filter_map (fun (st : IL.stmt) ->
                 match st.s with
                 | IL.Label (_, sid) -> Some sid
                 | _ -> None)
        in
        let rec duplicate (sids : AST_generic.SId.t list) : bool =
          match sids with
          | [] -> false
          | sid :: rest ->
              List.exists (AST_generic.SId.equal sid) rest || duplicate rest
        in
        if duplicate labels then failwith "a label is defined twice")
  in
  Testo.categorize "labels"
    [
      unique "a subshell in a while condition" Lang.Bash ".bash"
        "while ( x=$(source); return ); do :; done\n";
      unique "a subshell in an until condition" Lang.Bash ".bash"
        "until ( return ); do :; done\n";
      unique "a case in a while condition" Lang.Bash ".bash"
        "while case $x in a) y ;;& b) z ;; esac; do :; done\n";
      unique "a when in a Kotlin while condition" Lang.Kotlin ".kt"
        "fun f(x: Int) { while (when (x) { 1 -> true; else -> false }) { g() } }\n";
      unique "a subshell in a C-style for condition" Lang.Bash ".bash"
        "for ((i = 0; $( (return) ); i++)); do :; done\n";
    ]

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
   sequence '{1..N}' to N words: their IL, and the words that the matcher
   lists for a pattern of 2 words, grow linearly with n and do not depend on
   N *)
let brace_tests (parse_program : Fpath.t -> AST_generic.program) :
    Testo.t list =
  let groups (n : int) : string =
    String.concat "" (List.init n (fun (_ : int) -> "{a,bb}"))
  in
  let argument (text : string) : AST_generic.expr =
    UTmp.with_temp_file ~contents:text ~suffix:".bash" (fun (file : Fpath.t) ->
        match parse_program file with
        | [
         {
           s =
             ExprStmt
               ({ e = Call (_, (_, [ _; AST_generic.Arg word ], _)); _ }, _);
           _;
         };
        ] ->
            word
        | _ -> failwith "not a command of one argument")
  in
  (* the text of a listed word *)
  let texts (w : AST_generic.expr) : string =
    match w.e with
    | L (String (_, (text, _), _)) -> text
    | OtherExpr ((kind, _), [])
      when String.equal kind AST_generic_helpers.shell_brace_gap_kind ->
        "<gap>"
    | _ -> "<word>"
  in
  let seconds (f : unit -> unit) : float =
    let start = Unix.gettimeofday () in
    f ();
    Unix.gettimeofday () -. start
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
      t "listing the words of n groups takes linear time" (fun () ->
          let words (n : int) : string list =
            match
              AST_generic_helpers.shell_word_list_expansion 2
                [ argument ("sink " ^ groups n ^ "\n") ]
            with
            | Some words -> List.map texts words
            | None -> failwith "no expansion"
          in
          let time (n : int) : float =
            seconds (fun () ->
                let all_a = String.make n 'a' in
                match words n with
                | [ first; _; "<gap>"; _; last ] ->
                    if
                      not
                        (String.equal first all_a
                        && String.equal last
                             (String.concat ""
                                (List.init n (fun (_ : int) -> "bb"))))
                    then failwith (spf "words %s ... %s" first last)
                | words -> failwith (String.concat " " words))
          in
          let small = time 2000 and large = time 4000 in
          if large > (4. *. small) +. 0.05 then
            failwith (spf "%.3fs for n = 2000, %.3fs for n = 4000" small large));
      t "listing the words of a huge sequence takes no time" (fun () ->
          let elapsed =
            seconds (fun () ->
                match
                  AST_generic_helpers.shell_word_list_expansion 2
                    [ argument "sink x{1..100000000000000}\n" ]
                with
                | Some words -> (
                    match List.map texts words with
                    | [
                     "x1";
                     "x2";
                     "<gap>";
                     "x99999999999999";
                     "x100000000000000";
                    ] ->
                        ()
                    | words -> failwith (String.concat " " words))
                | None -> failwith "no expansion")
          in
          if elapsed > 0.05 then failwith (spf "%.3fs" elapsed));
    ]

let tests (caps : < Cap.time_limit >)
    (parse_program : Fpath.t -> AST_generic.program) : Testo.t list =
  subshell_tests parse_program @ label_tests parse_program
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
                 Naming_AST.resolve lang ast;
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
