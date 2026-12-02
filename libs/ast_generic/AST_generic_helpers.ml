(* Yoann Padioleau
 *
 * Copyright (C) 2019-2021 Semgrep Inc.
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
open AST_generic
module G = AST_generic
module Log = Log_ast_generic.Log

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* Helpers to build or convert AST_generic elements.
 *
 * The very often used helper functions are actually in AST_generic.ml at
 * the end (e.g., AST_generic.basic_entity).
 * This module is for the more rarely used helpers.
 *)

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

let str_of_ident = fst

let code_point_of_text (text : string) : int option =
  if Int.equal (String.length text) 0 then None
  else
    let decoded = String.get_utf_8_uchar text 0 in
    if
      Uchar.utf_decode_is_valid decoded
      && Int.equal (Uchar.utf_decode_length decoded) (String.length text)
    then Some (Uchar.to_int (Uchar.utf_decode_uchar decoded))
    else None

let code_point_of_quoted_text (text : string) : int option =
  let len = String.length text in
  if len >= 3 && Char.equal text.[0] '\'' && Char.equal text.[len - 1] '\''
  then code_point_of_text (String.sub text 1 (len - 2))
  else None

let name_of_ids_with_opt_typeargs xs =
  match List.rev xs with
  | [] -> failwith "name_of_ids_with_opt_typeargs: empty ids"
  | [ (x, None) ] -> Id (x, empty_id_info ())
  | (x, topt) :: xs ->
      let qualif = if xs =*= [] then None else Some (QDots (xs |> List.rev)) in
      IdQualified
        {
          name_last = (x, topt);
          name_middle = qualif;
          name_top = None;
          name_info = empty_id_info ();
        }

(* internal *)
let name_to_qualifier = function
  | Id (id, _idinfo) -> [ (id, None) ]
  | IdQualified { name_last = id, topt; name_middle = qu; _ } ->
      let rest =
        match qu with
        | None -> []
        | Some (QDots xs) -> xs
        (* TODO, raise exn? *)
        | Some (QExpr _) -> []
      in
      rest @ [ (id, topt) ]

(* used for Parse_csharp_tree_sitter.ml
 * less: could move there? *)
let add_id_opt_type_args_to_name name (id, topt) =
  let qdots = name_to_qualifier name in
  IdQualified
    {
      name_last = (id, topt);
      name_middle = Some (QDots qdots);
      name_top = None;
      name_info = empty_id_info () (* TODO reuse from name?*);
    }

(* used for Parse_hack_tree_sitter.ml
 * less: could move there? *)
let add_type_args_to_name name type_args =
  match name with
  | Id (ident, id_info) ->
      (* Only IdQualified supports typeargs *)
      IdQualified
        {
          name_last = (ident, Some type_args);
          name_middle = None;
          name_top = None;
          name_info = id_info;
        }
  | IdQualified qualified_info -> (
      match qualified_info.name_last with
      | _id, Some _x ->
          IdQualified qualified_info
          (* TODO: Enable raise Impossible *)
          (* raise Impossible *)
          (* Never should have to overwrite type args, but also doesn't make sense to merge *)
      | id, None ->
          IdQualified { qualified_info with name_last = (id, Some type_args) })

let add_type_args_opt_to_name name topt =
  match topt with
  | None -> name
  | Some t -> add_type_args_to_name name t

(* NOTE: [~hidden] flags only the envelope; inner qualifier idents
   in [name_middle] are not marked hidden. Current prefilter visitor
   short-circuits at the envelope so this is fine — keep in mind if
   you add a visitor that descends into [name_middle]. *)
let name_of_ids ?name_top ?(case_insensitive = false) ?(hidden = false) xs =
  match List.rev xs with
  | [] -> failwith "name_of_ids: empty ids"
  | [ x ] when Option.is_none name_top ->
    Id (x, empty_id_info ~case_insensitive ~hidden ())
  | x :: xs ->
      let qualif =
        if xs =*= [] then None
        else Some (QDots (xs |> List.rev |> List_.map (fun id -> (id, None))))
      in
      IdQualified
        {
          name_last = (x, None);
          name_middle = qualif;
          name_top;
          name_info = empty_id_info ~case_insensitive ~hidden ();
        }

let add_suffix_to_name suffix name =
  match name with
  | Id (first_id, _) -> name_of_ids [ first_id; suffix ]
  | IdQualified ({ name_last; name_middle; _ } as q_info) ->
      let new_name_middle =
        match name_middle with
        | Some (QDots qualifiers) -> Some (G.QDots (qualifiers @ [ name_last ]))
        | Some (QExpr (expr, tok)) ->
            Some (G.QExpr ({ expr with e = N name }, tok))
        | None -> Some (G.QDots [ name_last ])
      in
      IdQualified
        {
          q_info with
          name_last = (suffix, None);
          name_middle = new_name_middle;
        }

let name_of_id ?(case_insensitive = false) ?(hidden = false) id =
  Id (id, empty_id_info ~case_insensitive ~hidden ())

let name_of_dot_access e =
  let rec fetch_ids = function
    | G.N (G.Id (x, _)) -> Some [ x ]
    | G.N (G.IdQualified { name_last; name_middle; _ }) ->
        let* name_middle =
          match name_middle with
          | None -> Some []
          | Some (QDots xs) -> Some (List_.map (fun (id, _) -> id) xs)
          | Some (QExpr _) -> None
        in
        let name_last = fst name_last in
        Some (name_middle @ [ name_last ])
    | G.DotAccess (e1, _, G.FN (G.Id (x, _))) ->
        let* xs = fetch_ids e1.e in
        Some (xs @ [ x ])
    | ___else___ -> None
  in
  let* xs = fetch_ids e.e in
  Some (name_of_ids xs)

let name_of_entity_name (en : entity_name) : name option =
  match en with
  | EN name -> Some name
  | EDynamic ({ e = DotAccess _; _ } as e) -> name_of_dot_access e
  | EDynamic _
  | EPattern _
  | OtherEntity _ ->
      None

(* TODO: you should not need to use that. This is mostly because
 * Constructor and PatConstructor currently takes a dotted_ident instead
 * of a name, and because module_name accepts only DottedName
 * but C# and C++ allow names.
 *)
let dotted_ident_of_name (n : name) : dotted_ident =
  match n with
  | Id (id, _) -> [ id ]
  | IdQualified { name_last = ident, _toptTODO; name_middle; _ } ->
      let before =
        match name_middle with
        (* we skip the type parts in ds ... *)
        | Some (QDots ds) -> ds |> List_.map fst
        | Some (QExpr _) ->
            Log.warn (fun m -> m "unexpected qualifier type");
            []
        | None -> []
      in
      before @ [ ident ]

(* Duplicate of the one in AST_generic, but with an optimisation
 * we cannot do there because tests would fail. Leaving this here
 * for now. *)
let expr_to_stmt e =
  match e.e with
  | StmtExpr stmt -> stmt
  | _ -> ExprStmt (e, sc) |> G.s

type shell_construct =
  | Command
  | Coproc
  | Expand
  | Var_names
  | Array_keys
  | Concat
  | Quoted_concat
  | Translate
  | Cmd_subst
  | Proc_subst
  | Proc_subst_out
  | Proc_subst_temp
  | Redirect
  | Arithm_exp
  | Arithm_cmd
  | Test
  | Time
  | Brace_exp
  | Brace_seq

let shell_constructs : shell_construct list =
  [
    Command;
    Coproc;
    Expand;
    Var_names;
    Array_keys;
    Concat;
    Quoted_concat;
    Translate;
    Cmd_subst;
    Proc_subst;
    Proc_subst_out;
    Proc_subst_temp;
    Redirect;
    Arithm_exp;
    Arithm_cmd;
    Test;
    Time;
    Brace_exp;
    Brace_seq;
  ]

let shell_callee_id (construct : shell_construct) : string =
  match construct with
  | Command -> "!sh_cmd!"
  | Coproc -> "!sh_coproc!"
  | Expand -> "!sh_expand!"
  | Var_names -> "!sh_var_names!"
  | Array_keys -> "!sh_array_keys!"
  | Concat -> "!sh_concat!"
  | Quoted_concat -> "!sh_quoted_concat!"
  | Translate -> "!sh_translate!"
  | Cmd_subst -> "!sh_cmd_subst!"
  | Proc_subst -> "!sh_proc_subst!"
  | Proc_subst_out -> "!sh_proc_subst_out!"
  | Proc_subst_temp -> "!sh_proc_subst_temp!"
  | Redirect -> "!sh_redirect!"
  | Arithm_exp -> "!sh_arithm_exp!"
  | Arithm_cmd -> "!sh_arithm_cmd!"
  | Test -> "!sh_test!"
  | Time -> "!sh_time!"
  | Brace_exp -> "!sh_brace_exp!"
  | Brace_seq -> "!sh_brace_seq!"

let shell_construct_of_callee (callee : expr) : shell_construct option =
  match callee.e with
  | N (Id ((name, _), { id_flags; _ })) when IdFlags.is_hidden !id_flags -> (
      (* the inverse of shell_callee_id *)
      match name with
      | "!sh_cmd!" -> Some Command
      | "!sh_coproc!" -> Some Coproc
      | "!sh_expand!" -> Some Expand
      | "!sh_var_names!" -> Some Var_names
      | "!sh_array_keys!" -> Some Array_keys
      | "!sh_concat!" -> Some Concat
      | "!sh_quoted_concat!" -> Some Quoted_concat
      | "!sh_translate!" -> Some Translate
      | "!sh_cmd_subst!" -> Some Cmd_subst
      | "!sh_proc_subst!" -> Some Proc_subst
      | "!sh_proc_subst_out!" -> Some Proc_subst_out
      | "!sh_proc_subst_temp!" -> Some Proc_subst_temp
      | "!sh_redirect!" -> Some Redirect
      | "!sh_arithm_exp!" -> Some Arithm_exp
      | "!sh_arithm_cmd!" -> Some Arithm_cmd
      | "!sh_test!" -> Some Test
      | "!sh_time!" -> Some Time
      | "!sh_brace_exp!" -> Some Brace_exp
      | "!sh_brace_seq!" -> Some Brace_seq
      | _ -> None)
  | _ -> None

let shell_glob_kind : string = "glob"
let shell_tilde_kind : string = "tilde"
let shell_until_kind : string = "until"
let shell_pattern_kind : string = "pattern"
let shell_regex_kind : string = "regex"

type shell_input =
  | Shell_input_value
  | Shell_input_file
  | Shell_input_descriptor

type shell_output = Shell_output_file | Shell_output_descriptor

type shell_redirection_operator =
  | Rdr_out
  | Rdr_append
  | Rdr_in
  | Rdr_in_out
  | Rdr_dup_in
  | Rdr_dup_out
  | Rdr_clobber
  | Rdr_append_clobber
  | Rdr_heredoc
  | Rdr_heredoc_tabs
  | Rdr_herestring
  | Rdr_all
  | Rdr_all_clobber
  | Rdr_append_all
  | Rdr_append_all_clobber

let shell_redirection_operator_text (op : shell_redirection_operator) : string =
  match op with
  | Rdr_out -> ">"
  | Rdr_append -> ">>"
  | Rdr_in -> "<"
  | Rdr_in_out -> "<>"
  | Rdr_dup_in -> "<&"
  | Rdr_dup_out -> ">&"
  | Rdr_clobber -> ">|"
  | Rdr_append_clobber -> ">>|"
  | Rdr_heredoc -> "<<"
  | Rdr_heredoc_tabs -> "<<-"
  | Rdr_herestring -> "<<<"
  | Rdr_all -> "&>"
  | Rdr_all_clobber -> "&>|"
  | Rdr_append_all -> "&>>"
  | Rdr_append_all_clobber -> "&>>|"

let shell_redirection_key (descriptor : string option)
    (op : shell_redirection_operator) : string =
  Option.value ~default:"" descriptor ^ shell_redirection_operator_text op

let shell_redirection_of_key (key : string) :
    (string option * shell_redirection_operator) option =
  (* the descriptor: digits, or a name in braces *)
  let descriptor_end =
    if String.starts_with ~prefix:"{" key then
      match String.index_opt key '}' with
      | Some i -> i + 1
      | None -> 0
    else
      let rec digits (i : int) : int =
        if i < String.length key && key.[i] >= '0' && key.[i] <= '9' then
          digits (i + 1)
        else i
      in
      digits 0
  in
  let descriptor =
    if Int.equal descriptor_end 0 then None
    else Some (String.sub key 0 descriptor_end)
  in
  let operator =
    match
      String.sub key descriptor_end (String.length key - descriptor_end)
    with
    | ">" -> Some Rdr_out
    | ">>" -> Some Rdr_append
    | "<" -> Some Rdr_in
    | "<>" -> Some Rdr_in_out
    | "<&" -> Some Rdr_dup_in
    | ">&" -> Some Rdr_dup_out
    | ">|" -> Some Rdr_clobber
    | ">>|" -> Some Rdr_append_clobber
    | "<<" -> Some Rdr_heredoc
    | "<<-" -> Some Rdr_heredoc_tabs
    | "<<<" -> Some Rdr_herestring
    | "&>" -> Some Rdr_all
    | "&>|" -> Some Rdr_all_clobber
    | "&>>" -> Some Rdr_append_all
    | "&>>|" -> Some Rdr_append_all_clobber
    | _ -> None
  in
  Option.map
    (fun (op : shell_redirection_operator) -> (descriptor, op))
    operator

let shell_input_of_redirection (key : string) : shell_input option =
  match shell_redirection_of_key key with
  | Some ((None | Some "0"), op) -> (
      match op with
      | Rdr_heredoc
      | Rdr_heredoc_tabs
      | Rdr_herestring ->
          Some Shell_input_value
      | Rdr_in
      | Rdr_in_out ->
          Some Shell_input_file
      | Rdr_dup_in -> Some Shell_input_descriptor
      | Rdr_out
      | Rdr_append
      | Rdr_dup_out
      | Rdr_clobber
      | Rdr_append_clobber
      | Rdr_all
      | Rdr_all_clobber
      | Rdr_append_all
      | Rdr_append_all_clobber ->
          None)
  | Some (Some _, _)
  | None ->
      None

let shell_output_of_redirection (key : string) : shell_output option =
  match shell_redirection_of_key key with
  | Some (descriptor, op) -> (
      match (descriptor, op) with
      | ( (None | Some "1"),
          (Rdr_out | Rdr_append | Rdr_clobber | Rdr_append_clobber) )
      | ( None,
          (Rdr_all | Rdr_all_clobber | Rdr_append_all | Rdr_append_all_clobber)
        ) ->
          Some Shell_output_file
      | (None | Some "1"), Rdr_dup_out -> Some Shell_output_descriptor
      | _ -> None)
  | None -> None

let shell_builtin_ignores_stdin (name : string) : bool =
  List.exists (String.equal name)
    [
      "echo"; "printf"; "true"; "false"; ":"; "test"; "["; "cd"; "pwd";
      "export"; "unset"; "shift"; "set"; "local"; "declare"; "typeset";
      "readonly"; "alias"; "unalias"; "type"; "hash"; "umask"; "wait";
      "kill"; "trap"; "getopts"; "let";
    ]

(* Whether a word is an option of a command, '-x' or '+x', as getopt reads
   them *)
let shell_option (word : string option) : bool =
  match word with
  | Some w ->
      String.length w >= 2 && (Char.equal w.[0] '-' || Char.equal w.[0] '+')
  | None -> false

(* The options and the operands of the words [words] of a command whose
   options that [takes_argument] holds of take the next word as their
   argument, until '--' or the first operand *)
let shell_options_and_operands (takes_argument : string -> bool)
    (words : string option list) : string list * string option list =
  let rec split (options : string list) (words : string option list) =
    match words with
    | Some "--" :: rest -> (List.rev options, rest)
    | (Some opt as word) :: rest when shell_option word -> (
        match rest with
        | _ :: rest when takes_argument opt -> split (opt :: options) rest
        | _ -> split (opt :: options) rest)
    | words -> (List.rev options, words)
  in
  split [] words

(* An option among [options] *)
let one_of (options : string list) (opt : string) : bool =
  List.exists (String.equal opt) options

let shell_interpreter (path : string) : bool =
  one_of [ "sh"; "bash"; "dash"; "ash"; "ksh"; "mksh" ] (Filename.basename path)

let shell_reads_script_from_stdin (args : string option list) : bool =
  (* bash's options: a group of letters '-eo' whose last letter is 'o' or
     'O' takes the next word, as do '--rcfile' and '--init-file'; '-' ends
     the options, as '--' does *)
  let takes_argument (opt : string) : bool =
    if String.starts_with ~prefix:"--" opt then
      one_of [ "--rcfile"; "--init-file" ] opt
    else
      let last = opt.[String.length opt - 1] in
      Char.equal last 'o' || Char.equal last 'O'
  in
  let args =
    List_.map
      (fun (arg : string option) ->
        match arg with
        | Some "-" -> Some "--"
        | arg -> arg)
      args
  in
  let options, operands = shell_options_and_operands takes_argument args in
  let has_short_option (letter : char) : bool =
    List.exists
      (fun (opt : string) ->
        (not (String.starts_with ~prefix:"--" opt))
        && String.contains opt letter)
      options
  in
  (not (has_short_option 'c')) && (List_.null operands || has_short_option 's')

let shell_wrapper_length (words : string option list) : int =
  (* the words of the wrapper [name] before its command, its options and,
     for timeout, its duration; None when it runs no command *)
  let wrapper (name : string) (args : string option list) : int option =
    let skip_options (with_argument : string list) : int option =
      let _, operands = shell_options_and_operands (one_of with_argument) args in
      match operands with
      | [] -> None
      | _ :: _ -> Some (List.length args - List.length operands)
    in
    match name with
    | "sudo" ->
        skip_options
          [ "-u"; "-g"; "-h"; "-p"; "-r"; "-t"; "-U"; "-C"; "-D"; "-T"; "-R" ]
    | "env" ->
        (* its options and the assignments NAME=VALUE before the command *)
        let rec skip (n : int) (args : string option list) : int option =
          match args with
          | Some ("-u" | "-C") :: _ :: rest -> skip (n + 2) rest
          | Some "-S" :: _ -> None
          | Some w :: rest
            when shell_option (Some w) || String.contains w '=' ->
              skip (n + 1) rest
          | Some _ :: _ -> Some n
          | None :: _ -> Some n
          | [] -> None
        in
        skip 0 args
    | "command" ->
        (* 'command -v' and 'command -V' describe the command *)
        if
          List.exists
            (fun (arg : string option) ->
              match arg with
              | Some ("-v" | "-V") -> true
              | _ -> false)
            args
        then None
        else skip_options []
    | "exec" -> skip_options [ "-a" ]
    | "builtin"
    | "nohup" ->
        skip_options []
    | "nice" -> skip_options [ "-n" ]
    | "time" -> skip_options []
    | "timeout" -> (
        match skip_options [ "-s"; "-k"; "--signal"; "--kill-after" ] with
        | Some n when n < List.length args -> Some (n + 1)
        | Some _
        | None ->
            None)
    | _ -> None
  in
  let rec length (n : int) (words : string option list) : int =
    match words with
    | Some name :: args -> (
        match wrapper name args with
        | Some skipped ->
            length (n + 1 + skipped)
              (List.filteri (fun (i : int) _ -> i >= skipped) args)
        | None -> n)
    | None :: _
    | [] ->
        n
  in
  length 0 words

let shell_command_writes_stdout (name : string) (args : string option list) :
    bool =
  let options, operands = shell_options_and_operands (one_of []) args in
  match name with
  | "printf" ->
      not (List.exists (String.starts_with ~prefix:"-v") options)
  (* their lists of variables and of options without operands *)
  | "export"
  | "declare"
  | "local"
  | "readonly"
  | "typeset" ->
      List_.null operands
      || List.exists
           (fun (opt : string) ->
             String.contains opt 'p' || String.contains opt 'f'
             || String.contains opt 'F')
           options
  | "set" -> (
      match args with
      | [] -> true
      | [ Some ("-o" | "+o") ] -> true
      | _ -> false)
  | "alias" ->
      List_.null args
      || List.exists
           (fun (arg : string option) ->
             match arg with
             | Some a -> not (String.contains a '=')
             | None -> true)
           operands
  (* 'cd -' prints the directory; a directory found through CDPATH is
     printed too, which a name relative to the current directory is not *)
  | "cd" -> (
      match operands with
      | [ Some "-" ] -> true
      | _ -> false)
  | "shift"
  | "unset"
  | "true"
  | "false"
  | ":" ->
      false
  | _ -> true

let is_shell_brace_expansion (e : expr) : bool =
  match e.e with
  | Call (callee, _) -> (
      match shell_construct_of_callee callee with
      | Some (Brace_exp | Brace_seq) -> true
      | Some _
      | None ->
          false)
  | _ -> false

let is_shell_brace_word (e : expr) : bool =
  is_shell_brace_expansion e
  ||
  match e.e with
  | Call (callee, (_, args, _)) -> (
      match shell_construct_of_callee callee with
      | Some Concat ->
          List.exists
            (fun (arg : argument) ->
              match arg with
              | Arg part -> is_shell_brace_expansion part
              | ArgKwd _
              | ArgKwdOptional _
              | ArgType _
              | OtherArg _ ->
                  false)
            args
      | Some _
      | None ->
          false)
  | _ -> false

let shell_command_parts (args : argument list) : expr list * expr list =
  List.fold_right
    (fun (arg : argument) ((words, values) : expr list * expr list) ->
      match arg with
      | Arg e -> (e :: words, values)
      | ArgKwdOptional (_, e) -> (words, e :: values)
      | ArgKwd _
      | ArgType _
      | OtherArg _ ->
          (words, values))
    args ([], [])

let is_redirection_stmt (st : stmt) : bool =
  match st.s with
  | OtherStmtWithStmt (OSWS_Redirection, _, _) -> true
  | _ -> false

let is_redirection_expr (e : expr) : bool =
  match e.e with
  | StmtExpr st -> is_redirection_stmt st
  | _ -> false

(* The alternatives of a pattern [x] that [keep] holds of, as a pattern:
   [x] itself, or the alternatives of its operands when [disjuncts] splits
   it, which [disjunction] joins *)
let rec alternatives (keep : 'a -> bool) (disjuncts : 'a -> ('a * 'a) option)
    (disjunction : 'a -> 'a -> 'a) (x : 'a) : 'a option =
  match disjuncts x with
  | None -> if keep x then Some x else None
  | Some (x1, x2) -> (
      let alternatives = alternatives keep disjuncts disjunction in
      match (alternatives x1, alternatives x2) with
      | Some x1, Some x2 -> Some (disjunction x1 x2)
      | Some x, None
      | None, Some x ->
          Some x
      | None, None -> None)

let redirection_alternatives (st : stmt) : stmt option =
  alternatives is_redirection_stmt
    (fun (st : stmt) ->
      match st.s with
      | DisjStmt (st1, st2) -> Some (st1, st2)
      | _ -> None)
    (fun (st1 : stmt) (st2 : stmt) -> DisjStmt (st1, st2) |> G.s)
    st

let redirection_expr_alternatives (e : expr) : expr option =
  alternatives is_redirection_expr
    (fun (e : expr) ->
      match e.e with
      | DisjExpr (e1, e2) -> Some (e1, e2)
      | _ -> None)
    (fun (e1 : expr) (e2 : expr) -> DisjExpr (e1, e2) |> G.e)
    e

let redirected_command (x : any) : stmt option =
  let command (st : stmt) : stmt option =
    match st.s with
    | OtherStmtWithStmt (OSWS_Redirection, _, command) -> Some command
    | _ -> None
  in
  match x with
  | S st -> command st
  | E { e = StmtExpr st; _ } -> command st
  | _ -> None

let is_context_arg (a : argument) : bool =
  match a with
  (* the expression, which a Swift `using:` label, say, does not have *)
  | OtherArg ((tag, _), [ E _ ]) -> String.equal tag using_tag
  | _ -> false

let is_context_param (p : parameter) : bool =
  match p with
  | Param { pattrs; _ } ->
      List.exists
        (fun (attr : attribute) ->
          match attr with
          | OtherAttribute ((tag, _), []) -> String.equal tag using_tag
          | _ -> false)
        pattrs
  | _ -> false

(* A [PatList] / [PatConstructor] holds "map pairs" when every element is a
 * [PatKeyVal] in the canonical [(lookup_key, binding_pattern)] order,
 * possibly wrapped by exactly one [OtherPat("MapPairKeyword" |
 * "MapPairArrow", …)]. That tag is emitted by the Elixir parser to
 * preserve the source-level [:] vs [=>] distinction for rule matching;
 * no other parser uses it, and no parser nests it. *)
let is_map_pair_pattern (p : pattern) : bool =
  match p with
  | PatKeyVal (_, _) -> true
  | OtherPat
      ( (("MapPairKeyword" | "MapPairArrow"), _),
        [ P (PatKeyVal (_, _)) ] ) ->
      true
  | _ -> false

(* The tag of a Java switch rule (`case 1 -> s`) among the cases of its
 * branch: the branch has the form of a switch rule. *)
let is_switch_rule_arrow (c : case) : bool =
  match c with
  | OtherCase (("->", _), []) -> true
  | _ -> false

(* A non-empty list of map pairs ([is_map_pair_pattern]). *)
let is_map_pair_list (ps : pattern list) : bool =
  match ps with
  | [] -> false
  | _ :: _ -> List.for_all is_map_pair_pattern ps

(* The [PatKeyVal] of a map pair, without Elixir's map-pair tag. *)
let unwrap_map_pair_pattern (p : pattern) : pattern =
  match p with
  | OtherPat
      ( (("MapPairKeyword" | "MapPairArrow"), _),
        [ P (PatKeyVal (_, _) as inner) ] ) ->
      inner
  | _ -> p

(* A map pattern whose entries (map pairs and, in a rule, `...`) would
 * otherwise read as a list pattern, as an empty map or a map of only `...`
 * does: the entries, then the closing bracket, tagged "MapPattern" with the
 * opening bracket, or "ClosedMapPattern" for a pattern that matches only a
 * map with no other keys (Ruby `in {}`, `**nil`). *)
let map_pattern ?(closed : bool = false)
    ((l, entries, r) : pattern list bracket) : pattern =
  let tag = if closed then "ClosedMapPattern" else "MapPattern" in
  OtherPat ((tag, l), List_.map (fun p -> P p) entries @ [ Tk r ])

let is_closed_map_pattern (p : pattern) : bool =
  match p with
  | OtherPat (("ClosedMapPattern", _), _) -> true
  | _ -> false

(* The bracketed entries of a pattern built by [map_pattern]. *)
let map_pattern_entries (p : pattern) : pattern list bracket option =
  let rec entries acc = function
    | [ Tk r ] -> Some (List.rev acc, r)
    | P e :: rest -> entries (e :: acc) rest
    | _ -> None
  in
  match p with
  | OtherPat ((("MapPattern" | "ClosedMapPattern"), l), anys) ->
      Option.map (fun (es, r) -> (l, es, r)) (entries [] anys)
  | _ -> None

(* In Go/Swift a pattern can be a complex expressions. It is just
 * matched for equality with the thing it's matched against, so in that
 * case it should be a pattern like | _ when expr = x.
 * For Python you can actually have a PatDisj of exception classes.
 * coupling: see pattern_to_expr below
 *)
let rec expr_to_pattern e =
  match e.e with
  | N (Id (id, info)) -> PatId (id, info)
  | Container (Tuple, (t1, xs, t2)) ->
      PatTuple (t1, xs |> List_.map expr_to_pattern, t2)
  | L l -> PatLiteral l
  | Container ((List | Array), (t1, xs, t2)) ->
      PatList (t1, xs |> List_.map expr_to_pattern, t2)
  (* JS/TS rest binding [...rest_target] inside a destructure. *)
  | Call ({ e = IdSpecial (Spread, tok); _ }, (_, [ Arg rest_target ], _)) ->
      PatConstructor
        (Id (("...", tok), empty_id_info ()), [ expr_to_pattern rest_target ])
  (* Dict destructuring (e.g. Python [{"a": x}], Elixir map patterns
   * after the frontend lowers them). Each entry is
   * [Container(Tuple, [key; val])]. Entries whose key is a static
   * ident / string / atom are routed through [PatRecord]; the
   * [AST_to_IL.PatRecord] lowering emits a [Dot] offset per field,
   * which is what makes field-sensitive lookups and destructured HOF
   * callbacks work end-to-end.
   *
   * Entries with non-static keys are dropped here; their values never
   * bind usefully through pattern destructuring. *)
  | Container (Dict, (t1, xs, t2)) ->
      let fields =
        List.filter_map
          (fun entry ->
            match entry.e with
            | Container (Tuple, (_, [ k; v ], _)) -> (
                let key_ident =
                  match k.e with
                  | L (String (_, (s, tok), _)) -> Some (s, tok)
                  | L (Atom (tok, (s, _))) -> Some (s, tok)
                  | N (Id (id, _)) -> Some id
                  | _ -> None
                in
                match key_ident with
                | Some ident -> Some ([ ident ], expr_to_pattern v)
                | None -> None)
            | _ -> None)
          xs
      in
      PatRecord (t1, fields, t2)
  (* Object/record literal used as a destructuring pattern (JS/TS
   * [{cb, data}] or [{cb: handler}]). Each field is a [DefStmt] whose
   * entity name is the field label and whose [vinit] (or the
   * [FieldDefColon]'s [vinit]) is the value pattern.
   *
   * For JS shorthand [{cb}], the field's [vinit] is a reference [N (Id
   * ("cb", _))]; recursing into [expr_to_pattern] on that turns the
   * reference into a [PatId] binding, which Naming_AST later resolves. *)
  | Record (t1, fields, t2) ->
      let pat_fields =
        List.filter_map
          (fun f ->
            match f with
            | F
                {
                  s =
                    DefStmt
                      ( { name = EN (Id (id, _)); tparams = None; _ },
                        ( VarDef { vinit = Some v_expr; _ }
                        | FieldDefColon { vinit = Some v_expr; _ } ) );
                  _;
                } ->
                Some ([ id ], expr_to_pattern v_expr)
            | _ -> None)
          fields
      in
      PatRecord (t1, pat_fields, t2)
  | Constructor (n, (_, args, _)) ->
      PatConstructor (n, args |> List_.map expr_to_pattern)
  | Ellipsis t -> PatEllipsis t
  (* a skipped element of a destructuring target, as in '[, $b] = $a'
   * coupling: PatternHole in php_to_generic.ml, js_to_generic.ml,
   * Parse_hack_tree_sitter.ml, Parse_solidity_tree_sitter.ml *)
  | OtherExpr (("PatternHole", tok), []) -> OtherPat (("PatternHole", tok), [])
  | OtherExpr (tag, [ E e ]) -> OtherPat (tag, [ P (expr_to_pattern e) ])
  | Cast (ty, _tok, expr) -> PatTyped (expr_to_pattern expr, ty)
  | LetPattern (p, {e = N (Id (i, info)); _} ) -> PatAs (p, (i, info))
  (* coupling: emitted by Python_to_generic for `case ... if guard:`. *)
  | OtherExpr (("CasePatWhen", _), [ E inner; E guard ]) ->
      PatWhen (expr_to_pattern inner, guard)
  | _ -> OtherPat (("ExprToPattern", fake ""), [ E e ])

exception NotAnExpr

(* sgrep: this is to treat pattern metavars as expr metavars *)
let rec pattern_to_expr p =
  (match p with
  | PatId (id, info) -> N (Id (id, info))
  | PatTuple (t1, xs, t2) ->
      Container (Tuple, (t1, xs |> List_.map pattern_to_expr, t2))
  | PatLiteral l -> L l
  | PatList (t1, xs, t2) ->
      Container (List, (t1, xs |> List_.map pattern_to_expr, t2))
  | PatConstructor (n, ps) ->
      Constructor (n, Tok.unsafe_fake_bracket (ps |> List_.map pattern_to_expr))
  | PatEllipsis t -> Ellipsis t
  | PatTyped (p, ty) -> Cast (ty, fake "", pattern_to_expr p)
  | OtherPat (("ExprToPattern", _), [ E e ]) -> e.e
  (* A pattern built by [map_pattern] reads as a map. *)
  | OtherPat ((("MapPattern" | "ClosedMapPattern"), _), _) -> (
      match map_pattern_entries p with
      | Some (t1, xs, t2) ->
          Container (Dict, (t1, xs |> List_.map pattern_to_expr, t2))
      | None -> raise NotAnExpr)
  | OtherPat (tag, [ P p ]) -> OtherExpr (tag, [ E (pattern_to_expr p) ])
  | _ -> raise NotAnExpr)
  |> G.e

(* Primarily for usage in converting an Assign into a DefStmt. We fail to
 * produce an entity name if we don't definitely have something which is
 * a name.
 *)
let expr_to_entity_name_opt (e : G.expr) : G.entity_name option =
  match e.G.e with
  | N name -> Some (EN name)
  | _ -> None

let entity_of_pattern ?(attrs = []) (pat : G.pattern) : G.entity =
  (* TODO Desugar single-element tuples? *)
  let entity_name =
    match pat with
    (* Unwrap PatId into a regular name. map_property_binding_pattern has to
     * return a pattern because it is recursive, and might need to compose its
     * return value into larger patterns. So, we have to unwrap here. *)
    | G.PatId (id, id_info) -> G.EN (G.Id (id, id_info))
    | pattern -> G.EPattern pattern
  in
  { G.name = entity_name; attrs; tparams = None }

(* We would like to do more things here, like transform certain
 * N in TyN, but we can't do that from the Xxx_to_generic.ml
 * (e.g., Python_to_generic.ml). Indeed, certain transformations
 * require Naming_AST to have correctly resolved certain Ids.
 * See Graph_code_AST_xxx.expr_to_type_after_naming() below for that situation.
 *)
let expr_to_type e = TyExpr e |> G.t

(* TODO: recognize foo(args)? like in Kotlin/Java *)
let expr_to_class_parent e : class_parent = (expr_to_type e, None)

(* See also exprstmt, and stmt_to_expr in AST_generic.ml *)

let cond_to_expr = function
  | Cond e -> e
  | OtherCond (categ, xs) -> OtherExpr (categ, xs) |> G.e

(* old: there was a stmt_to_item before *)
(* old: there was a stmt_to_field before *)

(* see also Java_to_generic.entity_to_param *)
(* see also Python_to_generic.expr_to_attribute *)
(* see also Php_generic.list_expr_to_opt *)
(* see also Php_generic.name_of_qualified_ident (also in Java) *)

let opt_to_label_ident = function
  | None -> LNone
  | Some id -> LId id

(* used in abstract interpreter and type for PHP where we now reuse
 * 'AST_generic.arithmetic_operator' above *)
(*
let is_boolean_operator = function
  | Plus (* unary too *) | Minus (* unary too *)
  | Mult | Div | Mod
  | Pow | FloorDiv | MatMult (* Python *)
  | LSL | LSR | ASR (* L = logic, A = Arithmetic, SL = shift left *)
  | BitOr | BitXor | BitAnd | BitNot | BitClear (* unary *)
  | Range | Nullish | NotNullPostfix | Elvis | Length
  | RangeInclusive
    -> false
  | And | Or | Xor | Not
  | Eq     | NotEq
  | PhysEq | NotPhysEq
  | Lt | LtE | Gt | GtE
  | Cmp | Concat | Append
  | RegexpMatch | NotMatch
  | In | NotIn | Is | NotIs
    -> true
*)

(* this will be used for the lhs of an Assign. Maybe one day Assign
 * will have a more precise type and we can be more precise too here.
 *)
let entity_name_to_expr name idinfo_opt =
  match (name, idinfo_opt) with
  (* assert idinfo = _idinfo below? *)
  | EN (Id (id, idinfo)), None -> N (Id (id, idinfo)) |> G.e
  | EN (Id (id, _idinfo)), Some idinfo -> N (Id (id, idinfo)) |> G.e
  | EN (IdQualified n), None -> N (IdQualified n) |> G.e
  | EN (IdQualified n), Some idinfo ->
      N (IdQualified { n with name_info = idinfo }) |> G.e
  | EDynamic e, _ -> e
  | EPattern pat, _ -> G.OtherExpr (("EPattern", fake ""), [ P pat ]) |> G.e
  | OtherEntity (categ, xs), _ -> G.OtherExpr (categ, xs) |> G.e

let argument_to_expr arg =
  match arg with
  | Arg e -> e
  | ArgKwd (id, e)
  | ArgKwdOptional (id, e) ->
      let n = name_of_id id in
      let k = N n |> G.e in
      G.keyval k (fake "") e
  | ArgType _
  | OtherArg _ ->
      raise NotAnExpr

(* used in controlflow_build and semgrep *)
let vardef_to_assign (ent, def) =
  let name_or_expr = entity_name_to_expr ent.name None in
  let v =
    match def.vinit with
    | Some v -> v
    | None -> L (Null (Tok.unsafe_fake_tok "null")) |> G.e
  in
  Assign (name_or_expr, Tok.unsafe_fake_tok "=", v) |> G.e

(* TODO: pass also semicolon tok? not just the equal tok *)
let assign_to_vardef_opt ((e1, _teq, e2) : G.expr * G.tok * G.expr) =
  match e1.G.e with
  | Cast (ty, _, e) ->
      let* name = expr_to_entity_name_opt e in
      let ent = { name; attrs = []; tparams = None } in
      Some
        (DefStmt (ent, VarDef { vinit = Some e2; vtype = Some ty; vtok = no_sc })
        |> G.s)
  | _ ->
      let* name = expr_to_entity_name_opt e1 in
      let ent = { name; attrs = []; tparams = None } in
      Some
        (DefStmt (ent, VarDef { vinit = Some e2; vtype = None; vtok = no_sc })
        |> G.s)

(* used in controlflow_build *)
let funcdef_to_lambda (ent, def) resolved =
  let idinfo = { (empty_id_info ()) with id_resolved = ref resolved } in
  let name_or_expr = entity_name_to_expr ent.name (Some idinfo) in
  let v = Lambda def |> G.e in
  Assign (name_or_expr, Tok.unsafe_fake_tok "=", v) |> G.e

let funcbody_to_stmt = function
  | FBStmt st -> st
  | FBExpr e -> G.exprstmt e
  | FBDecl sc -> Block (sc, [], sc) |> G.s
  | FBNothing -> Block (Tok.unsafe_fake_bracket []) |> G.s

let has_keyword_attr kwd attrs =
  attrs
  |> List.exists (function
       | KeywordAttr (kwd2, _) -> kwd =*= kwd2
       | _ -> false)

let id_of_name = function
  | G.Id (id, id_info) -> (id, id_info)
  | G.IdQualified { G.name_last = id, _typeargs; name_info = id_info; _ } ->
      (id, id_info)

let name_is_global = function
  | Global (* OSS *)
  | GlobalName _ (* Pro *)
  | EnclosedVar (* OSS / a class variable *) ->
      true
  | LocalVar
  | Parameter
  | ImportedEntity _
  | ImportedModule _
  | TypeName
  | Macro
  | EnumConstant ->
      false

(* just used in cpp_to_generic.ml for now, could be moved there *)
let parameter_to_catch_exn_opt p =
  match p with
  | Param p -> Some (CatchParam p)
  | ParamEllipsis t -> Some (CatchPattern (PatEllipsis t))
  | ParamPattern (p, _) -> Some (G.CatchPattern p)
  (* TODO: valid in exn spec? *)
  | ParamRest (_, _p)
  | ParamHashSplat (_, _p) ->
      None
  | ParamReceiver _
  | OtherParam _ ->
      None

let ctype_of_literal = function
  | G.Bool _ -> G.Cbool
  | G.Int _ -> G.Cint
  | G.String _ -> G.Cstr
  | ___else___ -> G.Cany

(* TODO: The order of fields declaration in a class matter only in
 * some extremely rare cases. Since we need to deal with forward
 * references, we first process fields, before we touch methods.
 * It's a super-simple heuristic, a proper two-pass approach is
 * yet to be implemented. *)
let reorder_fields_in_class_definition (c : class_definition) : class_definition =
  let is_def_var d =
    match d with
    | F { s = (DefStmt (_, VarDef _)); _ } -> true
    | _ -> false
  in
  let (left_tok, body, right_tok) = c.cbody in
  let new_body =
    List_.exclude is_def_var body
    |> List_.filter_append is_def_var body
  in
  {c with cbody = (left_tok, new_body, right_tok)}

(*****************************************************************************)
(* Abstract position and svalue for comparison *)
(*****************************************************************************)

(* update: you should now use AST_generic.equal_any which internally
 * does not care about position information.
 * TODO: can we remove this function now then?
 *)
let abstract_for_comparison_visitor =
  object
    inherit [_] AST_generic.map_legacy as super
    method! visit_tok _env _i = Tok.Ab

    method! visit_id_info env ii =
      super#visit_id_info env { ii with AST_generic.id_svalue = ref None }
  end

let abstract_for_comparison_any x =
  abstract_for_comparison_visitor#visit_any () x

(*****************************************************************************)
(* Associative-Commutative (AC) matching *)
(*****************************************************************************)

let is_associative_operator op =
  match op with
  | Or
  | And
  | BitOr
  | BitAnd
  | BitXor
  | Concat ->
      true
  (* TODO: Plus, Mult, ... *)
  | __else__ -> false

let ac_matching_nf op args =
  (* yes... here we use exceptions like a "goto" to avoid the option monad *)
  let rec nf args1 =
    args1
    |> List_.map (function
         | Arg e -> e
         | ArgKwd _
         | ArgKwdOptional _
         | ArgType _
         | OtherArg _ ->
             raise_notrace Exit)
    |> List_.map nf_one |> List_.flatten
  and nf_one e =
    match e.e with
    | Call ({ e = IdSpecial (Op op1, _tok1); _ }, (_, args1, _)) when op =*= op1
      ->
        nf args1
    | _ -> [ e ]
  in
  if is_associative_operator op then (
    try Some (nf args) with
    | Exit ->
        Log.warn (fun m ->
            m "ac_matching_nf: %s(%s): unexpected ArgKwd | ArgType | ArgOther"
              (show_operator op)
              (show_arguments (Tok.unsafe_fake_bracket args)));
        None)
  else None

let undo_ac_matching_nf tok op : expr list -> expr option = function
  | [] -> None
  | [ arg ] -> Some arg
  | a1 :: a2 :: args ->
      let mk_op x y =
        Call
          ( IdSpecial (Op op, tok) |> G.e,
            Tok.unsafe_fake_bracket [ Arg x; Arg y ] )
        |> G.e
      in
      Some (List.fold_left mk_op (mk_op a1 a2) args)

let set_e_range l r e =
  match (Tok.loc_of_tok l, Tok.loc_of_tok r) with
  | Ok l, Ok r -> e.e_range <- Some (l, r)
  | Error _, _
  | _, Error _ ->
      (* Probably not super useful to dump the whole expression, or to log the
       * fake tokens themselves. Perhaps this will be useful for debugging
       * isolated examples, though. *)
      Log.warn (fun m -> m "set_e_range failed: missing token location");
      ()

(* coupling: you might want to update range_visitor if you update this *)
class ['self] extract_info_visitor =
  object (_self : 'self)
    inherit ['self] AST_generic.iter_no_id_info as super
    method! visit_tok globals tok = Stack_.push tok globals

    method! visit_expr globals x =
      match x.e with
      (* Ignore the tokens from the expression str is aliased to *)
      | Alias ((_str, t), _e) -> Stack_.push t globals
      | _ -> super#visit_expr globals x
  end

let extract_info_visitor_instance = new extract_info_visitor
let ii_of_any any =
  let v = extract_info_visitor_instance in
  let globals = ref [] in
  v#visit_any globals any;
  List.rev !globals
[@@profiling]

let info_of_any any =
  match ii_of_any any with
  | x :: _ -> x
  | [] -> assert false

(*e: function [[Lib_AST.ii_of_any]] *)

let first_info_of_any any =
  let xs = ii_of_any any in
  let xs = List.filter Tok.is_origintok xs in
  let min, _max = Tok_range.min_max_toks_by_pos xs in
  min

(*****************************************************************************)
(* Extract ranges *)
(*****************************************************************************)

(* Also used below by `nearest_any_of_pos` *)
let smaller t1 t2 =
  if compare t1.Tok.pos.bytepos t2.Tok.pos.bytepos < 0 then t1 else t2

let larger t1 t2 =
  if compare t1.Tok.pos.bytepos t2.Tok.pos.bytepos > 0 then t1 else t2

let incorporate_tokens ranges (left, right) =
  match !ranges with
  | None -> ranges := Some (left, right)
  | Some (orig_left, orig_right) ->
      ranges := Some (smaller orig_left left, larger orig_right right)

let incorporate_token ranges tok =
  if Tok.is_origintok tok then
    let tok_loc = Tok.unsafe_loc_of_tok tok in
    incorporate_tokens ranges (tok_loc, tok_loc)

(* coupling: you might want to update extract_info_visitor if you update this *)
class ['self] range_visitor =
  object (self : 'self)
    inherit ['self] AST_generic.iter_no_id_info as super
    method! visit_tok ranges tok = incorporate_token ranges tok

    method! visit_expr ranges expr =
      match expr.e_range with
      | None -> (
          let saved_ranges = !ranges in
          ranges := None;
          super#visit_expr ranges expr;
          expr.e_range <- !ranges;
          match saved_ranges with
          | None -> ()
          | Some r -> incorporate_tokens ranges r)
      | Some range -> incorporate_tokens ranges range

    method! visit_stmt ranges stmt =
      match stmt.s_range with
      | None -> (
          let saved_ranges = !ranges in
          ranges := None;
          super#visit_stmt ranges stmt;
          stmt.s_range <- !ranges;
          match saved_ranges with
          | None -> ()
          | Some r -> incorporate_tokens ranges r)
      | Some range -> incorporate_tokens ranges range

    (* Ignore the tokens from the aliased expression *)
    method! visit_Alias ranges id _e = self#visit_ident ranges id
  end

let extract_ranges_with_anys :
    AST_generic.any list -> (Tok.location * Tok.location) option =
  let v = new range_visitor in
  fun anys ->
    let ranges = ref None in
    List.iter (v#visit_any ranges) anys;
    !ranges

let extract_ranges any = extract_ranges_with_anys [ any ]

let set_e_range_with_anys anys e =
  match extract_ranges_with_anys anys with
  | Some (l, r) -> e.e_range <- Some (l, r)
  | None ->
      Log.warn (fun m -> m "set_e_range_with_anys failed: no locations found");
      ()

let range_of_tokens_unsafe tokens =
  List.filter Tok.is_origintok tokens |> Tok_range.min_max_toks_by_pos
[@@profiling]

let range_of_tokens tokens =
  match List.filter Tok.is_origintok tokens with
  | [] -> None
  | tokens -> Some (Tok_range.min_max_toks_by_pos tokens)
[@@profiling]

let range_of_any_opt any =
  (* Even if the ranges are cached, calling `extract_ranges` to get them
   * is extremely expensive (due to `mk_visitor`). Testing taint-mode
   * open-redirect rule on Django, we spent ~16 seconds computing range
   * info (despite caching). If we bypass `extract_ranges` as we do here,
   * that time drops to just ~1.5 seconds! *)
  match any with
  | G.E e when Option.is_some e.e_range -> e.e_range
  | G.S s when Option.is_some s.s_range -> s.s_range
  | G.Tk tok -> (
      match Tok.loc_of_tok tok with
      | Ok tok_loc -> Some (tok_loc, tok_loc)
      | Error _ -> None)
  | G.Anys [] -> None
  | _ -> extract_ranges any
[@@profiling]

(*****************************************************************************)
(* Nearest Any node of a position *)
(*****************************************************************************)

type any_range = {
  range : (Tok.location * Tok.location) option ref;
  any : (AST_generic.any * (Tok.location * Tok.location)) option ref;
  position : int; (* charpos *)
}

class ['self] any_range_visitor =
  let pos_within pos (t1', t2') =
    let _, _, t2'_charpos = Tok.end_pos_of_loc t2' in
    pos >= t1'.Tok.pos.bytepos && pos <= t2'_charpos
  in
  let range_within (t1, t2) (t1', t2') =
    let _, _, t2_charpos = Tok.end_pos_of_loc t2 in
    let _, _, t2'_charpos = Tok.end_pos_of_loc t2' in
    t1.Tok.pos.bytepos >= t1'.Tok.pos.bytepos && t2_charpos <= t2'_charpos
  in
  let set_any_range info (any, range) =
    let charpos = info.position in
    match (!(info.any), range) with
    | _, None -> ()
    | None, Some range ->
        if pos_within charpos range then info.any := Some (any, range)
    | Some (_, cur_range), Some range ->
        if range_within range cur_range && pos_within charpos range then
          info.any := Some (any, range)
  in
  let handle_any info any visit_fn =
    let saved_ranges = !(info.range) in
    info.range := None;
    visit_fn ();
    set_any_range info (any, !(info.range));
    match saved_ranges with
    | None -> ()
    | Some range -> incorporate_tokens info.range range
  in
  object (self : 'self)
    inherit ['self] AST_generic.iter_no_id_info as super
    method! visit_tok info tok = incorporate_token info.range tok

    method! visit_type_ info type_ =
      handle_any info (T type_) (fun () -> super#visit_type_ info type_)

    method! visit_pattern info pat =
      handle_any info (P pat) (fun () -> super#visit_pattern info pat)

    method! visit_field info field =
      handle_any info (Fld field) (fun () -> super#visit_field info field)

    method! visit_argument info arg =
      handle_any info (Ar arg) (fun () -> super#visit_argument info arg)

    method! visit_directive info directive =
      handle_any info (Dir directive) (fun () ->
          super#visit_directive info directive)

    method! visit_attribute info attr =
      handle_any info (At attr) (fun () -> super#visit_attribute info attr)

    method! visit_definition info def =
      handle_any info (Def def) (fun () -> super#visit_definition info def)

    method! visit_parameter info param =
      handle_any info (Pa param) (fun () -> super#visit_parameter info param)

    method! visit_expr info expr =
      handle_any info (E expr) (fun () -> super#visit_expr info expr)

    method! visit_stmt info stmt =
      handle_any info (S stmt) (fun () -> super#visit_stmt info stmt)

    (* Ignore the tokens from the aliased expression *)
    method! visit_Alias ranges id _e = self#visit_ident ranges id
  end

let any_range_visitor_instance = new any_range_visitor
let nearest_any_of_pos prog position =
  let v = any_range_visitor_instance in
  let info = { range = ref None; any = ref None; position } in
  v#visit_program info prog;
  !(info.any)

(*****************************************************************************)
(* Fix token locations *)
(*****************************************************************************)

let fix_token_locations_visitor =
  object (_self : 'self)
    inherit [_] AST_generic.map_legacy as super

    method! visit_id_info _fix ii =
      (* The id_info contains locations that should not be modified, and they
       * are likely outside the sub-AST of interest anyways. *)
      ii

    method! visit_expr fix e =
      super#visit_expr fix
        { e with e_range = Option.map (fun (x, y) -> (fix x, fix y)) e.e_range }

    method! visit_stmt fix s =
      super#visit_stmt fix
        { s with s_range = Option.map (fun (x, y) -> (fix x, fix y)) s.s_range }

    method! visit_tok fix t = Tok.fix_location fix t
  end

(* Exposing just these methods because we want the .mli file for this module,
 * and it's impractical to write out the type of an autogenerated visitor. If we
 * need more, we could consider putting the visitor in a separate file without
 * an mli and allowing direct access to it. *)
let fix_token_locations_any = fix_token_locations_visitor#visit_any
let fix_token_locations_program = fix_token_locations_visitor#visit_program

(*****************************************************************************)
(* Add semicolons *)
(*****************************************************************************)

let add_semicolon_to_last_var_def_and_convert_to_stmts (sc : sc)
    (xs : (entity * variable_definition) list) : stmt list =
  let ys =
    match List.rev xs with
    (* Impossible in principle *)
    | [] -> []
    | (ent, vardef) :: xs -> (ent, { vardef with vtok = Some sc }) :: xs
  in
  ys |> List_.map (fun (ent, vardef) -> DefStmt (ent, VarDef vardef) |> G.s)

let add_semicolon_to_last_def_and_convert_to_stmts (sc : sc)
    (xs : definition list) : stmt list =
  let ys =
    match List.rev xs with
    (* Impossible in principle *)
    | [] -> []
    | (ent, VarDef vardef) :: xs ->
        (ent, VarDef { vardef with vtok = Some sc }) :: xs
    | xs -> xs
  in
  ys |> List_.map (fun (ent, def) -> DefStmt (ent, def) |> G.s)

let ident_of_parameter_opt (p : parameter) : AST_generic.ident option =
  match p with
  | Param pc
  | ParamRest (_, pc)
  | ParamHashSplat (_, pc)
  | ParamReceiver pc ->
      pc.pname
  | _ -> None
    
let any_of_function_body (fb : function_body) : any =
  match fb with
  | FBStmt s -> S s
  | FBExpr e -> E e
  | FBDecl t -> Tk t
  | FBNothing -> Anys []

(*****************************************************************************)
(* Shell brace expansion *)
(*****************************************************************************)

let shell_brace_gap_kind : string = "brace_gap"

(* The terms of a sequence expression '{x..y..incr}' as bash's mkseq prints
   them, in order, or None when it is not one: integers, zero-padded to the
   width of an end point written '0n' or '-0n', or characters, from x
   towards y by steps of |incr|, 1 when incr is 0 or absent; and their
   number, at most [max_int]. *)
type shell_sequence = {
  first : Int64.t;
  step : Int64.t; (* signed, towards the last term *)
  count : int;
  print : Int64.t -> string;
}

let shell_sequence (x : string) (y : string) (incr : string option) :
    shell_sequence option =
  let integer (s : string) : Int64.t option =
    let digits_from (i : int) : bool =
      i < String.length s
      && String.for_all
           (fun (c : char) -> c >= '0' && c <= '9')
           (String.sub s i (String.length s - i))
    in
    if
      digits_from 0
      || String.length s > 1
         && (Char.equal s.[0] '-' || Char.equal s.[0] '+')
         && digits_from 1
    then Int64.of_string_opt s
    else None
  in
  let magnitude =
    match Option.map integer incr with
    | Some (Some i) when not (Int64.equal i 0L) -> Int64.abs i
    | Some _
    | None ->
        1L
  in
  let make (lo : Int64.t) (hi : Int64.t) (print : Int64.t -> string) :
      shell_sequence =
    let distance = Int64.abs (Int64.sub hi lo) in
    let count =
      (* a distance beyond max_int saturates *)
      if Int64.compare distance 0L < 0 then max_int
      else
        let terms = Int64.add (Int64.div distance magnitude) 1L in
        if Int64.compare terms (Int64.of_int max_int) >= 0 then max_int
        else Int64.to_int terms
    in
    let step =
      if Int64.compare lo hi <= 0 then magnitude else Int64.neg magnitude
    in
    { first = lo; step; count; print }
  in
  match (integer x, integer y) with
  | Some lo, Some hi ->
      let width (s : string) : int =
        if
          (String.length s > 1 && Char.equal s.[0] '0')
          || String.length s > 2
             && Char.equal s.[0] '-'
             && Char.equal s.[1] '0'
        then String.length s
        else 0
      in
      let width = Int.max (width x) (width y) in
      Some
        (make lo hi (fun (v : Int64.t) ->
             if width > 0 then Printf.sprintf "%0*Ld" width v
             else Int64.to_string v))
  | _ -> (
      match (String.length x, String.length y) with
      | 1, 1 ->
          Some
            (make
               (Int64.of_int (Char.code x.[0]))
               (Int64.of_int (Char.code y.[0]))
               (fun (v : Int64.t) -> String.make 1 (Char.chr (Int64.to_int v))))
      | _ -> None)

let saturating_add (a : int) (b : int) : int =
  if a > max_int - b then max_int else a + b

let saturating_mul (a : int) (b : int) : int =
  if Int.equal a 0 || Int.equal b 0 then 0
  else if a > max_int / b then max_int
  else a * b

let shell_arguments_of_call (args : argument list) : expr list =
  List.filter_map
    (fun (arg : argument) ->
      match arg with
      | Arg e -> Some e
      | ArgKwd _
      | ArgKwdOptional _
      | ArgType _
      | OtherArg _ ->
          None)
    args

let shell_sequence_of_call (args : argument list) : shell_sequence option =
  match List.map (fun (e : expr) -> e.e) (shell_arguments_of_call args) with
  | [ L (String (_, (x, _), _)); L (String (_, (y, _), _)) ] ->
      shell_sequence x y None
  | [
   L (String (_, (x, _), _));
   L (String (_, (y, _), _));
   L (String (_, (incr, _), _));
  ] ->
      shell_sequence x y (Some incr)
  | _ -> None

let rec shell_word_count (w : expr) : int =
  match w.e with
  | Call (callee, (_, args, _)) -> (
      match shell_construct_of_callee callee with
      | Some Concat ->
          List.fold_left
            (fun (acc : int) (part : expr) ->
              saturating_mul acc (shell_word_count part))
            1
            (shell_arguments_of_call args)
      | Some Brace_exp ->
          List.fold_left
            (fun (acc : int) (elem : expr) ->
              saturating_add acc (shell_word_count elem))
            0
            (shell_arguments_of_call args)
      | Some Brace_seq -> (
          match shell_sequence_of_call args with
          | Some seq -> seq.count
          | None -> 1)
      | Some _
      | None ->
          1)
  | _ -> 1

(* The words of [w] by brace expansion, each the list of its parts, in
   bash's order or, when [backward], in the reverse order, lazily *)
let rec shell_word_parts ~(backward : bool) (w : expr) : expr list Seq.t =
  let in_order (l : 'a list) : 'a Seq.t =
    if backward then List.to_seq (List.rev l) else List.to_seq l
  in
  match w.e with
  | Call (callee, (_, args, _)) -> (
      match shell_construct_of_callee callee with
      | Some Concat ->
          (* the first part varies slowest, as in bash *)
          let rec product (parts : expr list) : expr list Seq.t =
            match parts with
            | [] -> Seq.return []
            | part :: rest ->
                Seq.flat_map
                  (fun (head : expr list) ->
                    Seq.map
                      (fun (tail : expr list) -> head @ tail)
                      (product rest))
                  (shell_word_parts ~backward part)
          in
          product (shell_arguments_of_call args)
      | Some Brace_exp ->
          in_order (shell_arguments_of_call args)
          |> Seq.flat_map (fun (elem : expr) ->
                 shell_word_parts ~backward elem)
      | Some Brace_seq -> (
          match shell_sequence_of_call args with
          | Some seq ->
              let term (i : int) : expr list =
                let i = if backward then seq.count - 1 - i else i in
                let v =
                  Int64.add seq.first (Int64.mul (Int64.of_int i) seq.step)
                in
                [
                  L
                    (String
                       (Tok.unsafe_fake_bracket
                          (seq.print v, Tok.unsafe_fake_tok "")))
                  |> G.e;
                ]
              in
              Seq.init seq.count term
          | None -> Seq.return [ w ])
      | Some _
      | None ->
          Seq.return [ w ])
  | _ -> Seq.return [ w ]

(* A word of the parts [parts], with the range [(start, end_)]: the String of
   the text of adjacent literals, or their concatenation *)
let shell_word_of_parts ((start, end_) : Tok.t * Tok.t) (parts : expr list) :
    expr =
  let literal (e : expr) : string option =
    match e.e with
    | L (String (_, (s, _), _)) -> Some s
    | _ -> None
  in
  let joined =
    List.fold_right
      (fun (part : expr) (acc : expr list) ->
        match (literal part, acc) with
        | Some s1, ({ e = L (String (_, (s2, tok), _)); _ } :: rest) ->
            (L (String (Tok.unsafe_fake_bracket (s1 ^ s2, tok))) |> G.e) :: rest
        | _ -> part :: acc)
      parts []
  in
  match joined with
  | [ { e = L (String (_, (s, tok), _)); _ } ] ->
      L (String (start, (s, tok), end_)) |> G.e
  | [] -> L (String (start, ("", Tok.unsafe_fake_tok ""), end_)) |> G.e
  | parts ->
      let callee =
        N
          (Id
             ( ( shell_callee_id Concat,
                 Tok.fake_tok start (shell_callee_id Concat) ),
               empty_id_info ~hidden:true () ))
        |> G.e
      in
      Call (callee, (start, List.map (fun (e : expr) -> Arg e) parts, end_))
      |> G.e

(* The range of a word, at a fake token when it has none *)
let shell_word_range (w : expr) : Tok.t * Tok.t =
  match range_of_any_opt (E w) with
  | Some (start, end_) -> (Tok.tok_of_loc start, Tok.tok_of_loc end_)
  | None -> (Tok.unsafe_fake_tok "", Tok.unsafe_fake_tok "")

(* The words that the word [w] expands to by brace expansion, with the range
   of [w], in bash's order or, when [backward], in the reverse order, lazily *)
let shell_brace_words ~(backward : bool) (w : expr) : expr Seq.t =
  shell_word_parts ~backward w |> Seq.map (shell_word_of_parts (shell_word_range w))

(* An element of a word list that has brace expansions: a brace word, or an
   assignment of a declaration builtin whose value is one, as 'declare
   d={a,b}', which bash 5 runs as 'declare d=a d=b' *)
let shell_list_element_with_braces (e : expr) : bool =
  is_shell_brace_word e
  ||
  match e.e with
  | Assign (_, _, value) -> is_shell_brace_word value
  | _ -> false

let rec shell_word_list_expansion (budget : int) (words : expr list) :
    expr list option =
  if not (List.exists shell_list_element_with_braces words) then None
  else
    Some
      (List.concat_map
         (fun (w : expr) ->
           match w.e with
           | Assign (lhs, tok, value) when is_shell_brace_word value -> (
               match shell_word_list_expansion budget [ value ] with
               | Some values ->
                   List.map
                     (fun (value : expr) ->
                       match value.e with
                       | OtherExpr ((kind, _), [])
                         when String.equal kind shell_brace_gap_kind ->
                           value
                       | _ -> Assign (lhs, tok, value) |> G.e)
                     values
               | None -> [ w ])
           | _ ->
           if not (is_shell_brace_word w) then [ w ]
           else
             let words (backward : bool) (n : int) : expr list =
               shell_brace_words ~backward w |> Seq.take n |> List.of_seq
             in
             let count = shell_word_count w in
             if count <= 2 * budget then words false count
             else
               let gap =
                 OtherExpr ((shell_brace_gap_kind, fst (shell_word_range w)), [])
                 |> G.e
               in
               words false budget @ [ gap ] @ List.rev (words true budget))
         words)

(*****************************************************************************)
(* Shell commands *)
(*****************************************************************************)

(* An expansion with an operator, as '${v:-word}', has the words of its
   operators as optional keyword arguments after the variable. *)
let variable_of_quoted_expansion (callee : expr) (args : argument list) :
    expr option =
  match (shell_construct_of_callee callee, args) with
  | Some Quoted_concat, [ Arg { e = Call (expand, (_, expand_args, _)); _ } ]
    -> (
      match (shell_construct_of_callee expand, expand_args) with
      | Some Expand, [ Arg ({ e = N (Id ((variable, _), _)); _ } as value) ]
        when not (String.equal variable "*") ->
          Some value
      | _ -> None)
  | _ -> None

(* The number of positional parameters that a function reads one by one,
   $1 to $9 *)
let shell_single_digit_positions : int = 9

(* The elements of the list of the positional parameters of the words
   [words]: a brace word is the words it expands to, in order, while they
   are among the first [shell_single_digit_positions] parameters, of which
   no more are listed. The brace word that crosses that bound and the
   words after it are one last element, the list of them, at a position
   that no single-digit position reaches without a shift: a position read
   in it or after it gets the taint of the whole list. *)
let positional_parameter_elements (words : expr list) : expr list =
  let rec elements (count : int) (rev_acc : expr list) (words : expr list) :
      expr list =
    match words with
    | [] -> List.rev rev_acc
    | w :: rest when not (is_shell_brace_word w) ->
        elements (count + 1) (w :: rev_acc) rest
    | w :: rest ->
        let room = Int.max 0 (shell_single_digit_positions - count) in
        let word_count = shell_word_count w in
        let listed =
          shell_brace_words ~backward:false w
          |> Seq.take room
          |> Seq.fold_left (fun (acc : expr list) (x : expr) -> x :: acc) rev_acc
        in
        if word_count <= room then elements (count + word_count) listed rest
        else
          List.rev
            ((Container (List, Tok.unsafe_fake_bracket words) |> e) :: listed)
  in
  elements 0 [] words

(* The words of a shell command after the first, as one list: the called
   function receives them as its positional parameters. A word ["$@"]
   expands to the positional parameters of the caller, one word each, so
   when it is the only word they are the positional parameters of the
   callee. *)
let positional_parameters_of_words (words : expr list) : argument =
  match words with
  | [ ({ e = Call (callee, (_, args, _)); _ } as word) ]
    when match variable_of_quoted_expansion callee args with
         | Some { e = N (Id (("@", _), _)); _ } -> true
         | Some _
         | None ->
             false ->
      Arg word
  | _ ->
      Arg
        (Container
           (List, Tok.unsafe_fake_bracket (positional_parameter_elements words))
        |> e)

(* The first word of a command as the callee. It keeps the marker's
   [id_info], which every rewrite of the command shares. *)
let shell_command_callee (id : ident) (marker_info : id_info) : expr =
  N (Id (id, marker_info)) |> e

(* A shell simple command [f a b] is a call of the hidden function of
   [Command] with the words and the prefix assignments, optional keyword
   arguments. When its first word is a literal, the command calls that name
   with one argument, the list of the other words. *)
let call_of_shell_command (callee : expr) (args : argument list) :
    (expr * argument list) option =
  match shell_construct_of_callee callee with
  | Some Command -> (
      match (callee.e, shell_command_parts args) with
      | N (Id (_, marker_info)), ({ e = L (String (_, id, _)); _ } :: words, _)
        ->
          Some
            ( shell_command_callee id marker_info,
              [ positional_parameters_of_words words ] )
      | _ -> None)
  | Some _
  | None ->
      None

let command_output_tag = "CommandOutputAndArguments"

let command_output_attribute (tok : tok) : attribute =
  OtherAttribute ((command_output_tag, tok), [])

let returns_command_output (fdef : function_definition) : bool =
  List.exists
    (fun (attr : attribute) ->
      match attr with
      | OtherAttribute ((tag, _), []) -> String.equal tag command_output_tag
      | _ -> false)
    fdef.fattrs
