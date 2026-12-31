module G = AST_generic
module H = AST_generic_helpers

type input = Input_value | Input_file | Input_descriptor
type output = Output_file | Output_descriptor

let input_of_redirection (key : string) : input option =
  match H.shell_redirection_of_key key with
  | Some ((None | Some "0"), op) -> (
      match op with
      | H.Rdr_heredoc
      | H.Rdr_heredoc_tabs
      | H.Rdr_herestring ->
          Some Input_value
      | H.Rdr_in
      | H.Rdr_in_out ->
          Some Input_file
      | H.Rdr_dup_in -> Some Input_descriptor
      | H.Rdr_out
      | H.Rdr_append
      | H.Rdr_dup_out
      | H.Rdr_clobber
      | H.Rdr_append_clobber
      | H.Rdr_all
      | H.Rdr_all_clobber
      | H.Rdr_append_all
      | H.Rdr_append_all_clobber ->
          None)
  | Some (Some _, _)
  | None ->
      None

let output_of_redirection (key : string) : output option =
  match H.shell_redirection_of_key key with
  | Some (descriptor, op) -> (
      match (descriptor, op) with
      | ( (None | Some "1"),
          (H.Rdr_out | H.Rdr_append | H.Rdr_clobber | H.Rdr_append_clobber) )
      | ( None,
          ( H.Rdr_all | H.Rdr_all_clobber | H.Rdr_append_all
          | H.Rdr_append_all_clobber ) ) ->
          Some Output_file
      | (None | Some "1"), H.Rdr_dup_out -> Some Output_descriptor
      | _ -> None)
  | None -> None

type jump = Break | Continue | Return | Exit

let jump (name : string) (word_count : int) : jump option =
  match name with
  | "break" -> Some Break
  | "continue" -> Some Continue
  | "return" when word_count <= 1 -> Some Return
  | "exit" when word_count <= 1 -> Some Exit
  | _ -> None

type loop_level = Loops of int | Out_of_range | Not_a_number

let number_argument (word : string) : int option =
  let first =
    Option.value ~default:(String.length word)
      (String.find_first_index (Fun.negate Char.Ascii.is_white) word)
  in
  let last =
    Option.value ~default:(first - 1)
      (String.find_last_index (Fun.negate Char.Ascii.is_white) word)
  in
  (* bash reads the number as an intmax_t, of 64 bits; a number outside the
     range of int becomes max_int or min_int *)
  Option.map
    (fun (n : int64) ->
      if Int64.compare n (Int64.of_int max_int) > 0 then max_int
      else if Int64.compare n (Int64.of_int min_int) < 0 then min_int
      else Int64.to_int n)
    (Int64_.of_decimal_string_opt (String.sub word first (last - first + 1)))

let loop_level (word : string) : loop_level =
  match number_argument word with
  | Some n when n >= 1 -> Loops n
  | Some _ -> Out_of_range
  | None -> Not_a_number

(* An option among [options] *)
let one_of (options : string list) (opt : string) : bool =
  List.exists (String.equal opt) options

(* The utility that the path [name] refers to when it is in one of the
   directories where systems install the POSIX utilities, and else [name] *)
let utility_of_path (name : string) : string =
  match
    List.find_opt
      (fun (dir : string) -> String.starts_with ~prefix:dir name)
      [ "/bin/"; "/usr/bin/"; "/sbin/"; "/usr/sbin/" ]
  with
  | Some dir ->
      String.sub name (String.length dir) (String.length name - String.length dir)
  | None -> name

let ignores_stdin (name : string) : bool =
  let builtin =
    [
      "echo"; "printf"; "true"; "false"; ":"; "test"; "["; "cd"; "pwd";
      "export"; "unset"; "shift"; "set"; "local"; "declare"; "typeset";
      "readonly"; "alias"; "unalias"; "type"; "hash"; "umask"; "wait";
      "kill"; "trap"; "getopts"; "let"; "break"; "continue"; "exit";
      "return"; "logout"; "times"; "ulimit"; "shopt"; "help";
      "caller"; "complete"; "compopt"; "dirs"; "pushd"; "popd"; "bg";
      "disown"; "suspend"; "exec"; "command";
    ]
  in
  let posix_utility =
    [
      "basename"; "chgrp"; "chmod"; "chown"; "df"; "dirname"; "expr";
      "getconf"; "id"; "link"; "ln"; "logname"; "ls"; "mkdir"; "mkfifo";
      "mv"; "ps"; "rm"; "rmdir"; "sleep"; "touch"; "tty"; "uname"; "unlink";
    ]
  in
  (* a path refers to the utility, also that of a builtin, as '/bin/echo',
     but for 'exec' and 'command', which [wrappers] reads only without a
     path; another path refers to a program of its own *)
  let utility = utility_of_path name in
  one_of builtin name
  || (one_of builtin utility && not (one_of [ "exec"; "command" ] utility))
  || one_of posix_utility utility

(* Whether a word is an option of a command, '-x', as getopt reads them,
   or also '+x' when [plus] holds, as the shells and the declaration
   builtins read them *)
let is_option ~(plus : bool) (word : string option) : bool =
  match word with
  | Some w ->
      String.length w >= 2
      && (Char.equal w.[0] '-' || (plus && Char.equal w.[0] '+'))
  | None -> false

(* The options and the operands of the words [words] of a command whose
   options that [takes_argument] holds of take the next word as their
   argument, until '--' or the first operand *)
let options_and_operands ~(plus : bool) (takes_argument : string -> bool)
    (words : string option list) : string list * string option list =
  let rec split (options : string list) (words : string option list) =
    match words with
    | Some "--" :: rest -> (List.rev options, rest)
    | (Some opt as word) :: rest when is_option ~plus word -> (
        match rest with
        | _ :: rest when takes_argument opt -> split (opt :: options) rest
        | _ -> split (opt :: options) rest)
    | words -> (List.rev options, words)
  in
  split [] words

(* The option of the option word [opt] that takes an argument, for a
   command that reads its options with getopt_long, and the argument when
   it is in [opt]; else the argument is the next word. It is a long option
   of [long], or its abbreviation that no other option of [long] starts
   with, or the first option of a group of short options that is in
   [short], which takes the rest of the group when there is one. *)
type getopt_argument = { option : string; attached : string option }

let getopt_argument ~(short : string) ~(long : string list) (opt : string) :
    getopt_argument option =
  if String.starts_with ~prefix:"--" opt then
    let name, attached =
      match String.index_opt opt '=' with
      | Some i ->
          ( String.sub opt 0 i,
            Some (String.sub opt (i + 1) (String.length opt - i - 1)) )
      | None -> (opt, None)
    in
    let option =
      if one_of long name then Some name
      else
        match
          List.filter
            (fun (option : string) -> String.starts_with ~prefix:name option)
            long
        with
        | [ option ] -> Some option
        | _ -> None
    in
    Option.map (fun (option : string) -> { option; attached }) option
  else
    let letters = String.sub opt 1 (String.length opt - 1) in
    Seq.find_index (fun (c : char) -> String.contains short c)
      (String.to_seq letters)
    |> Option.map (fun (i : int) ->
           let rest = String.length letters - i - 1 in
           {
             option = "-" ^ String.make 1 letters.[i];
             attached =
               (if Int.equal rest 0 then None
                else Some (String.sub letters (i + 1) rest));
           })

(* Whether the option word [opt] takes the next word as its argument *)
let getopt_takes_argument ~(short : string) ~(long : string list)
    (opt : string) : bool =
  match getopt_argument ~short ~long opt with
  | Some { attached = None; _ } -> true
  | Some { attached = Some _; _ }
  | None ->
      false

type word =
  | Literal of string
  | Assignment
  | Other

let assignment_name (text : string) : string option =
  match String.index_opt text '=' with
  | Some i when Bash_parser_state.valid_name (String.sub text 0 i) ->
      Some (String.sub text 0 i)
  | Some _
  | None ->
      None

let of_expr (w : G.expr) : word =
  match H.shell_leading_text w with
  | text, true -> Literal text
  | text, false when String.contains text '=' -> Assignment
  | _, false -> Other

let literal (w : word) : string option =
  match w with
  | Literal s -> Some s
  | Assignment
  | Other ->
      None

let jump_arguments (words : G.expr list) : G.expr list option =
  match words with
  | first :: rest -> (
      match literal (of_expr first) with
      | Some "--help" -> None
      | Some "--" -> Some rest
      | _ -> Some words)
  | [] -> Some []

let is_assignment (w : word) : bool =
  match w with
  | Literal s -> String.contains s '='
  | Assignment -> true
  | Other -> false

(* The arguments of 'env' before its command: their number, whether an
   option empties the environment ('-i', '-' or '--ignore-environment'),
   and the variables that '-u' removes; None when the command is in the
   string of '-S' *)
type env_arguments = {
  skipped : int;
  assignments : int;
  ignore_environment : bool;
  unset : string list;
}

(* The letters of the group of short options [opt] before the first one of
   [short], which takes the rest of the group as its argument *)
let flags_before_argument ~(short : string) (opt : string) : string =
  let letters = String.sub opt 1 (String.length opt - 1) in
  match
    Seq.find_index
      (fun (c : char) -> String.contains short c)
      (String.to_seq letters)
  with
  | Some i -> String.sub letters 0 i
  | None -> letters

let env_arguments (args : word list) : env_arguments option =
  (* the assignments NAME=VALUE after the options *)
  let rec assignments (x : env_arguments) (args : word list) : env_arguments =
    match args with
    | w :: rest when is_assignment w ->
        assignments
          { x with skipped = x.skipped + 1; assignments = x.assignments + 1 }
          rest
    | _ -> x
  in
  let rec options (x : env_arguments) (args : word list) :
      env_arguments option =
    match args with
    | Literal "--" :: rest ->
        Some (assignments { x with skipped = x.skipped + 1 } rest)
    (* '-' is '-i' and ends the options *)
    | Literal "-" :: rest ->
        Some
          (assignments
             { x with skipped = x.skipped + 1; ignore_environment = true }
             rest)
    | Literal w :: rest when is_option ~plus:false (Some w) -> (
        let ignores =
          if String.starts_with ~prefix:"--" w then
            String.length w > 2
            && String.starts_with ~prefix:w "--ignore-environment"
            && not (String.starts_with ~prefix:w "--ignore-signal")
          else String.contains (flags_before_argument ~short:"uCS" w) 'i'
        in
        let x =
          { x with ignore_environment = x.ignore_environment || ignores }
        in
        match
          getopt_argument ~short:"uCS"
            ~long:[ "--unset"; "--chdir"; "--split-string" ] w
        with
        | Some { option = "-S" | "--split-string"; _ } -> None
        | Some { option; attached = None } -> (
            match rest with
            | arg :: rest ->
                options
                  {
                    x with
                    skipped = x.skipped + 2;
                    unset =
                      (match (option, arg) with
                      | ("-u" | "--unset"), Literal name -> name :: x.unset
                      | _ -> x.unset);
                  }
                  rest
            | [] -> Some { x with skipped = x.skipped + 1 })
        | Some { option; attached = Some value } ->
            options
              {
                x with
                skipped = x.skipped + 1;
                unset =
                  (match option with
                  | "-u"
                  | "--unset" ->
                      value :: x.unset
                  | _ -> x.unset);
              }
              rest
        | None -> options { x with skipped = x.skipped + 1 } rest)
    | _ -> Some (assignments x args)
  in
  options
    { skipped = 0; assignments = 0; ignore_environment = false; unset = [] }
    args

let is_interpreter (path : string) : bool =
  one_of [ "sh"; "bash"; "dash"; "ash"; "ksh"; "mksh" ] (Filename.basename path)

let reads_script_from_stdin (args : string option list) : bool =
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
  let options, operands = options_and_operands ~plus:true takes_argument args in
  let has_short_option (letter : char) : bool =
    List.exists
      (fun (opt : string) ->
        (not (String.starts_with ~prefix:"--" opt))
        && String.contains opt letter)
      options
  in
  (not (has_short_option 'c')) && (List_.null operands || has_short_option 's')

(* A wrapper of a command, its arguments before the command, and the
   number of assignments NAME=VALUE that end them *)
type wrapper = { name : string; args : word list; assignments : int }

let wrappers (words : word list) : wrapper list =
  (* the number of words of the wrapper [name] before its command, its
     options, its assignments and, for timeout, its duration, and the
     number of its assignments; None when it runs no command *)
  let wrapper (name : string) (args : word list) : (int * int) option =
    let skip_options ~(short : string) ~(long : string list) : int option =
      let _, operands =
        options_and_operands ~plus:false
          (getopt_takes_argument ~short ~long)
          (List_.map literal args)
      in
      match operands with
      | [] -> None
      | _ :: _ -> Some (List.length args - List.length operands)
    in
    let without_assignments (n : int option) : (int * int) option =
      Option.map (fun (n : int) -> (n, 0)) n
    in
    (* the builtins and the keyword 'time' without a path, the other
       wrappers also by the path of their utility *)
    match (name, utility_of_path name) with
    | _, "sudo" ->
        (* its options and the assignments NAME=VALUE before the command *)
        Option.bind
          (skip_options ~short:"ughprtUCDTR"
             ~long:
               [
                 "--user";
                 "--group";
                 "--host";
                 "--prompt";
                 "--role";
                 "--type";
                 "--other-user";
                 "--close-from";
                 "--chdir";
                 "--command-timeout";
                 "--chroot";
               ])
          (fun (n : int) ->
            let assignments =
              List.drop n args |> List.take_while is_assignment |> List.length
            in
            if n + assignments < List.length args then
              Some (n + assignments, assignments)
            else None)
    | _, "env" -> (
        match env_arguments args with
        | Some { skipped; assignments; _ } when skipped < List.length args ->
            Some (skipped, assignments)
        | Some _
        | None ->
            None)
    | "command", _ ->
        (* 'command -v' and 'command -V' describe the command *)
        let options, _ =
          options_and_operands ~plus:false (one_of []) (List_.map literal args)
        in
        if
          List.exists
            (fun (opt : string) ->
              (not (String.starts_with ~prefix:"--" opt))
              && (String.contains opt 'v' || String.contains opt 'V'))
            options
        then None
        else without_assignments (skip_options ~short:"" ~long:[])
    | "exec", _ -> without_assignments (skip_options ~short:"a" ~long:[])
    | "builtin", _
    | _, "nohup" ->
        without_assignments (skip_options ~short:"" ~long:[])
    | _, "nice" ->
        without_assignments
          (skip_options ~short:"n" ~long:[ "--adjustment" ])
    | "time", _ -> without_assignments (skip_options ~short:"" ~long:[])
    (* the program 'time', whose '-o' and '-f' take the file of the report
       and its format *)
    | _, "time" ->
        without_assignments
          (skip_options ~short:"of" ~long:[ "--output"; "--format" ])
    | _, "timeout" -> (
        match
          skip_options ~short:"sk" ~long:[ "--signal"; "--kill-after" ]
        with
        (* the duration, then the command *)
        | Some n when n + 1 < List.length args -> Some (n + 1, 0)
        | Some _
        | None ->
            None)
    | _ -> None
  in
  let rec chain (words : word list) : wrapper list =
    match words with
    | Literal name :: args -> (
        match wrapper name args with
        | Some (skipped, assignments) ->
            {
              name = utility_of_path name;
              args = List.take skipped args;
              assignments;
            }
            :: chain (List.drop skipped args)
        | None -> [])
    | (Assignment | Other) :: _
    | [] ->
        []
  in
  chain words

let wrapper_length (words : word list) : int =
  List.fold_left
    (fun (n : int) (x : wrapper) -> n + 1 + List.length x.args)
    0 (wrappers words)

let wrapper_assignments (words : word list) : int list =
  List.fold_left
    (fun ((start, indices) : int * int list) (x : wrapper) ->
      let end_ = start + 1 + List.length x.args in
      ( end_,
        indices @ List.init x.assignments (fun (i : int) ->
            end_ - x.assignments + i) ))
    (0, []) (wrappers words)
  |> snd

(* Whether the options [args] of 'exec' include '-c', which runs the
   command with an empty environment; in a group, the letters after 'a' are
   its argument *)
let exec_ignores_environment (args : word list) : bool =
  let options, _ =
    options_and_operands ~plus:false
      (getopt_takes_argument ~short:"a" ~long:[])
      (List_.map literal args)
  in
  List.exists
    (fun (opt : string) ->
      Char.equal opt.[0] '-'
      && String.contains (flags_before_argument ~short:"a" opt) 'c')
    options

let removed_variables (words : word list) : string list option =
  List.fold_left
    (fun (removed : string list option) (x : wrapper) ->
      match (removed, x.name, env_arguments x.args) with
      | None, _, _ -> None
      | Some _, "env", Some { ignore_environment = true; _ } -> None
      | Some names, "env", Some { unset; _ } -> Some (unset @ names)
      | Some _, "exec", _ when exec_ignores_environment x.args -> None
      | Some _, _, _ -> removed)
    (Some []) (wrappers words)

let writes_stdout (name : string) (args : string option list) : bool =
  let options, operands =
    options_and_operands
      ~plus:(one_of [ "declare"; "local"; "typeset" ] name)
      (one_of []) args
  in
  (* an option with one of the letters [letters], '-x', or also '+x' when
     [plus] holds *)
  let has_option ~(plus : bool) (letters : string) : bool =
    List.exists
      (fun (opt : string) ->
        (String.starts_with ~prefix:"-" opt
        || (plus && String.starts_with ~prefix:"+" opt))
        && String.exists (String.contains letters) opt)
      options
  in
  match name with
  | "printf" ->
      not (List.exists (String.starts_with ~prefix:"-v") options)
  (* their lists of variables and of options without operands; with
     operands, '-p' or '+p', '-f' and '-F' of 'declare', 'typeset' and
     'local' print the operands, and the options of 'export' and 'readonly'
     print nothing *)
  | "declare"
  | "typeset"
  | "local" ->
      List_.null operands
      || has_option ~plus:true "p"
      || has_option ~plus:false "fF"
  | "export"
  | "readonly" ->
      List_.null operands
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

type 'w input_assigned = Operands of 'w list | Variable of string

type 'w input_assignment = {
  assigned : 'w input_assigned;
  standard_input : bool;
}

let input_assignments (name : string) (literal : 'w -> string option)
    (words : 'w list) :
    'w input_assignment option =
  (* the options, as (letter, argument), and the operands *)
  let rec split (with_argument : string) (options : (char * string) list)
      (words : 'w list) : (char * string) list * 'w list =
    match words with
    | [] -> (options, [])
    | w :: rest -> (
        match literal w with
        | Some "--" -> (options, rest)
        | Some opt when String.length opt >= 2 && Char.equal opt.[0] '-' -> (
            let letters = String.sub opt 1 (String.length opt - 1) in
            match
              String.to_seq letters
              |> Seq.find_index (fun (c : char) ->
                     String.contains with_argument c)
            with
            | None ->
                split with_argument
                  (String.fold_right
                     (fun (c : char) (acc : (char * string) list) ->
                       (c, "") :: acc)
                     letters options)
                  rest
            | Some i -> (
                let letter = letters.[i] in
                let inline =
                  String.sub letters (i + 1) (String.length letters - i - 1)
                in
                match (inline, rest) with
                | "", arg :: rest ->
                    let arg = Option.value ~default:"" (literal arg) in
                    split with_argument ((letter, arg) :: options) rest
                | "", [] -> ((letter, "") :: options, [])
                | inline, rest ->
                    split with_argument ((letter, inline) :: options) rest))
        | Some _
        | None ->
            (options, words))
  in
  let other_descriptor (options : (char * string) list) : bool =
    List.exists
      (fun ((letter, arg) : char * string) ->
        Char.equal letter 'u' && not (String.equal arg "0"))
      options
  in
  let operands (words : 'w list) : 'w list =
    List.filter (fun (w : 'w) -> Option.is_some (literal w)) words
  in
  match name with
  | "read" -> (
      let options, words = split "adinNptu" [] words in
      let assigned =
        match
          List.find_opt
            (fun ((letter, _) : char * string) -> Char.equal letter 'a')
            options
        with
        | Some (_, array) -> Variable array
        | None -> (
            match operands words with
            | [] -> Variable "REPLY"
            | vars -> Operands vars)
      in
      Some { assigned; standard_input = not (other_descriptor options) })
  | "mapfile"
  | "readarray" -> (
      let options, words = split "dnOsuCc" [] words in
      let assigned =
        match operands words with
        | [] -> Variable "MAPFILE"
        | var :: _ -> Operands [ var ]
      in
      Some { assigned; standard_input = not (other_descriptor options) })
  | _ -> None

let input_variables (name : string) (name_tok : Tok.t) (words : G.expr list) :
    G.ident list =
  match input_assignments name H.shell_literal words with
  | Some { assigned = Operands words; standard_input = true } ->
      List.filter_map H.shell_literal_ident words
  | Some { assigned = Variable var; standard_input = true } ->
      [ (var, Tok.fake_tok name_tok var) ]
  | Some { standard_input = false; _ }
  | None ->
      []
