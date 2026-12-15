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

type jump = Break | Continue | Leave

let jump (name : string) (word_count : int) : jump option =
  match name with
  | "break" -> Some Break
  | "continue" -> Some Continue
  | "return"
  | "exit"
    when word_count <= 1 ->
      Some Leave
  | _ -> None

(* An option among [options] *)
let one_of (options : string list) (opt : string) : bool =
  List.exists (String.equal opt) options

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
  one_of builtin name || one_of posix_utility name

(* Whether a word is an option of a command, '-x' or '+x', as getopt reads
   them *)
let is_option (word : string option) : bool =
  match word with
  | Some w ->
      String.length w >= 2 && (Char.equal w.[0] '-' || Char.equal w.[0] '+')
  | None -> false

(* The options and the operands of the words [words] of a command whose
   options that [takes_argument] holds of take the next word as their
   argument, until '--' or the first operand *)
let options_and_operands (takes_argument : string -> bool)
    (words : string option list) : string list * string option list =
  let rec split (options : string list) (words : string option list) =
    match words with
    | Some "--" :: rest -> (List.rev options, rest)
    | (Some opt as word) :: rest when is_option word -> (
        match rest with
        | _ :: rest when takes_argument opt -> split (opt :: options) rest
        | _ -> split (opt :: options) rest)
    | words -> (List.rev options, words)
  in
  split [] words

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
  let options, operands = options_and_operands takes_argument args in
  let has_short_option (letter : char) : bool =
    List.exists
      (fun (opt : string) ->
        (not (String.starts_with ~prefix:"--" opt))
        && String.contains opt letter)
      options
  in
  (not (has_short_option 'c')) && (List_.null operands || has_short_option 's')

let wrapper_length (words : string option list) : int =
  (* the words of the wrapper [name] before its command, its options and,
     for timeout, its duration; None when it runs no command *)
  let wrapper (name : string) (args : string option list) : int option =
    let skip_options (with_argument : string list) : int option =
      let _, operands = options_and_operands (one_of with_argument) args in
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
            when is_option (Some w) || String.contains w '=' ->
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

let writes_stdout (name : string) (args : string option list) : bool =
  let options, operands = options_and_operands (one_of []) args in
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

let input_variables (name : string) (name_tok : Tok.t) (words : G.expr list) :
    G.ident list =
  (* the options, as (letter, argument), and the operands *)
  let rec split (with_argument : string) (options : (char * string) list)
      (words : G.expr list) : (char * string) list * G.expr list =
    match words with
    | [] -> (options, [])
    | w :: rest -> (
        match H.shell_literal_ident w with
        | Some ("--", _) -> (options, rest)
        | Some (opt, _)
          when String.length opt >= 2 && Char.equal opt.[0] '-' -> (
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
                    let arg = Option.value ~default:"" (H.shell_literal arg) in
                    split with_argument ((letter, arg) :: options) rest
                | "", [] -> ((letter, "") :: options, [])
                | inline, rest ->
                    split with_argument ((letter, inline) :: options) rest))
        | Some _
        | None ->
            (options, words))
  in
  let operands (words : G.expr list) : G.ident list =
    List.filter_map H.shell_literal_ident words
  in
  let other_descriptor (options : (char * string) list) : bool =
    List.exists
      (fun ((letter, arg) : char * string) ->
        Char.equal letter 'u' && not (String.equal arg "0"))
      options
  in
  let default (var : string) : G.ident = (var, Tok.fake_tok name_tok var) in
  match name with
  | "read" -> (
      let options, words = split "adinNptu" [] words in
      if other_descriptor options then []
      else
        match
          List.find_opt
            (fun ((letter, _) : char * string) -> Char.equal letter 'a')
            options
        with
        | Some (_, array) -> [ (array, Tok.fake_tok name_tok array) ]
        | None -> (
            match operands words with
            | [] -> [ default "REPLY" ]
            | vars -> vars))
  | "mapfile"
  | "readarray" -> (
      let options, words = split "dnOsuCc" [] words in
      if other_descriptor options then []
      else
        match operands words with
        | [] -> [ default "MAPFILE" ]
        | var :: _ -> [ var ])
  | _ -> []
