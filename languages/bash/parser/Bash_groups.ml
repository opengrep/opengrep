(* Lenient: the groups of the input as bash's [parse_matched_pair] reads
   them, which the fallbacks, the recovery and the lexer use to find where a
   construct ends. See the section Matching groups of README.md. *)

open Bash_parser_state

(* Lenient: the closing byte of a group, and the last byte of the
   brackets which close it, which is the closing byte, or the second [)] of
   [))]. *)
type group_end = { close : int; last : int }

(* Lenient: how a group is read (see the section Matching groups of
   README.md): the byte which closes it, the byte which opens a nested
   group of the same kind, whether the quotes and expansions nest in it
   ([quotes]: in backquotes, only escaped bytes are skipped), which
   expansions nest ([$( )], [${ }], [$[ ]], [<( )] and [>( )]), and whether
   the content is read as [parse_comsub] reads it ([comsub]): its comments,
   the patterns of [case] and the bodies of heredocs. *)
type group_rules = {
  close_byte : char;
  open_byte : char option;
  quotes : bool;
  commands : bool;
  parameters : bool;
  brackets : bool;
  processes : bool;
  comsub : bool;
}

let rules_of (group : group) : group_rules =
  let nested =
    {
      close_byte = ')';
      open_byte = None;
      quotes = true;
      commands = true;
      parameters = true;
      brackets = true;
      processes = true;
      comsub = false;
    }
  in
  match group with
  | Parameter_group -> { nested with close_byte = '}' }
  | Command_group -> { nested with open_byte = Some '('; comsub = true }
  | Paren_group ->
      {
        nested with
        open_byte = Some '(';
        parameters = false;
        brackets = false;
        processes = false;
      }
  | Bracket_group ->
      {
        nested with
        close_byte = ']';
        open_byte = Some '[';
        commands = false;
        parameters = false;
        processes = false;
      }
  | Subscript_group -> { nested with close_byte = ']'; open_byte = Some '[' }
  | Backquote_group ->
      {
        nested with
        close_byte = '`';
        quotes = false;
        commands = false;
        parameters = false;
        brackets = false;
        processes = false;
      }

(* Lenient: a byte which ends a word. *)
let is_blank_or_operator (c : char) : bool =
  match c with
  | ' '
  | '\t'
  | '\n'
  | ';'
  | '&'
  | '|'
  | '('
  | ')'
  | '<'
  | '>' ->
      true
  | _ -> false

(* Lenient: where a word of a command substitution is, as [parse_comsub]
   reads it to recognise [case] and [esac]: where a command starts, after
   [case] (its subject), before [in], in the patterns of a case item, or
   elsewhere (an argument). *)
type word_position = Command | Case_subject | Case_in | Pattern | Argument
[@@deriving eq]

(* Lenient: the reserved words which [scan_group] reads: [case], [esac],
   [in] after the subject of a case, and the words after which a command
   starts. *)
type reserved = Case | Esac | In | Command_start

(* Lenient: the reserved words at [position], when [cases] case statements
   are open. *)
let reserved_words (position : word_position) ~(cases : int) :
    (string * reserved) list =
  let command_words : (string * reserved) list =
    ("case", Case)
    :: List.map
         (fun (word : string) -> (word, Command_start))
         [
           "if";
           "then";
           "else";
           "elif";
           "do";
           "while";
           "until";
           "!";
           "{";
           "time";
           "coproc";
         ]
  in
  match position with
  | Command when cases > 0 -> ("esac", Esac) :: command_words
  | Command -> command_words
  | Case_in -> [ ("in", In) ]
  | Pattern -> [ ("esac", Esac) ]
  | Case_subject
  | Argument ->
      []

(* Lenient: the position after the blank or operator [c] at [position]. *)
let operator_position (position : word_position) (c : char) : word_position =
  match (c, position) with
  | (' ' | '\t'), _
  | ('\n' | '|' | '&' | '(' | ')'), Pattern
  | '\n', (Case_subject | Case_in) ->
      position
  | ('<' | '>'), _ -> Argument
  | _ -> Command

(* Lenient: the bytes that bash reads as the nested groups of a word, for
   [holds_shell_operator]. *)
let word_rules : group_rules =
  { (rules_of Parameter_group) with processes = false }

(* Lenient: the offset of the byte which closes the group [group] whose
   content starts at [start], as bash's [parse_matched_pair] finds it with
   the rules of [rules_of], or [None] if the group does not close before
   [hdoc.limit], the end of the body of the heredoc being read, or of the
   input. The bytes are read through program offsets, across the
   gaps between segments. The end of each group read is recorded (see
   [scan_group]), so that a group is read once whatever the number of
   fallbacks which look for its end. *)
let rec group_close (st : t) (group : group) (start : int) : int option =
  let limit = st.hdoc.limit in
  match Group_table.find_opt st.memo.group_ends { start; group; limit } with
  | Some close -> close
  | None -> scan_group st group start ~limit

(* Lenient: the position after what starts at [i] and nests in a group
   read with [rules]: an escaped byte, and with [rules.quotes], a quote,
   [$'...'], [$$], a backquote and the expansions of [rules]; [Some None]
   if it does not end before [limit], and [None] if nothing starts at
   [i]. *)
and skip_nested (st : t) ~(limit : int) (rules : group_rules) (i : int) :
    int option option =
  match st.src.text.[i] with
  | '\\'
  | '\''
  | '"'
  | '`'
  | '$'
  | '<'
  | '>' ->
      skip_nested_at st ~limit rules i
  | _ -> None

(* [skip_nested] at a byte which may start what nests. *)
and skip_nested_at (st : t) ~(limit : int) (rules : group_rules) (i : int) :
    int option option =
  let src = st.src in
  let next = Bash_source.next_offset src ~limit in
  let next2 (i : int) : int option = Option.bind (next i) next in
  let byte_is = Bash_source.byte_is src in
  (* the position after the group which ends at [close] *)
  let after (close : int option) : int option = Option.bind close next in
  let nested (group : group) (content : int option) : int option option =
    Some (after (Option.bind content (group_close st group)))
  in
  (* the position after the expansion whose [$] is at [i] *)
  let expansion (i : int) : int option option =
    match next i with
    | Some o when Char.equal src.text.[o] '(' && byte_is (next o) '(' -> (
        (* [$((], arithmetic, without comments, when its content closes
           with [))], and a command substitution otherwise, as bash reads
           it *)
        match next2 o with
        | Some content -> (
            match matching_close st Paren_group content ~twice:true with
            | Some { last; _ } -> Some (next last)
            | None -> nested Command_group (next o))
        | None -> Some None)
    | Some o when Char.equal src.text.[o] '(' -> nested Command_group (next o)
    | Some o when Char.equal src.text.[o] '{' -> nested Parameter_group (next o)
    | Some o when Char.equal src.text.[o] '[' -> nested Bracket_group (next o)
    | _ -> None
  in
  let backquoted (i : int) : int option option =
    nested Backquote_group (next i)
  in
  let rec single_quoted (i : int option) ~(escapes : bool) : int option =
    match i with
    | None -> None
    | Some i -> (
        match src.text.[i] with
        | '\\' when escapes -> single_quoted (next2 i) ~escapes
        | '\'' -> next i
        | _ -> single_quoted (next i) ~escapes)
  in
  let rec double_quoted (i : int option) : int option =
    match i with
    | None -> None
    | Some i -> (
        let nested_or_next (j : int option option) : int option =
          match j with
          | Some j -> double_quoted j
          | None -> double_quoted (next i)
        in
        match src.text.[i] with
        | '\\' -> double_quoted (next2 i)
        | '"' -> next i
        | '`' -> nested_or_next (backquoted i)
        | '$' when byte_is (next i) '$' -> double_quoted (next2 i)
        | '$' -> nested_or_next (expansion i)
        | _ -> double_quoted (next i))
  in
  let dollar_then (c : char) : bool =
    Char.equal src.text.[i] '$' && byte_is (next i) c
  in
  match src.text.[i] with
  | '\\' -> Some (next2 i)
  | _ when not rules.quotes -> None
  | '\'' -> Some (single_quoted (next i) ~escapes:false)
  | '"' -> Some (double_quoted (next i))
  | '`' -> backquoted i
  | _ when dollar_then '\'' -> Some (single_quoted (next2 i) ~escapes:true)
  | _ when dollar_then '$' -> Some (next2 i)
  | _ when rules.commands && dollar_then '(' -> expansion i
  | _ when rules.parameters && dollar_then '{' -> expansion i
  | _ when rules.brackets && dollar_then '[' -> expansion i
  | '<'
  | '>'
    when rules.processes && byte_is (next i) '(' ->
      (* a process substitution, read as [parse_comsub] reads it *)
      nested Command_group (next2 i)
  | _ -> None

(* Lenient: reads a group with [rules_of group]. A scan which reaches an
   offset at the start of a word in command position and outside a case is
   in the state in which a scan of the group starts there: the end of the
   group is the end of the group read from there. When the group does not
   close, this is recorded for each such offset ([visited]), so that a
   later scan stops at the first one it reaches, and a scan stops at an
   offset whose end is recorded.
   With [rules.comsub], [case] and [esac] are reserved words where
   [parse_comsub] recognises them ([word_position]); [cases] is the number
   of [case] open, whose patterns end with a [)] which closes nothing. *)
and scan_group (st : t) (group : group) (start : int) ~(limit : int) :
    int option =
  let src = st.src in
  let rules = rules_of group in
  let next = Bash_source.next_offset src ~limit in
  let key (start : int) : group_key = { start; group; limit } in
  (* the offset after the word [word] at [i], when it is at [i] *)
  let word_at (i : int) (word : string) : int option option =
    let n = String.length word in
    let rec from (k : int) (j : int option) : int option option =
      match j with
      | _ when Int.equal k n -> (
          match j with
          | None -> Some None
          | Some j when is_blank_or_operator src.text.[j] -> Some (Some j)
          | Some _ -> None)
      | Some j when Char.equal src.text.[j] word.[k] -> from (k + 1) (next j)
      | _ -> None
    in
    from 0 (Some i)
  in
  (* the reserved word at [i] among [words], and the offset after it *)
  let reserved_at (i : int) (words : (string * reserved) list) :
      (reserved * int option) option =
    List.find_map
      (fun ((word, reserved) : string * reserved) ->
        Option.map
          (fun (after : int option) -> (reserved, after))
          (word_at i word))
      words
  in
  (* the delimiter of the heredoc whose operator ends before [i], with
     whether its tabs are stripped ([<<-]), and the offset after its word;
     the quotes and backslashes of the word are removed, as bash compares
     the lines with its text *)
  let heredoc_word (i : int option) : ((string * bool) * int option) option =
    let tabs = Bash_source.byte_is src i '-' in
    let rec blanks (j : int option) : int option =
      match j with
      | Some j when Char.equal src.text.[j] ' ' || Char.equal src.text.[j] '\t'
        ->
          blanks (next j)
      | j -> j
    in
    let buf = Buffer.create 8 in
    let rec word (j : int option) : int option =
      match j with
      | Some j when not (is_blank_or_operator src.text.[j]) ->
          (match src.text.[j] with
          | '"'
          | '\''
          | '\\' ->
              ()
          | c -> Buffer.add_char buf c);
          word (next j)
      | j -> j
    in
    let after = word (blanks (if tabs then Option.bind i next else i)) in
    if Int.equal (Buffer.length buf) 0 then None
    else Some ((Buffer.contents buf, tabs), after)
  in
  (* the offset after the bodies of the heredocs [heredocs], which start at
     [i]: a body ends after the line of its delimiter, or at the [)] after
     a line which starts with it, as bash 5.3 reads a command substitution
     (see [stop_line]); [None] if a body does not end *)
  let rec skip_bodies (i : int option) (heredocs : (string * bool) list) :
      int option =
    match (heredocs, i) with
    | [], _ -> i
    | _ :: _, None -> None
    | (stop, tabs) :: rest, Some line -> (
        match stop_line src ~stop ~tabs ~in_cmd_subst:true line with
        | Some { body_end = Stop_paren_line; stop_end; _ } ->
            Bash_source.program_offset_at src stop_end
        | Some { body_end = Stop_line; _ } ->
            skip_bodies (Option.bind (line_end line) next) rest
        | None -> skip_bodies (Option.bind (line_end line) next) heredocs)
  (* the newline which ends the line from [line], which no backslash
     escapes *)
  and line_end (line : int) : int option =
    match Bash_source.find_program_byte src line '\n' with
    | Some nl when nl < limit -> (
        match Bash_source.escaping_backslash ~reading:Heredoc_lines src nl with
        | Some _ -> line_end (nl + 1)
        | None -> Some nl)
    | Some _
    | None ->
        None
  in
  let rec go ~(pending : (string * bool) list) (i : int option)
      ~(word_start : bool) (position : word_position) (cases : int)
      (visited : int list) : int option * int list =
    match i with
    | None -> (None, visited)
    | Some i -> (
        let scan_start =
          word_start && Int.equal cases 0 && List.is_empty pending
          && ((not rules.comsub) || equal_word_position position Command)
        in
        match
          if scan_start then Group_table.find_opt st.memo.group_ends (key i)
          else None
        with
        | Some close -> (close, visited)
        | None -> (
            let visited = if scan_start then i :: visited else visited in
            (* the position after a word which is not a reserved word *)
            let after_word : word_position =
              match position with
              | Case_subject -> Case_in
              | Pattern -> Pattern
              | Command
              | Case_in
              | Argument ->
                  Argument
            in
            let reserved =
              if word_start && rules.comsub then
                reserved_at i (reserved_words position ~cases)
              else None
            in
            match reserved with
            | Some (Case, after) ->
                go ~pending after ~word_start:true Case_subject (cases + 1)
                  visited
            | Some (Esac, after) ->
                go ~pending after ~word_start:true Argument (cases - 1) visited
            | Some (In, after) ->
                go ~pending after ~word_start:true Pattern cases visited
            | Some (Command_start, after) ->
                go ~pending after ~word_start:true Command cases visited
            | None -> (
                match skip_nested st ~limit rules i with
                | Some j ->
                    go ~pending j ~word_start:false
                      (if word_start then after_word else position)
                      cases visited
                | None -> (
                    match src.text.[i] with
                    | '#' when word_start && rules.comsub ->
                        let rec line (j : int option) : int option =
                          match j with
                          | Some j when not (Char.equal src.text.[j] '\n') ->
                              line (next j)
                          | _ -> j
                        in
                        go ~pending
                          (line (next i))
                          ~word_start:true position cases visited
                    | '<'
                      when rules.comsub && Bash_source.byte_is src (next i) '<'
                      -> (
                        let after_op = Option.bind (next i) next in
                        if Bash_source.byte_is src after_op '<' then
                          (* a here-string *)
                          go ~pending
                            (Option.bind after_op next)
                            ~word_start:true Argument cases visited
                        else
                          (* a heredoc, whose body follows the next newline *)
                          match heredoc_word after_op with
                          | Some (heredoc, after) ->
                              go ~pending:(pending @ [ heredoc ]) after
                                ~word_start:false Argument cases visited
                          | None ->
                              go ~pending after_op ~word_start:true Argument
                                cases visited)
                    | '\n' when not (List.is_empty pending) ->
                        go ~pending:[]
                          (skip_bodies (next i) pending)
                          ~word_start:true Command cases visited
                    | '(' when cases > 0 && equal_word_position position Pattern
                      ->
                        (* the parenthesis which may open the patterns *)
                        go ~pending (next i) ~word_start:true Pattern cases
                          visited
                    | ')' when cases > 0 ->
                        go ~pending (next i) ~word_start:true Command cases
                          visited
                    | c when Char.equal c rules.close_byte -> (Some i, visited)
                    | c when Option.equal Char.equal (Some c) rules.open_byte ->
                        (* a nested group, read once *)
                        go ~pending
                          (Option.bind
                             (Option.bind (next i) (group_close st group))
                             next)
                          ~word_start:true Command cases visited
                    | ';'
                      when cases > 0
                           && (Bash_source.byte_is src (next i) ';'
                              || Bash_source.byte_is src (next i) '&') ->
                        (* a case operator, after which patterns start *)
                        go ~pending
                          (Option.bind (next i) next)
                          ~word_start:true Pattern cases visited
                    | c when is_blank_or_operator c ->
                        go ~pending (next i) ~word_start:true
                          (operator_position position c)
                          cases visited
                    | _ ->
                        go ~pending (next i) ~word_start:false
                          (if word_start then after_word else position)
                          cases visited))))
  in
  let close, visited =
    match Bash_source.program_offset_at src start with
    | Some first when first < limit ->
        go ~pending:[] (Some first) ~word_start:true Command 0 [ start ]
    | _ -> (None, [ start ])
  in
  (* a group which closes is recorded from its start only: recording each
     visited offset costs more than the scans it saves *)
  List.iter
    (fun (i : int) -> Group_table.replace st.memo.group_ends (key i) close)
    (match close with
    | None -> visited
    | Some _ -> [ start ]);
  close

(* Lenient: whether the program bytes from [start] to [end_] hold, outside
   what nests in a word (see [skip_nested]), a byte which bash reads as an
   operator in a word: [<], [>], [|], [&] or [;]. *)
and holds_shell_operator (st : t) ~(start : int) ~(end_ : int) : bool =
  let rec from (i : int option) : bool =
    match i with
    | None -> false
    | Some i -> (
        match skip_nested st ~limit:end_ word_rules i with
        | Some j -> from j
        | None -> (
            match st.src.text.[i] with
            | '<'
            | '>'
            | '|'
            | '&'
            | ';' ->
                true
            | _ -> from (Bash_source.next_offset st.src ~limit:end_ i)))
  in
  match Bash_source.program_offset_at st.src start with
  | Some first when first < end_ -> from (Some first)
  | _ -> false

(* Lenient: the end of the group [group] whose content starts at [start]
   (see [group_close]); with [twice], the next byte that [rune] reads after
   the closing byte must close too, as the [))] of arithmetic, which
   escaped newlines and gaps may separate, and [None] is returned
   otherwise. *)
and matching_close (st : t) (group : group) (start : int) ~(twice : bool) :
    group_end option =
  match group_close st group start with
  | None -> None
  | Some close when not twice -> Some { close; last = close }
  | Some close -> (
      match Bash_source.rune_from st.src ~limit:st.hdoc.limit (close + 1) with
      | Some last when Char.equal st.src.text.[last] st.src.text.[close] ->
          Some { close; last }
      | _ -> None)
