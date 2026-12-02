(* Port of mvdan/sh syntax/parser.go: the functions that are not in
   [Bash_parser_state] or [Bash_parser_base], and the entry point [Parse].
   See README.md in this directory. *)

open Bash_parser_state
open Bash_parser_base
open Bash_lexer
open Bash_parser_arithm
open Bash_pattern
open Bash_groups
open Bash_lenient
open AST_bash

(* The token from [start] to the next rune, for a token whose runes the
   parser reads itself. Escaped newlines before the next rune belong to
   neither. *)
let tok_to_next_rune (st : t) (start : pos) : tok =
  tok st ~start ~end_:(token_end st start)

(* Go's [string(r)] for a code point or a sentinel. *)
let string_of_rune (r : int) : string =
  let u = if Uchar.is_valid r then Uchar.of_int r else Uchar.rep in
  let buf = Buffer.create 4 in
  Buffer.add_utf_8_uchar buf u;
  Buffer.contents buf

let new_stmt (position : tok) : stmt =
  {
    position;
    semicolon = None;
    negated = false;
    repeated_negations = [];
    background = false;
    coprocess = false;
    disown = false;
    cmd = None;
    redirs = [];
  }

let quoted_bin_cmd (op : Bash_token.bin_cmd_operator) : string =
  quoted (Bash_token.to_string (Bash_token.token_of_bin_cmd_operator op))

let quoted_bin_test (op : Bash_token.bin_test_operator) : string =
  quoted (Bash_token.to_string (Bash_token.token_of_bin_test_operator op))

let quoted_un_test (op : Bash_token.un_test_operator) : string =
  quoted (Bash_token.to_string (Bash_token.token_of_un_test_operator op))

(* wordAnyNumber *)
let rec word_any_number (st : t) : word =
  match word_parts st with
  | [ Lit l ] ->
      (* Pattern: a word which is only [...] is an ellipsis. *)
      { parts = [ whole_word_part st l ] }
  | parts -> { parts }

(* call *)
and call (w : word) : call_expr = { assigns = []; args = [ w ] }

(* unquotedWordBytes *)
and unquoted_word_bytes (w : word) : string * bool =
  unquoted_word_bytes_with w ~expansion:(fun (_ : Buffer.t) (_ : word_part) ->
      ())

(* [unquotedWordBytes], where [expansion] appends the bytes of a part which
   is not a literal or a quote. *)
and unquoted_word_bytes_with (w : word)
    ~(expansion : Buffer.t -> word_part -> unit) : string * bool =
  let buf = Buffer.create 4 in
  let quoted =
    List.fold_left
      (fun (quoted : bool) (part : word_part) ->
        unquoted_word_part buf part false ~expansion || quoted)
      false w.parts
  in
  (Buffer.contents buf, quoted)

(* unquotedWordPart: appends the unquoted bytes of [part] to [buf]. *)
and unquoted_word_part (buf : Buffer.t) (part : word_part) (quotes : bool)
    ~(expansion : Buffer.t -> word_part -> unit) : bool =
  match part with
  | Lit (value, _) ->
      let len = String.length value in
      let rec from (i : int) (quoted : bool) : bool =
        if i >= len then quoted
        else if
          Char.equal value.[i] '\\'
          && ((not quotes)
             || (i + 1 < len && dquote_escaped (Char.code value.[i + 1])))
        then (
          if i + 1 < len then Buffer.add_char buf value.[i + 1];
          from (i + 2) true)
        else (
          Buffer.add_char buf value.[i];
          from (i + 1) quoted)
      in
      from 0 false
  | SglQuoted { value = value, _; _ } ->
      Buffer.add_string buf value;
      true
  | DblQuoted q ->
      List.iter
        (fun (part : word_part) ->
          ignore (unquoted_word_part buf part true ~expansion))
        q.parts;
      true
  | part ->
      expansion buf part;
      false

(* doHeredocs *)
and do_heredocs (st : t) : unit =
  if st.heredocs_count > st.buried_hdocs then (
    ignore (rune st);
    (* consume '\n', since we know [st.tok] is [Newl] *)
    let old = st.quote and old_hdoc = st.hdoc in
    let hdocs = take_unburied_heredocs st in
    List.iteri
      (fun (i : int) (r : redirect) ->
        st.quote <-
          (match r.op with
          | DashHdoc -> HdocBodyTabs
          | _ -> HdocBody);
        let stop, quoted = heredoc_stop st r.word in
        st.hdoc_stops <- Some stop :: st.hdoc_stops;
        (* the body of a heredoc in another one ends before the end of
           the other one *)
        st.hdoc <-
          {
            (no_hdoc st.src) with
            limit = old_hdoc.limit;
            read_end = old_hdoc.limit;
            in_cmd_subst = lenient st && st.in_comsub;
          };
        if i > 0 && rune_is st '\n' then ignore (rune st);
        if quoted then r.hdoc <- quoted_hdoc_word st
        else if lenient st then r.hdoc <- heredoc_body_lenient st r stop
        else (
          next st;
          r.hdoc <- get_word st);
        match st.hdoc_stops with
        | None :: rest ->
            r.close_pos <- st.hdoc_close_pos;
            st.hdoc_stops <- rest
        | Some _ :: rest -> st.hdoc_stops <- rest
        | [] -> ())
      hdocs;
    st.quote <- old;
    st.hdoc <- old_hdoc)

(* The delimiter of a heredoc, and whether it is quoted. With Lenient,
   which accepts expansions in the word, as bash, which does not expand
   them, an expansion is its text. *)
and heredoc_stop (st : t) (w : word) : string * bool =
  if lenient st then
    (* as bash, the escapes of [$'...'] are expanded *)
    let ansi_c (part : word_part) : word_part =
      match part with
      | SglQuoted ({ dollar = true; value = value, value_tok; _ } as q) ->
          SglQuoted { q with value = (ansi_c_value value, value_tok) }
      | part -> part
    in
    unquoted_word_bytes_with
      { parts = List.map ansi_c w.parts }
      ~expansion:(fun (buf : Buffer.t) (part : word_part) ->
        Buffer.add_string buf
          (program_value st
             (tok_offset (AST_bash_loc.word_part_pos part))
             (tok_end_offset (AST_bash_loc.word_part_last_tok part))))
  else unquoted_word_bytes w

(* gotRsrv: the token of the reserved word [value], if it is the current
   token, which is then consumed. *)
and got_rsrv (st : t) (value : string) : tok option =
  if lit_word_is st value then (
    let pos = cur_tok st in
    next st;
    Some pos)
  else None

(* follow *)
and follow (st : t) (lpos : pos) (left : string) (tok : Bash_token.token) : unit
    =
  if not (got st tok) then follow_err st lpos (quoted left) (quoted_token tok)

(* followRsrv *)
and follow_rsrv (st : t) (lpos : pos) (left : string) (value : string) : tok =
  match got_rsrv st value with
  | Some pos -> pos
  | None ->
      recover st
        (fun () -> recovered_tok st)
        (fun () -> follow_err st lpos (quoted left) (quoted value))

(* followStmts *)
and follow_stmts (st : t) (left : string) (lpos : pos) (stops : string list) :
    stmt list =
  (* Bash disallows empty command lists: "A list is a sequence of one or
     more pipelines...". *)
  if got st Semicolon then follow_err st lpos (quoted left) "a statement list"
  else
    let error_count = st.error_count in
    match stmt_list st stops with
    | [] when lenient st && st.error_count > error_count ->
        (* Lenient: the list is empty because its statements failed, which
           is reported already. *)
        []
    | [] ->
        recover st
          (fun () -> [ new_stmt (recovered_tok st) ])
          (fun () -> follow_err st lpos (quoted left) "a statement list")
    | stmts -> stmts

(* followWordTok *)
and follow_word_tok (st : t) (tok : Bash_token.token) (pos : pos) : word =
  match get_word st with
  | Some w -> w
  | None ->
      recover st
        (fun () -> word_one (Lit ("", recovered_tok st)))
        (fun () -> follow_err st pos (quoted_token tok) "a word")

(* stmtEnd. [n_pos] is the position of the node. *)
and stmt_end (st : t) (n_pos : pos) (start : string) (end_ : string) : tok =
  match got_rsrv st end_ with
  | Some pos -> pos
  | None ->
      recover st
        (fun () -> recovered_tok st)
        (fun () ->
          pos_err st n_pos
            (Printf.sprintf "%s statement must end with %s" (quoted start)
               (quoted end_)))

(* quoteErr *)
and quote_err : 'a. t -> pos -> Bash_token.token -> 'a =
 fun (st : t) (lpos : pos) (quote : Bash_token.token) ->
  pos_err st lpos
    (Printf.sprintf "reached %s without closing quote %s" (quoted_token st.tok)
       (quoted_token quote))

(* IsKeyword: whether [word] is a reserved word of bash. Upstream's
   [isKeyword] adds the reserved words of zsh, so that under bash it is
   [IsKeyword]. *)
and is_keyword (word : string) : bool =
  match word with
  | "!"
  | "[["
  | "]]"
  | "case"
  | "coproc"
  | "do"
  | "done"
  | "elif"
  | "else"
  | "esac"
  | "fi"
  | "for"
  | "function"
  | "if"
  | "in"
  | "select"
  | "then"
  | "time"
  | "until"
  | "while"
  | "{"
  | "}" ->
      true
  | _ -> false

(* stmts: the statements up to one of [stops], or to the end of the
   enclosing construct. *)
and stmts (st : t) (stops : string list) : stmt list =
  let rec loop (got_end : bool) (acc : stmt list) : stmt list =
    if tok_is st EOF then acc
    else
      let new_line = got st Newl in
      let next_stmt () : stmt option =
        let stop =
          match st.tok with
          | LitWord ->
              if List.exists (String.equal st.val_) stops then true
              else (
                if String.equal st.val_ "}" then
                  cur_err st
                    (Printf.sprintf "%s can only be used to close a block"
                       (quoted_token RightBrace));
                false)
          | RightParen -> equal_quote_state st.quote SubCmd
          | BckQuote -> backquote_end st
          | DblSemicolon
          | SemiAnd
          | DblSemiAnd
          | SemiOr -> (
              match st.quote with
              | SwitchCase -> true
              | _ ->
                  cur_err st
                    (Printf.sprintf "%s can only be used in a case clause"
                       (quoted_token st.tok)))
          | _ -> false
        in
        if stop then None
        else (
          if (not new_line) && not got_end then
            cur_err st "statements must be separated by &, ; or a newline";
          if tok_is st EOF then None
          else
            match get_stmt st ~read_end:true ~bin_cmd:false with
            | None -> invalid_stmt_start st
            | Some s -> Some s)
      in
      match
        if lenient st && recovering st then recover_stmt st ~stops next_stmt
        else Option.map Option.some (next_stmt ())
      with
      | None -> acc
      | Some (Some s) -> loop (Option.is_some s.semicolon) (s :: acc)
      | Some None -> loop true acc
  in
  List.rev (loop true [])

(* stmtList *)
and stmt_list (st : t) (stops : string list) : stmt list = stmts st stops

(* invalidStmtStart *)
and invalid_stmt_start : 'a. t -> 'a =
 fun (st : t) ->
  match st.tok with
  | Semicolon
  | And
  | Or
  | AndAnd
  | OrOr
  | AndPipe
  | AndBang ->
      cur_err st
        (Printf.sprintf "%s can only immediately follow a statement"
           (quoted_token st.tok))
  | RightParen ->
      cur_err st
        (Printf.sprintf "%s can only be used to close a subshell"
           (quoted_token st.tok))
  | _ ->
      cur_err st
        (Printf.sprintf "%s is not a valid start for a statement"
           (quoted_token st.tok))

(* getWord *)
and get_word (st : t) : word option =
  match word_any_number st with
  | { parts = [] } -> None
  | w -> Some w

(* wordParts *)
and word_parts (st : t) : word_part list =
  let old = st.word_cont in
  st.word_cont <- true;
  let rec loop (acc : word_part list) : word_part list =
    enter_node st;
    let n = if lenient st then word_part_lenient st else word_part st in
    leave_node st;
    match n with
    | None -> acc
    | Some n -> if st.spaced then n :: acc else loop (n :: acc)
  in
  let parts = List.rev (loop []) in
  st.word_cont <- old;
  parts

(* ensureNoNested *)
and ensure_no_nested (st : t) (pos : pos) : unit =
  (* Lenient: bash allows expansions in heredoc words. *)
  if st.forbid_nested && not (lenient st) then
    pos_err st pos "expansions not allowed in heredoc words"

(* wordPart *)
and word_part (st : t) : word_part option =
  match st.tok with
  | Lit
  | LitWord
  | LitRedir ->
      let l = lit st st.pos st.val_ in
      next st;
      Some (Lit l)
  | DollBrace ->
      ensure_no_nested st st.pos;
      if rune_is st '|' || rune_is st ' ' || rune_is st '\t' || rune_is st '\n'
      then (
        let left = cur_tok st in
        let left_pos = st.pos in
        let reply_var = rune_is st '|' in
        let old = pre_nested st SubCmdBraces in
        ignore (rune st);
        (* don't tokenize '|' *)
        next st;
        let stmts = stmt_list st [ "}" ] in
        post_nested st old;
        match got_rsrv st "}" with
        | Some right ->
            Some
              (CmdSubst
                 {
                   left;
                   right;
                   stmts;
                   backquotes = false;
                   temp_file = not reply_var;
                   reply_var;
                 })
        | None -> matching_err st left_pos DollBrace RightBrace)
      else Option.map (fun (pe : param_exp) -> ParamExp pe) (param_exp st)
  | DollDblParen
  | DollBrack ->
      arithm_exp_part st
  | DollParen ->
      ensure_no_nested st st.pos;
      Some (CmdSubst (cmd_subst st))
  | Dollar when is_pattern st -> dollar_part st
  | Dollar -> dollar st
  | RdrIn when deep_ellipsis_start st -> Some (deep_ellipsis st)
  | AssgnParen ->
      (* Lenient: zsh's process substitution [=(...)]. *)
      if lenient st then Some (proc_subst st CmdInTemp)
      else
        reject_lang st st.pos [ LangZsh ]
          (Printf.sprintf "%s process substitutions" (quoted_token st.tok))
  | CmdIn -> Some (proc_subst st CmdIn)
  | CmdOut -> Some (proc_subst st CmdOut)
  | SglQuote
  | DollSglQuote ->
      let left = cur_tok st in
      let left_pos = st.pos in
      let value_start = st.tok_end in
      let dollar = tok_is st DollSglQuote in
      let rec loop (r : int) : word_part option =
        if Int.equal r (Char.code '\\') then (
          if dollar then ignore (rune st);
          loop (rune st))
        else if Int.equal r (Char.code '\'') then (
          let right_pos = next_pos st in
          (* Lenient: the value ends before the bytes that [rune] drops *)
          let value_end =
            if lenient st then
              end_before ~escaped_newlines:false st ~start:value_start right_pos
            else right_pos
          in
          let value = (end_lit st, tok st ~start:value_start ~end_:value_end) in
          ignore (rune st);
          let right = tok_to_next_rune st right_pos in
          next st;
          Some (SglQuoted { left; right; dollar; value }))
        else if Int.equal r esc_newl then (
          append_lit st "\\\n";
          loop (rune st))
        else if
          lenient st
          && Int.equal r (Char.code '`')
          && st.open_bquotes > 0 && backquote_end st
        then
          (* Lenient: as bash finds the end of a command substitution in
             backquotes before it reads the quotes inside, a quote does not
             hold the closing backquote. *)
          quote_err st left_pos SglQuote
        else if Int.equal r rune_eof then (
          st.tok <- EOF;
          recover st
            (fun () ->
              Some
                (SglQuoted
                   {
                     left;
                     right = recovered_tok st;
                     dollar;
                     value = ("", recovered_tok st);
                   }))
            (fun () -> quote_err st left_pos SglQuote))
        else loop (rune st)
      in
      let r = st.r in
      new_lit st r;
      loop r
  | DblQuote
  | DollDblQuote -> (
      match st.quote with
      | DblQuotes ->
          (* [st.tok] is [DblQuote], as "foo$" puts $ in the lit *)
          None
      | _ -> Some (DblQuoted (dbl_quoted st)))
  | BckQuote -> if backquote_end st then None else backquote_cmd_subst st
  | tok -> (
      match Bash_token.glob_operator_of_token tok with
      | Some op -> Some (ext_glob st op)
      | None -> None)

(* The case [dollar] of [wordPart]. *)
and dollar (st : t) : word_part option =
  let dollar_pos = st.pos in
  match param_exp st with
  | None ->
      (* was not actually a parameter expansion, like: "foo$" *)
      let l = lit st st.pos "$" in
      next st;
      Some (Lit l)
  | Some pe ->
      ensure_no_nested st dollar_pos;
      Some (ParamExp pe)

(* The case [dollDblParen] or [dollBrack] of [wordPart]. *)
and arithm_exp_part (st : t) : word_part option =
  ensure_no_nested st st.pos;
  let left_tok = st.tok in
  let left = cur_tok st in
  let left_pos = st.pos in
  let bracket = Bash_token.equal_token left_tok DollBrack in
  let old = pre_nested st ArithmExpr in
  next st;
  let unsigned = got st Hash in
  (* Lenient: mksh's unsigned expression. *)
  if unsigned && not (lenient st) then
    reject_lang st left_pos [ LangMirBSDKorn ] "unsigned expressions";
  let x =
    (* Lenient: an empty expression, which bash evaluates to 0. *)
    if lenient st then arithm_expr st false
    else Some (follow_arithm st left_tok left_pos)
  in
  let arithm (right : tok) : word_part =
    ArithmExp { left; right; bracket; unsigned; x }
  in
  if not bracket then Some (arithm (arithm_end st DollDblParen left_pos old))
  else if tok_is st RightBrack then (
    post_nested st old;
    let right = cur_tok st in
    next st;
    Some (arithm right))
  else
    recover st
      (fun () -> Some (arithm (recovered_tok st)))
      (fun () -> arithm_matching_err st left_pos DollBrack RightBrack)

(* The case [bckQuote] of [wordPart], once [backquoteEnd] is false. *)
and backquote_cmd_subst (st : t) : word_part option =
  ensure_no_nested st st.pos;
  let left = cur_tok st in
  let left_pos = st.pos in
  let old = pre_nested st SubCmdBckquo in
  st.open_bquotes <- st.open_bquotes + 1;
  (match old.quote with
  | DblQuotes -> st.open_bquote_dbls <- st.open_bquote_dbls + 1
  | _ -> ());
  (* The lexer didn't call [rune] for us, so that it could have the
     right [open_bquotes] to properly handle backslashes. *)
  ignore (rune st);
  next st;
  let stmts = with_comsub st false (fun () -> stmt_list st []) in
  if tok_is st BckQuote && st.last_bquote_esc < st.open_bquotes - 1 then (
    (* e.g. found ` before the nested backquote \` was closed. *)
    st.tok <- EOF;
    quote_err st left_pos BckQuote);
  (* Like other shells, end heredocs whose bodies did not start
     before the closing backquote, unlike with "$(". *)
  ignore (take_unburied_heredocs st : redirect list);
  post_nested st old;
  st.open_bquotes <- st.open_bquotes - 1;
  (match old.quote with
  | DblQuotes -> st.open_bquote_dbls <- st.open_bquote_dbls - 1
  | _ -> ());
  let right = cur_tok st in
  (* Like above, the lexer didn't call [rune] for us. *)
  ignore (rune st);
  let right =
    if got st BckQuote then right
    else
      recover st
        (fun () -> recovered_tok st)
        (fun () -> quote_err st left_pos BckQuote)
  in
  Some
    (CmdSubst
       {
         left;
         right;
         stmts;
         backquotes = true;
         temp_file = false;
         reply_var = false;
       })

(* The case of [cmdIn] and [cmdOut] of [wordPart]. *)
and proc_subst (st : t) (op : Bash_token.proc_operator) : word_part =
  ensure_no_nested st st.pos;
  let op_pos = cur_tok st in
  let op_offset = st.pos in
  let old = pre_nested st SubCmd in
  next st;
  let stmts = with_comsub st true (fun () -> stmt_list st []) in
  post_nested st old;
  let rparen =
    matched st op_offset (Bash_token.token_of_proc_operator op) RightParen
  in
  ProcSubst { op_pos; rparen; op; stmts }

(* The case of the extended globs of [wordPart]. *)
and ext_glob (st : t) (op : Bash_token.glob_operator) : word_part =
  let op_pos = cur_tok st in
  let op_offset = st.pos in
  let rec loop (r : int) (lparens : int) : int =
    if Int.equal r rune_eof then lparens
    else if Int.equal r (Char.code '(') then loop (rune st) (lparens + 1)
    else if Int.equal r (Char.code ')') then
      if Int.equal (lparens - 1) 0 then 0 else loop (rune st) (lparens - 1)
    else loop (rune st) lparens
  in
  let r = st.r in
  (* the first byte of the value, past the escaped newlines and gaps after
     the parenthesis *)
  let pattern_start =
    let end_ = Bash_source.program_end st.src in
    Option.value ~default:end_
      (Bash_source.rune_from st.src ~limit:end_
         (if Int.equal r esc_newl then st.esc_newl_end else next_pos st))
  in
  let close =
    if lenient st then Some (ext_glob_close_lenient st op op_offset pattern_start)
    else None
  in
  new_lit st r;
  let lparens =
    match close with
    | Some close -> ext_glob_loop_lenient st r close
    | None -> loop r 1
  in
  let value = end_lit st in
  let pattern = lit st pattern_start value in
  ignore (rune st);
  next st;
  if not (Int.equal lparens 0) then
    matching_err st op_offset (Bash_token.token_of_glob_operator op) RightParen;
  ExtGlob { op_pos; op; pattern }

(* cmdSubst *)
and cmd_subst (st : t) : cmd_subst =
  let left = cur_tok st in
  let left_pos = st.pos in
  let old = pre_nested st SubCmd in
  next st;
  let stmts = with_comsub st true (fun () -> stmt_list st []) in
  post_nested st old;
  let right = matched st left_pos DollParen RightParen in
  {
    left;
    right;
    stmts;
    backquotes = false;
    temp_file = false;
    reply_var = false;
  }

(* dblQuoted *)
and dbl_quoted (st : t) : dbl_quoted =
  let left = cur_tok st in
  let left_pos = st.pos in
  let dollar = tok_is st DollDblQuote in
  let old = st.quote in
  st.quote <- DblQuotes;
  next st;
  let parts = word_parts st in
  st.quote <- old;
  let right = cur_tok st in
  let right =
    if got st DblQuote then right
    else
      recover st
        (fun () -> recovered_tok st)
        (fun () -> quote_err st left_pos DblQuote)
  in
  { left; right; dollar; parts }

(* paramExp parses a short or full parameter expansion, depending on
   whether [st.tok] is [Dollar] or [DollBrace]. It returns [None] if a
   [Dollar] token does not form a valid parameter expansion, in which case
   it should be parsed as a literal. *)
and param_exp (st : t) : param_exp option =
  let old_processes = st.param_exp_processes in
  let pe = param_exp_body st in
  st.param_exp_processes <- old_processes;
  pe

(* The code of [paramExp]. *)
and param_exp_body (st : t) : param_exp option =
  let old = st.quote in
  (* whether the expansion is in double quotes or in a heredoc body *)
  let in_dquotes =
    match old with
    | DblQuotes
    | HdocBody
    | HdocBodyTabs ->
        true
    | _ -> false
  in
  st.quote <- RuneByRune;
  let dollar_pos = st.pos in
  (* [short] means we are parsing $exp rather than ${exp}. *)
  let pe =
    new_param_exp ~dollar:(Some (cur_tok st)) ~short:(tok_is st Dollar)
  in
  if (not pe.short) && rune_is st '(' then
    (* Lenient: zsh's parameter expansion flags. *)
    if lenient st then pe.flags <- Some (zsh_flags st)
    else reject_lang st dollar_pos [ LangZsh ] "parameter expansion flags";
  if not pe.short then
    (* Prefixes, like ${#name} to get the length of a variable. *)
    if rune_is st '#' then (if param_name_start st pe then pe.length <- true)
    else if rune_is st '%' then (
      if param_name_start st pe then
        (* Lenient: mksh's ${%foo}. *)
        if lenient st then pe.width <- true
        else reject_lang st dollar_pos [ LangMirBSDKorn ] "`${%foo}`")
    else if rune_is st '!' then (if param_name_start st pe then pe.excl <- true)
    else if rune_is st '+' then
      if param_name_start st pe then
        (* Lenient: zsh's ${+foo}. *)
        if lenient st then pe.is_set <- true
        else reject_lang st dollar_pos [ LangZsh ] "`${+foo}`";
  match param_exp_parameter st dollar_pos pe with
  | None ->
      st.quote <- old;
      None (* just "$" *)
  | Some pe ->
      (* In short mode, any indexing or suffixes is not allowed, and we
         don't require '}'. *)
      if pe.short then (
        st.quote <- old;
        next st;
        Some pe)
      else (
        (* Index expressions like ${foo[1]}. Note that expansion suffixes
           can be combined, like ${foo[@]//replace/with}. *)
        if rune_is st '[' then (
          (match pe.param with
          | Some (value, _)
            when (not (valid_name value))
                 && (not (lenient st))
                 (* Pattern: a metavariable as the parameter, [${$X[1]}]. *)
                 && not (is_pattern st && AST_generic.is_metavar_name value) ->
              (* Lenient: bash checks the subscript of a special parameter at
                 run time. *)
              pos_err st (next_pos st) "cannot index a special parameter name"
          | _ -> ());
          st.pos <- next_pos st;
          ignore (rune st);
          pe.index <- Some (either_index st);
          let rec subscripts (rev_subscripts : arithm_expr list) :
              arithm_expr list =
            if rune_is st '[' then
              (* Lenient: zsh's further subscripts. *)
              if lenient st then (
                st.pos <- next_pos st;
                ignore (rune st);
                subscripts (either_index st :: rev_subscripts))
              else
                reject_lang st (next_pos st) [ LangZsh ] "multiple subscripts"
            else rev_subscripts
          in
          pe.subscripts <- List.rev (subscripts []));
        let tok_rune = st.r in
        st.pos <- next_pos st;
        set_param_token st;
        if tok_is st RightBrace then (
          pe.rbrace <- Some (cur_tok st);
          st.quote <- old;
          next st;
          Some pe)
        else (
          (* Lenient: bash checks the combination at run time. *)
          if
            (not (tok_is st EOF))
            && (pe.length || pe.width || pe.is_set)
            && not (lenient st)
          then
            cur_err st "cannot combine multiple parameter expansion operators";
          match st.tok with
          | Colon ->
              (* slicing *)
              let colon_pos = st.pos in
              st.quote <- ParamExpSlice;
              next st;
              let offset =
                if tok_is st Colon then None
                else Some (follow_arithm st Colon colon_pos)
              in
              let colon_pos = st.pos in
              let length =
                if got st Colon then Some (follow_arithm st Colon colon_pos)
                else None
              in
              pe.slice <- Some { offset; length };
              (* Need to use a different matched style so arithm errors get
                 reported correctly *)
              st.quote <- old;
              pe.rbrace <- Some (cur_tok st);
              matched_arithm st dollar_pos DollBrace RightBrace;
              Some pe
          | _ ->
              (match st.tok with
              | Slash
              | DblSlash ->
                  (* pattern search and replace *)
                  let all = tok_is st DblSlash in
                  (* Lenient: as bash, also in double quotes *)
                  st.param_exp_processes <- lenient st;
                  st.quote <- ParamExpRepl;
                  next st;
                  let orig = get_word st in
                  st.quote <- ParamExpExp;
                  let with_ = if got st Slash then get_word st else None in
                  pe.repl <- Some { all; orig; with_ }
              | Caret
              | DblCaret
              | Comma
              | DblComma ->
                  (* upper/lower case *)
                  pe.exp <- Some (param_exp_exp st ~in_dquotes)
              | Star when not pe.excl ->
                  cur_err st
                    (Printf.sprintf
                       "not a valid parameter expansion operator: %s"
                       (quoted_token st.tok))
              | At
              | Star
                when pe.excl && rune_is st '}' ->
                  pe.names <-
                    Some
                      (match st.tok with
                      | Star -> NamesPrefix
                      | _ -> NamesPrefixWords);
                  next st
              | At
              | Star ->
                  pe.exp <- Some (param_exp_exp st ~in_dquotes)
              | Plus
              | ColPlus
              | Minus
              | ColMinus
              | Quest
              | ColQuest
              | Assgn
              | ColAssgn
              | Perc
              | DblPerc
              | Hash
              | DblHash
              | ColHash
              | ColPipe
              | ColStar ->
                  pe.exp <- Some (param_exp_exp st ~in_dquotes)
              | EOF -> ()
              | _ ->
                  if param_name_rune tok_rune then
                    match pe.param with
                    | Some (value, _) ->
                        cur_err st
                          (Printf.sprintf "%s cannot be followed by a word"
                             (quoted value))
                    | None ->
                        cur_err st
                          "nested parameter expansion cannot be followed by a \
                           word"
                  else
                    cur_err st
                      (Printf.sprintf
                         "not a valid parameter expansion operator: %s"
                         (quoted (string_of_rune tok_rune))));
              if not (tok_is st EOF || tok_is st RightBrace) then
                set_param_token st;
              st.quote <- old;
              pe.rbrace <- Some (matched st dollar_pos DollBrace RightBrace);
              Some pe))

(* [p.tok = p.paramToken(p.r)]. [st.tok_end] follows the runes that
   [param_token] reads, for [cur_tok]. *)
and set_param_token (st : t) : unit =
  st.tok <- param_token st st.r;
  st.tok_end <- token_end st st.pos

(* paramNameStart reports whether a parameter name can begin after a
   prefix rune such as the '#' in ${#foo}, consuming the prefix rune if
   so. Only the long form allows a quoted nested expansion like
   ${#"$(foo)"} or EOF; in the short form the prefix rune is the parameter
   itself, as in "$#" or $#"$foo". *)
and param_name_start (st : t) (pe : param_exp) : bool =
  let r = peek st in
  if
    param_name_start_rune r
    || ((not pe.short) && (Int.equal r (Char.code '"') || Int.equal r rune_self))
  then (
    ignore (rune st);
    true)
  else false

(* nestedParameterStart. It returns the token which opens a nested
   expansion, [Dollar] when only a double quote starts the parameter, or
   [IllegalTok], and the position of the double quote or [invalid_pos]. *)
and nested_parameter_start (st : t) (pe : param_exp) : Bash_token.token * pos =
  if pe.short then (IllegalTok, invalid_pos)
  else
    let quote_pos =
      if rune_is st '"' then (
        let quote_pos = next_pos st in
        ignore (rune st);
        quote_pos)
      else invalid_pos
    in
    if not (rune_is st '$') then
      if pos_is_valid quote_pos then (Dollar, quote_pos)
      else (IllegalTok, invalid_pos)
    else
      let p1 = peek st in
      if Int.equal p1 (Char.code '{') || Int.equal p1 (Char.code '(') then (
        st.pos <- next_pos st;
        (* Lenient: zsh's nested parameter expansions. *)
        if not (lenient st) then
          reject_lang st st.pos [ LangZsh ] "nested parameter expansions";
        ignore (rune st);
        ignore (rune st);
        st.tok_end <- token_end st st.pos;
        ( (if Int.equal p1 (Char.code '{') then DollBrace else DollParen),
          quote_pos ))
      else (IllegalTok, quote_pos)

(* paramExpParameter. [dollar_pos] is the offset of [pe.dollar]. *)
and param_exp_parameter (st : t) (dollar_pos : pos) (pe : param_exp) :
    param_exp option =
  match nested_parameter_start st pe with
  | Dollar, _ -> pos_err st dollar_pos "invalid nested parameter expansion"
  | ((DollBrace | DollParen) as left), quote_pos ->
      (* Lenient: zsh's nested parameter expansions, as upstream builds
         them. *)
      st.tok <- left;
      let wp =
        match left with
        | DollBrace -> (
            enter_node st;
            let wp = param_exp st in
            leave_node st;
            match wp with
            | Some wp -> ParamExp wp
            | None -> pos_err st dollar_pos "invalid nested parameter expansion"
            )
        | _ -> CmdSubst (cmd_subst st)
      in
      if pos_is_valid quote_pos then (
        if not (rune_is st '"') then (
          st.tok <- param_token st st.r;
          if tok_is st IllegalTok then
            pos_err st dollar_pos "invalid nested parameter expansion"
          else quote_err st quote_pos DblQuote);
        let right_pos = next_pos st in
        ignore (rune st);
        pe.nested_param <-
          Some
            (DblQuoted
               {
                 left = tok st ~start:quote_pos ~end_:(quote_pos + 1);
                 right = tok st ~start:right_pos ~end_:(right_pos + 1);
                 dollar = false;
                 parts = [ wp ];
               }))
      else pe.nested_param <- Some wp;
      Some pe
  | _ -> (
      (* The parameter name itself, like $foo or $?. *)
      let single_rune () : param_exp option =
        let r = st.r in
        let pos = next_pos st in
        ignore (rune st);
        pe.param <- Some (lit st pos (string_of_rune r));
        Some pe
      in
      match
        if is_pattern st && not pe.short then metavar_at st (next_pos st)
        else None
      with
      | Some ((_, name_tok) as name) ->
          (* Pattern: a metavariable as the parameter, [${$X}]. *)
          skip_runes_to st (tok_end_offset name_tok);
          pe.param <- Some name;
          Some pe
      | None ->
          if
            (rune_is st '?' || rune_is st '-')
            && pe.length
            && not (Int.equal (peek st) (Char.code '}'))
          then (
            (* actually ${#-default}, not ${#-}; fix the ambiguity *)
            pe.length <- false;
            let pos = next_pos st in
            pe.param <- Some ("#", tok st ~start:(pos - 1) ~end_:pos);
            Some pe)
          else if
            rune_is st '?' || rune_is st '-' || rune_is st '@' || rune_is st '*'
            || rune_is st '#' || rune_is st '!' || rune_is st '$'
          then single_rune ()
          else
            (* Note that $1a is equivalent to ${1}a, but ${1a} is not. POSIX
               Shell says the latter is unspecified behavior, so match Bash's
               behavior. *)
            let pos = next_pos st in
            if pe.short && single_rune_param st.r then (
              st.val_ <- string_of_rune st.r;
              ignore (rune st);
              pe.param <- Some (lit st pos st.val_);
              Some pe)
            else (
              new_lit st st.r;
              (* [first] is the position of the first rune of the name, after
                 any escaped newlines, where its token starts. *)
              let rec loop (first : pos option) : pos option =
                if
                  (not (Int.equal st.r rune_eof))
                  && (param_name_rune st.r || Int.equal st.r esc_newl)
                then (
                  let first =
                    match first with
                    | None when not (Int.equal st.r esc_newl) ->
                        Some (next_pos st)
                    | _ -> first
                  in
                  ignore (rune st);
                  loop first)
                else first
              in
              let first = loop None in
              st.val_ <- end_lit st;
              if
                (not (number_literal st.val_))
                && (not (valid_name st.val_))
                (* Lenient: bash checks a name like ${1a} at run time. *)
                && not
                     ((not pe.short) && lenient st
                     && not (String.equal st.val_ ""))
              then
                if pe.short then None (* just "$" *)
                else pos_err st pos "invalid parameter name"
              else (
                pe.param <-
                  Some (lit st (Option.value first ~default:pos) st.val_);
                Some pe)))

(* paramExpExp *)
and param_exp_exp (st : t) ~(in_dquotes : bool) : expansion =
  let op =
    match Bash_token.par_exp_operator_of_token st.tok with
    | Some op -> op
    (* [param_exp_body] reads an expansion at an operator token *)
    | None -> raise Common.Impossible
  in
  (* Lenient: bash reads a process substitution in the word of a pattern,
     and outside double quotes in the word of any operator but [@] *)
  st.param_exp_processes <-
    (lenient st
    &&
    match op with
    | RemSmallSuffix
    | RemLargeSuffix
    | RemSmallPrefix
    | RemLargePrefix
    | UpperFirst
    | UpperAll
    | LowerFirst
    | LowerAll ->
        true
    | OtherParamOps -> false
    | _ -> not in_dquotes);
  (match op with
  | MatchEmpty
  | ArrayExclude
  | ArrayIntersect ->
      (* Lenient: zsh's operators. *)
      if not (lenient st) then
        reject_lang st st.pos [ LangZsh ]
          (Printf.sprintf "${name%sarg}"
             (Bash_token.to_string (Bash_token.token_of_par_exp_operator op)))
  | _ -> ());
  st.quote <- ParamExpExp;
  next st;
  (match op with
  | OtherParamOps -> (
      (* Lenient: bash checks the operator at run time. *)
      if (not (Bash_token.is_lit st.tok)) && not (lenient st) then
        cur_err st "@ expansion operator requires a literal";
      match st.val_ with
      | "a"
      | "k"
      | "u"
      | "A"
      | "E"
      | "K"
      | "L"
      | "P"
      | "U" ->
          ()
      | "#" ->
          (* Lenient: mksh's operator. *)
          if not (lenient st) then
            reject_lang st st.pos [ LangMirBSDKorn ] "this expansion operator"
      | "Q" -> ()
      | _ ->
          if not (lenient st) then
            cur_err st
              (Printf.sprintf "invalid @ expansion operator %s" (quoted st.val_))
      )
  | _ -> ());
  let word = get_word st in
  { op; word }

(* eitherIndex *)
and either_index (st : t) : arithm_expr =
  let lpos = st.pos in
  if lenient st then either_index_lenient st lpos else arithm_index st lpos

(* The rest of [eitherIndex], after the subscript of zsh. *)
and arithm_index (st : t) (lpos : pos) : arithm_expr =
  let old = st.quote in
  st.quote <- ParamExpArithm;
  next st;
  (match st.tok with
  | Star
  | At ->
      st.val_ <- Bash_token.to_string st.tok;
      st.tok <- LitWord
  | _ -> ());
  let expr = follow_arithm st LeftBrack lpos in
  st.quote <- old;
  matched_arithm st lpos LeftBrack RightBrack;
  expr

(* zshSubscript parses a subscript as a word, as zsh treats the text
   between the brackets like a double-quoted string. Lenient reads a
   subscript which does not parse as arithmetic with it, as bash reads the
   subscript of an associative array, like [${a[$x:$y]}]; zsh's flags are
   omitted. *)
and zsh_subscript (st : t) (lpos : pos) : arithm_expr =
  (* Lenient: a subscript whose [[] does not close, which bash rejects,
     fails before it is read as a word to the end of the input *)
  if lenient st && Option.is_none (subscript_close st ~content_start:(lpos + 1))
  then matching_err st lpos LeftBrack RightBrack;
  let w =
    with_word_state st ZshSubscript (fun () ->
        next st;
        get_word st)
  in
  matched_arithm st lpos LeftBrack RightBrack;
  match w with
  | Some w -> Word w
  | None -> follow_err_exp st lpos (quoted_token LeftBrack)

(* zshFlags lexes parenthesized zsh flags like ${(flags)name}, with [r]
   at the opening paren, leaving the rune after ')' as next. Lenient only:
   upstream reaches it with zsh. *)
and zsh_flags (st : t) : lit =
  let lparen = next_pos st in
  ignore (rune st);
  st.pos <- next_pos st;
  new_lit st st.r;
  let rec loop () : unit =
    if (not (Int.equal st.r rune_eof)) && not (rune_is st ')') then (
      ignore (rune st);
      loop ())
  in
  loop ();
  st.val_ <- end_lit st;
  if not (rune_is st ')') then (
    (* we can only get here due to EOF *)
    st.tok <- EOF;
    matching_err st lparen LeftParen RightParen);
  let flags = lit st st.pos st.val_ in
  ignore (rune st);
  flags

(* stopToken *)
and stop_token (st : t) : bool =
  match st.tok with
  | EOF
  | Newl
  | Semicolon
  | And
  | Or
  | AndAnd
  | OrOr
  | OrAnd
  | AndPipe
  | AndBang
  | DblSemicolon
  | SemiAnd
  | DblSemiAnd
  | SemiOr
  | RightParen ->
      true
  | BckQuote -> backquote_end st
  | _ -> false

(* hasValidIdent *)
and has_valid_ident (st : t) : bool =
  if not (Bash_token.is_lit st.tok) then
    (* Pattern: an assignment to a metavariable, [$X=v]. *)
    is_pattern st && tok_is st Dollar
    && Option.is_some (metavar_assign_at st st.pos)
  else
    let end_ = st.eql_offs in
    if end_ > 0 then
      let end_ = if Char.equal st.val_.[end_ - 1] '+' then end_ - 1 else end_ in
      (* a+=x *)
      valid_name (String.sub st.val_ 0 end_) || rune_is st '['
    else if not (valid_name st.val_) then false (* *[i]=x *)
    else rune_is st '[' (* a[i]=x *)

(* getAssign *)
and get_assign (st : t) (need_equal : bool) : assign = assign st need_equal

(* assign *)
and assign (st : t) (need_equal : bool) : assign =
  let start = st.pos in
  match
    if is_pattern st && tok_is st Dollar then metavar_assign_at st start
    else None
  with
  | Some { name; eq_pos; append; value_start } ->
      (* Pattern: an assignment to a metavariable, [$X=v] or [$X+=v]. *)
      consume_to st value_start;
      assign_value st ~append ~eq_pos ~name ~index:None ~value:None
  | None ->
      if st.eql_offs > 0 then (
        (* foo=bar *)
        let append = Char.equal st.val_.[st.eql_offs - 1] '+' in
        (* a+=b *)
        let name_end = if append then st.eql_offs - 1 else st.eql_offs in
        let eq =
          match Bash_source.find_program_byte st.src start '=' with
          | Some eq -> eq
          | None -> invalid_arg "an assignment holds a '='"
        in
        let op_start =
          if append then Bash_source.rune_end_before st.src eq - 1 else eq
        in
        let eq_pos = tok st ~start:op_start ~end_:(eq + 1) in
        (* The end of the name and the start of the value: upstream adds the
           offsets in the value to the start, which is wrong after removed
           bytes; with Lenient, they are placed from the '=' in the source,
           and the removed bytes before the operator belong to the name,
           which may be empty, without crossing its start. *)
        let name_source_end, value_start =
          if lenient st then
            (end_before st ~start op_start, rune_or_end st (eq + 1))
          else (start + name_end, start + 1 + st.eql_offs)
        in
        (* since we're not using the entire [st.val_] *)
        let name =
          (String.sub st.val_ 0 name_end, tok st ~start ~end_:name_source_end)
        in
        let left =
          String.sub st.val_ (st.eql_offs + 1)
            (String.length st.val_ - st.eql_offs - 1)
        in
        let value =
          if String.equal left "" then None
          else
            let left =
              ( left,
                tok st ~start:value_start ~end_:(lit_value_end st (start + 1))
              )
            in
            (* Pattern: a value which is the rest of a [LitWord] is a whole
               word, which may be an ellipsis. *)
            Some
              (word_one
                 (if tok_is st LitWord then whole_word_part st left
                  else Lit left))
        in
        next st;
        assign_value st ~append ~eq_pos ~name ~index:None ~value)
      else
        (* foo[x]=bar *)
        let name = lit st st.pos st.val_ in
        (* hasValidIdent already checks [st.r] is '[' *)
        let bracket = next_pos st in
        ignore (rune st);
        (* Lenient: the position of the bracket, which upstream takes one
           byte after the start of the name *)
        st.pos <- (if lenient st then bracket else st.pos + 1);
        let index = either_index st in
        if st.spaced || stop_token st then
          if need_equal then
            follow_err st start (quoted "a[b]") (quoted_token Assgn)
          else naked_assign ~name:(Some name) ~index:(Some index) ~value:None
        else if tok_is st AssgnParen && lenient st then (
          (* Lenient: an array assigned to an element, [a[i]=(x)], which
             bash rejects at run time; as upstream reads it with zsh. *)
          let eq_pos = tok st ~start:st.pos ~end_:(st.pos + 1) in
          st.tok <- LeftParen;
          st.pos <- st.pos + 1;
          assign_value st ~append:false ~eq_pos ~name ~index:(Some index)
            ~value:None)
        else if tok_is st AssgnParen then cur_err st "arrays cannot be nested"
        else
          let op_start = st.pos in
          (* the next rune of the operator: upstream adds one to the
             position; Lenient reads past the bytes that [rune] removes *)
          let next_rune_pos () : pos =
            if lenient st then rune_or_end st (st.pos + 1) else st.pos + 1
          in
          (* the value of the token after [']'], which only a literal has *)
          let literal = Bash_token.is_lit st.tok in
          let append =
            literal && String.length st.val_ > 0 && Char.equal st.val_.[0] '+'
          in
          if append then (
            st.val_ <- String.sub st.val_ 1 (String.length st.val_ - 1);
            st.pos <- next_rune_pos ());
          if
            (not literal) || String.equal st.val_ ""
            || not (Char.equal st.val_.[0] '=')
          then
            follow_err st start
              (quoted (if append then "a[b]+" else "a[b]"))
              (quoted_token Assgn);
          let eq_pos = tok st ~start:op_start ~end_:(st.pos + 1) in
          st.pos <- next_rune_pos ();
          st.val_ <- String.sub st.val_ 1 (String.length st.val_ - 1);
          if String.equal st.val_ "" then next st;
          assign_value st ~append ~eq_pos ~name ~index:(Some index) ~value:None

(* The part of [assign] after the name and the index: the value. *)
and assign_value (st : t) ~(append : bool) ~(eq_pos : tok) ~(name : lit)
    ~(index : arithm_expr option) ~(value : word option) : assign =
  let make (value : word option) (array : array_expr option) : assign =
    {
      append;
      naked = false;
      eq_pos = Some eq_pos;
      name = Some name;
      index;
      value;
      array;
    }
  in
  if st.spaced || stop_token st then make value None
  else if Option.is_none value && tok_is st LeftParen then (
    let lparen = cur_tok st in
    let lparen_pos = st.pos in
    let old = pre_nested st ArrayElems in
    next st;
    ignore (got st Newl);
    let rec elems (acc : array_elem list) : array_elem list =
      if tok_is st EOF || tok_is st RightParen then List.rev acc
      else
        let index () : arithm_expr option =
          if tok_is st LeftBrack then (
            let left = st.pos in
            let index = either_index st in
            if tok_is st AssgnParen then cur_err st "arrays cannot be nested";
            follow st left "[x]" Assgn;
            Some index)
          else None
        in
        let index, value =
          (* Lenient: like bash, an element which starts with [[] and
             is not followed by [=] after its [']'] is a word, as the glob
             [[^_]*.txt]; so are [[k]+=v], which the tree does not
             represent, and an index which does not parse, as [[]=v],
             which bash reports at run time *)
          match
            if tok_is st LeftBrack && lenient st then
              subscript_assigns st ~content_start:st.tok_end
            else Some Assign
          with
          | Some Assign when lenient st -> (
              match
                attempt_either st Array_index index (fun (_ : error) ->
                    Some (prefix_word st))
              with
              | Left index -> (index, element_value st)
              | Right value -> (None, value))
          | Some Assign ->
              let index = index () in
              (index, element_value st)
          | Some Append
          | None ->
              (None, Some (prefix_word st))
        in
        (match value with
        | None -> (
            match st.tok with
            | Newl
            | RightParen
            | LeftBrack ->
                ()
            | _ -> cur_err st "array element values must be words")
        | Some _ -> ());
        let elem = { index; value } in
        ignore (got st Newl);
        elems (elem :: acc)
    in
    let elems = elems [] in
    post_nested st old;
    let rparen = matched st lparen_pos LeftParen RightParen in
    if lenient st && (not st.spaced) && (tok_is st LitWord || starts_word st)
    then
      (* Lenient: as bash, [a=(1)x] assigns the word [(1)x]: the
         parentheses followed by a word are a part of the word. *)
      let paren_end = tok_end_offset rparen in
      let group = program_lit st ~start:lparen_pos ~end_:paren_end in
      let rest =
        match get_word st with
        | Some w -> w.parts
        | None -> []
      in
      make (Some { parts = group :: rest }) None
    else make None (Some { lparen; rparen; elems }))
  else
    match get_word st with
    | Some w -> (
        match value with
        | None -> make (Some w) None
        | Some value -> make (Some { parts = value.parts @ w.parts }) None)
    | None -> make value None

(* The value of an array element: a word, also, with Lenient, one which
   starts with [=], which bash allows ([a=(=x)]). *)
and element_value (st : t) : word option =
  match get_word st with
  | None when lenient st && tok_is st Assgn -> Some (prefix_word st)
  | value -> value

(* doRedirect. It adds the redirect to [s.redirs] in reverse order, which
   [got_stmt_pipe] reverses once the statement has all its redirects. *)
and do_redirect (st : t) (s : stmt) : unit =
  let n = get_lit st in
  let op =
    match Bash_token.redir_operator_of_token st.tok with
    | Some op -> op
    (* [peek_redir] holds, and the lexer only produces [LitRedir] before a
       redirect operator. *)
    | None -> raise Common.Impossible
  in
  let op_pos = cur_tok st in
  let op_offset = st.pos in
  let quoted_op =
    quoted (Bash_token.to_string (Bash_token.token_of_redir_operator op))
  in
  (match op with
  | AppClob
  | RdrAllClob
  | AppAllClob ->
      (* Lenient: zsh's redirects. *)
      if not (lenient st) then
        reject_lang st st.pos [ LangZsh ]
          (Printf.sprintf "%s redirects" quoted_op)
  | _ -> ());
  next st;
  let redirect (word : word) : redirect =
    { op_pos; close_pos = None; op; n; word; hdoc = None }
  in
  match op with
  | Hdoc
  | DashHdoc ->
      let old = st.quote in
      st.quote <- HdocWord;
      st.forbid_nested <- true;
      let r =
        redirect
          (follow_word_tok st (Bash_token.token_of_redir_operator op) op_offset)
      in
      s.redirs <- r :: s.redirs;
      (* Only queue heredocs with a word, unlike a broken "<<" alone. *)
      (* Lenient: not with a word which the recovery assumed, whose empty
         delimiter would end the body at the first empty line. *)
      if not (Tok.is_fake (AST_bash_loc.word_pos r.word)) then push_heredoc st r;
      st.quote <- old;
      st.forbid_nested <- false;
      if tok_is st Newl then do_heredocs st
  | _ ->
      let r =
        redirect
          (follow_word_tok st (Bash_token.token_of_redir_operator op) op_offset)
      in
      s.redirs <- r :: s.redirs

(* getStmt *)
(* Lenient: the tokens which end an operand of an and-or list: its
   operators and the separators of statements *)
and ends_operand (tok : Bash_token.token) : bool =
  match tok with
  | AndAnd
  | OrOr
  | Semicolon
  | And
  | AndPipe
  | AndBang ->
      true
  | _ -> false

and is_and_or (tok : Bash_token.token) : bool =
  match tok with
  | AndAnd
  | OrOr ->
      true
  | _ -> false

and is_pipe (tok : Bash_token.token) : bool =
  match tok with
  | Or
  | OrAnd ->
      true
  | _ -> false

and get_stmt (st : t) ~(read_end : bool) ~(bin_cmd : bool) : stmt option =
  let open_nodes = st.open_nodes in
  enter_node st;
  let start = st.pos in
  let s = new_stmt (cur_tok st) in
  let banged = Option.is_some (got_rsrv st "!") in
  if banged then
    (* Lenient: bash runs a lone [!], which negates an empty command, and
       repeated negations. *)
    if lenient st then negated_lenient st s
    else (
      s.negated <- true;
      if stop_token st then
        pos_err st start
          (Printf.sprintf "%s cannot form a statement alone"
             (quoted_token ExclMark));
      if Option.is_some (got_rsrv st "!") then
        pos_err st start "cannot negate a command multiple times");
  let result =
    let piped =
      (* the first operand of a list is kept only when an operator of the
         list follows it *)
      recover_operand st
        ~ends_at:(fun (tok : Bash_token.token) ->
          is_pipe tok || ends_operand tok)
        ~keeps:(fun (tok : Bash_token.token) ->
          bin_cmd || is_and_or tok || is_pipe tok)
        (fun () ->
          match got_stmt_pipe st s ~bin_cmd:false with
          | None when banged && lenient st -> Some s
          | piped -> piped)
      (* a pipeline that has read its elements is at no pipe: a pipe
         follows a first element which failed *)
      |> Option.map (fun (piped : stmt) ->
             if is_pipe st.tok then pipeline st piped ~bin_cmd:false
             else piped)
    in
    match piped with
    | None -> None
    | Some s -> (
        (* instead of using recursion, iterate manually *)
        let rec and_or (s : stmt) : stmt =
          let op : Bash_token.bin_cmd_operator option =
            match st.tok with
            | AndAnd -> Some AndStmt
            | OrOr -> Some OrStmt
            | _ -> None
          in
          match op with
          | None -> s
          | Some op ->
              (* Each operator in a chain nests the syntax tree one level
                 deeper. *)
              enter_node st;
              let op_pos = cur_tok st in
              let op_offset = st.pos in
              next st;
              ignore (got st Newl);
              let y =
                match get_stmt st ~read_end:false ~bin_cmd:true with
                | Some y -> y
                | None ->
                    recover st
                      (fun () -> new_stmt (recovered_tok st))
                      (fun () ->
                        follow_err st op_offset (quoted_bin_cmd op)
                          "a statement")
              in
              let s2 = new_stmt s.position in
              s2.cmd <- Some (BinaryCmd { op_pos; op; x = s; y });
              and_or s2
        in
        match st.tok with
        | AndAnd
        | OrOr
          when bin_cmd ->
            (* left associativity: in a list of BinaryCmds, the right
               recursion should only read a single element *)
            Some s
        | _ ->
            let s = and_or s in
            (if read_end then
               match st.tok with
               | Semicolon ->
                   s.semicolon <- Some (cur_tok st);
                   next st
               | And ->
                   s.semicolon <- Some (cur_tok st);
                   next st;
                   s.background <- true
               | OrAnd ->
                   s.semicolon <- Some (cur_tok st);
                   next st;
                   s.coprocess <- true
               | AndPipe
               | AndBang ->
                   s.semicolon <- Some (cur_tok st);
                   next st;
                   s.disown <- true
               | _ -> ());
            Some s)
  in
  st.open_nodes <- open_nodes;
  result

(* gotStmtPipe. [s.redirs] is in reverse order until the redirects after
   the command are read; [redirs_start] and the test of a missing
   statement only use its length. *)
and got_stmt_pipe (st : t) (s : stmt) ~(bin_cmd : bool) : stmt option =
  let rec redirects () : unit =
    (* Pattern: [<...] starts a deep expression, not a redirect. *)
    if peek_redir st && not (deep_ellipsis_start st) then (
      do_redirect st s;
      redirects ())
  in
  redirects ();
  let redirs_start = List.length s.redirs in
  (match st.tok with
  | LitWord when lenient st && redirs_start > 0 && is_keyword st.val_ ->
      (* Lenient: after a redirect, bash recognises no reserved word: the
         word is the name of a command, as [{] in [>f { foo }]. *)
      let name = lit st st.pos st.val_ in
      next st;
      call_expr st s (Some (word_one (Lit name))) []
  | LitWord ->
      if not (got_block st s) then (
        (match st.val_ with
        | "if" -> if_clause st s
        | "while"
        | "until" ->
            while_clause st s
        | "for" -> for_clause st s
        | "case" -> case_clause st s
        | "}"
        | "then"
        | "elif"
        | "else"
        | "fi"
        | "do"
        | "done"
        | "esac"
        | "!" -> (
            if
              (* Only reserved as the first word, so not after a redirect. *)
              redirs_start > 0
            then ()
            else
              match st.val_ with
              | "}" ->
                  cur_err st
                    (Printf.sprintf "%s can only be used to close a block"
                       (quoted_token RightBrace))
              | "then"
              | "elif"
              | "else" ->
                  cur_err st
                    (Printf.sprintf "%s can only be used in an `if`"
                       (quoted st.val_))
              | "fi" ->
                  cur_err st
                    (Printf.sprintf "%s can only be used to end an `if`"
                       (quoted st.val_))
              | "do" ->
                  cur_err st
                    (Printf.sprintf "%s can only be used in a loop"
                       (quoted st.val_))
              | "done" ->
                  cur_err st
                    (Printf.sprintf "%s can only be used to end a loop"
                       (quoted st.val_))
              | "esac" ->
                  cur_err st
                    (Printf.sprintf "%s can only be used to end a `case`"
                       (quoted st.val_))
              | _ ->
                  (* "!" *)
                  if not s.negated then
                    cur_err st
                      (Printf.sprintf "%s can only be used in full statements"
                         (quoted_token ExclMark)))
        | "[[" -> test_clause st s
        | "]]" when lenient st ->
            (* Lenient: outside a test, bash reads the word ]] as a
               plain word. *)
            ()
        | "]]" ->
            cur_err st
              (Printf.sprintf "%s can only be used to close a test"
                 (quoted_token DblRightBrack))
        | _
          when lenient st
               && (is_decl_keyword st || lit_word_is st "let")
               && function_parens_follow st ->
            (* Lenient: the name of a function, as [let() { ...; }],
               which bash allows: the word is read below *)
            ()
        | "let" ->
            if lenient st then let_clause_lenient st s else let_clause st s
        | "function" -> bash_func_decl st s
        | "declare"
        | "local"
        | "export"
        | "readonly"
        | "typeset"
        | "nameref" ->
            if is_decl_keyword st then decl_clause st s []
        | "time" -> time_clause st s
        | "coproc" -> coproc_clause st s
        | "select" -> for_clause st s
        | _ -> ());
        if Option.is_none s.cmd then (
          if has_valid_ident st then call_expr st s None [ get_assign st true ]
          else
            let name = lit st st.pos st.val_ in
            next st;
            if tok_is st LeftParen then (
              next st;
              paren_function st s name)
            else
              (* Pattern: the command name may be an ellipsis. *)
              call_expr st s (Some (word_one (whole_word_part st name))) []))
  | RdrIn when deep_ellipsis_start st ->
      (* Pattern: a command which starts with a deep expression. *)
      call_expr st s (Some (word_any_number st)) []
  | BckQuote when backquote_end st -> ()
  | tok when Bash_token.starts_word tok ->
      let word_from (w : word) : unit =
        match if lenient st then empty_glob_function_name st w else None with
        | Some name -> glob_function_or_call st s w name
        | None when got st LeftParen -> (
            match w with
            | { parts = [ Metavar name ] } ->
                (* Pattern: a metavariable as the name, [$F() ...]. *)
                paren_function st s name
            | _ when lenient st ->
                (* Lenient: bash allows any word as the name of a function, as
                   [bar[x]() { ...; }] or ["f"() ...]. *)
                paren_function st s (word_name st w)
            | _ ->
                pos_err st
                  (tok_offset (AST_bash_loc.word_pos w))
                  "invalid func name")
        | None -> call_expr st s (Some w) []
      in
      let word () : unit = word_from (word_any_number st) in
      if got_block st s then ()
      else if has_valid_ident st then
        if lenient st then
          (* Lenient: a word like [a[b]] which is not an assignment, such
             as the name of a function [a[b]() ...] or a command, is read
             again as a word. *)
          match assignment_or_word st with
          | Left a -> call_expr st s None [ a ]
          | Right w -> word_from w
        else call_expr st s None [ get_assign st true ]
      else word ()
  | LeftParen ->
      if rune_is st ')' then (
        ignore (rune st);
        let fpos = cur_tok st in
        let fpos_offset = st.pos in
        next st;
        (* Lenient: zsh's anonymous functions. *)
        if lit_word_is st "{" && not (lenient st) then
          reject_lang st fpos_offset [ LangZsh ] "anonymous functions";
        func_decl st s fpos ~long:false ~with_parens:true [])
      else subshell st s
  | DblLeftParen ->
      if lenient st then arithm_cmd_lenient st s else arithm_exp_cmd st s
  | _ -> ());
  match (s.cmd, s.redirs) with
  | None, [] ->
      (* No statement found. *)
      None
  | _ ->
      (if redirs_start > 0 then
         match s.cmd with
         | Some (CallExpr _)
         | None ->
             ()
         | Some _ ->
             (* Lenient: zsh's redirects before a compound command. *)
             if not (lenient st) then
               reject_lang st (tok_offset s.position) [ LangZsh ]
                 "redirects before compound commands");
      redirects ();
      s.redirs <- List.rev s.redirs;
      Some (pipeline st s ~bin_cmd)

(* The pipeline whose first element is [s], with the elements after it;
   only [s] in a right operand of a list ([bin_cmd]) *)
and pipeline (st : t) (s : stmt) ~(bin_cmd : bool) : stmt =
  (* instead of using recursion, iterate manually *)
  let open_nodes = st.open_nodes in
  let rec pipes (s : stmt) : stmt =
    let op : Bash_token.bin_cmd_operator option =
      match st.tok with
      | Or -> Some Pipe
      | OrAnd -> Some PipeAll
      | _ -> None
    in
    match op with
    | None -> s
    | Some _ when bin_cmd ->
        (* left associativity: in a list of BinaryCmds, the right
           recursion should only read a single element *)
        s
    | Some op ->
        (* Each operator in a chain nests the syntax tree one level
           deeper. *)
        enter_node st;
        let op_pos = cur_tok st in
        let op_offset = st.pos in
        next st;
        ignore (got st Newl);
        let y =
          match
            recover_operand st
              ~ends_at:(fun (tok : Bash_token.token) ->
                is_pipe tok || ends_operand tok)
              ~keeps:(fun (_ : Bash_token.token) -> true)
              (fun () ->
                got_stmt_pipe st (new_stmt (cur_tok st)) ~bin_cmd:true)
          with
          | Some y -> y
          | None ->
              recover st
                (fun () -> new_stmt (recovered_tok st))
                (fun () ->
                  follow_err st op_offset (quoted_bin_cmd op) "a statement")
        in
        let s2 = new_stmt s.position in
        s2.cmd <- Some (BinaryCmd { op_pos; op; x = s; y });
        (* in "! x | y", the bang applies to the entire pipeline *)
        s2.negated <- s.negated;
        s2.repeated_negations <- s.repeated_negations;
        s.negated <- false;
        s.repeated_negations <- [];
        pipes s2
  in
  let s = pipes s in
  st.open_nodes <- open_nodes;
  s

(* The case [_LitWord] of [gotStmtPipe] after [foo(], also with a word or
   a metavariable as the name: the function [name], its [)] and body. *)
and paren_function (st : t) (s : stmt) (name : lit) : unit =
  follow st (tok_offset (snd name)) "foo(" RightParen;
  func_decl st s (snd name) ~long:false ~with_parens:true [ name ]

(* subshell *)
and subshell (st : t) (s : stmt) : unit =
  let lparen = cur_tok st in
  let lparen_pos = st.pos in
  let old = pre_nested st SubCmd in
  next st;
  let stmts = follow_stmts st "(" lparen_pos [] in
  post_nested st old;
  let rparen = matched st lparen_pos LeftParen RightParen in
  s.cmd <- Some (Subshell { lparen; rparen; stmts })

(* arithmExpCmd *)
and arithm_exp_cmd (st : t) (s : stmt) : unit =
  let left = cur_tok st in
  let left_pos = st.pos in
  let old = pre_nested st ArithmExprCmd in
  next st;
  let unsigned = got st Hash in
  (* Lenient: mksh's unsigned expression. *)
  if unsigned && not (lenient st) then
    reject_lang st left_pos [ LangMirBSDKorn ] "unsigned expressions";
  let x =
    (* Lenient: an empty expression, which bash evaluates to 0. *)
    if lenient st then arithm_expr st false
    else Some (follow_arithm st DblLeftParen left_pos)
  in
  let right = arithm_end st DblLeftParen left_pos old in
  s.cmd <- Some (ArithmCmd { left; right; unsigned; x })

(* gotBlock parses a block if the current token in command position opens
   one. *)
and got_block (st : t) (s : stmt) : bool =
  match open_block st with
  | None -> false
  | Some b ->
      if not (lit_word_is st "always") then (
        s.cmd <- Some (Block b);
        true)
      else if not (lenient st) then
        reject_lang st st.pos [ LangZsh ] "`always` blocks"
      else
        (* Lenient: zsh's [{ try-list } always { always-list }], as upstream
           builds it. *)
        let always_pos = cur_tok st in
        let always_offset = st.pos in
        next st;
        let rec separators () : unit =
          if got st Newl || got st Semicolon then separators ()
        in
        separators ();
        let always =
          match open_block st with
          | Some always -> always
          | None ->
              recover st
                (fun () ->
                  {
                    lbrace = recovered_tok st;
                    rbrace = recovered_tok st;
                    stmts = [];
                  })
                (fun () ->
                  follow_err st always_offset (quoted "always") (quoted "{"))
        in
        s.cmd <- Some (TryClause { try_ = b; always_pos; always });
        true

(* openBlock parses a block if the current token in command position opens
   one, returning [None] otherwise. *)
and open_block (st : t) : block option =
  if lit_word_is st "{" then (
    let lbrace = cur_tok st in
    let lbrace_pos = st.pos in
    next st;
    Some (block_body st lbrace lbrace_pos))
  else None

(* blockBody *)
and block_body (st : t) (lbrace : tok) (lbrace_pos : pos) : block =
  let stmts = follow_stmts st "{" lbrace_pos [ "}" ] in
  let rbrace =
    match got_rsrv st "}" with
    | Some pos -> pos
    | None ->
        recover st
          (fun () -> recovered_tok st)
          (fun () -> matching_err st lbrace_pos LeftBrace RightBrace)
  in
  { lbrace; rbrace; stmts }

(* ifClause. The clauses are built once [fi] is read, since all of them
   share its token. *)
and if_clause (st : t) (s : stmt) : unit =
  let position = cur_tok st in
  let position_pos = st.pos in
  next st;
  let cond = follow_stmts st "if" position_pos [ "then" ] in
  let then_pos = follow_rsrv st position_pos "if <cond>" "then" in
  let then_ =
    follow_stmts st "then" (tok_offset then_pos) [ "fi"; "elif"; "else" ]
  in
  let open_nodes = st.open_nodes in
  let rec elifs (acc : (tok * stmt list * tok * stmt list) list) :
      (tok * stmt list * tok * stmt list) list =
    if lit_word_is st "elif" then (
      (* Each elif nests the syntax tree one level deeper. *)
      enter_node st;
      let position = cur_tok st in
      let position_pos = st.pos in
      next st;
      let cond = follow_stmts st "elif" position_pos [ "then" ] in
      let then_pos = follow_rsrv st position_pos "elif <cond>" "then" in
      let then_ =
        follow_stmts st "then" (tok_offset then_pos) [ "fi"; "elif"; "else" ]
      in
      elifs ((position, cond, then_pos, then_) :: acc))
    else List.rev acc
  in
  let elifs = elifs [] in
  let else_ =
    match got_rsrv st "else" with
    | Some else_pos ->
        Some (else_pos, follow_stmts st "else" (tok_offset else_pos) [ "fi" ])
    | None -> None
  in
  let fi_pos = stmt_end st position_pos "if" "fi" in
  let else_ =
    Option.map
      (fun ((position, then_) : tok * stmt list) : if_clause ->
        { position; then_pos = None; fi_pos; cond = []; then_; else_ = None })
      else_
  in
  let else_ =
    List.fold_right
      (fun ((position, cond, then_pos, then_) :
             tok * stmt list * tok * stmt list) (else_ : if_clause option) :
           if_clause option ->
        Some { position; then_pos = Some then_pos; fi_pos; cond; then_; else_ })
      elifs else_
  in
  st.open_nodes <- open_nodes;
  s.cmd <-
    Some
      (IfClause
         { position; then_pos = Some then_pos; fi_pos; cond; then_; else_ })

(* whileClause parses a while or until loop. *)
and while_clause (st : t) (s : stmt) : unit =
  let rsrv = st.val_ in
  let while_pos = cur_tok st in
  let while_offset = st.pos in
  let until = String.equal rsrv "until" in
  next st;
  let cond = follow_stmts st rsrv while_offset [ "do" ] in
  let do_pos, end_, do_, done_pos =
    loop_body st while_offset ~while_clause:true rsrv
  in
  s.cmd <-
    Some
      (WhileClause
         {
           while_pos;
           do_pos = Some do_pos;
           done_pos = Some done_pos;
           until;
           braces = String.equal end_ "}";
           short = false;
           cond;
           do_;
         })

(* forClause parses a for or select loop. *)
and for_clause (st : t) (s : stmt) : unit =
  let rsrv = st.val_ in
  let for_pos = cur_tok st in
  let for_offset = st.pos in
  let select = String.equal rsrv "select" in
  next st;
  let loop = loop st rsrv for_offset in
  let do_pos, end_, do_, done_pos =
    loop_body st for_offset ~while_clause:false rsrv
  in
  s.cmd <-
    Some
      (ForClause
         {
           for_pos;
           do_pos = Some do_pos;
           done_pos = Some done_pos;
           select;
           foreach = false;
           braces = String.equal end_ "}";
           short = false;
           loop;
           do_;
         })

(* loopBody parses the body of the loop at [n_pos], as `do list done` or
   `{ list }`. [while_clause] holds for a while or an until loop. *)
and loop_body (st : t) (n_pos : pos) ~(while_clause : bool) (rsrv : string) :
    tok * string * stmt list * tok =
  let start, end_, do_pos =
    match got_rsrv st "{" with
    | Some pos -> ("{", "}", pos)
    | None -> (
        match got_rsrv st "do" with
        | Some pos -> ("do", "done", pos)
        | None ->
            let header =
              if while_clause then rsrv ^ " <cond>"
              else rsrv ^ " foo [in words]"
            in
            ("do", "done", follow_rsrv st n_pos header "do"))
  in
  let body = follow_stmts st start (tok_offset do_pos) [ end_ ] in
  let done_pos = stmt_end st n_pos rsrv end_ in
  (do_pos, end_, body, done_pos)

(* loop *)
and loop (st : t) (ftok : string) (fpos : pos) : loop =
  if not (String.equal ftok "for") then WordIter (word_iter st ftok fpos)
  else if tok_is st DblLeftParen then
    if lenient st then c_style_loop_lenient st else c_style_loop st
  else WordIter (word_iter st ftok fpos)

(* The C-style for of [loop]. *)
and c_style_loop (st : t) : loop =
  let lparen = cur_tok st in
  let lparen_pos = st.pos in
  let old = pre_nested st ArithmExprCmd in
  next st;
  let init = arithm_expr st false in
  let cond, post =
    match init with
    | Some (Word { parts = [ Ellipsis _ ] }) when tok_is st RightParen ->
        (* Pattern: a header which is only an ellipsis, [((...))]. *)
        (None, None)
    | _ ->
        let cond =
          if got st DblSemicolon then None
          else (
            follow st st.pos "expr" Semicolon;
            let cond = arithm_expr st false in
            follow st st.pos "expr" Semicolon;
            cond)
        in
        let post = arithm_expr st false in
        (cond, post)
  in
  let rparen = arithm_end st DblLeftParen lparen_pos old in
  ignore (got st Semicolon);
  ignore (got st Newl);
  CStyleLoop { lparen; rparen; init; cond; post }

(* wordIter *)
and word_iter (st : t) (ftok : string) (fpos : pos) : word_iter =
  let name =
    match take_metavar_name st with
    | Some name ->
        (* Pattern: a metavariable as the loop variable, [for $X in]. *)
        name
    | None -> (
        match get_lit st with
        | Some name -> name
        | None when lenient st && starts_word st ->
            (* Lenient: a loop variable which is a word, as [for 'i' in],
               which bash allows. *)
            word_name st (word_any_number st)
        | None -> follow_err st fpos (quoted ftok) "a literal")
  in
  let rec more_names (rev_names : lit list) : lit list =
    if
      (not (String.equal ftok "select"))
      && tok_is st LitWord && valid_name st.val_
      && not (is_keyword st.val_)
    then
      (* Lenient: zsh's loop over several names. *)
      if lenient st then more_names (take_lit st :: rev_names)
      else reject_lang st fpos [ LangZsh ] "multi-name for loops"
    else rev_names
  in
  let name, names =
    match more_names [] with
    | [] -> (Some name, [])
    | rev_names -> (None, name :: List.rev rev_names)
  in
  let make (in_pos : tok option) (items : word list) : word_iter =
    { name; names; in_pos; lparen = None; rparen = None; items }
  in
  if got st Semicolon then (
    ignore (got st Newl);
    make None [])
  else (
    ignore (got st Newl);
    match got_rsrv st "in" with
    | Some pos ->
        let rec items (acc : word list) : word list =
          if stop_token st then List.rev acc
          else items (word_iter_item st :: acc)
        in
        let items = items [] in
        ignore (got st Semicolon);
        ignore (got st Newl);
        make (Some pos) items
    | None ->
        if not (lit_word_is st "do") then
          follow_err st fpos
            (quoted (ftok ^ " foo"))
            "`in`, `do`, `;`, or a newline";
        make None [])

(* wordIterItem: the next word of the list. *)
and word_iter_item (st : t) : word =
  match get_word st with
  | None -> cur_err st "word list can only contain words"
  | Some w -> w

(* caseClause *)
and case_clause (st : t) (s : stmt) : unit =
  let case = cur_tok st in
  let case_pos = st.pos in
  next st;
  let word =
    match get_word st with
    | Some word -> word
    | None -> follow_err st case_pos (quoted "case") "a word"
  in
  ignore (got st Newl);
  let in_, braces =
    match got_rsrv st "{" with
    | Some pos ->
        (* Lenient: mksh's [case i { ... }]. *)
        if lenient st then (pos, true)
        else reject_lang st case_pos [ LangMirBSDKorn ] "`case i {`"
    | None -> (follow_rsrv st case_pos "case x" "in", false)
  in
  let end_ = if braces then "}" else "esac" in
  let items = case_items st end_ in
  let esac = stmt_end st case_pos "case" end_ in
  s.cmd <- Some (CaseClause { case; in_; esac; braces; word; items })

(* caseItems *)
and case_items (st : t) (stop : string) : case_entry list =
  ignore (got st Newl);
  let rec items (acc : case_entry list) : case_entry list =
    if tok_is st EOF || lit_word_is st stop then List.rev acc
    else
      match Bash_pattern.case_ellipsis st with
      | Some ellipsis ->
          (* Pattern: an ellipsis in place of case items, and the [;;]
             after it; another case operator, which the entry does not
             keep, is an error *)
          next st;
          (match Bash_token.case_operator_of_token st.tok with
          | Some Break -> next st
          | Some (Fallthrough | Resume | ResumeKorn) ->
              cur_err st
                (Printf.sprintf
                   "an ellipsis in place of case items can only be followed by \
                    %s"
                   (quoted_token DblSemicolon))
          | None -> ());
          ignore (got st Newl);
          items (Case_ellipsis ellipsis :: acc)
      | None -> (
          let lparen =
            if tok_is st LeftParen then (
              let lparen = cur_tok st in
              next st;
              Some lparen)
            else None
          in
          let rec patterns (acc : word list) : word list =
            if tok_is st EOF then List.rev acc
            else
              let acc =
                match get_word st with
                | None -> cur_err st "case patterns must consist of words"
                | Some w -> w :: acc
              in
              if tok_is st RightParen then List.rev acc
              else (
                if not (got st Or) then
                  cur_err st
                    (Printf.sprintf "case patterns must be separated with %s"
                       (quoted_token Or));
                patterns acc)
          in
          let patterns =
            match patterns [] with
            | [] ->
                (* reached EOF right after "(" *)
                recover st
                  (fun () -> [ word_one (Lit ("", recovered_tok st)) ])
                  (fun () -> cur_err st "case patterns must consist of words")
            | patterns -> patterns
          in
          let old = pre_nested st SwitchCase in
          next st;
          let stmts = stmt_list st [ stop ] in
          post_nested st old;
          let op = Bash_token.case_operator_of_token st.tok in
          match op with
          | None ->
              List.rev
                (Case_item
                   { op = Break; op_pos = None; lparen; patterns; stmts }
                :: acc)
          | Some op ->
              let op_pos = cur_tok st in
              next st;
              ignore (got st Newl);
              items
                (Case_item { op; op_pos = Some op_pos; lparen; patterns; stmts }
                :: acc))
  in
  items []

(* testClause *)
and test_clause (st : t) (s : stmt) : unit =
  let left = cur_tok st in
  let left_pos = st.pos in
  let old = pre_nested st TestExpr in
  next st;
  let x =
    match test_expr_binary st false with
    | Some x -> x
    | None -> follow_err_exp st left_pos (quoted_token DblLeftBrack)
  in
  let right = cur_tok st in
  if Option.is_none (got_rsrv st "]]") then
    matching_err st left_pos DblLeftBrack DblRightBrack;
  post_nested st old;
  s.cmd <- Some (TestClause { left; right; x })

(* testExprBinary *)
and test_expr_binary (st : t) (past_and_or : bool) : test_expr option =
  ignore (got st Newl);
  if not past_and_or then enter_node st;
  let left =
    if past_and_or then test_expr_unary st else test_expr_binary st true
  in
  let result =
    match left with
    | None -> None
    | Some left -> (
        ignore (got st Newl);
        let op : Bash_token.bin_test_operator option =
          match st.tok with
          | AndAnd -> Some AndTest
          | OrOr -> Some OrTest
          | LitWord when String.equal st.val_ "]]" -> None
          | LitWord -> (
              match test_binary_op st.val_ with
              | Some op ->
                  st.tok <- Bash_token.token_of_bin_test_operator op;
                  Some op
              | None ->
                  st.tok <- IllegalTok;
                  cur_err st
                    (Printf.sprintf "not a valid test operator: %s"
                       (quoted st.val_)))
          | RdrIn -> Some TsBefore
          | RdrOut -> Some TsAfter
          | EOF
          | RightParen ->
              None
          | Lit ->
              cur_err st "test operator words must consist of a single literal"
          | _ ->
              cur_err st
                (Printf.sprintf "not a valid test operator: %s"
                   (quoted_token st.tok))
        in
        match op with
        | None -> Some left
        | Some op ->
            let op_pos = cur_tok st in
            let op_offset = st.pos in
            let y : test_expr =
              match op with
              | AndTest
              | OrTest -> (
                  next st;
                  match test_expr_binary st false with
                  | Some y -> y
                  | None -> follow_err_exp st op_offset (quoted_bin_test op))
              | _ ->
                  (match op with
                  | TsReMatch ->
                      st.rx_open_parens <- 0;
                      st.quote <- TestExprRegexp
                  | _ -> ());
                  (match left with
                  | Word _ -> ()
                  | _ ->
                      pos_err st op_offset
                        (Printf.sprintf
                           "expected %s, %s or %s after complex expr"
                           (quoted_bin_test AndTest) (quoted_bin_test OrTest)
                           (quoted_token DblRightBrack)));
                  next st;
                  Word
                    (follow_word_tok st
                       (Bash_token.token_of_bin_test_operator op)
                       op_offset)
            in
            Some (BinaryTest { op_pos; op; x = left; y }))
  in
  if not past_and_or then leave_node st;
  result

(* testExprUnary *)
and test_expr_unary (st : t) : test_expr option =
  match st.tok with
  | EOF
  | RightParen ->
      None
  | _ -> (
      (match st.tok with
      | LitWord -> (
          match test_unary_op st.val_ with
          | None -> ()
          | Some op -> st.tok <- Bash_token.token_of_un_test_operator op)
      | _ -> ());
      match st.tok with
      | ExclMark ->
          let op_pos = cur_tok st in
          let op_offset = st.pos in
          next st;
          let x =
            match test_expr_binary st false with
            | Some x -> x
            | None -> follow_err_exp st op_offset (quoted_un_test TsNot)
          in
          Some (UnaryTest { op_pos; op = TsNot; x })
      | LeftParen ->
          let lparen = cur_tok st in
          let lparen_pos = st.pos in
          next st;
          let x =
            match test_expr_binary st false with
            | Some x -> x
            | None -> follow_err_exp st lparen_pos (quoted_token LeftParen)
          in
          let rparen = matched st lparen_pos LeftParen RightParen in
          Some (ParenTest { lparen; rparen; x })
      | LitWord when String.equal st.val_ "]]" -> None
      | tok -> (
          match Bash_token.un_test_operator_of_token tok with
          | Some op ->
              let op_pos = cur_tok st in
              let op_offset = st.pos in
              next st;
              let x =
                follow_word_tok st
                  (Bash_token.token_of_un_test_operator op)
                  op_offset
              in
              Some (UnaryTest { op_pos; op; x = Word x })
          | None -> (
              match get_word st with
              | Some w -> Some (Word w)
              | None -> None)))

(* isDeclKeyword *)
and is_decl_keyword (st : t) : bool =
  match st.val_ with
  | "declare"
  | "local"
  | "export"
  | "readonly"
  | "typeset"
  | "nameref" ->
      true
  | _ -> false

(* declClause *)
and decl_clause (st : t) (s : stmt) (assigns : assign list) : unit =
  let variant = lit st st.pos st.val_ in
  next st;
  decl_args st s assigns variant

(* The rest of [declClause], after the variant [variant]. *)
and decl_args (st : t) (s : stmt) (assigns : assign list) (variant : lit) : unit
    =
  let naked (name : lit option) (value : word option) : assign =
    naked_assign ~name ~index:None ~value
  in
  let rec args (acc : assign list) : assign list =
    (* Pattern: [<...] starts a deep expression, which is an argument *)
    let redirect = peek_redir st && not (deep_ellipsis_start st) in
    if redirect && lenient st && not (stop_token st) then (
      (* Lenient: redirects between the arguments, as bash allows. *)
      do_redirect st s;
      args acc)
    else if stop_token st || redirect then List.rev acc
    else if deep_ellipsis_start st then
      args (naked None (Some (word_any_number st)) :: acc)
    else if has_valid_ident st then
      args
        ((if lenient st then decl_arg_lenient st else get_assign st false)
        :: acc)
    else if
      Bash_token.is_lit st.tok && st.eql_offs > 0
      && (not (String.contains (String.sub st.val_ 0 st.eql_offs) '{'))
      (* Lenient: bash reports an invalid name at run time; the word is a
         naked argument. *)
      && not (lenient st)
    then cur_err st "invalid var name"
    else if tok_is st LitWord && valid_name st.val_ then
      args (naked (get_lit st) None :: acc)
    else
      match get_word st with
      | Some w -> args (naked None (Some w) :: acc)
      | None ->
          follow_err st st.pos (quoted (fst variant)) "names or assignments"
  in
  let args = args [] in
  s.cmd <- Some (DeclClause { variant; args; assigns })

(* isBashCompoundCommand *)
and is_bash_compound_command (tok : Bash_token.token) (value : string) : bool =
  match tok with
  | LeftParen
  | DblLeftParen ->
      true
  | LitWord -> (
      match value with
      | "{"
      | "if"
      | "while"
      | "until"
      | "for"
      | "case"
      | "[["
      | "coproc"
      | "let"
      | "function"
      | "declare"
      | "local"
      | "export"
      | "readonly"
      | "typeset"
      | "nameref" ->
          true
      | _ -> false)
  | _ -> false

(* timeClause *)
and time_clause (st : t) (s : stmt) : unit =
  let time = cur_tok st in
  next st;
  let posix_format = Option.is_some (got_rsrv st "-p") in
  enter_node st;
  let inner = new_stmt (cur_tok st) in
  let banged = lenient st && Option.is_some (got_rsrv st "!") in
  (* Lenient: [time ! cmd], which bash runs. *)
  if banged then negated_lenient st inner;
  let stmt =
    match got_stmt_pipe st inner ~bin_cmd:false with
    | None when banged -> Some inner
    | stmt -> stmt
  in
  leave_node st;
  s.cmd <- Some (TimeClause { time; posix_format; stmt })

(* coprocClause *)
and coproc_clause (st : t) (s : stmt) : unit =
  let coproc = cur_tok st in
  let coproc_pos = st.pos in
  enter_node st;
  next st;
  (if
     compound_command st
     ||
     (* Lenient: an assignment starts a simple command, without a name,
        as in bash: [coproc a=(1)x] *)
     (lenient st && has_valid_ident st)
   then
     (* has no name *)
     match got_stmt_pipe st (new_stmt (cur_tok st)) ~bin_cmd:false with
     | Some stmt -> s.cmd <- Some (CoprocClause { coproc; name = None; stmt })
     (* Each compound command sets the command of its statement or fails. *)
     | None -> raise Common.Impossible
   else
     let name = get_word st in
     let stmt = got_stmt_pipe st (new_stmt (cur_tok st)) ~bin_cmd:false in
     let name, stmt =
       match (name, stmt) with
       | None, None -> pos_err st coproc_pos "coproc clause requires a command"
       | Some name, None ->
           (* name was in fact the stmt *)
           let stmt = new_stmt (AST_bash_loc.word_pos name) in
           stmt.cmd <- Some (CallExpr (call name));
           (None, stmt)
       | Some name, Some stmt -> (
           match stmt.cmd with
           | Some (CallExpr call) ->
               (* name was in fact the start of a call *)
               call.args <- name :: call.args;
               (None, stmt)
           | _ -> (Some name, stmt))
       | None, Some stmt -> (None, stmt)
     in
     s.cmd <- Some (CoprocClause { coproc; name; stmt }));
  leave_node st

(* letClause *)
and let_clause (st : t) (s : stmt) : unit =
  let let_ = cur_tok st in
  let let_pos = st.pos in
  let old = pre_nested st ArithmExprLet in
  next st;
  let rec exprs (acc : arithm_expr list) : arithm_expr list =
    if stop_token st || peek_redir st then List.rev acc
    else
      match arithm_expr st true with
      | None -> List.rev acc
      | Some x -> exprs (x :: acc)
  in
  let exprs = exprs [] in
  (* Lenient: bash reports a [let] without arguments at run time. *)
  if List.is_empty exprs && not (lenient st) then
    follow_err_exp st let_pos (quoted "let");
  post_nested st old;
  s.cmd <- Some (LetClause { let_; exprs })

(* bashFuncDecl *)
and bash_func_decl (st : t) (s : stmt) : unit =
  let fpos = cur_tok st in
  let fpos_offset = st.pos in
  next st;
  let rec names (acc : lit list) : lit list =
    if lenient st && (not (List.is_empty acc)) && compound_command st then
      (* Lenient: a compound command after the name is the body, as in
         [function f if ...; fi], which bash allows. *)
      List.rev acc
    else if tok_is st LitWord && not (String.equal st.val_ "{") then (
      let name = lit st st.pos st.val_ in
      next st;
      names (name :: acc))
    else
      match take_metavar_name st with
      | Some name ->
          (* Pattern: a metavariable as the name, [function $F]. *)
          names (name :: acc)
      | None when lenient st && List.is_empty acc && starts_word st ->
          (* Lenient: bash allows any word as the name of a function, as
             [function foo[x] { ...; }] or
             [function "f" { ...; }]; the words after it are the body. *)
          names (word_name st (word_any_number st) :: acc)
      | None -> List.rev acc
  in
  let names = names [] in
  let has_parens =
    if lenient st && tok_is st LeftParen then
      (* Lenient: [( ... )] after the name is the body when it is not [()],
         as in [function f ( : )], which bash allows. *)
      bytes_follow st [ ')' ]
      &&
      (next st;
       follow st fpos_offset "function foo(" RightParen;
       true)
    else got st LeftParen
  in
  (match names with
  | [] ->
      if has_parens || lit_word_is st "{" then (
        if
          (* Lenient: zsh's anonymous functions. *)
          not (lenient st)
        then reject_lang st fpos_offset [ LangZsh ] "anonymous functions")
      else follow_err st fpos_offset (quoted "function") "a name"
  | [ _ ] -> (* allowed in all variants *) ()
  | _ :: _ :: _ ->
      (* Lenient: zsh's functions with several names. *)
      if not (lenient st) then
        reject_lang st fpos_offset [ LangZsh ] "multi-name functions");
  if has_parens && not (lenient st) then
    follow st fpos_offset "function foo(" RightParen;
  func_decl st s fpos ~long:true ~with_parens:has_parens names

(* unexpectedInCallExpr *)
and unexpected_in_call_expr : 'a. t -> 'a =
 fun (st : t) ->
  (* Note that we'll only keep the first error that happens. *)
  cur_err st
    (Printf.sprintf
       "a command can only contain words and redirects; encountered %s"
       (quoted_token st.tok))

(* callExpr *)
and call_expr (st : t) (s : stmt) (w : word option) (assigns : assign list) :
    unit =
  let args = Option.to_list w in
  (* [assigns] and [args] are in reverse order. *)
  let rec loop (assigns : assign list) (args : word list) :
      (assign list * word list) option =
    loop_tokens assigns args
  (* An assignment before the command; with Lenient, a word [NAME[...]]
     which is not an assignment is the name of the command, as bash reads
     [x=1 a[x]]. *)
  and prefix_assign (assigns : assign list) (args : word list) :
      (assign list * word list) option =
    if lenient st && rune_is st '[' then
      match assignment_or_word st with
      | Left a -> loop (a :: assigns) args
      | Right w -> loop assigns (w :: args)
    else loop (get_assign st true :: assigns) args
  (* the rest of the command after its command word [w] *)
  and command_word (assigns : assign list) (w : word) :
      (assign list * word list) option =
    if lenient st then
      eval_arguments st s assigns w (fun () -> loop assigns [ w ])
    else loop assigns [ w ]
  and loop_tokens (assigns : assign list) (args : word list) :
      (assign list * word list) option =
    match st.tok with
    | EOF
    | Newl
    | Semicolon
    | And
    | Or
    | AndAnd
    | OrOr
    | OrAnd
    | AndPipe
    | AndBang
    | DblSemicolon
    | SemiAnd
    | DblSemiAnd
    | SemiOr ->
        Some (assigns, args)
    | LitWord
      when is_pattern st && lit_word_is st "}"
           &&
           match args with
           | [ { parts = [ Ellipsis _ ] } ] -> true
           | _ -> false ->
        (* Pattern: an ellipsis is a statement which [}] ends, as in
           [{ ... }] *)
        Some (assigns, args)
    | LitWord ->
        if List.is_empty args && has_valid_ident st then
          prefix_assign assigns args
        else if List.is_empty args && is_decl_keyword st then (
          let assigns = List.rev assigns in
          check_inline_assigns st assigns;
          decl_clause st s assigns;
          None)
        else if stop_token st then Some (assigns, args)
        else
          (* Pattern: an argument may be an ellipsis. *)
          let w = word_one (whole_word_part st (lit st st.pos st.val_)) in
          next st;
          if List.is_empty args then command_word assigns w
          else loop assigns (w :: args)
    | Lit ->
        if List.is_empty args && has_valid_ident st then
          prefix_assign assigns args
        else loop assigns (word_any_number st :: args)
    | BckQuote when backquote_end st -> Some (assigns, args)
    | Dollar when List.is_empty args && has_valid_ident st ->
        (* Pattern: an assignment to a metavariable, [$X=v]. *)
        loop (get_assign st true :: assigns) args
    | RdrIn when deep_ellipsis_start st ->
        (* Pattern: an argument which is a deep expression. *)
        loop assigns (word_any_number st :: args)
    | tok when Bash_token.starts_word tok ->
        loop assigns (word_any_number st :: args)
    | DblLeftParen ->
        cur_err st
          (Printf.sprintf "%s can only be used to open an arithmetic cmd"
             (quoted_token st.tok))
    | LeftParen -> unexpected_in_call_expr st
    | RightParen -> (
        match st.quote with
        | SubCmd -> Some (assigns, args)
        | _ -> unexpected_in_call_expr st)
    | _ ->
        if peek_redir st then (
          do_redirect st s;
          loop assigns args)
        else unexpected_in_call_expr st
  in
  match
    match args with
    | [ w ] -> command_word assigns w
    | _ -> loop assigns args
  with
  | None -> ()
  | Some (assigns, args) ->
      let assigns = List.rev assigns in
      let args = List.rev args in
      if not (List.is_empty args) then check_inline_assigns st assigns;
      s.cmd <- Some (CallExpr { assigns; args })

(* checkInlineAssigns *)
and check_inline_assigns (st : t) (assigns : assign list) : unit =
  List.iter
    (fun (asgn : assign) ->
      (* Lenient: bash allows an array element or an array before a
         command. *)
      if
        (Option.is_some asgn.index || Option.is_some asgn.array)
        && not (lenient st)
      then
        pos_err st
          (tok_offset (AST_bash_loc.assign_pos asgn))
          "inline variables cannot be arrays")
    assigns

(* funcDecl *)
and func_decl (st : t) (s : stmt) (pos : tok) ~(long : bool)
    ~(with_parens : bool) (names : lit list) : unit =
  let name, names =
    match names with
    | [ name ] -> (Some name, [])
    | names -> (None, names)
  in
  ignore (got st Newl);
  let read_body () : stmt option =
    if lenient st then (
      (* Lenient: as in bash, the body of a function is one command with
         its redirects, and an operator after it, [&&], [||] or [|],
         continues the list or the pipeline of the definition. Upstream
         reads a whole list as the body. *)
      let open_nodes = st.open_nodes in
      enter_node st;
      let body = got_stmt_pipe st (new_stmt (cur_tok st)) ~bin_cmd:true in
      st.open_nodes <- open_nodes;
      body)
    else get_stmt st ~read_end:false ~bin_cmd:false
  in
  let body =
    match read_body () with
    | None -> follow_err st (tok_offset pos) (quoted "foo()") "a statement"
    | Some body -> body
  in
  s.cmd <-
    Some
      (FuncDecl
         {
           position = pos;
           rsrv_word = long;
           parens = with_parens;
           name;
           names;
           body;
           args = [];
         })

(* Pattern *)

(* Pattern: the case [dollar] of [wordPart] in a pattern: a named ellipsis
   [$...X], a metavariable [$X], or as in a program. *)
and dollar_part (st : t) : word_part option =
  let dollar_pos = st.pos in
  match named_ellipsis_at st dollar_pos with
  | Some ((_, ellipsis_tok) as ellipsis) ->
      consume_to st (tok_end_offset ellipsis_tok);
      Some (Named_ellipsis ellipsis)
  | None -> (
      match dollar st with
      | Some
          (ParamExp
             { short = true; index = None; param = Some (name, name_tok); _ })
        when AST_generic.is_metavar_name ("$" ^ name) ->
          Some
            (Metavar
               ( "$" ^ name,
                 tok st ~start:dollar_pos ~end_:(tok_end_offset name_tok) ))
      | part -> part)

(* Pattern: a deep expression [<... word ...>]. *)
and deep_ellipsis (st : t) : word_part =
  let open_pos = st.pos in
  let open_ = tok st ~start:open_pos ~end_:(open_pos + 4) in
  consume_to st (open_pos + 4);
  let w =
    match get_word st with
    | Some w -> w
    | None -> follow_err st open_pos (quoted "<...") "a word"
  in
  if lit_word_is st "..." && rune_is st '>' then (
    let close = tok st ~start:st.pos ~end_:(st.pos + 4) in
    ignore (rune st);
    next st;
    Deep_ellipsis (open_, w, close))
  else follow_err st open_pos (quoted "<... word") (quoted "...>")

(* Lenient *)

(* Lenient: the offset of the [)] which ends the pattern of the extended
   glob [op] from [pattern_start], where bash's [parse_matched_pair] ends
   it: quotes and backquotes nest in the pattern, as upstream's loop, which
   counts the parentheses only, does not read them. A pattern which does not
   close fails at once, so that the recovery after each of many such
   patterns reads the rest of the input once. *)
and ext_glob_close_lenient (st : t) (op : Bash_token.glob_operator)
    (op_offset : pos) (pattern_start : int) : int =
  match matching_close st Paren_group pattern_start ~twice:false with
  | Some { close; _ } -> close
  | None ->
      read_from st (Bash_source.program_end st.src);
      matching_err st op_offset (Bash_token.token_of_glob_operator op) RightParen

(* Lenient: the loop of [ext_glob], which reads the runes of the pattern up
   to the offset [close] of its [)], and returns the parentheses left open,
   as upstream's loop does. *)
and ext_glob_loop_lenient (st : t) (r : int) (close : int) : int =
  if Int.equal r rune_eof then 1
  else if rune_start st >= close then 0
  else ext_glob_loop_lenient st (rune st) close

(* Lenient: the unquoted body of the heredoc [r] with the delimiter
   [stop]. An expansion of the body which does not parse, which bash
   parses when it runs it, is a literal of its text, which the fallbacks
   find before [hdoc.limit]; a body which does not parse anyway is read as
   a quoted body. Bash ends the body at a line which is the text of the
   delimiter, joined with the lines after its escaped newlines: when the
   delimiter holds an expansion, which the lexer does not compare with the
   lines, and at such a line, which the lexer does not join, the body ends
   at [hdoc.limit] ([hdoc.raw_stop]). *)
and heredoc_body_lenient (st : t) (r : redirect) (stop : string) : word option =
  let tabs =
    match r.op with
    | DashHdoc -> true
    | _ -> false
  in
  let end_, line = heredoc_body_end st (rune_start st) stop tabs in
  st.hdoc <-
    {
      st.hdoc with
      limit = Int.min st.hdoc.limit end_;
      read_end =
        (match line with
        | Some { line_end; _ } when end_ <= st.hdoc.limit -> line_end
        | Some _
        | None ->
            st.hdoc.limit);
      raw_stop =
        ((not (List.for_all quoted_literal r.word.parts))
        || end_ <= st.hdoc.limit
           &&
           match line with
           | Some { body_end = Stop_line; joined = true; _ } -> true
           | Some _
           | None ->
               false);
    };
  attempt st Heredoc_body
    (fun () ->
      next st;
      get_word st)
    (fun (_ : error) -> quoted_hdoc_word st)

(* Lenient: [read ()], the next statement of a list: [None] at the end of
   the list, and [Some None] when the statement fails, which is skipped
   from its start to the point that [resync] finds, and recorded with its
   error in [skipped]; not during an attempt, which reads the input in
   another way instead. A statement of the top-level list that nests
   deeper than [max_nesting] fails in the same way, so that the statements
   around it are kept; inside a construct, the nesting failure ends the
   enclosing statements up to that one. *)
and recover_stmt (st : t) ~(stops : string list) (read : unit -> stmt option) :
    stmt option option =
  let top_level = Int.equal st.open_nodes 0 in
  try_or_restore st
    (fun () ->
      match read () with
      | stmt -> Option.map Option.some stmt
      | exception Nesting_failure err when top_level ->
          raise (Parse_failure err))
    (fun (err : error) ->
      let start = st.pos in
      resync st ~stops ~ends_at:(fun (_ : Bash_token.token) -> false)
        ~until:(error_pos err);
      record_skipped st err start;
      Some None)

(* Lenient: records the error [err] of the text skipped from [start] to
   the current token: up to the token which ends it, or after its
   separator, without blanks. *)
and record_skipped (st : t) (err : error) (start : pos) : unit =
  record_error st err;
  let next_start =
    match st.tok with
    | EOF -> Bash_source.program_end st.src
    | Newl -> st.tok_end
    | _ -> st.pos
  in
  let end_ =
    Int.max start (Bash_source.skip_blanks_backward st.src next_start)
  in
  st.skipped <- { error = err; start; end_ } :: st.skipped

(* Lenient: [read ()], an operand of an and-or list or of a pipeline. When
   it fails, it is skipped to the first token after its error that
   [ends_at] holds of outside the groups it opens; if [keeps] holds of
   that token, the operand is recorded with its error in [skipped] and is
   an empty statement, so that the other operands of the list are kept.
   Otherwise, and during an attempt, the failure goes on to the statement
   recovery. *)
and recover_operand (st : t) ~(ends_at : Bash_token.token -> bool)
    ~(keeps : Bash_token.token -> bool) (read : unit -> stmt option) :
    stmt option =
  if not (lenient st && recovering st) then read ()
  else
    let start_tok = cur_tok st in
    try_or_restore st read (fun (err : error) ->
        let snap = snapshot st in
        let start = st.pos in
        resync st ~stops:[] ~ends_at ~until:(error_pos err);
        if keeps st.tok then (
          record_skipped st err start;
          Some (new_stmt start_tok))
        else (
          restore st snap;
          raise (Parse_failure err)))

(* Lenient: moves the lexer past the statement which failed to parse and
   whose first token is the current one, to the newline, [;] or [&] which
   ends it outside the groups it opens (consumed but for the newline), at
   or after the offset [until] of its error, which the parse read as a
   part of it, or to the token which closes the enclosing list. The tokens
   are read by the lexer, the words and redirects by the parser without
   recovery, so that quotes, expansions and heredocs follow the rules of
   the parse. *)
and resync (st : t) ~(stops : string list)
    ~(ends_at : Bash_token.token -> bool) ~(until : pos) : unit =
  let quote = st.quote in
  let scratch = new_stmt (cur_tok st) in
  (* a word; if it does not parse, the group which its first token opens
     up to its close, so that no statement is read inside the word, or the
     token if it opens no group. A word whose first token opens a group
     which does not close, which the parse reads to the end of the input,
     is not read: it extends to the end of the input, as resync runs in no
     heredoc body (see [recovering]). *)
  let skip_word ~(command : bool) : unit =
    (* the array of [NAME=(...)], whose elements are words up to the [)]
       which closes it, as bash reads a compound assignment *)
    let array_close =
      if
        Bash_token.is_lit st.tok
        && String.ends_with ~suffix:"=" st.val_
        && rune_is st '('
      then matching_close st Paren_group (next_pos st + 1) ~twice:false
      else None
    in
    let limit = Bash_source.program_end st.src in
    match array_close with
    | Some { close; _ } -> read_from st (close + 1)
    | None -> (
        match skip_nested st ~limit (rules_of Parameter_group) st.pos with
        | Some None -> read_from st limit
        | first_group ->
            let after =
              Option.value (Option.join first_group) ~default:st.tok_end
            in
            try_or_restore st
              (fun () ->
                match
                  if command && has_valid_ident st then
                    ignore (get_assign st true : assign)
                  else ignore (get_word st : word option)
                with
                | () -> ()
                (* a word nested too deeply is skipped as one that fails *)
                | exception Nesting_failure err -> raise (Parse_failure err))
              (fun (_ : error) -> read_from st after))
  in
  (* the innermost open group *)
  let innermost (stack : open_group list) : skipped_group option =
    match stack with
    | g :: _ -> Some g.group
    | [] -> None
  in
  (* whether the innermost group is a test, where [<], [>], [(] and [)]
     are operators of the test *)
  let in_test (stack : open_group list) : bool =
    match innermost stack with
    | Some (Test | Test_paren) -> true
    | _ -> false
  in
  (* a group whose end is not recorded *)
  let inner (group : skipped_group) : open_group =
    { group; opened_at = None; heredocs = 0 }
  in
  (* a group opened by the current token *)
  let opened (group : skipped_group) : open_group =
    { group; opened_at = Some st.pos; heredocs = st.heredocs_count }
  in
  (* the current token closes [g]: its end is recorded, unless a heredoc
     opened in the group is pending, whose body the lexer reads after it *)
  let close (g : open_group) : unit =
    (match g.opened_at with
    | Some start when Int.equal g.heredocs st.heredocs_count ->
        Skip_table.replace st.memo.group_skips { start; quote } st.tok_end
    | _ -> ());
    next st
  in
  (* whether a group which the current token opens was skipped by an
     earlier recovery: the lexer is then moved past its close *)
  let skipped_before () : bool =
    match Skip_table.find_opt st.memo.group_skips { start = st.pos; quote } with
    | Some after ->
        read_from st after;
        true
    | None -> false
  in
  (* the [)] after the content, from [start], of a parenthesis after a word
     when that content is words and quotes on its line, without an
     operator, a nested parenthesis, a comment, backquotes, a substitution
     or an ANSI-C quote, whose bytes the lexer would read differently. A
     quote that reaches a [(] ends the scan, so that no scan reads past a
     [(] that the lexer reads as a token, and the scans of a line are linear
     in its length. *)
  let words_paren_close (start : int) : int option =
    let src = st.src in
    let limit = Bash_source.program_end src in
    let next (i : int) : int option = Bash_source.next_offset src ~limit i in
    let substitution_or_ansi_c (i : int) : bool =
      Char.equal src.text.[i] '$'
      && (Bash_source.byte_is src (next i) '('
         || Bash_source.byte_is src (next i) '\'')
    in
    (* [word_start]: whether the byte at [i] starts a word, where '#'
       starts a comment *)
    let rec words ~(word_start : bool) (i : int option) : int option =
      match i with
      | None -> None
      | Some i -> (
          match src.text.[i] with
          | ')' -> Some i
          | '#' when word_start -> None
          | '('
          | ';'
          | '&'
          | '|'
          | '<'
          | '>'
          | '\n'
          | '`' ->
              None
          | _ when substitution_or_ansi_c i -> None
          | ' '
          | '\t' ->
              words ~word_start:true (next i)
          (* an escaped newline continues the line and ends no word *)
          | '\\' ->
              words
                ~word_start:
                  (word_start && Bash_source.byte_is src (next i) '\n')
                (Option.bind (next i) next)
          | '\'' -> single (next i)
          | '"' -> double (next i)
          | _ -> words ~word_start:false (next i))
    and single (i : int option) : int option =
      match i with
      | None -> None
      | Some i -> (
          match src.text.[i] with
          | '\'' -> words ~word_start:false (next i)
          | '\n'
          | '(' ->
              None
          | _ -> single (next i))
    and double (i : int option) : int option =
      match i with
      | None -> None
      | Some i -> (
          match src.text.[i] with
          | '"' -> words ~word_start:false (next i)
          | '\n'
          | '('
          | '`' ->
              None
          | '\\' -> double (Option.bind (next i) next)
          | _ -> double (next i))
    in
    words ~word_start:true (Bash_source.program_offset_at src start)
  in
  (* a redirect, or its operator if it does not parse *)
  let skip_redirect () : unit =
    try_or_restore st
      (fun () -> do_redirect st scratch)
      (fun (_ : error) -> next st)
  in
  (* [stack] holds the open groups, innermost first;
     [command] is whether a reserved word is recognised here; [continued]
     is whether the statement goes on after a newline, as after [&&], [|]
     or [NAME()]. *)
  let rec scan (stack : open_group list) ~(command : bool) ~(first : bool)
      ~(continued : bool) : unit =
    let continue_ (stack : open_group list) ~(command : bool) : unit =
      scan stack ~command ~first:false ~continued:false
    in
    let continue_on_next_line (stack : open_group list) : unit =
      scan stack ~command:true ~first:false ~continued:true
    in
    let at_top = List.is_empty stack in
    match st.tok with
    | EOF -> ()
    | tok when at_top && (not first) && st.tok_end > until && ends_at tok -> ()
    | LeftParen when in_test stack ->
        next st;
        continue_ (inner Test_paren :: stack) ~command:false
    | RightParen when in_test stack -> (
        next st;
        match stack with
        | { group = Test_paren; _ } :: rest -> continue_ rest ~command:false
        | _ -> continue_ stack ~command:false)
    | _
      when peek_redir st
           && (in_test stack
              ||
              (* in the word of a case, [>] starts no redirect *)
              match innermost stack with
              | Some Case_head -> true
              | _ -> false) ->
        next st;
        continue_ stack ~command:false
    | Newl when at_top && (not first) && (not continued) && st.tok_end > until
      ->
        ()
    | Newl when continued ->
        next st;
        continue_on_next_line stack
    | Newl ->
        next st;
        continue_ stack ~command:true
    | Semicolon
    | And
      when at_top && st.tok_end > until ->
        next st
    | DblSemicolon
    | SemiAnd
    | DblSemiAnd
    | SemiOr -> (
        match (stack, quote) with
        | { group = Case_body; _ } :: _, _ ->
            next st;
            continue_ (inner Case_patterns :: stack) ~command:false
        | [], SwitchCase when not first -> ()
        | _ ->
            next st;
            continue_ stack ~command:true)
    | BckQuote when backquote_end st ->
        (* a backquote which closes backquotes ends the statement; as its
           first token, the backquote is a token of its own, which [next]
           does not consume *)
        if not first then ()
        else (
          ignore (rune st);
          next st;
          continue_ stack ~command:false)
    | LeftParen when command && skipped_before () ->
        continue_ stack ~command:false
    | LeftParen -> (
        let subshell = opened Subshell in
        let content = st.tok_end in
        next st;
        match stack with
        | { group = Case_patterns; _ } :: _ -> continue_ stack ~command:false
        | _ when tok_is st RightParen ->
            (* the parentheses of [NAME()], after which a body starts *)
            next st;
            continue_on_next_line stack
        | _ when command -> continue_ (subshell :: stack) ~command:true
        | _ -> (
            (* a parenthesis after a word, which bash rejects, is skipped
               with its content when that content is words, so that its [)]
               closes no enclosing group; it opens nothing otherwise *)
            match words_paren_close content with
            | Some close ->
                read_from st (close + 1);
                continue_ stack ~command:false
            | None -> continue_ stack ~command:false))
    | RightParen -> (
        match (stack, quote) with
        | ({ group = Subshell; _ } as g) :: rest, _ ->
            close g;
            continue_ rest ~command:false
        | { group = Case_patterns; _ } :: rest, _ ->
            next st;
            continue_ rest ~command:true
        | _, SubCmd
          when (not first)
               && not
                    (List.exists
                       (fun (g : open_group) ->
                         match g.group with
                         | Subshell -> true
                         | _ -> false)
                       stack) ->
            (* the [)] closes the command substitution, also when a
               compound command in it is not closed *)
            ()
        | _ ->
            next st;
            continue_ stack ~command:true)
    | DblLeftParen -> (
        (* as in bash, arithmetic when its parenthesis closes with [))],
           nested subshells otherwise *)
        match matching_close st Paren_group st.tok_end ~twice:true with
        | Some { last; _ } ->
            read_from st (last + 1);
            continue_ stack ~command:false
        | None ->
            next st;
            if command then
              continue_
                (inner Subshell :: inner Subshell :: stack)
                ~command:true
            else continue_ stack ~command:false)
    | Semicolon
    | And ->
        next st;
        continue_ stack ~command:true
    | AndAnd
    | OrOr
    | Or
    | OrAnd ->
        next st;
        continue_on_next_line stack
    | LitWord -> (
        let word = st.val_ in
        match stack with
        | { group = Test | Test_paren; _ } :: _ ->
            (* inside a test only ]] matters, which closes it with its
               parentheses *)
            if String.equal word "]]" then
              let rec close_test (stack : open_group list) : open_group list =
                match stack with
                | { group = Test_paren; _ } :: rest -> close_test rest
                | ({ group = Test; _ } as g) :: rest ->
                    close g;
                    rest
                | rest ->
                    next st;
                    rest
              in
              continue_ (close_test stack) ~command:false
            else (
              skip_word ~command:false;
              continue_ stack ~command:false)
        | { group = Case_patterns; _ } :: rest when String.equal word "esac"
          -> (
            match rest with
            | ({ group = Case_body; _ } as g) :: outer ->
                close g;
                continue_ outer ~command:false
            | _ ->
                next st;
                continue_ rest ~command:false)
        | { group = Case_patterns; _ } :: _ ->
            skip_word ~command:false;
            continue_ stack ~command:false
        | ({ group = Case_head; _ } as g) :: rest when String.equal word "in" ->
            next st;
            continue_
              (inner Case_patterns :: { g with group = Case_body } :: rest)
              ~command:false
        | ({ group = Loop_header; _ } as g) :: rest
          when String.equal word "do" || String.equal word "{" ->
            (* the body of [for] or [select], also in braces *)
            next st;
            continue_
              ({
                 g with
                 group =
                   Compound
                     (if String.equal word "do" then Done else Close_brace);
               }
              :: rest)
              ~command:true
        | g :: rest
          when command
               && Option.equal String.equal (closing_word g.group) (Some word)
          ->
            close g;
            continue_ rest ~command:false
        | [] when command && List.exists (String.equal word) stops ->
            if not first then ()
            else (
              next st;
              continue_ stack ~command:false)
        | _ when command -> (
            match (group_opened_by word, word) with
            | Some _, _ when skipped_before () -> continue_ stack ~command:false
            | Some group, _ -> (
                let g = opened group in
                next st;
                match group with
                | Loop_header
                  when not
                         (Bash_token.is_lit st.tok || starts_word st
                         || tok_is st DblLeftParen) ->
                    (* as in bash, a [for] or [select] which no name and no
                       [((] follow opens no loop, so that a later [do] or
                       [{] is not read as its body *)
                    continue_ stack ~command:false
                | _ ->
                    (* a command starts in the body of a compound command *)
                    continue_ (g :: stack)
                      ~command:
                        (match group with
                        | Compound _ -> true
                        | _ -> false))
            | None, ("then" | "else" | "elif" | "do" | "!" | "time") ->
                next st;
                continue_ stack ~command:true
            | None, ("fi" | "done" | "esac" | "}") ->
                (* a closing word which closes no group *)
                next st;
                continue_ stack ~command:false
            | None, "function" ->
                (* the name, after which the body starts *)
                next st;
                skip_word ~command:false;
                continue_on_next_line stack
            | None, "coproc" ->
                (* the name, if a compound command follows it *)
                next st;
                if tok_is st LitWord && not (is_keyword st.val_) then
                  skip_word ~command:false;
                continue_ stack ~command:true
            | None, _ ->
                skip_word ~command:true;
                continue_ stack ~command:false)
        | _ ->
            skip_word ~command:false;
            continue_ stack ~command:false)
    | _ when peek_redir st ->
        skip_redirect ();
        continue_ stack ~command:false
    | _ when starts_word st ->
        skip_word ~command;
        continue_ stack ~command:false
    | _ ->
        next st;
        continue_ stack ~command
  in
  let errors = st.errors in
  let error_count = st.error_count in
  without_recovery st (fun () ->
      scan [] ~command:true ~first:true ~continued:false);
  st.errors <- errors;
  st.error_count <- error_count

(* Lenient: the command whose command word [w] ends with an extended
   glob of an empty pattern list, as [f@()]: bash without extglob reads
   [name], the word without [()], as the name of a function whose body
   follows, and with extglob, the word as a command name. *)
and glob_function_or_call (st : t) (s : stmt) (w : word) (name : lit) : unit =
  attempt_stmt st s Glob_function
    (fun () -> func_decl st s (snd name) ~long:false ~with_parens:true [ name ])
    (fun (_ : error) -> call_expr st s (Some w) [])

(* Lenient: an argument of a declaration, as [get_assign], or when it does
   not parse, a naked word, as bash reads [foo[]]. *)
and decl_arg_lenient (st : t) : assign =
  attempt st Declaration
    (fun () -> get_assign st false)
    (fun (err : error) ->
      match subscript_or_word st with
      | Some w -> naked_assign ~name:None ~index:None ~value:(Some w)
      | None -> err_pass st err)

(* Lenient: an assignment [NAME[...]=...], or when it does not parse, the
   word that bash reads: a word [NAME[...]] with its subscript (see
   [subscript_word]), or else a word. *)
and assignment_or_word (st : t) : (assign, word) Either.t =
  let word () : word =
    match subscript_or_word st with
    | Some w -> w
    | None -> cur_err st "a word must follow"
  in
  if subscript_without_assignment st then Right (word ())
  else
    attempt_either st Assignment
      (fun () -> get_assign st true)
      (fun (_ : error) -> word ())

(* Lenient: the word [NAME[...]] (see [subscript_word]), or else a word. *)
and subscript_or_word (st : t) : word option =
  match subscript_word st with
  | Some w -> Some w
  | None -> get_word st

(* Lenient: whether the current literal, which holds no [=], is followed
   by a subscript [[...]] after which neither [=] nor [+=] follows, or which
   does not close (see [subscript_assigns]), so that the word is no
   assignment. *)
and subscript_without_assignment (st : t) : bool =
  Bash_token.is_lit st.tok
  && (not (String.contains st.val_ '='))
  && rune_is st '['
  && Option.is_none (subscript_assigns st ~content_start:(next_pos st + 1))

(* Lenient: [read ()], the rest of a simple command whose command word is
   [w], or when [w] is the literal [eval] or [alias] and the arguments do
   not parse, the arguments as those of a declaration, whose variant is
   [w]: bash reads the compound assignments [NAME=(...)] which follow these
   command words, as those of the assignment builtins ([eval a=(b)]).
   [assigns] are the assignments before [w], the last one first. *)
and eval_arguments (st : t) (s : stmt) (assigns : assign list) (w : word)
    (read : unit -> (assign list * word list) option) :
    (assign list * word list) option =
  match w.parts with
  | [ Lit ((word, _) as variant) ] when reads_compound_assignments word ->
      attempt_stmt st s Eval_arguments read (fun (_ : error) ->
          let assigns = List.rev assigns in
          check_inline_assigns st assigns;
          decl_args st s assigns variant;
          None)
  | _ -> read ()

(* Lenient: [word_part], whose cases which do not parse Lenient reads in
   another way. *)
and word_part_lenient (st : t) : word_part option =
  let start = st.pos and content_start = st.tok_end in
  match st.tok with
  | DollBrace
    when not
           (rune_is st '|' || rune_is st ' ' || rune_is st '\t'
          || rune_is st '\n') ->
      (* a parameter expansion which does not parse, which bash checks at
         run time, is a literal of its source text, up to the brace which
         closes it; not when a [|], a blank or a newline follows [${],
         which bash 5.3 reads as a command substitution in the current
         shell, as [${ cmd; }], which is no group of words *)
      ensure_no_nested st st.pos;
      or_literal st Param_expansion Parameter_group ~start ~content_start
        ~unclosed:(err_pass st) (fun () ->
          Option.map (fun (pe : param_exp) -> ParamExp pe) (param_exp st))
  | DollDblParen
  | DollBrack -> (
      let left = cur_tok st in
      let bracket = tok_is st DollBrack in
      match
        if bracket then
          matching_close st Bracket_group content_start ~twice:false
        else matching_close st Paren_group content_start ~twice:true
      with
      | None when (not bracket) && not (in_hdoc_body st) ->
          (* as [((], [$((] whose parenthesis does not close with [))] is a
             command substitution of a subshell, without an attempt as
             arithmetic; not in a heredoc body, where the substitution could
             be read past the end of the body *)
          subshell_cmd_subst st ~left_pos:start
      | None when in_hdoc_body st ->
          (* see [or_literal] *)
          err_pass st (unclosed_in_body st start)
      | group ->
          attempt st Arithm_expansion
            (fun () -> arithm_exp_part st)
            (fun (err : error) ->
              arithm_exp_fallback st err ~left ~content_start ~bracket group))
  | DollParen when in_hdoc_body st ->
      (* in a heredoc body, a command substitution which does not parse,
         which bash parses when it runs it, is a literal of its text *)
      ensure_no_nested st st.pos;
      or_literal st Command_substitution Command_group ~start ~content_start
        ~unclosed:(err_pass st) (fun () -> Some (CmdSubst (cmd_subst st)))
  | (CmdIn | CmdOut) as op when rune_is st '(' ->
      (* bash reads [<((...))] and [>((...))] as text, which it parses when
         it runs it, as the content of [((], without comments: a process
         substitution which does not parse is a literal of its text *)
      let op =
        match op with
        | CmdIn -> Bash_token.CmdIn
        | _ -> Bash_token.CmdOut
      in
      or_literal st Process_substitution Paren_group ~start ~content_start
        ~unclosed:(err_pass st) (fun () -> Some (proc_subst st op))
  | BckQuote when Int.equal st.open_bquotes 0 && not (backquote_end st) ->
      (* a command substitution in backquotes which does not parse, which
         bash parses when it runs it, is a literal of its source text up to
         the closing backquote; backquotes which do not close are read
         again, with the recovery which closes them at the end of the
         input *)
      or_literal st Backquotes Backquote_group ~start ~content_start:(start + 1)
        ~unclosed:(fun (_ : error) -> backquote_cmd_subst st)
        (fun () -> backquote_cmd_subst st)
  | _ -> word_part st

(* Lenient: [f ()] in an attempt of [kind], or when it fails, the literal
   of its text from [start] up to the end of [group] whose content starts
   at [content_start], after which the lexer reads next, or [unclosed] if
   the group does not close. In a heredoc body, a group which does not
   close before the end of the body is not read with [f]: the bodies of
   the heredocs in it would be read again for each body around it. *)
and or_literal (st : t) (kind : attempt_kind) (group : group) ~(start : int)
    ~(content_start : int) ~(unclosed : error -> word_part option)
    (f : unit -> word_part option) : word_part option =
  if
    in_hdoc_body st
    && Option.is_none (matching_close st group content_start ~twice:false)
  then unclosed (unclosed_in_body st start)
  else
    attempt st kind f (fun (err : error) ->
        match matching_close st group content_start ~twice:false with
        | Some { close; _ } ->
            let part = program_lit st ~start ~end_:(close + 1) in
            read_from st (close + 1);
            Some part
        | None -> unclosed err)

(* Lenient: the error of the construct which the current token opens at
   [start], and which does not close before the end of the heredoc body. *)
and unclosed_in_body (st : t) (start : pos) : error =
  parse_error st start
    (Printf.sprintf "%s does not close before the end of the heredoc body"
       (quoted_token st.tok))

(* Lenient: the case [dollDblParen] or [dollBrack] of [wordPart] whose
   content does not parse as arithmetic, which bash expands and evaluates
   at run time: the words of its text (see [arithm_text]). *)
and arithm_exp_fallback (st : t) (err : error) ~(left : tok)
    ~(content_start : pos) ~(bracket : bool) (group : group_end option) :
    word_part option =
  match group with
  | Some group ->
      let x, right =
        arithm_text st ~content_start group
          ~quote:(if bracket then ZshSubscript else ArithmWord)
      in
      Some (ArithmExp { left; right; bracket; unsigned = false; x })
  | None -> err_pass st err

(* Lenient: the content of arithmetic from [content_start] to the group
   end [group], as words in the state [quote] (see [arithm_words]), and the
   token of its closing brackets, after which the lexer reads next. *)
and arithm_text (st : t) ~(content_start : pos) (group : group_end)
    ~(quote : quote_state) : arithm_expr option * tok =
  let x = arithm_words st ~content_start ~close:group.close ~quote in
  read_from st (group.last + 1);
  (x, closing_tok st group)

(* Lenient: [$((] as a command substitution of a subshell, as bash reads
   [$((] which does not close with [))]: the lexer reads again from the
   second parenthesis. A substitution which does not parse either, which
   bash parses when it runs it, is a literal of its text, which bash reads
   as the content of [((], without comments. *)
and subshell_cmd_subst (st : t) ~(left_pos : pos) : word_part option =
  let second_paren = reread_from_second_paren st in
  st.tok <- DollParen;
  st.pos <- left_pos;
  st.tok_end <- second_paren;
  or_literal st Command_substitution Paren_group ~start:left_pos
    ~content_start:second_paren ~unclosed:(err_pass st) (fun () ->
      (* bash reads the substitution as text, which holds the bodies of its
         heredocs: those which it leaves pending have no body *)
      let heredocs = st.heredocs and heredocs_count = st.heredocs_count in
      let part = cmd_subst st in
      st.heredocs <- heredocs;
      st.heredocs_count <- heredocs_count;
      Some (CmdSubst part))

(* Lenient: moves the lexer to the second parenthesis of the current token
   [((] or [$((], its last byte, which the lexer reads next, and returns
   its offset. *)
and reread_from_second_paren (st : t) : int =
  let second_paren = Bash_source.rune_end_before st.src st.tok_end - 1 in
  seek st second_paren;
  second_paren

(* Lenient: the content from [content_start] of an arithmetic expression
   which does not parse, read as a word in the state [quote] up to its
   closing token, or [None] if it is empty. Bash expands the content
   before it evaluates it, so its expansions remain nodes. *)
and arithm_words (st : t) ~(content_start : pos) ~(close : pos)
    ~(quote : quote_state) : arithm_expr option =
  seek st content_start;
  with_word_state st quote (fun () ->
      attempt st Arithm_words
        (fun () ->
          next st;
          let w = get_word st in
          (* the word ends at the closing byte that [matching_close]
             found *)
          if not (Int.equal st.pos close) then
            cur_err st "the content does not end at its closing bracket";
          Option.map (fun (w : word) : arithm_expr -> Word w) w)
        (fun (_ : error) : arithm_expr option ->
          (* a content which is not a word there, as [${x] in [$[ ${x]}],
             which bash reports at run time, is a literal *)
          match Bash_source.program_offset_at st.src content_start with
          | Some first when first < close ->
              Some (Word (word_one (program_lit st ~start:first ~end_:close)))
          | _ -> None))

(* Lenient: the parts of the subscript of [subscript_word] from
   [content_start], read as a word in the state [ZshSubscript], and the
   [\]] where the word ends, which bash reads as the end of the subscript;
   or when the word does not end at a [\]], the literal of the text up to
   [close], which [subscript_close] found. *)
and subscript_parts (st : t) ~(content_start : pos) ~(close : pos) :
    word_part list * pos =
  seek st content_start;
  with_word_state st ZshSubscript (fun () ->
      attempt st Arithm_words
        (fun () ->
          next st;
          let parts =
            match get_word st with
            | Some w -> w.parts
            | None -> []
          in
          match Bash_source.program_offset_at st.src st.pos with
          | Some i when Int.equal i st.pos && Char.equal st.src.text.[i] ']' ->
              (parts, i)
          | _ -> cur_err st "the subscript does not end at a closing bracket")
        (fun (_ : error) ->
          match Bash_source.program_offset_at st.src content_start with
          | Some first when first < close ->
              ([ program_lit st ~start:first ~end_:close ], close)
          | _ -> ([], close)))

(* Lenient: the word which starts with the current token, of one byte, as
   the [[] or the [=] that the lexer reads as tokens in an array, and the
   further [=] tokens of the word. *)
and prefix_word (st : t) : word =
  let start = st.pos in
  let rec prefix (value : string) : string =
    let value = value ^ Bash_token.to_string st.tok in
    next st;
    if tok_is st Assgn && not st.spaced then prefix value else value
  in
  let value = prefix "" in
  let end_ = start + String.length value in
  if st.spaced then word_one (Lit (value, tok st ~start ~end_))
  else
    match word_parts st with
    | Lit (rest_value, rest_tok) :: rest ->
        {
          parts =
            Lit
              (value ^ rest_value, tok st ~start ~end_:(tok_end_offset rest_tok))
            :: rest;
        }
    | parts -> { parts = Lit (value, tok st ~start ~end_) :: parts }

(* Lenient: the word [NAME[...]...] whose name is the current literal,
   followed by [[], which bash reads in command position up to the
   [']'] which matches the [[], as the subscript of an assignment: [a[)]]
   and [foo[ x ]] are words. The subscript is read as a word in the state
   [ZshSubscript], so that its expansions remain nodes. *)
and subscript_word (st : t) : word option =
  let bracket = next_pos st in
  if Bash_token.is_lit st.tok && rune_is st '[' && valid_name st.val_ then
    match subscript_close st ~content_start:(bracket + 1) with
    | Some close ->
        let name =
          Lit (st.val_ ^ "[", tok st ~start:st.pos ~end_:(bracket + 1))
        in
        let subscript, close =
          subscript_parts st ~content_start:(bracket + 1) ~close
        in
        let right = Lit ("]", tok st ~start:close ~end_:(close + 1)) in
        read_from st (close + 1);
        let rest = if st.spaced then [] else word_parts st in
        Some { parts = (name :: subscript) @ (right :: rest) }
    | None -> None
  else None

(* Lenient: the name which is the word [w]: its value without quotes when
   its parts are literals or quotes of literals, and else its value as
   [rune] reads it, with the token covering the word. *)
and word_name (st : t) (w : word) : lit =
  let start = tok_offset (AST_bash_loc.word_pos w) in
  let end_ = tok_end_offset (AST_bash_loc.word_last_tok w) in
  let t = tok st ~start ~end_ in
  if List.for_all quoted_literal w.parts then (fst (unquoted_word_bytes w), t)
  else (program_value st start end_, t)

(* Whether the current token opens a compound command: also, with
   Lenient, [select], which bash allows. *)
and compound_command (st : t) : bool =
  is_bash_compound_command st.tok st.val_
  || (lenient st && lit_word_is st "select")

(* Lenient: [s] negated by the [!] just read, and by the [!] which repeat
   it, which bash runs: each one negates the status again. *)
and negated_lenient (st : t) (s : stmt) : unit =
  s.negated <- true;
  let rec bangs (rev_bangs : tok list) : tok list =
    match got_rsrv st "!" with
    | Some bang -> bangs (bang :: rev_bangs)
    | None -> List.rev rev_bangs
  in
  s.repeated_negations <- bangs []

(* Lenient: [arithm_index], or when it does not parse, [zsh_subscript],
   as bash reads the subscript of an associative array. *)
and either_index_lenient (st : t) (lpos : pos) : arithm_expr =
  attempt st Subscript
    (fun () -> arithm_index st lpos)
    (fun (_ : error) -> zsh_subscript st lpos)

(* Lenient: [((] which closes with [))] is [arithm_exp_cmd], or when its
   content does not parse, as [arithm_exp_fallback], the words of its
   text; nested subshells otherwise. *)
and arithm_cmd_lenient (st : t) (s : stmt) : unit =
  let left = cur_tok st and content_start = st.tok_end in
  match matching_close st Paren_group content_start ~twice:true with
  | Some group ->
      attempt st Arithm_command
        (fun () -> arithm_exp_cmd st s)
        (fun (_ : error) ->
          let x, right =
            arithm_text st ~content_start group ~quote:ArithmWord
          in
          s.cmd <- Some (ArithmCmd { left; right; unsigned = false; x }))
  | None ->
      (* as bash, [((] which does not close with [))] is two subshells,
         without an attempt as arithmetic *)
      nested_subshells st s

(* Lenient: the subshells of [((] which does not close with [))]: the lexer
   reads again from the second parenthesis, the last byte of the [((]
   token. *)
and nested_subshells (st : t) (s : stmt) : unit =
  let first_paren = st.pos in
  ignore (reread_from_second_paren st : int);
  (* the current token is the first parenthesis, and the lexer reads the
     second one next *)
  st.tok <- LeftParen;
  st.pos <- first_paren;
  st.tok_end <- first_paren + 1;
  subshell st s

(* Lenient: [c_style_loop], or when it fails, [c_style_loop_words]. *)
and c_style_loop_lenient (st : t) : loop =
  let lparen = cur_tok st and content_start = st.tok_end in
  attempt st C_style_header
    (fun () -> c_style_loop st)
    (fun (err : error) -> c_style_loop_words st err lparen content_start)

(* Lenient: a C-style for whose header does not parse as arithmetic, which
   bash evaluates at run time: its three parts are words read in the state
   [ArithmWordFor] (see [arithm_words]), up to the [))] that
   [matching_close] finds. [err] is the error of the first reading. *)
and c_style_loop_words (st : t) (err : error) (lparen : tok)
    (content_start : pos) : loop =
  match matching_close st Paren_group content_start ~twice:true with
  | None -> err_pass st err
  | Some ({ close; last } as group) ->
      seek st content_start;
      let init, cond, post =
        with_word_state st ArithmWordFor (fun () ->
            next st;
            let part () : arithm_expr option =
              Option.map (fun (w : word) : arithm_expr -> Word w) (get_word st)
            in
            let separator () : unit =
              if not (got st Semicolon) then err_pass st err
            in
            let init = part () in
            separator ();
            let cond = part () in
            separator ();
            let post = part () in
            if not (tok_is st RightParen && Int.equal st.pos close) then
              err_pass st err;
            (init, cond, post))
      in
      read_from st (last + 1);
      ignore (got st Semicolon);
      ignore (got st Newl);
      CStyleLoop { lparen; rparen = closing_tok st group; init; cond; post }

(* Lenient: [let_clause], whose arguments end where bash ends them, or
   when they do not, [let_words]. *)
and let_clause_lenient (st : t) (s : stmt) : unit =
  let let_ = cur_tok st in
  let args_start = st.tok_end in
  attempt st Let_arguments
    (fun () ->
      let_clause st s;
      (match st.tok with
      | Newl
      | EOF ->
          ()
      | _ ->
          (* the token after the arguments, read in the state of
             arithmetic, is read again as a shell token, as [|&] in
             [let a=1 |& cat] *)
          let spaced = st.spaced in
          read_from st st.pos;
          st.spaced <- spaced);
      (* arguments which remain are read as words *)
      if not (stop_token st || peek_redir st) then
        cur_err st "the arguments of let are not arithmetic";
      (* bash reads the arguments as words, where [<], [>], [|], [&] and
         [;] are operators, as the heredoc in [let a=1<<2] *)
      let args_end =
        match st.tok with
        | Newl
        | EOF ->
            next_pos st
        | _ -> st.pos
      in
      if holds_shell_operator st ~start:args_start ~end_:args_end then
        cur_err st "the arguments of let hold an operator")
    (fun (_ : error) -> let_words st s let_)

(* Lenient: arguments of [let] which do not parse as arithmetic, which
   bash evaluates at run time, are words. *)
and let_words (st : t) (s : stmt) (let_ : tok) : unit =
  next st;
  (* a word, with the group [(...)] which follows it, as in
     [a=(1+2)], which bash reads as an assignment *)
  let rec word () : word option =
    match get_word st with
    | Some w when tok_is st LeftParen && not st.spaced -> (
        let start = st.pos in
        match matching_close st Paren_group st.tok_end ~twice:false with
        | Some { close; _ } ->
            let group = program_lit st ~start ~end_:(close + 1) in
            read_from st (close + 1);
            let rest =
              if st.spaced then []
              else
                match word () with
                | Some rest -> rest.parts
                | None -> []
            in
            Some { parts = w.parts @ (group :: rest) }
        | None -> Some w)
    | w -> w
  in
  let rec words (acc : arithm_expr list) : arithm_expr list =
    if peek_redir st then (
      (* redirects between the arguments, as bash allows *)
      do_redirect st s;
      words acc)
    else if stop_token st then List.rev acc
    else
      match word () with
      | Some w -> words (Word w :: acc)
      | None -> List.rev acc
  in
  s.cmd <- Some (LetClause { let_; exprs = words [] })

let hooks : hooks = { do_heredocs; get_word; either_index }

type parsed = { file : file; errors : error list; skipped : skipped list }

(* [l] sorted stably by [offset], which most lists already are. *)
let in_input_order (offset : 'a -> int) (l : 'a list) : 'a list =
  let rec sorted (l : 'a list) : bool =
    match l with
    | a :: (b :: _ as rest) -> offset a <= offset b && sorted rest
    | _ -> true
  in
  if sorted l then l
  else
    List.stable_sort
      (fun (a : 'a) (b : 'a) -> Int.compare (offset a) (offset b))
      l

(* Lenient: the number of missing tokens which the parse assumes, as
   upstream's [RecoverErrors]. *)
let max_recovered_errors : int = 10_000

(* Parse *)
let parse ~(strictness : strictness) ~(input_kind : input_kind)
    (src : Bash_source.t) : parsed =
  let recover_errors_max =
    match strictness with
    | Upstream -> 0
    (* Lenient: upstream's recovery of missing tokens. *)
    | Lenient -> max_recovered_errors
  in
  let st = make ~strictness ~input_kind ~recover_errors_max hooks src in
  try
    ignore (rune st);
    next st;
    let stmts = stmt_list st [] in
    (* EOF immediately after heredoc word so no newline to trigger the
       parsing error. *)
    (match strictness with
    | Upstream -> do_heredocs st
    | Lenient ->
        try_or_restore st
          (fun () -> without_recovery st (fun () -> do_heredocs st))
          (fun (err : error) -> record_error st err));
    {
      file = { stmts };
      errors =
        (* the errors are recorded as the parse recovers from them, an
           inner one first *)
        in_input_order error_pos (List.rev st.errors);
      skipped =
        in_input_order
          (fun (s : skipped) : int -> s.start)
          (List.rev st.skipped);
    }
  with
  | Parse_failure err
  | Nesting_failure err ->
      { file = { stmts = [] }; errors = [ err ]; skipped = [] }
