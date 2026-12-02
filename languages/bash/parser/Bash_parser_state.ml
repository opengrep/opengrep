(* Port of the parser state of mvdan/sh syntax/parser.go: the [Parser]
   struct, [quoteState], [saveState], and the helpers of parser.go that
   do not call the lexer. See README.md in this directory.

   OCaml modules cannot be mutually recursive, while upstream's lexer and
   parser call each other. The functions of parser.go that the lexer and
   the arithmetic parser call are reached through [hooks], which the
   parser provides when it creates the state. *)

open AST_bash

(* A position is a byte offset in [Bash_source.t.text]. *)
type pos = int

(* Upstream's zero [Pos{}]. *)
let invalid_pos : pos = -1

(* recoveredPos: a position missing from the input. It is not valid. *)
let recovered_pos : pos = -2
let pos_is_valid (p : pos) : bool = p >= 0

(* [Pos.After]. Upstream compares offsets; the offset of [Pos{}] is 0 and
   the offset of [recoveredPos] is above every valid offset. *)
let pos_after (p : pos) (p2 : pos) : bool =
  let offset_of_p2 =
    if Int.equal p2 recovered_pos then Int.max_int else Int.max p2 0
  in
  pos_is_valid p && p > offset_of_p2

(* Sentinel values of [r]: [utf8.MaxRune + 1] and [utf8.MaxRune + 2]. *)
let rune_eof : int = 0x110000
let esc_newl : int = 0x110001

(* utf8.RuneSelf: the bytes below it are ASCII runes; [peek] returns it
   past the end of the program. *)
let rune_self : int = 0x80

type lang_variant = LangBash | LangPOSIX | LangMirBSDKorn | LangBats | LangZsh
[@@deriving eq]

type quote_state =
  | NoState
  | RuneByRune
  | SubCmd
  | SubCmdBckquo
  | SubCmdBraces
  | DblQuotes
  | HdocWord
  | HdocBody
  | HdocBodyTabs
  | ArithmExpr
  | ArithmExprLet
  | ArithmExprCmd
  | TestExpr
  | TestExprRegexp
  | SwitchCase
  | ParamExpArithm
  | ParamExpSlice
  | ParamExpRepl
  | ParamExpExp
  | ArrayElems
  (* zshSubscript: a subscript lexed like a double-quoted string where
     brackets nest unless escaped; Lenient reads a subscript which does not
     parse as arithmetic in this state. *)
  | ZshSubscript
  (* Lenient: the content of [$(( ))] or [(( ))] which does not parse as
     arithmetic, which bash expands as in double quotes before it
     evaluates it, read as a word up to the [)] at depth 0; with
     [ArithmWordFor], the header of a C-style for, whose parts end at a
     [;] at depth 0. *)
  | ArithmWord
  | ArithmWordFor
[@@deriving eq]

(* allKeepSpaces *)
let all_keep_spaces (q : quote_state) : bool =
  match q with
  | RuneByRune
  | ParamExpRepl
  | DblQuotes
  | HdocBody
  | HdocBodyTabs
  | ParamExpExp
  | ZshSubscript
  | ArithmWord
  | ArithmWordFor ->
      true
  | _ -> false

(* allRegTokens *)
let all_reg_tokens (q : quote_state) : bool =
  match q with
  | NoState
  | SubCmd
  | SubCmdBckquo
  | SubCmdBraces
  | HdocWord
  | SwitchCase
  | ArrayElems
  | TestExpr ->
      true
  | _ -> false

(* allArithmExpr *)
let all_arithm_expr (q : quote_state) : bool =
  match q with
  | ArithmExpr
  | ArithmExprLet
  | ArithmExprCmd
  | ParamExpArithm
  | ParamExpSlice ->
      true
  | _ -> false

(* allParamExp *)
let all_param_exp (q : quote_state) : bool =
  match q with
  | ParamExpArithm
  | ParamExpSlice
  | ParamExpRepl
  | ParamExpExp ->
      true
  | _ -> false

(* What the parser accepts. [Upstream] accepts exactly the programs that
   upstream accepts, and stops at the first error. [Lenient] also accepts
   the syntax that upstream rejects and bash runs, the constructs of the
   other variants which the tree can represent, and recovers from errors;
   see the category accept of README.md. *)
type strictness = Upstream | Lenient

(* Lenient: the constructs that [Bash_lenient.attempt] reads in a first
   way, and reads in another way when it fails. *)
type attempt_kind =
  | Arithm_expansion
  | Arithm_command
  | Subscript
  | Param_expansion
  | Assignment
  | Backquotes
  | Heredoc_body
  | Declaration
  | Array_index
  | Let_arguments
  | Command_substitution
  | Arithm_words
  | Process_substitution
  | C_style_header
  | Eval_arguments
  | Glob_function
[@@deriving eq]

(* Lenient: a hash table of the keys of a memo, which carry an offset of
   the input. The offset is the hash: the keys at one offset are few, and
   the hash is computed without a call to the runtime, as the parse looks
   up a key at each word of a group it scans. *)
module Memo_table (Key : sig
  type t

  val equal : t -> t -> bool
  val offset : t -> int
end) =
Hashtbl.Make (struct
  include Key

  let hash = offset
end)

(* Lenient: an attempt at an offset, in a quote state, with or without the
   recovery from errors, which runs outside attempts only, and with the
   offset before which its fallbacks read ([hdoc.limit]). *)
type attempt_key = {
  offset : int;
  kind : attempt_kind;
  quote : quote_state;
  recovering : bool;
  limit : int;
}
[@@deriving eq]

module Attempt_table = Memo_table (struct
  type t = attempt_key

  let equal = equal_attempt_key
  let offset (k : t) : int = k.offset
end)

(* Lenient: a group whose closing byte [Bash_lenient.matching_close] finds
   as bash's [parse_matched_pair] does. *)
type group =
  | Parameter_group (* the content of [${ }] *)
  | Command_group (* the content of [$( )] *)
  | Paren_group (* the content of [( )], also in [(( ))] and [$(( ))] *)
  | Bracket_group (* the content of [$[ ]] *)
  | Subscript_group (* the subscript of [NAME[...]] *)
  | Backquote_group (* the content of backquotes *)
[@@deriving eq]

(* Lenient: a group from the offset [start] of its content, read before
   the offset [limit]. *)
type group_key = { start : int; group : group; limit : int } [@@deriving eq]

module Group_table = Memo_table (struct
  type t = group_key

  let equal = equal_group_key
  let offset (k : t) : int = k.start
end)

(* Lenient: a group that [Bash_parser.resync] opened at the offset
   [start], in the quote state [quote]. *)
type skip_key = { start : int; quote : quote_state } [@@deriving eq]

module Skip_table = Memo_table (struct
  type t = skip_key

  let equal = equal_skip_key
  let offset (k : t) : int = k.start
end)

(* Lenient: a line of a heredoc body with the delimiter [stop], whose
   tabs are stripped with [tabs], in a command substitution with
   [in_cmd_subst]. *)
type body_line = { line : int; stop : string; tabs : bool; in_cmd_subst : bool }
[@@deriving eq]

module Body_line_table = Memo_table (struct
  type t = body_line

  let equal = equal_body_line
  let offset (k : t) : int = k.line
end)

(* How a line ends a heredoc body: it is the stop word, or (Lenient) in a
   command substitution, it starts with the stop word and holds a [)]
   after it, as bash 5.3 reads [$(cat <<EOF ... EOF)]; the rest of the
   line after the stop word is then read as shell input. *)
type body_end = Stop_line | Stop_paren_line

(* How a line which starts with the stop word ends a heredoc body, from
   the rest of the line after the stop word: whether it is empty, and
   whether it holds a [)]. *)
let body_end_after_stop ~(in_cmd_subst : bool) ~(rest_empty : bool)
    ~(rest_holds_paren : bool) : body_end option =
  if rest_empty then Some Stop_line
  else if in_cmd_subst && rest_holds_paren then Some Stop_paren_line
  else None

(* Whether [line] ends a heredoc body with the stop word [stop]. *)
let line_ends_body ~(stop : string) ~(in_cmd_subst : bool) (line : string) :
    body_end option =
  if String.starts_with ~prefix:stop line then
    body_end_after_stop ~in_cmd_subst
      ~rest_empty:(Int.equal (String.length line) (String.length stop))
      ~rest_holds_paren:(String.contains_from line (String.length stop) ')')
  else None

(* Lenient: a line of an unquoted heredoc body which ends the body: how it
   ends it, the offset of the first byte of its stop word and the offset
   after it, and whether the line ends with an escaped newline, which joins
   it with the next one. *)
type stop_line = {
  body_end : body_end;
  stop_start : pos;
  stop_end : pos;
  joined : bool;
  (* the offset after the newline which ends the line, or the end of the
     program *)
  line_end : pos;
}

(* Lenient: the line of an unquoted heredoc body which starts at [start],
   if it ends the body with the stop word [stop], compared in place as bash
   reads it: joined with the lines after its escaped newlines, without the
   bytes that [rune] drops and, with [tabs], without its leading tabs. *)
let stop_line (src : Bash_source.t) ~(stop : string) ~(tabs : bool)
    ~(in_cmd_subst : bool) (start : pos) : stop_line option =
  let text = src.text in
  let limit = Bash_source.program_end src in
  let rune (c : Bash_source.cursor) : int option =
    Bash_source.next_rune ~reading:Heredoc_lines src ~limit c
  in
  let rec skip_tabs (c : Bash_source.cursor) : Bash_source.cursor =
    match rune c with
    | Some i when tabs && Char.equal text.[i] '\t' ->
        skip_tabs (Bash_source.after_rune src i)
    | _ -> c
  in
  (* the cursor after the stop word, read from [c] *)
  let rec after_stop (c : Bash_source.cursor) (k : int) :
      Bash_source.cursor option =
    if Int.equal k (String.length stop) then Some c
    else
      match rune c with
      | Some i when Char.equal text.[i] stop.[k] ->
          after_stop (Bash_source.after_rune src i) (k + 1)
      | _ -> None
  in
  (* whether a [)] is in the rest of the line from [c] *)
  let rec holds_paren (c : Bash_source.cursor) : bool =
    match rune c with
    | Some i when Char.equal text.[i] '\n' -> false
    | Some i ->
        Char.equal text.[i] ')' || holds_paren (Bash_source.after_rune src i)
    | None -> false
  in
  let first = skip_tabs { at = start; after_backslash = false } in
  let stop_start = Option.value (rune first) ~default:limit in
  match after_stop first 0 with
  | None -> None
  | Some rest -> (
      let stop_end =
        if Int.equal (String.length stop) 0 then stop_start else rest.at
      in
      match
        body_end_after_stop ~in_cmd_subst
          ~rest_empty:
            (match rune rest with
            | None -> true
            | Some i -> Char.equal text.[i] '\n')
          ~rest_holds_paren:(holds_paren rest)
      with
      | None -> None
      | Some body_end ->
          let joined =
            match Bash_source.find_program_byte src start '\n' with
            | Some nl ->
                Option.is_some
                  (Bash_source.escaping_backslash ~reading:Heredoc_lines src nl)
            | None -> false
          in
          (* the newline which no backslash escapes *)
          let rec line_end (off : int) : pos =
            match Bash_source.find_program_byte src off '\n' with
            | Some nl
              when Option.is_some
                     (Bash_source.escaping_backslash ~reading:Heredoc_lines src
                        nl) ->
                line_end (nl + 1)
            | Some nl -> nl + 1
            | None -> limit
          in
          Some
            {
              body_end;
              stop_start;
              stop_end;
              joined;
              line_end = line_end stop_end;
            })

(* Lenient: the heredoc whose body is being read. *)
type hdoc_context = {
  (* the offset of the line which ends the body, or the end of the
     input: the constructs of the body end before it *)
  limit : int;
  (* the offset after the line which ends the body, from which the lexer
     reads no rune of the body, or the end of the content of the enclosing
     body, or of the input *)
  read_end : int;
  (* whether the heredoc is in a command substitution, where bash also
     ends its body at a line which starts with the stop word and holds a
     [)] (see [line_ends_body]) *)
  in_cmd_subst : bool;
  (* the offset after the stop word of such a line, from which the lexer
     reads the rest of the line *)
  stop_line_rest : int option;
  (* whether the body ends at [limit], as its delimiter holds an
     expansion, which the lexer does not compare with the lines of the
     body *)
  raw_stop : bool;
}

(* The context outside every heredoc body. *)
let no_hdoc (src : Bash_source.t) : hdoc_context =
  {
    limit = Bash_source.program_end src;
    read_end = Bash_source.program_end src;
    in_cmd_subst = false;
    stop_line_rest = None;
    raw_stop = false;
  }

type error =
  | Parse_error of { pos : pos; text : string; incomplete : bool }
  | Lang_error of { pos : pos; feature : string; langs : lang_variant list }

(* The offset of an error. *)
let error_pos (err : error) : pos =
  match err with
  | Parse_error { pos; _ }
  | Lang_error { pos; _ } ->
      pos

(* Lenient: a statement which failed to parse and which the recovery
   skipped: its error, and the offsets of the first byte of the statement
   and after its last byte. *)
type skipped = { error : error; start : pos; end_ : pos }

(* Lenient: how an attempt failed: its first reading, or both. *)
type attempt_failure = First_failed of error | Both_failed of error

(* Lenient: the results which the parse records to read nothing twice. *)
type memo = {
  (* the attempts which failed, with their error, so that a second reading
     at the same point does not run the attempt again *)
  failed_attempts : attempt_failure Attempt_table.t;
  (* the offset of the closing byte of each group that
     [Bash_lenient.matching_close] read from its start, or [None] if the
     group does not close, which is also recorded at the offsets at the
     start of a word and outside a case where the same scan continues *)
  group_ends : int option Group_table.t;
  (* the offset of the line which ends a heredoc body whose lines from a
     line are read (see [Bash_lenient.heredoc_body_end]) *)
  body_ends : (int * stop_line option) Body_line_table.t;
  (* the offset after the token which closes each group that
     [Bash_parser.resync] skipped, from the offset of the token which
     opens it, so that a later recovery jumps past it *)
  group_skips : int Skip_table.t;
}

type save_state = { quote : quote_state; buried_hdocs : int; word_cont : bool }

type t = {
  src : Bash_source.t;
  strictness : strictness;
  input_kind : input_kind;
  hooks : hooks;
  (* Index in [src.segments] of the segment containing [bsp]. *)
  mutable seg : int;
  (* Offset in [src.text] of the byte after [r]. *)
  mutable bsp : int;
  (* Next code point; [rune_eof] past the end, or [esc_newl]. *)
  mutable r : int;
  (* Width in bytes of [r]. For [esc_newl], the width of the newline
     after the backslash: 1, or 2 for a carriage return and a newline. *)
  mutable w : int;
  (* Whether [tok] has whitespace on its left. *)
  mutable spaced : bool;
  mutable tok : Bash_token.token;
  (* Current value, valid if [tok] is a literal. *)
  mutable val_ : string;
  (* Start of the run of escaped newlines (or removed segment gaps) last
     read, and the offset right after it; see [lit_end]. *)
  mutable esc_newl_pos : pos;
  mutable esc_newl_end : pos;
  (* The offset of the first of the backslashes right before [r] which
     [rune] removed for backquotes, or of [r] when there are none: a token
     which is not a literal ends there (see [token_end]). *)
  mutable bquote_start : pos;
  (* Position of [tok]. *)
  mutable pos : pos;
  (* Offset right after [tok], excluding trailing escaped newlines. *)
  mutable tok_end : pos;
  mutable quote : quote_state;
  (* Position of '=' in [val_] when [tok] is a literal. *)
  mutable eql_offs : int;
  mutable recovered_errors : int;
  recover_errors_max : int;
  mutable forbid_nested : bool;
  mutable buried_hdocs : int;
  (* Pending heredoc redirects, the last one first, and their number.
     Upstream's [heredocs[:n]] is the last [heredocs_count - n] elements
     dropped. *)
  mutable heredocs : redirect list;
  mutable heredocs_count : int;
  (* Stack of end words for open heredocs, innermost first; [None] once
     the closing word was found. *)
  mutable hdoc_stops : string option list;
  (* The token of the last closing heredoc word. Unlike the other
     positions of the state it is a token, since it is only stored in
     the tree. *)
  mutable hdoc_close_pos : tok option;
  (* Lenient: the end of the literal of the current token when the lexer
     read past it, the line which ends a heredoc body: the offset of the
     first rune of the line, after the leading tabs of [<<-] which the value
     of the body holds (see [lit_value_end]); [next] and [new_lit] unset
     it *)
  mutable body_lit_end : pos option;
  (* Lenient: whether the statements being read are those of a command or a
     process substitution, which bash reads with [parse_comsub], also in
     the subshells in them, and not those of backquotes: there a heredoc
     body also ends at a line of its stop word and a [)] *)
  mutable in_comsub : bool;
  mutable open_nodes : int;
  mutable open_bquotes : int;
  mutable open_bquote_dbls : int;
  mutable last_bquote_esc : int;
  (* Lenient: whether the last rune is a backslash which is the value of
     [\\] in backquotes. *)
  mutable reduced_backslash : bool;
  mutable rx_open_parens : int;
  (* Lenient: the offset of the [)] which closes the innermost parenthesis
     open in a regular expression, found from a blank after an expansion
     (see [Bash_lexer.rx_paren_closes]) *)
  mutable rx_paren_close : pos option;
  mutable word_cont : bool;
  (* zshSubDepth: the unclosed '[' within the current subscript read in
     the state [ZshSubscript]; Lenient: the unclosed '(' in the word read
     in the state [ArithmWord] or [ArithmWordFor]. *)
  mutable zsh_sub_depth : int;
  (* Lenient: the errors from which the parse recovered, the last one
     first. *)
  mutable errors : error list;
  (* Lenient: the length of [errors] *)
  mutable error_count : int;
  (* Lenient: the statements which the recovery skipped, the last one
     first. *)
  mutable skipped : skipped list;
  (* Lenient: the number of attempts in progress (see
     [Bash_lenient.attempt]), during which no error is recovered, so that
     the input is read in another way instead. *)
  mutable attempts : int;
  (* Lenient: the results which the parse records to read nothing twice,
     which [restore] does not change, as the field is immutable. *)
  memo : memo;
  (* Lenient: the heredoc whose body is being read. *)
  mutable hdoc : hdoc_context;
  (* Lenient: whether [<(] and [>(] are process substitutions in the word
     of the parameter expansion being read, as bash reads them in a
     pattern and, outside double quotes, in any word of [${ }]. *)
  mutable param_exp_processes : bool;
  (* Bytes of the literal being read, if any. *)
  mutable lit_bs : Buffer.t option;
}

(* Functions of parser.go called from the lexer or the arithmetic parser. *)
and hooks = {
  do_heredocs : t -> unit;
  get_word : t -> word option;
  either_index : t -> arithm_expr;
}

(* NewParser and reset *)
let make ~(strictness : strictness) ~(input_kind : input_kind)
    ~(recover_errors_max : int) (hooks : hooks) (src : Bash_source.t) : t =
  let first = src.segments.(0) in
  {
    src;
    strictness;
    input_kind;
    hooks;
    seg = 0;
    bsp = first.start;
    r = 0;
    w = 0;
    spaced = false;
    tok = IllegalTok;
    val_ = "";
    esc_newl_pos = invalid_pos;
    esc_newl_end = invalid_pos;
    bquote_start = 0;
    pos = invalid_pos;
    tok_end = invalid_pos;
    quote = NoState;
    eql_offs = 0;
    recovered_errors = 0;
    recover_errors_max;
    forbid_nested = false;
    buried_hdocs = 0;
    heredocs = [];
    heredocs_count = 0;
    hdoc_stops = [];
    hdoc_close_pos = None;
    body_lit_end = None;
    in_comsub = false;
    open_nodes = 0;
    open_bquotes = 0;
    open_bquote_dbls = 0;
    last_bquote_esc = 0;
    reduced_backslash = false;
    rx_open_parens = 0;
    rx_paren_close = None;
    word_cont = false;
    zsh_sub_depth = 0;
    errors = [];
    error_count = 0;
    skipped = [];
    attempts = 0;
    memo =
      {
        failed_attempts = Attempt_table.create 16;
        group_ends = Group_table.create 16;
        body_ends = Body_line_table.create 16;
        group_skips = Skip_table.create 16;
      };
    hdoc = no_hdoc src;
    param_exp_processes = false;
    lit_bs = None;
  }

(* maxNesting *)
let max_nesting : int = 10_000

(* The token covering the source bytes from [start] to [end_]. *)
let tok (st : t) ~(start : pos) ~(end_ : pos) : tok =
  Bash_source.tok st.src ~start ~end_

(* The token of [st.tok]. Upstream does not move [pos] for [EOF] and
   [Newl], so their token is the one before them; before the first token
   it is a fake token. *)
let cur_tok (st : t) : tok =
  if pos_is_valid st.pos then tok st ~start:st.pos ~end_:st.tok_end
  else Tok.unsafe_fake_tok ""

(* recoveredPos: a token missing from the input, located at the start of
   the current token when there is one, without its text: at the end of
   the input, the current token spans from [pos] to the end. *)
let recovered_tok (st : t) : tok =
  if pos_is_valid st.pos then
    Tok.fake_tok (tok st ~start:st.pos ~end_:st.pos) ""
  else Tok.unsafe_fake_tok ""

(* nextPos: the position of the next rune, [r]. *)
let next_pos (st : t) : pos = st.bsp - st.w

(* The offset of the first byte of the current rune: of the run of escaped
   newlines which it is, or [next_pos]. *)
let rune_start (st : t) : pos =
  if Int.equal st.r esc_newl then st.esc_newl_pos else next_pos st

(* Lenient: whether the parser accepts more than upstream. *)
let lenient (st : t) : bool =
  match st.strictness with
  | Lenient -> true
  | Upstream -> false

let rune_is (st : t) (c : char) : bool = Int.equal st.r (Char.code c)

let tok_is (st : t) (tok : Bash_token.token) : bool =
  Bash_token.equal_token st.tok tok

let lit_word_is (st : t) (value : string) : bool =
  tok_is st LitWord && String.equal st.val_ value

(* Whether the lexer reads a heredoc body. *)
let in_hdoc_body (st : t) : bool =
  match st.quote with
  | HdocBody
  | HdocBodyTabs ->
      true
  | _ -> false

(* litEnd: the end of a literal starting at [pos] and followed by [r].
   Escaped newlines between them belong to neither. *)
let lit_end (st : t) (pos : pos) : pos =
  let end_ = next_pos st in
  if Int.equal st.esc_newl_end end_ || Int.equal st.r esc_newl then
    if pos_after pos st.esc_newl_pos then pos else st.esc_newl_pos
  else end_

(* The end of a token starting at [start] whose last byte is before
   [off]: before the bytes that [rune] drops and, with [escaped_newlines],
   removes before [off] (see [Bash_source.rune_end_before]), without
   crossing [start]. *)
let end_before ?(escaped_newlines : bool = true) (st : t) ~(start : pos)
    (off : pos) : pos =
  Int.max start (Bash_source.rune_end_before ~escaped_newlines st.src off)

(* The end of a literal token starting at [pos]: [lit_end], before the
   bytes that [rune] drops, so that the token covers the bytes of its
   value. *)
let lit_token_end (st : t) (pos : pos) : pos =
  end_before ~escaped_newlines:false st ~start:pos (lit_end st pos)

(* The end of a token which is not a literal, starting at [pos]: as
   [lit_token_end], and also before the backslashes removed for backquotes
   ([bquote_start]), so that [$(] before [\`] in backquotes covers [$(]. *)
let token_end (st : t) (pos : pos) : pos =
  let end_ = lit_end st pos in
  if Int.equal end_ (next_pos st) then
    end_before ~escaped_newlines:false st ~start:pos st.bquote_start
  else lit_token_end st pos

(* The end of a literal starting at [pos]: upstream's [ValueEnd], which
   [lit_end] follows and which includes a carriage return that [rune] drops
   and the line which ends a heredoc body, as the oracle compares; with
   Lenient, [body_lit_end] for the literal of a heredoc body, else
   [lit_token_end], so that the literal covers the bytes of its value. *)
let lit_value_end (st : t) (pos : pos) : pos =
  if lenient st then
    match st.body_lit_end with
    | Some end_ -> end_
    | None -> lit_token_end st pos
  else lit_end st pos

(* The offset of the first rune that [rune] reads at or after [off], where
   the rune before [off] is not a backslash, or the end of the program. *)
let rune_or_end (st : t) (off : int) : int =
  let end_ = Bash_source.program_end st.src in
  Option.value ~default:end_ (Bash_source.rune_from st.src ~limit:end_ off)

(* The operator of an assignment: [=], or [+=], which appends. *)
type assignment_operator = Assign | Append

(* The operator of an assignment which the runes from [off] are, where the
   rune before [off] is not a backslash. *)
let assignment_operator_at (st : t) (off : int) : assignment_operator option =
  let src = st.src in
  let rune (off : int) : int option =
    Bash_source.rune_from src ~limit:(Bash_source.program_end src) off
  in
  match rune off with
  | Some i when Char.equal src.text.[i] '=' -> Some Assign
  | Some i
    when Char.equal src.text.[i] '+'
         && Bash_source.byte_is src (rune (i + 1)) '=' ->
      Some Append
  | _ -> None

(* Whether the bytes [bytes] follow the current token, each after blanks
   and escaped newlines. *)
let bytes_follow (st : t) (bytes : char list) : bool =
  let src = st.src in
  let rec from (off : int) (bytes : char list) : bool =
    match bytes with
    | [] -> true
    | c :: rest -> (
        match Bash_source.skip_blanks_forward src off with
        | Some i -> Char.equal src.text.[i] c && from (i + 1) rest
        | None -> false)
  in
  from st.tok_end bytes

(* The byte after the current token and the blanks and escaped newlines
   after it. *)
let byte_after_blanks (st : t) : char option =
  Option.map
    (fun (i : int) -> st.src.text.[i])
    (Bash_source.skip_blanks_forward st.src st.tok_end)

(* A naked assignment: an argument of a declaration without [=]. *)
let naked_assign ~(name : lit option) ~(index : arithm_expr option)
    ~(value : word option) : assign =
  {
    append = false;
    naked = true;
    eq_pos = None;
    name;
    index;
    value;
    array = None;
  }

(* [f ()] with [in_comsub] set to [in_comsub], restored after it. *)
let with_comsub (st : t) (in_comsub : bool) (f : unit -> 'a) : 'a =
  let old = st.in_comsub in
  st.in_comsub <- in_comsub;
  let x = f () in
  st.in_comsub <- old;
  x

(* lit *)
let lit (st : t) (pos : pos) (value : string) : lit =
  (value, tok st ~start:pos ~end_:(lit_value_end st pos))

(* wordOne *)
let word_one (part : word_part) : word = { parts = [ part ] }

(* Pattern: whether the input is an opengrep pattern. *)
let is_pattern (st : t) : bool =
  match st.input_kind with
  | Pattern -> true
  | Program -> false

(* The first error, which [err_pass] raises; only the entry point of
   [Bash_parser] handles it. *)
exception Parse_failure of error

(* The error of a nesting deeper than [max_nesting]. It is not a
   [Parse_failure], so that no attempt reads the input in another way and
   no recovery skips it: every enclosing construct would reach the limit
   too, and the parse ends at once. *)
exception Nesting_failure of error

(* Go's [strconv.CanBackquote]: valid UTF-8 without a backquote, a
   control character other than tab, or a byte order mark. In valid UTF-8,
   the bytes below 0x80 are the ASCII characters, and the bytes of the
   byte order mark are its encoding. *)
let can_backquote (s : string) : bool =
  let rec has_bom (i : int) : bool =
    match String.index_from_opt s i '\xef' with
    | Some j ->
        j + 2 < String.length s
        && Char.equal s.[j + 1] '\xbb'
        && Char.equal s.[j + 2] '\xbf'
        || has_bom (j + 1)
    | None -> false
  in
  String.is_valid_utf_8 s
  && String.for_all
       (fun (c : char) ->
         Char.code c >= 0x80
         || (Char.equal c '\t' || Char.code c >= 0x20)
            && (not (Char.equal c '`'))
            && not (Char.equal c '\x7f'))
       s
  && not (has_bom 0)

(* Go's [unicode.IsPrint], above ASCII: the letters, marks, numbers,
   punctuation and symbols, whose general category Uucp gives. Go's tables
   follow the version of Unicode of the Go release, which may differ from
   Uucp's for the code points assigned since. *)
let go_is_print (c : int) : bool =
  Uchar.is_valid c
  &&
  match Uucp.Gc.general_category (Uchar.of_int c) with
  | `Lu
  | `Ll
  | `Lt
  | `Lm
  | `Lo
  | `Mn
  | `Mc
  | `Me
  | `Nd
  | `Nl
  | `No
  | `Pc
  | `Pd
  | `Ps
  | `Pe
  | `Pi
  | `Pf
  | `Po
  | `Sm
  | `Sc
  | `Sk
  | `So ->
      true
  | _ -> false

(* Go's [strconv.Quote]: the code points which are not printable are
   escaped, as [\uXXXX] or [\UXXXXXXXX], and each invalid byte as [\xNN]. *)
let go_quote (s : string) : string =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  let rec from (i : int) : unit =
    if i < String.length s then
      let d = String.get_utf_8_uchar s i in
      let len = Uchar.utf_decode_length d in
      let c = Uchar.to_int (Uchar.utf_decode_uchar d) in
      if not (Uchar.utf_decode_is_valid d) then (
        (* as Go, an invalid byte is one rune *)
        Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code s.[i]));
        from (i + 1))
      else (
        (if c > 0x7f then
           if go_is_print c then Buffer.add_substring buf s i len
           else if c < 0x10000 then
             Buffer.add_string buf (Printf.sprintf "\\u%04x" c)
           else Buffer.add_string buf (Printf.sprintf "\\U%08x" c)
         else
           match s.[i] with
           | '"' -> Buffer.add_string buf "\\\""
           | '\\' -> Buffer.add_string buf "\\\\"
           | '\x07' -> Buffer.add_string buf "\\a"
           | '\b' -> Buffer.add_string buf "\\b"
           | '\x0c' -> Buffer.add_string buf "\\f"
           | '\n' -> Buffer.add_string buf "\\n"
           | '\r' -> Buffer.add_string buf "\\r"
           | '\t' -> Buffer.add_string buf "\\t"
           | '\x0b' -> Buffer.add_string buf "\\v"
           | ch when Char.code ch < 0x20 || Char.equal ch '\x7f' ->
               Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code ch))
           | ch -> Buffer.add_char buf ch);
        from (i + len))
  in
  from 0;
  Buffer.add_char buf '"';
  Buffer.contents buf

(* The text of an argument which upstream formats with [%#q] in an error
   message. *)
let quoted (s : string) : string =
  if can_backquote s then "`" ^ s ^ "`" else go_quote s

let quoted_token (t : Bash_token.token) : string =
  if Bash_token.is_real_token t then quoted (Bash_token.to_string t)
  else Bash_token.to_string t

(* errPass. Upstream records the first error, moves to the end of the
   input and keeps building nodes, which it discards; here the first error
   ends the parse. *)
let err_pass (_ : t) (err : error) : 'a = raise (Parse_failure err)

(* Incomplete *)
let incomplete (st : t) : bool =
  st.open_nodes > 0
  ||
  match st.lit_bs with
  | Some bytes -> Buffer.length bytes > 0
  | None -> false

(* posErr *)
(* The error [text] at [pos]. *)
let parse_error (st : t) (pos : pos) (text : string) : error =
  Parse_error
    {
      pos;
      text;
      incomplete =
        tok_is st EOF && incomplete st
        (* Lenient: a reading inside a heredoc body, whose fallbacks end at
           [hdoc.limit], does not leave the constructs around the body
           open at the end of the input *)
        && st.hdoc.limit >= Bash_source.program_end st.src;
    }

let pos_err (st : t) (pos : pos) (text : string) : 'a =
  err_pass st (parse_error st pos text)

(* curErr *)
let cur_err (st : t) (text : string) : 'a = pos_err st st.pos text

(* [checkLang] for a construct whose set of variants [langs] lacks bash:
   it always fails, so the code which follows it upstream is omitted. *)
let reject_lang (st : t) (pos : pos) (langs : lang_variant list)
    (feature : string) : 'a =
  err_pass st (Lang_error { pos; feature; langs })

(* Lenient: a copy of the lexer and parser state, to read the input again
   from the same point after a failed attempt (see [Bash_lenient.attempt]).
   The literal being read is copied, since its buffer is mutable. *)
type snapshot = { state : t; lit : string option }

let snapshot (st : t) : snapshot =
  {
    state = { st with seg = st.seg };
    lit = Option.map Buffer.contents st.lit_bs;
  }

(* [attempts] and [memo] are not restored: the count of the attempts in
   progress belongs to the caller of [restore], and what [memo] records holds
   for any later reading. *)
let restore (st : t) ({ state = snapshot; lit } : snapshot) : unit =
  st.seg <- snapshot.seg;
  st.bsp <- snapshot.bsp;
  st.r <- snapshot.r;
  st.w <- snapshot.w;
  st.spaced <- snapshot.spaced;
  st.tok <- snapshot.tok;
  st.val_ <- snapshot.val_;
  st.esc_newl_pos <- snapshot.esc_newl_pos;
  st.esc_newl_end <- snapshot.esc_newl_end;
  st.bquote_start <- snapshot.bquote_start;
  st.pos <- snapshot.pos;
  st.tok_end <- snapshot.tok_end;
  st.quote <- snapshot.quote;
  st.eql_offs <- snapshot.eql_offs;
  st.recovered_errors <- snapshot.recovered_errors;
  st.forbid_nested <- snapshot.forbid_nested;
  st.buried_hdocs <- snapshot.buried_hdocs;
  st.heredocs <- snapshot.heredocs;
  st.heredocs_count <- snapshot.heredocs_count;
  st.hdoc_stops <- snapshot.hdoc_stops;
  st.hdoc_close_pos <- snapshot.hdoc_close_pos;
  st.body_lit_end <- snapshot.body_lit_end;
  st.in_comsub <- snapshot.in_comsub;
  st.open_nodes <- snapshot.open_nodes;
  st.open_bquotes <- snapshot.open_bquotes;
  st.open_bquote_dbls <- snapshot.open_bquote_dbls;
  st.last_bquote_esc <- snapshot.last_bquote_esc;
  st.reduced_backslash <- snapshot.reduced_backslash;
  st.rx_open_parens <- snapshot.rx_open_parens;
  st.rx_paren_close <- snapshot.rx_paren_close;
  st.word_cont <- snapshot.word_cont;
  st.zsh_sub_depth <- snapshot.zsh_sub_depth;
  st.errors <- snapshot.errors;
  st.error_count <- snapshot.error_count;
  st.skipped <- snapshot.skipped;
  st.hdoc <- snapshot.hdoc;
  st.param_exp_processes <- snapshot.param_exp_processes;
  st.lit_bs <-
    Option.map
      (fun (bytes : string) ->
        let buf = Buffer.create (String.length bytes + 16) in
        Buffer.add_string buf bytes;
        buf)
      lit

(* Lenient: [f ()], or when it fails, [fallback err] with the state
   restored as it was before [f] ran. *)
let try_or_restore (st : t) (f : unit -> 'a) (fallback : error -> 'a) : 'a =
  let snap = snapshot st in
  match f () with
  | x -> x
  | exception Parse_failure err ->
      restore st snap;
      fallback err

(* Lenient: [f ()] as a reading in which the recovery from errors does not
   run (see [recover_error]). *)
let without_recovery (st : t) (f : unit -> 'a) : 'a =
  st.attempts <- st.attempts + 1;
  Fun.protect ~finally:(fun () -> st.attempts <- st.attempts - 1) f

(* enterNode *)
let enter_node (st : t) : unit =
  st.open_nodes <- st.open_nodes + 1;
  if st.open_nodes > max_nesting then
    raise
      (Nesting_failure
         (parse_error st st.pos
            (Printf.sprintf "nesting is deeper than %d levels" max_nesting)))

(* leaveNode *)
let leave_node (st : t) : unit = st.open_nodes <- st.open_nodes - 1

(* Lenient: whether the parse recovers from errors here: outside the
   attempts, which read the input in another way instead. *)
let recovering (st : t) : bool = Int.equal st.attempts 0

(* recoverError *)
let recover_error (st : t) : bool =
  if st.recovered_errors < st.recover_errors_max && recovering st then (
    st.recovered_errors <- st.recovered_errors + 1;
    true)
  else false

(* Lenient: records the error [err] from which the parse recovered *)
let record_error (st : t) (err : error) : unit =
  st.errors <- err :: st.errors;
  st.error_count <- st.error_count + 1

(* [if p.recoverError() { recovered } else { fail }]: [fail ()] raises the
   error of the missing token, as upstream reports it without the
   recovery, at the token which opens the construct when the closing one
   is missing. Lenient: when the parse recovers, this error is recorded,
   and [recovered ()] is the result. *)
let recover (st : t) (recovered : unit -> 'a) (fail : unit -> 'a) : 'a =
  if recover_error st then (
    match fail () with
    | (_ : 'a) -> recovered ()
    | exception Parse_failure err ->
        record_error st err;
        recovered ())
  else fail ()

(* preNested *)
let pre_nested (st : t) (quote : quote_state) : save_state =
  let saved =
    {
      quote = st.quote;
      buried_hdocs = st.buried_hdocs;
      word_cont = st.word_cont;
    }
  in
  st.buried_hdocs <- st.heredocs_count;
  st.quote <- quote;
  st.word_cont <- false;
  saved

(* [p.heredocs = append(p.heredocs, r)] *)
let push_heredoc (st : t) (r : redirect) : unit =
  st.heredocs <- r :: st.heredocs;
  st.heredocs_count <- st.heredocs_count + 1

(* [p.heredocs[p.buriedHdocs:]], in source order, which it removes from
   [heredocs] as [p.heredocs = p.heredocs[:p.buriedHdocs]] does. *)
let take_unburied_heredocs (st : t) : redirect list =
  let unburied = st.heredocs_count - st.buried_hdocs in
  let rec split (n : int) (rev_taken : redirect list) (rest : redirect list) :
      redirect list =
    match rest with
    | r :: rest when n > 0 -> split (n - 1) (r :: rev_taken) rest
    | _ ->
        st.heredocs <- rest;
        rev_taken
  in
  let taken = split unburied [] st.heredocs in
  st.heredocs_count <- st.buried_hdocs;
  taken

(* postNested *)
let post_nested (st : t) (saved : save_state) : unit =
  st.quote <- saved.quote;
  st.buried_hdocs <- saved.buried_hdocs;
  st.word_cont <- saved.word_cont

(* backquoteEnd *)
let backquote_end (st : t) : bool = st.last_bquote_esc < st.open_bquotes

(* peekRedir *)
let peek_redir (st : t) : bool =
  match st.tok with
  | LitRedir
  | RdrOut
  | AppOut
  | RdrIn
  | RdrInOut
  | DplIn
  | DplOut
  | RdrClob
  | AppClob
  | Hdoc
  | DashHdoc
  | WordHdoc
  | RdrAll
  | RdrAllClob
  | AppAll
  | AppAllClob ->
      true
  | _ -> false

(* The character of an ASCII rune, and '\x80' (upstream's [utf8.RuneSelf],
   which no pattern of the lexer matches and no class of [Char.Ascii]
   contains) for any other rune, byte or sentinel. *)
let ascii (r : int) : char =
  if r >= 0 && r < rune_self then Char.chr r else Char.chr rune_self

(* asciiLetter and asciiDigit, of lexer.go. The argument is a code point,
   a byte, or a sentinel. *)
let ascii_letter (r : int) : bool = Char.Ascii.is_letter (ascii r)
let ascii_digit (r : int) : bool = Char.Ascii.is_digit (ascii r)

(* ValidName: whether [value] is a valid name as per the POSIX spec. *)
let valid_name (value : string) : bool =
  (not (String.equal value ""))
  && String.for_all
       (fun (c : char) -> Char.Ascii.is_alphanum c || Char.equal c '_')
       value
  && not (Char.Ascii.is_digit value.[0])

(* numberLiteral *)
let number_literal (value : string) : bool =
  (not (String.equal value "")) && String.for_all Char.Ascii.is_digit value

(* The offsets of the first byte of a token and after its last byte, for a
   token with a location; a fake token is at the location of the token it
   is next to, and covers its own content. *)
let tok_span (t : tok) : (int * int) option =
  match Tok.loc_of_tok t with
  | Ok loc ->
      Some
        (loc.pos.bytepos, loc.pos.bytepos + String.length (Tok.content_of_tok t))
  | Error _ -> None

(* The byte offset of a token stored in the tree, for an error message. A
   recovered token without a location is at [recovered_pos]. *)
let tok_offset (t : tok) : pos =
  match tok_span t with
  | Some (start, _) -> start
  | None -> recovered_pos

(* The offset right after a token stored in the tree. *)
let tok_end_offset (t : tok) : pos =
  match tok_span t with
  | Some (_, end_) -> end_
  | None -> recovered_pos + String.length (Tok.content_of_tok t)
