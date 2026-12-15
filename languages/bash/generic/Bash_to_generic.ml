(*
   Convert the shell syntax tree (AST_bash, a port of mvdan/sh) to the
   generic AST.

   A shell program is a list of statements. A statement carries a command
   and the redirections, negation ('!') and background ('&') that apply to
   it. Pipelines and '&&'/'||' lists are binary commands whose operands are
   statements. A '!sh_X!' below is a call of a hidden function (see
   AST_generic_helpers.shell_construct); a flag is an optional keyword
   argument whose value is true, which a pattern without it ignores.

   Specification:

   statement with redirections  OtherStmtWithStmt (OSWS_Redirection,
                                [E !sh_redirect!(op=word, ...)], command),
                                op the descriptor and operator, as '2>';
                                a pattern without redirections matches
                                the command, whose range excludes them
   here-document '3<<EOF'       the argument 3<<=body: the delimiter only
                                ends the body; '<<-' removes the leading
                                tabs of the body; a pattern that ends
                                after the operator leaves the body free.
                                The here-document that a POSIX shell
                                reads as its script, as 'bash -eo
                                pipefail <<EOF', also through wrappers,
                                is the parsed script, OSWS_Shell_program
                                with the variables it does not inherit
                                (script_heredoc), when it parses
   redirections alone           !sh_redirect!(...), an expression: there is
                                no command to wrap
   negation '! c'               Not (c), outside the redirections of c
   background 'c &'             Background (c), outside the redirections;
                                zsh's '&|' and '&!' have the flag disown
   pipe 'a | b', 'a |& b'       Pipe (a, b), with the flag '|&', which the
                                IL lowers as a chain of standard inputs
                                (AST_to_IL.pipeline): the standard input
                                of a command is one of its arguments,
                                also for a command that does not read
                                it, except a builtin that ignores it, so
                                a sink command in a stage or in a 'while
                                read' body is reached by the taint of
                                its standard input, which a function
                                that a stage calls passes on to the
                                commands of its body; the last stage
                                runs in a subshell, as without 'shopt -s
                                lastpipe'; 'a | b | c'
                                is Pipe (Pipe (a, b), c): a pattern
                                pipeline matches the stages that start a
                                pipeline, 'curl ... | sh' does not match
                                'cat f | curl -K - | sh', whose later
                                stages have no node of their own to be
                                the range of a match
   list 'a && b', 'a || b'      And (a, b), Or (a, b); an operand is the
                                statement, in a StmtExpr when needed
   simple command               !sh_cmd!(word, ..., name=value, ...): the
                                prefix assignments are optional keyword
                                arguments 'name' or 'name+', of value
                                (index, value) for 'a[i]=v'.
                                A command whose first word is a literal
                                'f' is a call of f with the list of the
                                other words, or with the word "$@" alone
                                (AST_generic_helpers.call_of_shell_command),
                                as the IL, the call graph and the project
                                index read it; 'source f' and '. f' import
                                f
   assignment 'a=b', 'a+=b'     Assign (a, b), AssignOp (a, Plus, b);
                                'a[i]=b' assigns ArrayAccess (a, i)
   array '(x [i]=y)'            Container (Array, [x; (i, y)])
   declaration 'declare -r a=b c', also local, export, readonly, typeset,
                                nameref: !sh_cmd!(declare, -r, Assign
                                (a, b), c), the prefix assignments of the
                                command, as 'x=1 declare a', its optional
                                keyword arguments; 'eval' and 'alias' with an
                                argument 'a=(b)' that bash reads as a
                                compound assignment: eval's assignments
                                are Assign, as eval runs them. An
                                argument 'name=value' of 'alias' is
                                OtherExpr ("alias", [name; value]): an
                                alias is not a variable
   let 'let a=1'                !sh_cmd!(let, arithmetic)
   break, continue, return, exit  commands, which AST_to_IL lowers as
                                jumps
   group '{ ... }'              Block with the braces
   subshell '( ... )'           OtherStmtWithStmt (OSWS_Subshell, [], Block);
                                a pattern subshell of one command matches
                                a subshell of one command, possibly
                                redirected, at the root of the command
                                (Generic_vs_generic.m_stmt); a Dockerfile
                                instruction's program is OSWS_Shell_program
   '$( ... )', backquotes       !sh_cmd_subst!(StmtExpr (subshell)), with
                                the flag '`' for backquotes in a program
   '${ ...;}', its REPLY form   !sh_cmd_subst!(statements), with the flag
                                '${', or that of '${' and a bar for the
                                REPLY form: no subshell
   '<(...)', '>(...)', '=(...)' !sh_proc_subst!, !sh_proc_subst_out!,
                                !sh_proc_subst_temp! of a subshell
   if, while                    If, While; 'until c' is While
                                (OtherCond ("until", [c]))
   for, select, c-style for     For (ForEach (x, items)), with PatTuple
                                of the names for zsh's 'for a b in';
                                'for x;' iterates OtherExpr
                                ("positional_parameters", ["$@"]); select
                                iterates OtherExpr ("select", [items]);
                                For (ForClassic)
   case                         Switch with OtherPat ("pattern", [word])
                                cases, words of pattern matching;
                                ';&' ends a body with OS_Fallthrough, ';;&'
                                with OS_CaseResume; in a pattern, '...' in
                                place of case items is CaseEllipsis
   function 'f() {...}'         DefStmt (FuncDef); 'function f' has the
                                attribute 'function': a pattern 'f()'
                                matches both forms. In a program, its one
                                parameter is a ParamPattern of a list,
                                which binds the positional parameters that
                                the body reads ($1 to $9, "$@", "$*"),
                                renumbered by the 'shift' and 'shift N'
                                that precede the reads, or bound to the
                                whole list (positional_parameters_pattern),
                                and its attribute
                                AST_generic_helpers.command_output_attribute
                                makes its result its output; in a pattern,
                                its parameter is ParamEllipsis. A zsh
                                anonymous function is called with the list
                                of its arguments
   '(( ... ))', '[[ ... ]]'     !sh_arithm_cmd!, !sh_test! (Not, And, Or and
                                RegexpMatch are operators, the other tests
                                OtherExpr of their operator); the right
                                operand of '==', '=', '!=' is a word of
                                pattern matching, that of '=~' a regular
                                expression, the others literal words:
                                '[[ -f a* ]]' tests the file 'a*'
   '$(( ... ))'                 !sh_arithm_exp!
   time, coproc                 !sh_time!(c) with the flag '-p',
                                !sh_coproc!(NAME, c); mksh's 'c |&' is
                                !sh_coproc!(c)
   expansion '$x', '${x}'       !sh_expand!(x, operator=word, ...): '$x'
                                and '${x}' are equated; '${!x}' expands
                                DeRef (x); '${!p*}' is !sh_var_names!(p);
                                '${!a[@]}' is !sh_array_keys!(a[@]);
                                '${#x}' expands Length (x)
   word 'a"b"$c'                !sh_concat!(parts); a quoted string is a
                                String, with its quotes; '$"..."' is
                                !sh_translate!; '$'...'' a String of the
                                decoded text; an unquoted literal is a
                                String of its text without the backslashes
                                that quote, 'a\*' the String "a*". A
                                pattern matches a concatenation part by
                                part: '$A/x' does not match '/etc/x',
                                whose '/etc/' is one part
   unquoted pattern 'a*', '~/x' by the context of the word (word_context):
                                in a command word OtherExpr ("glob",
                                [String]), a pattern of filename
                                expansion; in a word of pattern matching
                                OtherExpr ("pattern", [String]); in a
                                regular expression, any unquoted literal,
                                OtherExpr ("regex", [String]); in a
                                literal word the String; an extended glob
                                '@(a|b)' is one such literal. A '~' that
                                starts a word, or follows a ':' in the
                                value of an assignment, makes OtherExpr
                                ("tilde", [Str]); the pattern, regex and
                                tilde words carry their text as a Str,
                                which no expression pattern reaches.
                                A String "a*" and the glob a* match each
                                other: the glob is the word when no file
                                matches it (nullglob off); a
                                pattern word and a regular expression
                                never stand for their text, and a tilde
                                word is always expanded: none is
                                equated to a String
   brace expansion '/{a,b}'     !sh_concat!("/", !sh_brace_exp!(a, b)),
                                '{1..9..2}' !sh_brace_seq!(1, 9, 2): the
                                BraceExp parts of Bash_braces.split_braces,
                                in command words and the values of the
                                assignments of declaration builtins
                                ('declare d={a,b}' is 'declare d=a d=b' in
                                bash 5); '{a}', '{}' and quoted braces are
                                literal. Empty unquoted words, which bash
                                removes, are kept. The IL value of a brace expansion
                                is the list of its elements

   A hidden call has the tokens of its construct that are not tokens of its
   arguments as brackets (see [call_args]). A variant of a construct that
   computes a different value, as '${!p*}', is a call of another hidden
   function; a variant with the same value is a flag.

   Shell variables and opengrep metavariables:

   - In a pattern, '$XXX' is interpreted as an opengrep metavariable,
     at matching time, represented as '$XXX'.
   - In a program, '$XXX' is interpreted as the dereferencing of a
     shell variable, at matching time, represented as 'XXX'.
   - '${XXX}' is always interpreted as the dereferencing of a shell variable
     and should be used in opengrep patterns to disambiguate from the
     metavariable '$XXX'.
*)

open! Common
open AST_bash
module G = AST_generic

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

let fb = Tok.unsafe_fake_bracket

(* The context of the literals of a word, which decides what bash does with
   them. Outside quotes, a backslash quotes the next character.
   - Command_word: the words of a command, of an array and of a 'for', the
     target of a redirection: brace expansion, then filename expansion, of
     which an unquoted pattern is a glob word;
   - Pattern_word: the patterns of a case, of the right operand of '==',
     '=' and '!=' in '[[ ]]' and of '${x#p}', '${x%p}', '${x/p/r}',
     '${x^p}', '${x,p}': an unquoted '*', '?' or '[...]' or an extended
     glob is a character of pattern matching, which makes a pattern word;
   - Regex_word: the right operand of '=~', whose unquoted literals are
     regular expressions;
   - Declaration_value: the value of an assignment argument of a
     declaration builtin, as 'declare d={a,b}': brace expansion, which bash 5
     performs there, and no filename expansion;
   - Literal_word: the value of an assignment, the subject of a case, the
     other operands of '[[ ]]', a here-string and the words of a parameter
     expansion other than its value, as the message of '${x:?m}': '*' is a
     character. The words of the value of an expansion, as 'y' in
     '${x:-y}', are in the context of the expansion;
   - Quoted_word quotes: the literals in double quotes and in a
     here-document body, where a backslash quotes the characters that
     [quotes] holds of: '$', '`', '"', '\\' and newline in double quotes,
     the same but '"' in a body, none in the body of a quoted delimiter. *)
type word_context =
  | Command_word
  | Declaration_value
  | Pattern_word
  | Regex_word
  | Literal_word
  | Quoted_word of (char -> bool)

(* We apply a different mapping whether we're parsing a pattern or target
   program. [tilde_expansion] is where a '~' is expanded: outside
   quotes, also in an assignment value, as after '=' in bash. [src] is the
   source of the program, in which the braces of a word are located. *)
(* Where bash expands a '~': at the start of a word, also after a ':' in the
   value of an assignment, or nowhere, as in quotes *)
type tilde_expansion =
  | Tilde_none
  | Tilde_leading
  | Tilde_assignment
  (* the parts of the value of an assignment after its first *)
  | Tilde_after_colon

(* The variables of a file: those it assigns, those it reads before it
   assigns them, which come from its environment and stay exported, and
   those that the shells it runs inherit, all of them after 'set -a' or
   'set -o allexport', else those that a declaration exports, 'export' or
   'declare -x', wherever it is in the file. A variable that the file does
   not assign also comes from its environment. *)
type variables = {
  assigned : Common.SSet.t;
  from_environment : Common.SSet.t;
  exported : Common.SSet.t;
  allexport : bool;
}

let no_variables : variables =
  {
    assigned = Common.SSet.empty;
    from_environment = Common.SSet.empty;
    exported = Common.SSet.empty;
    allexport = false;
  }

(* The command that runs a here-document as its script: the index of the
   here-document among its redirections, the variables that its prefix
   assignments assign, those that its wrappers ('env A=1', 'sudo A=$x')
   assign, and those that its wrappers remove from the environment (see
   Shell_commands.removed_variables) *)
type script_command = {
  index : int;
  prefix_assigned : string list;
  wrapper_assigned : string list;
  removed : string list option;
}

type env = {
  kind : AST_bash.input_kind;
  context : word_context;
  tilde_expansion : tilde_expansion;
  src : Bash_source.t;
  (* the variables of the file, read only by a file with a here-document
     script *)
  variables : variables Lazy.t;
}

let is_pattern (env : env) : bool =
  match env.kind with
  | Pattern -> true
  | Program -> false

let in_command_word (env : env) : env =
  { env with context = Command_word; tilde_expansion = Tilde_leading }

let in_pattern_word (env : env) : env = { env with context = Pattern_word }
let in_regex_word (env : env) : env = { env with context = Regex_word }
let in_literal_word (env : env) : env = { env with context = Literal_word }

let in_declaration_value (env : env) : env =
  { env with context = Declaration_value }

let in_quotes (quotes : char -> bool) (env : env) : env =
  { env with context = Quoted_word quotes; tilde_expansion = Tilde_none }

(* The characters that a backslash quotes in double quotes, and in the body
   of a here-document whose delimiter is not quoted *)
let quoted_in_double_quotes (c : char) : bool = String.contains "$`\"\\\n" c
let quoted_in_heredoc (c : char) : bool = String.contains "$`\\\n" c

(* A '...' literal is an ellipsis in a pattern and a word in a program. *)
let is_pattern_ellipsis (env : env) (str : string) : bool =
  is_pattern env && String.equal str "..."

(* Whether the text [str] of a pattern has an ellipsis '...', other than
   that of a metavariable ellipsis '$...X' *)
let text_has_ellipsis (str : string) : bool =
  let length = String.length str in
  (* the end of the characters of a metavariable name from [i] *)
  let rec name_end (i : int) : int =
    if
      i < length
      && (Char.Ascii.is_upper str.[i]
         || Char.Ascii.is_digit str.[i]
         || Char.equal str.[i] '_')
    then name_end (i + 1)
    else i
  in
  Seq.exists
    (fun (i : int) ->
      String.equal (String.sub str i 3) "..."
      && not
           (i > 0
           && AST_generic.is_metavar_ellipsis
                (String.sub str (i - 1) (name_end (i + 3) - i + 1))))
    (Seq.init (max 0 (length - 2)) Fun.id)

(* Temporary representation.
   Avoids superfluous early wrapping of expressions in statements and
   vice-versa. *)
type stmt_or_expr = Stmt of G.stmt | Expr of G.expr

let as_stmt (x : stmt_or_expr) : G.stmt =
  match x with
  | Stmt st -> st
  | Expr e -> AST_generic_helpers.expr_to_stmt e

let as_expr (x : stmt_or_expr) : G.expr =
  match x with
  | Stmt st -> G.stmt_to_expr st
  | Expr e -> e

let block (l : stmt_or_expr list) : stmt_or_expr =
  match l with
  | [ x ] -> x
  | several -> Stmt (G.s (G.Block (fb (List_.map as_stmt several))))

(* This returns a Block on purpose e.g. for the body of a 'for' loop, which
   is needed for matching. We can't simplify it into a single expression
   if there's only one statement. *)
let stmt_group ((start, end_) : tok * tok) (l : stmt_or_expr list) :
    stmt_or_expr =
  Stmt (G.s (G.Block (start, List_.map as_stmt l, end_)))

let mk_name (str_wrap : string wrap) : G.name =
  G.Id (str_wrap, G.empty_id_info ())

let id_expr (str_wrap : string wrap) : G.expr = G.N (mk_name str_wrap) |> G.e

let string_expr (str_wrap : string wrap) : G.expr =
  G.L (G.String (fb str_wrap)) |> G.e

let empty_string_expr (tok : tok) : G.expr = string_expr ("", tok)
let true_expr (tok : tok) : G.expr = G.L (G.Bool (true, tok)) |> G.e

let last_of (first : 'a) (rest : 'a list) : 'a =
  match List_.last_opt rest with
  | Some last -> last
  | None -> first

(* Hidden functions representing shell constructs that don't have an
   equivalent in the generic AST. *)
module C = struct
  (* The callee [id] of a call, a fake token located at [tok]: the name is
     not in the source. *)
  let mk (tok : tok) (id : string) : G.expr =
    let id_info = G.empty_id_info ~hidden:true () in
    G.N (G.Id ((id, Tok.fake_tok tok id), id_info)) |> G.e

  let id = AST_generic_helpers.shell_callee_id

  (* For simple commands, e.g.
       $echo "$@"
  *)
  let cmd = id AST_generic_helpers.Command

  (*
     Expand a variable X referenced as $X or ${X} in a program.
     In a pattern, $X is a metavariable that stands for anything
     (no expansion necessary), whereas ${$X} in a pattern is the expansion
     of any variable represented by the metavariable $X.
  *)
  let expand = id AST_generic_helpers.Expand

  (* Concatenate two string fragments e.g.
       foo"$bar"
  *)
  let concat = id AST_generic_helpers.Concat

  (* Concatenate two string fragments within double-quotes e.g.
       "foo $bar"
  *)
  let quoted_concat = id AST_generic_helpers.Quoted_concat

  (* Command substitution: $(...) *)
  let cmd_subst = id AST_generic_helpers.Cmd_subst

  (* Process substitution: <(...) *)
  let proc_subst = id AST_generic_helpers.Proc_subst

  (* Process substitution: >(...) *)
  let proc_subst_out = id AST_generic_helpers.Proc_subst_out

  (* Process substitution of zsh: =(...) *)
  let proc_subst_temp = id AST_generic_helpers.Proc_subst_temp

  (* Redirections of a statement whose command is not a simple command:
       while read -r x; do ...; done < file
  *)
  let redirect = id AST_generic_helpers.Redirect

  (* Arithmetic expansion: $((...)) *)
  let arithm_exp = id AST_generic_helpers.Arithm_exp

  (* Arithmetic command: ((...)) *)
  let arithm_cmd = id AST_generic_helpers.Arithm_cmd

  (* Test command: [[ ... ]] *)
  let test = id AST_generic_helpers.Test

  (* time cmd *)
  let time = id AST_generic_helpers.Time

  (* coproc NAME cmd *)
  let coproc = id AST_generic_helpers.Coproc

  (* Locale-specific translation: $"..." *)
  let translate = id AST_generic_helpers.Translate

  (* The names of the variables that start with a prefix: ${!prefix*} *)
  let var_names = id AST_generic_helpers.Var_names

  (* The keys of an array: ${!a[@]} *)
  let array_keys = id AST_generic_helpers.Array_keys

  (* Brace expansion: {a,b} and {1..9} *)
  let brace_exp = id AST_generic_helpers.Brace_exp
  let brace_seq = id AST_generic_helpers.Brace_seq
end

(* A call of the hidden function [id]. Its brackets are the tokens of the
   construct that are not tokens of its arguments: its two delimiters, as
   '$(' and ')'; its keyword and [unbracketed] end, as for 'time'; or else
   [unbracketed] at its first token, as for a simple command. *)
let call_args ((start, end_) : tok * tok) (id : string) (args : G.argument list)
    : G.expr =
  G.Call (C.mk start id, (start, args, end_)) |> G.e

(* A statement whose generic form has no token for the keyword that ends it,
   'esac' or 'fi', with the range up to that keyword *)
let ending_at (end_tok : tok) (st : G.stmt) : G.stmt =
  st.s_range <-
    AST_generic_helpers.range_of_any_opt (G.Anys [ G.S st; G.Tk end_tok ]);
  st

(* The brackets of a call whose source text is that of its arguments, at
   [tok] *)
let unbracketed (tok : tok) : tok * tok =
  (Tok.fake_tok tok "", Tok.fake_tok tok "")

(* The brackets of a call that starts with the keyword [tok] *)
let keyword_bracketed (tok : tok) : tok * tok = (tok, snd (unbracketed tok))

let call (loc : tok * tok) (id : string) (exprs : G.expr list) : G.expr =
  call_args loc id (List_.map (fun (e : G.expr) -> G.Arg e) exprs)

(* The kind of an OtherExpr, OtherCond or OtherPat, which is not in the
   source: a fake token located at [tok] *)
let kind (name : string) (tok : tok) : G.todo_kind =
  (name, Tok.fake_tok tok name)

(* An optional keyword argument whose key is not in the source, a fake
   token located at [tok] *)
let kwd_arg (tok : tok) (key : string) (value : G.expr) : G.argument =
  G.ArgKwdOptional ((key, Tok.fake_tok tok key), value)

let flag_arg (tok : tok) (key : string) : G.argument =
  kwd_arg tok key (true_expr (Tok.fake_tok tok key))

(* A flag that is the token [tok] of the source, as '|&' *)
let token_flag_arg (tok : tok) : G.argument =
  G.ArgKwdOptional ((Tok.content_of_tok tok, tok), true_expr tok)

(* The statements that run in a subshell, whose assignments do not reach the
   shell that runs it, in a block with the brackets [loc]: '(' and ')' for
   '( ... )', the delimiters of a substitution belonging to its call *)
let subshell ((lbrace, rbrace) : tok * tok) (body : stmt_or_expr list) : G.stmt
    =
  G.OtherStmtWithStmt
    ( G.OSWS_Subshell,
      [],
      G.Block (lbrace, List_.map as_stmt body, rbrace) |> G.s )
  |> G.s

let negate_expr (neg_tok : tok) (e : G.expr) : G.expr =
  G.opcall (G.Not, neg_tok) [ e ]

(* The parser builds an assignment without a name only for a word argument
   of a declaration, as in 'declare "$x"'. *)
let assign_name (x : assign) : lit =
  match x.name with
  | Some name -> name
  | None -> raise Impossible

(* Whether a ':' is followed by a '~' in [str] *)
let colon_tilde (str : string) : bool =
  let rec from (i : int) : bool =
    match String.index_from_opt str i ':' with
    | Some j ->
        (j + 1 < String.length str && Char.equal str.[j + 1] '~') || from (j + 1)
    | None -> false
  in
  from 0

(* The value of an unquoted literal: its text without the backslashes that
   quote the next character *)
let remove_quoting_backslashes (quotes : char -> bool) (str : string) : string =
  match String.index_opt str '\\' with
  | None -> str
  | Some _ ->
      let len = String.length str in
      let buf = Buffer.create len in
      let rec copy (i : int) : unit =
        if i < len then
          if Char.equal str.[i] '\\' && i + 1 < len && quotes str.[i + 1] then (
            (* a quoted newline is a line continuation, removed *)
            if not (Char.equal str.[i + 1] '\n') then
              Buffer.add_char buf str.[i + 1];
            copy (i + 2))
          else (
            Buffer.add_char buf str.[i];
            copy (i + 1))
      in
      copy 0;
      Buffer.contents buf

let unquote_backslashes (str : string) : string =
  remove_quoting_backslashes (fun (_ : char) -> true) str

(* Whether an unquoted literal has a character of filename expansion that is
   not escaped: '*', '?', or a '[' that a ']' closes. *)
let has_glob (str : string) : bool =
  let len = String.length str in
  let rec scan (i : int) (bracket : bool) : bool =
    if i >= len then false
    else
      match str.[i] with
      | '\\' -> scan (i + 2) bracket
      | '*'
      | '?' ->
          true
      | '[' -> scan (i + 1) true
      | ']' when bracket -> true
      | _ -> scan (i + 1) bracket
  in
  scan 0 false

(* A part of the body of a '<<-' here-document without the tabs that start
   its lines, which bash removes: those after each newline, and at its
   start when it is the [first] part *)
let strip_leading_tabs (first : bool) (part : word_part) : word_part =
  match part with
  | Lit (str, tok) ->
      Lit (String_.lstrip_tabs_of_lines ~first_line:first str, tok)
  | _ -> part

(* The texts of the runs of adjacent literals of [parts] *)
let literal_runs (parts : word_part list) : string list =
  let current, runs =
    List.fold_left
      (fun ((current, runs) : string * string list) (part : word_part) ->
        match part with
        | Lit (str, _) -> (current ^ str, runs)
        | _ -> ("", current :: runs))
      ("", []) parts
  in
  current :: runs

(*****************************************************************************)
(* Locations *)
(*****************************************************************************)

(* An extended glob '@(a|b)' is one token, from its operator through the
   closing ')' *)
let ext_glob_tok (x : ext_glob) : tok =
  Tok.tok_add_s (fst x.pattern ^ ")") x.op_pos

let rec word_toks (w : word) : tok * tok =
  match w.parts with
  | [] -> (G.fake "", G.fake "")
  | first :: rest ->
      let start, _ = word_part_toks first in
      let _, end_ = word_part_toks (last_of first rest) in
      (start, end_)

and word_part_toks (part : word_part) : tok * tok =
  match part with
  | Lit (_, tok) -> (tok, tok)
  | SglQuoted x -> (x.left, x.right)
  | DblQuoted x -> (x.left, x.right)
  | ParamExp x -> param_exp_toks x
  | CmdSubst x -> (x.left, x.right)
  | ArithmExp x -> (x.left, x.right)
  | ProcSubst x -> (x.op_pos, x.rparen)
  | ExtGlob x -> (ext_glob_tok x, ext_glob_tok x)
  | BraceExp x -> (x.lbrace, x.rbrace)
  | Ellipsis tok -> (tok, tok)
  | Metavar (_, tok) -> (tok, tok)
  | Named_ellipsis (_, tok) -> (tok, tok)
  | Deep_ellipsis (open_, _, close) -> (open_, close)

and param_exp_toks (x : param_exp) : tok * tok =
  let param_toks =
    match (x.param, x.nested_param) with
    | Some (_, tok), _ -> Some (tok, tok)
    | None, Some part -> Some (word_part_toks part)
    | None, None -> None
  in
  let start =
    match (x.dollar, param_toks, x.rbrace) with
    | Some tok, _, _ -> tok
    | None, Some (tok, _), _ -> tok
    | None, None, Some tok -> tok
    | None, None, None -> G.fake "$"
  in
  let end_ =
    match (x.rbrace, x.index, param_toks) with
    | Some tok, _, _ -> tok
    | None, Some index, _ -> snd (arithm_toks index)
    | None, None, Some (_, tok) -> tok
    | None, None, None -> start
  in
  (start, end_)

and arithm_toks (x : arithm_expr) : tok * tok =
  match x with
  | BinaryArithm b -> (fst (arithm_toks b.x), snd (arithm_toks b.y))
  | UnaryArithm u ->
      if u.post then (fst (arithm_toks u.x), u.op_pos)
      else (u.op_pos, snd (arithm_toks u.x))
  | ParenArithm p -> (p.lparen, p.rparen)
  (* zsh's subscript flags, which the parser does not build for bash *)
  | FlagsArithm _ -> raise Impossible
  | CallArithm c -> (snd c.name, c.rparen)
  | Word w -> word_toks w

(* The value of a word that is one unquoted literal *)
let literal_word (w : word) : string option =
  match w.parts with
  | [ Lit (str, _) ] -> Some (unquote_backslashes str)
  | _ -> None

(*****************************************************************************)
(* Positional parameters *)
(*****************************************************************************)

(*
   A shell function declares no parameters: a call 'f a b' sets its
   positional parameters to (a b), which its body reads as $1, $2, ... and
   all at once as "$@" or "$*". 'shift' and 'set -- ...' renumber them.

   The function takes one argument, the list of the words of the call (see
   AST_generic_helpers.call_of_shell_command), destructured by a pattern
   that binds each positional parameter the body reads to its element of
   the list. A name read where the position is not known statically is
   bound to the whole list.
*)

(* The parameters a statement expands, and whether it runs a command that
   renumbers the positional parameters, outside the functions it defines *)
type parameter_use = { expanded : string list; renumbers : bool }

let no_parameter_use = { expanded = []; renumbers = false }

(* A word of single-letter options of 'set', such as '-eu' or '+x'. *)
let is_set_option_cluster (word : string) : bool =
  String.length word > 1
  && (String.starts_with ~prefix:"-" word
     || String.starts_with ~prefix:"+" word)

(* The option clusters of 'set' at the start of [words], each with the
   option names that its 'o's take, as in 'set -euo pipefail', and the words
   after them, which start with '--', '-' or an argument. The words are
   their values when they are literals. *)
let rec set_options (words : string option list) :
    (string * string option list) list * string option list =
  match words with
  | Some word :: rest
    when is_set_option_cluster word && not (String.equal word "--") ->
      let option_names =
        String.fold_left
          (fun (count : int) (c : char) ->
            if Char.equal c 'o' then count + 1 else count)
          0 word
      in
      let options, after = set_options (List.drop option_names rest) in
      ((word, List.take option_names rest) :: options, after)
  | _ -> ([], words)

(* 'set' replaces the positional parameters when an argument follows its
   options, when '--' ends them (with no argument, it unsets them), or when
   '-' ends them and an argument follows. *)
let sets_positional_parameters (words : string option list) : bool =
  match snd (set_options words) with
  | [] -> false
  | Some "--" :: _ -> true
  | Some "-" :: rest -> not (List_.null rest)
  | _ :: _ -> true

let renumbers_positional_parameters (args : word list) : bool =
  match List_.map literal_word args with
  | Some "shift" :: _ -> true
  | Some "set" :: words -> sets_positional_parameters words
  | _ -> false

let rec use_of_stmts (acc : parameter_use) (l : stmt list) : parameter_use =
  List.fold_left use_of_stmt acc l

and use_of_stmt (acc : parameter_use) (x : stmt) : parameter_use =
  let acc = List.fold_left use_of_redirect acc x.redirs in
  match x.cmd with
  | Some cmd -> use_of_command acc cmd
  | None -> acc

and use_of_redirect (acc : parameter_use) (x : redirect) : parameter_use =
  let acc = use_of_word acc x.word in
  match x.hdoc with
  | Some body -> use_of_word acc body
  | None -> acc

and use_of_command (acc : parameter_use) (cmd : command) : parameter_use =
  match cmd with
  | CallExpr x ->
      let acc = List.fold_left use_of_assign acc x.assigns in
      let acc = List.fold_left use_of_word acc x.args in
      if renumbers_positional_parameters x.args then
        { acc with renumbers = true }
      else acc
  | IfClause x -> use_of_if acc x
  | WhileClause x -> use_of_stmts (use_of_stmts acc x.cond) x.do_
  | ForClause x ->
      let acc =
        match x.loop with
        (* Without 'in', the loop iterates over "$@". *)
        | WordIter { in_pos = None; lparen = None; _ } ->
            { acc with expanded = "@" :: acc.expanded }
        | WordIter iter -> List.fold_left use_of_word acc iter.items
        | CStyleLoop loop ->
            List.fold_left use_of_arithm_opt acc [ loop.init; loop.cond; loop.post ]
      in
      use_of_stmts acc x.do_
  | RepeatClause x -> use_of_stmts (use_of_word acc x.count) x.do_
  | CaseClause x ->
      List.fold_left
        (fun (acc : parameter_use) (entry : case_entry) ->
          match entry with
          | Case_item item ->
              use_of_stmts (List.fold_left use_of_word acc item.patterns)
                item.stmts
          | Case_ellipsis _ -> acc)
        (use_of_word acc x.word) x.items
  | Block x -> use_of_stmts acc x.stmts
  | TryClause x -> use_of_stmts (use_of_stmts acc x.try_.stmts) x.always.stmts
  | Subshell x -> use_of_stmts acc x.stmts
  | BinaryCmd x -> use_of_stmt (use_of_stmt acc x.x) x.y
  (* A function defined here has positional parameters of its own; the
     arguments of a zsh anonymous function are expanded here. *)
  | FuncDecl x -> List.fold_left use_of_word acc x.args
  | ArithmCmd x -> use_of_arithm_opt acc x.x
  | TestClause x -> use_of_test acc x.x
  | DeclClause x ->
      List.fold_left use_of_assign
        (List.fold_left use_of_assign acc x.args)
        x.assigns
  | LetClause x -> List.fold_left use_of_arithm acc x.exprs
  | TimeClause x -> (
      match x.stmt with
      | Some st -> use_of_stmt acc st
      | None -> acc)
  | CoprocClause x ->
      let acc =
        match x.name with
        | Some name -> use_of_word acc name
        | None -> acc
      in
      use_of_stmt acc x.stmt
  | TestDecl x -> use_of_stmt (use_of_word acc x.description) x.body

and use_of_if (acc : parameter_use) (x : if_clause) : parameter_use =
  let acc = use_of_stmts (use_of_stmts acc x.cond) x.then_ in
  match x.else_ with
  | Some else_ -> use_of_if acc else_
  | None -> acc

and use_of_assign (acc : parameter_use) (x : assign) : parameter_use =
  let acc = use_of_arithm_opt acc x.index in
  let acc =
    match x.value with
    | Some w -> use_of_word acc w
    | None -> acc
  in
  match x.array with
  | Some array ->
      List.fold_left
        (fun (acc : parameter_use) (elem : array_elem) ->
          let acc = use_of_arithm_opt acc elem.index in
          match elem.value with
          | Some w -> use_of_word acc w
          | None -> acc)
        acc array.elems
  | None -> acc

and use_of_word (acc : parameter_use) (w : word) : parameter_use =
  List.fold_left use_of_word_part acc w.parts

and use_of_word_opt (acc : parameter_use) (w : word option) : parameter_use =
  match w with
  | Some w -> use_of_word acc w
  | None -> acc

and use_of_word_part (acc : parameter_use) (part : word_part) : parameter_use
    =
  match part with
  | Lit _
  | SglQuoted _
  | ExtGlob _
  | Ellipsis _
  | Metavar _
  | Named_ellipsis _ ->
      acc
  | DblQuoted x -> List.fold_left use_of_word_part acc x.parts
  | ParamExp x -> use_of_param_exp acc x
  | CmdSubst x -> use_of_stmts acc x.stmts
  | ArithmExp x -> use_of_arithm_opt acc x.x
  | ProcSubst x -> use_of_stmts acc x.stmts
  | BraceExp x -> List.fold_left use_of_word acc x.elems
  | Deep_ellipsis (_, w, _) -> use_of_word acc w

and use_of_param_exp (acc : parameter_use) (x : param_exp) : parameter_use =
  let acc =
    match (x.param, x.nested_param) with
    | Some (name, _), _ -> { acc with expanded = name :: acc.expanded }
    | None, Some part -> use_of_word_part acc part
    | None, None -> acc
  in
  let acc =
    List.fold_left use_of_arithm acc (Option.to_list x.index @ x.subscripts)
  in
  let acc =
    match x.slice with
    | Some { offset; length } ->
        use_of_arithm_opt (use_of_arithm_opt acc offset) length
    | None -> acc
  in
  let acc =
    match x.repl with
    | Some { orig; with_; _ } -> use_of_word_opt (use_of_word_opt acc orig) with_
    | None -> acc
  in
  match x.exp with
  | Some { word; _ } -> use_of_word_opt acc word
  | None -> acc

and use_of_arithm (acc : parameter_use) (x : arithm_expr) : parameter_use =
  match x with
  | BinaryArithm b -> use_of_arithm (use_of_arithm acc b.x) b.y
  | UnaryArithm u -> use_of_arithm acc u.x
  | ParenArithm p -> use_of_arithm acc p.x
  | FlagsArithm f -> use_of_arithm_opt acc f.x
  | CallArithm c -> List.fold_left use_of_arithm acc c.args
  | Word w -> use_of_word acc w

and use_of_arithm_opt (acc : parameter_use) (x : arithm_expr option) :
    parameter_use =
  match x with
  | Some x -> use_of_arithm acc x
  | None -> acc

and use_of_test (acc : parameter_use) (x : test_expr) : parameter_use =
  match x with
  | BinaryTest b -> use_of_test (use_of_test acc b.x) b.y
  | UnaryTest u -> use_of_test acc u.x
  | ParenTest p -> use_of_test acc p.x
  | Word w -> use_of_word acc w

(* Whether the arguments of 'set' turn the option allexport on: an option
   cluster '-...' with 'a', or the name 'allexport' among the option names
   that its 'o's take, as in 'set -euo allexport' *)
let sets_allexport (words : string option list) : bool =
  List.exists
    (fun ((cluster, names) : string * string option list) ->
      String.starts_with ~prefix:"-" cluster
      && (String.contains cluster 'a'
         || List.exists
              (fun (w : string option) ->
                match w with
                | Some "allexport" -> true
                | Some _
                | None ->
                    false)
              names))
    (fst (set_options words))

let assign_names (assigns : assign list) : string list =
  List.filter_map (fun (a : assign) -> Option.map fst a.name) assigns

(* [acc] with the variables of [use] that the file has not assigned yet,
   which come from the environment *)
let reads (acc : variables) (use : parameter_use) : variables =
  {
    acc with
    from_environment =
      List.fold_left
        (fun (env : Common.SSet.t) (name : string) ->
          if Common.SSet.mem name acc.assigned then env
          else Common.SSet.add name env)
        acc.from_environment use.expanded;
  }

let assigns (acc : variables) (names : string list) : variables =
  { acc with assigned = Common.SSet.add_seq (List.to_seq names) acc.assigned }

(* [acc] with the variables that [cmd] reads before it assigns them and with
   the variables [names] it assigns *)
let reads_then_assigns (acc : variables) (cmd : command)
    (names : string list) : variables =
  assigns (reads acc (use_of_command no_parameter_use cmd)) names

let rec variables_of_stmts (acc : variables) (l : stmt list) : variables =
  List.fold_left variables_of_stmt acc l

and variables_of_stmt (acc : variables) (x : stmt) : variables =
  let acc =
    reads acc (List.fold_left use_of_redirect no_parameter_use x.redirs)
  in
  match x.cmd with
  | None -> acc
  | Some cmd -> variables_of_command acc cmd

and variables_of_command (acc : variables) (cmd : command) : variables =
  match cmd with
  | CallExpr x -> (
      let words = List_.map literal_word x.args in
      (* the variables that the builtins which read input assign *)
      let input_names =
        match words with
        | Some name :: words -> (
            match Shell_commands.input_assignments name Fun.id words with
            | Some { assigned = Shell_commands.Operands names; _ } ->
                List.filter_map
                  (fun (w : string option) ->
                    match w with
                    | Some name when Bash_parser_state.valid_name name ->
                        Some name
                    | Some _
                    | None ->
                        None)
                  names
            | Some { assigned = Shell_commands.Variable name; _ } -> [ name ]
            | None -> [])
        | None :: _
        | [] ->
            []
      in
      (* the prefix assignments of a command assign the variables of the
         command, and those of an assignment without a command those of
         the shell *)
      let assigned =
        if List_.null x.args then assign_names x.assigns else input_names
      in
      let acc = reads_then_assigns acc cmd assigned in
      match words with
      | Some "set" :: words when sets_allexport words ->
          { acc with allexport = true }
      | _ -> acc)
  | DeclClause x ->
      let flags =
        List.filter_map
          (fun (a : assign) ->
            match (a.name, a.value) with
            | None, Some w -> literal_word w
            | _ -> None)
          x.args
      in
      let has (c : char) : bool =
        List.exists
          (fun (flag : string) ->
            String.starts_with ~prefix:"-" flag && String.contains flag c)
          flags
      in
      (* 'export -n' removes the export; 'declare -n' is a nameref *)
      let exports =
        (String.equal (fst x.variant) "export" && not (has 'n')) || has 'x'
      in
      let names = assign_names x.args in
      let acc = reads_then_assigns acc cmd (names @ assign_names x.assigns) in
      if exports then
        {
          acc with
          exported = Common.SSet.add_seq (List.to_seq names) acc.exported;
        }
      else acc
  | IfClause x -> variables_of_if acc x
  | WhileClause x -> variables_of_stmts (variables_of_stmts acc x.cond) x.do_
  | ForClause x ->
      let acc =
        match x.loop with
        | WordIter iter ->
            assigns
              (reads acc
                 (List.fold_left use_of_word no_parameter_use iter.items))
              (List.map fst (Option.to_list iter.name @ iter.names))
        | CStyleLoop loop ->
            reads acc
              (List.fold_left use_of_arithm_opt no_parameter_use
                 [ loop.init; loop.cond; loop.post ])
      in
      variables_of_stmts acc x.do_
  | RepeatClause x ->
      variables_of_stmts
        (reads acc (use_of_word no_parameter_use x.count))
        x.do_
  | CaseClause x ->
      List.fold_left
        (fun (acc : variables) (entry : case_entry) ->
          match entry with
          | Case_item item ->
              variables_of_stmts
                (reads acc
                   (List.fold_left use_of_word no_parameter_use item.patterns))
                item.stmts
          | Case_ellipsis _ -> acc)
        (reads acc (use_of_word no_parameter_use x.word))
        x.items
  | Block x -> variables_of_stmts acc x.stmts
  | TryClause x ->
      variables_of_stmts (variables_of_stmts acc x.try_.stmts) x.always.stmts
  | Subshell x -> variables_of_stmts acc x.stmts
  | BinaryCmd x -> variables_of_stmt (variables_of_stmt acc x.x) x.y
  (* the body runs later, after the assignments that follow the
     definition: its reads do not come from the environment *)
  | FuncDecl x ->
      {
        (variables_of_stmt acc x.body) with
        from_environment = acc.from_environment;
      }
  | TimeClause x -> variables_of_stmts acc (Option.to_list x.stmt)
  | CoprocClause x -> variables_of_stmt acc x.stmt
  | TestDecl x -> variables_of_stmt acc x.body
  | ArithmCmd _
  | TestClause _
  | LetClause _ ->
      reads_then_assigns acc cmd []

and variables_of_if (acc : variables) (x : if_clause) : variables =
  let acc = variables_of_stmts (variables_of_stmts acc x.cond) x.then_ in
  match x.else_ with
  | Some else_ -> variables_of_if acc else_
  | None -> acc

(* Whether a shell run by a shell of the file does not inherit the variable
   [name] *)
let not_inherited (variables : variables) (name : string) : bool =
  (not variables.allexport)
  && Common.SSet.mem name variables.assigned
  && (not (Common.SSet.mem name variables.from_environment))
  && not (Common.SSet.mem name variables.exported)

(* $1 to $9; $0 is the script, not a positional parameter. *)
let single_digit_position (name : string) : int option =
  match int_of_string_opt name with
  | Some n
    when Int.equal (String.length name) 1
         && n >= 1
         && n <= AST_generic_helpers.shell_single_digit_positions ->
      Some n
  | _ -> None

(* A name that reads the positional parameters: a position, "@" or "*". A
   name that begins with a digit and has more than one character, the "10"
   of '${10}', is not a single-digit position. *)
let is_positional_name (name : string) : bool =
  match name with
  | "@"
  | "*" ->
      true
  | "0" -> false
  | _ -> String.length name > 0 && Char.Ascii.is_digit name.[0]

(* How the positional parameters the body reads relate to the arguments of
   the call: shifted by a number of positions when every 'shift' precedes
   every read at the top level of the body, or not known statically. *)
type renumbering = Shifted_by of int | Not_static

let top_level_stmts (body : stmt) : stmt list =
  match body.cmd with
  | Some (Block x) when List_.null body.redirs -> x.stmts
  | Some _
  | None ->
      [ body ]

(* 'shift' or 'shift N' with N a single digit, in the foreground *)
let literal_shift (x : stmt) : int option =
  match x with
  | { cmd = Some (CallExpr { args; _ }); background = false; coprocess = false;
      disown = false; _ } -> (
      match List_.map literal_word args with
      | [ Some "shift" ] -> Some 1
      | [ Some "shift"; Some count ] -> single_digit_position count
      | _ -> None)
  | _ -> None

let renumbering_of_body (body : stmt) : renumbering =
  let renumbering, _read =
    List.fold_left
      (fun ((renumbering, read) : renumbering * bool) (x : stmt) ->
        match (renumbering, literal_shift x) with
        | Not_static, _ -> (Not_static, read)
        | Shifted_by _, Some _ when read -> (Not_static, read)
        | Shifted_by offset, Some count -> (Shifted_by (offset + count), read)
        | Shifted_by _, None ->
            let use = use_of_stmt no_parameter_use x in
            if use.renumbers then (Not_static, read)
            else
              (renumbering, read || List.exists is_positional_name use.expanded))
      (Shifted_by 0, false) (top_level_stmts body)
  in
  renumbering

(* The pattern the list of the arguments of a call is destructured by. Each
   single-digit position read is bound to its element; "@", "*", the other
   names that begin with a digit, and every position when the renumbering is
   not static, are bound to the whole list. After a static shift by N, when no
   single-digit position is read, the names bound to the whole list are
   bound instead to the list without its first N elements, in a rest
   pattern [...] (see Dataflow_tainting.pattern_leaves_with_offsets). *)
let positional_parameters_pattern (body : stmt) : G.pattern =
  let names =
    (use_of_stmt no_parameter_use body).expanded
    |> List.filter is_positional_name
    |> List.sort_uniq String.compare
  in
  let pat_id (name : string) : G.ident * G.id_info =
    ((name, Tok.unsafe_fake_tok name), G.empty_id_info ())
  in
  let bind_names (pat : G.pattern) (names : string list) : G.pattern =
    List.fold_left
      (fun (pat : G.pattern) (name : string) -> G.PatAs (pat, pat_id name))
      pat names
  in
  let elements, whole_list_names =
    match renumbering_of_body body with
    | Shifted_by offset -> (
        let highest =
          List.fold_left
            (fun (highest : int) (name : string) ->
              match single_digit_position name with
              | Some position -> Int.max highest position
              | None -> highest)
            0 names
        in
        let shifted =
          List.init offset (fun (_ : int) ->
              G.PatWildcard (Tok.unsafe_fake_tok "_"))
        in
        let read =
          List.init highest (fun (i : int) ->
              let id, id_info = pat_id (string_of_int (i + 1)) in
              G.PatId (id, id_info))
        in
        let list_names =
          List.filter
            (fun (name : string) -> Option.is_none (single_digit_position name))
            names
        in
        match list_names with
        | first :: others when offset > 0 && Int.equal highest 0 ->
            let id, id_info = pat_id first in
            let rest_tok = Tok.unsafe_fake_tok "..." in
            let rest =
              G.PatConstructor
                ( G.Id (("...", rest_tok), G.empty_id_info ()),
                  [ bind_names (G.PatId (id, id_info)) others ] )
            in
            (shifted @ [ rest ], [])
        | _ -> (shifted @ read, list_names))
    | Not_static -> ([], names)
  in
  bind_names (G.PatList (fb elements)) whole_list_names

(*****************************************************************************)
(* Converter from the shell syntax tree to the generic AST *)
(*****************************************************************************)

(* [next] is the token that follows a list of statements in its construct,
   as the 'fi' of an 'if' or the '|' after a pipeline element, if any: a
   statement followed by a token before the body of one of its
   here-documents is not the whole text of the lines it spans. *)
let rec stmts (env : env) (next : tok option) (l : stmt list) :
    stmt_or_expr list =
  match l with
  | [] -> []
  | [ x ] -> [ stmt env next x ]
  | x :: (y :: _ as rest) -> stmt env (Some y.position) x :: stmts env next rest

(* A shell statement is one generic statement, the command or its
   redirections that wrap it. *)
and stmt (env : env) (next : tok option) (x : stmt) : stmt_or_expr =
  let env = in_command_word env in
  let redirected =
    match (x.cmd, x.redirs) with
    | None, [] -> block []
    | None, first :: rest -> Expr (redirections env None first rest)
    | Some cmd, [] -> command env next cmd
    | Some cmd, first :: rest ->
        let command = as_stmt (command env next cmd) in
        let script = script_heredoc env cmd command x.redirs in
        let redirected =
          G.OtherStmtWithStmt
            ( G.OSWS_Redirection,
              [ G.E (redirections env script first rest) ],
              command )
          |> G.s
        in
        (* the ';' or '&' that ends the statement follows its command *)
        let follower =
          match x.semicolon with
          | Some semicolon -> Some semicolon
          | None -> next
        in
        heredoc_range follower x.redirs command redirected;
        Stmt redirected
  in
  (* the redirections apply to the command, and '!' and '&' to the
     command with its redirections *)
  negation_and_background x redirected

(* A statement in a pipeline or a list *)
and stmt_expr (env : env) (next : tok option) (x : stmt) : G.expr =
  stmt env next x |> as_expr

(* The bodies of here-documents are on the lines after the command line.
   When the statement is followed by no token before the end of its bodies,
   its range runs to the last terminator; otherwise it is that of its
   command line, and each body has its own range. *)
and heredoc_range (next : tok option) (redirs : redirect list)
    (command : G.stmt) (redirected : G.stmt) : unit =
  match heredocs_end redirs with
  | None -> ()
  | Some last ->
      let whole =
        match next with
        | None -> true
        | Some next -> (
            match (Tok.loc_of_tok next, Tok.loc_of_tok last) with
            | Ok next, Ok last -> next.pos.bytepos > last.pos.bytepos
            | Error _, _
            | _, Error _ ->
                false)
      in
      redirected.s_range <-
        AST_generic_helpers.range_of_any_opt
          (G.Anys
             (if whole then [ G.S redirected; G.Tk last ]
              else G.S command :: List.concat_map redirect_line_toks redirs))

(* The last token of the here-documents of redirections, their last
   terminator or the end of the last body, if they have any *)
and heredocs_end (redirs : redirect list) : tok option =
  redirs
  |> List.filter_map (fun (r : redirect) ->
      match (r.hdoc, r.close_pos) with
      | Some _, Some close -> Some close
      | Some body, None -> Some (snd (word_toks body))
      | None, _ -> None)
  |> List_.last_opt

and negation_and_background (x : stmt) (converted : stmt_or_expr) : stmt_or_expr
    =
  let converted =
    if x.negated then
      (* '! ! cmd' negates twice; the first '!' is the outermost *)
      let negated =
        List.fold_right negate_expr x.repeated_negations (as_expr converted)
      in
      Expr (negate_expr x.position negated)
    else converted
  in
  (* '&' runs the command in the background, and zsh's '&|' and '&!' also
     disown it, which the call carries as a flag; mksh's 'cmd |&' runs the
     command as a coprocess, as bash's 'coproc cmd' *)
  let amp_tok = Option.value ~default:x.position x.semicolon in
  let background (flags : G.argument list) : stmt_or_expr =
    Expr
      (G.Call
         ( G.IdSpecial (G.Op G.Background, amp_tok) |> G.e,
           fb (G.Arg (as_expr converted) :: flags) )
      |> G.e)
  in
  match (x.background, x.disown, x.coprocess) with
  | true, _, _ -> background []
  | false, true, _ -> background [ flag_arg amp_tok "disown" ]
  | false, false, true ->
      Expr (call (unbracketed amp_tok) C.coproc [ as_expr converted ])
  | false, false, false -> converted

(* The redirections of a statement, of which the one at the index of
   [script], if any, is the here-document that a shell reads as its script,
   with the variables that the prefix of its command assigns *)
and redirections (env : env) (script : script_command option)
    (first : redirect) (rest : redirect list) : G.expr =
  call_args (unbracketed first.op_pos) C.redirect
    (List.mapi
       (fun (i : int) (x : redirect) ->
         match script with
         | Some command when Int.equal i command.index -> (
             match (heredoc_script env command x, env.kind) with
             | Some script, Program -> heredoc_arg x script
             (* the command of a pattern may run the body as a script or
                read it as text, as the target's body does when it does
                not parse *)
             | Some script, Pattern ->
                 heredoc_arg x (G.DisjExpr (heredoc_body env x, script) |> G.e)
             | None, _ -> redirect env x)
         | Some _
         | None ->
             redirect env x)
       (first :: rest))

(* The index of the here-document that the command [cmd], converted to
   [converted], with the redirections [redirs] reads as its script: a POSIX
   shell, possibly run by wrappers, that reads its script from its standard
   input, whose last redirection is that here-document. In a pattern, a
   command that is a metavariable or an ellipsis may be such a shell. *)
and script_heredoc (env : env) (cmd : command) (converted : G.stmt)
    (redirs : redirect list) : script_command option =
  let reads_stdin (x : redirect) : bool =
    (match x.n with
      | None -> true
      | Some (fd, _) -> String.equal fd "0")
    &&
    match x.op with
    | RdrIn
    | RdrInOut
    | DplIn
    | Hdoc
    | DashHdoc
    | WordHdoc ->
        true
    | RdrOut
    | AppOut
    | DplOut
    | RdrClob
    | AppClob
    | RdrAll
    | RdrAllClob
    | AppAll
    | AppAllClob ->
        false
  in
  let last =
    List.fold_left
      (fun ((i, last) : int * (int * redirect) option) (x : redirect) ->
        (i + 1, if reads_stdin x then Some (i, x) else last))
      (0, None) redirs
    |> snd
  in
  (* the words of the command; in a pattern, a command that converts to
     another expression, as '...', is one word that may be a shell *)
  let words : G.expr list option =
    match (converted.s, env.kind) with
    | G.ExprStmt ({ e = G.Call (callee, args); _ }, _), _
      when match AST_generic_helpers.shell_construct_of_callee callee with
           | Some Command -> true
           | Some _
           | None ->
               false ->
        Some (AST_generic_helpers.shell_arguments_of_call (Tok.unbracket args))
    | G.ExprStmt (e, _), Pattern -> Some [ e ]
    | _, _ -> None
  in
  match (last, cmd, words) with
  | ( Some (index, { op = Hdoc | DashHdoc; _ }),
      CallExpr { assigns; _ },
      Some words ) ->
      let wrapper_words = List_.map Shell_commands.of_expr words in
      let wrapped = Shell_commands.wrapper_length wrapper_words in
      let runs_script =
        match List.drop wrapped wrapper_words with
        | Literal name :: interpreter_args ->
            Shell_commands.is_interpreter name
            && Shell_commands.reads_script_from_stdin
                 (List_.map Shell_commands.literal interpreter_args)
        | (Assignment | Other) :: _ -> (
            match env.kind with
            | Pattern -> true
            | Program -> false)
        | [] -> false
      in
      if runs_script then
        (* the assignments of the command, and those of wrappers as
           'env A=1' and 'sudo A=1' *)
        Some
          {
            index;
            prefix_assigned = assign_names assigns;
            wrapper_assigned =
              List.filter_map
                (fun (i : int) ->
                  Shell_commands.assignment_name
                    (fst
                       (AST_generic_helpers.shell_leading_text
                          (List.nth words i))))
                (Shell_commands.wrapper_assignments wrapper_words);
            removed = Shell_commands.removed_variables wrapper_words;
          }
      else None
  | _ -> None

(* Whether the delimiter of a here-document is quoted, which makes its body
   literal *)
and delimiter_quoted (x : redirect) : bool =
  List.exists
    (fun (part : word_part) ->
      match part with
      | SglQuoted _
      | DblQuoted _ ->
          true
      | Lit (str, _) -> String.contains str '\\'
      | _ -> false)
    x.word.parts

(* The body of a here-document parsed as a script, which runs in a shell of
   its own, when it parses. With a quoted delimiter, the node lists the
   variables that the script reads and that it does not inherit, which are
   empty there: those of the file that are not exported and that [command]
   does not assign, and those that the wrappers of [command] remove, all of
   them after 'env -i'. A variable that [command] assigns keeps the value
   of the shell of the file. With an unquoted delimiter, the shell of the
   file expands the body first. *)
and heredoc_script (env : env) (command : script_command) (x : redirect) :
    G.expr option =
  match x.hdoc with
  | Some ({ parts = _ :: _; _ } as body) -> (
      let start, end_ = word_toks body in
      match (Tok.loc_of_tok start, Tok.loc_of_tok end_) with
      | Ok start_loc, Ok end_loc -> (
          let src =
            Bash_source.make ~file:env.src.file ~text:env.src.text
              ~converters:env.src.converters
              ~segments:
                [|
                  {
                    start = start_loc.pos.bytepos;
                    end_ = end_loc.pos.bytepos + String.length end_loc.str;
                  };
                |]
          in
          match Parse_bash.parse_source env.kind src with
          | script, [] ->
              let cleared =
                if delimiter_quoted x then
                  let variables = Lazy.force env.variables in
                  let among (names : string list) (name : string) : bool =
                    List.exists (String.equal name) names
                  in
                  (* the wrappers remove variables from the environment
                     that the prefix assignments make, and then make their
                     own assignments *)
                  let cleared (name : string) : bool =
                    (not (among command.wrapper_assigned name))
                    &&
                    match command.removed with
                    | None -> true
                    | Some unset ->
                        among unset name
                        || (not (among command.prefix_assigned name))
                           && not_inherited variables name
                  in
                  List.filter
                    (fun (name : string) ->
                      Bash_parser_state.valid_name name && cleared name)
                    (List.sort_uniq String.compare
                       (use_of_stmts no_parameter_use script.stmts).expanded)
                else []
              in
              let body =
                stmts
                  {
                    env with
                    src;
                    variables =
                      lazy (variables_of_stmts no_variables script.stmts);
                  }
                  (Some end_) script.stmts
              in
              Some
                (G.OtherStmtWithStmt
                   ( G.OSWS_Shell_program
                       (if delimiter_quoted x then G.Heredoc_literal
                        else G.Heredoc_expanded),
                     List_.map
                       (fun (name : string) ->
                         G.E (id_expr (name, Tok.fake_tok x.op_pos name)))
                       cleared,
                     G.Block (start, List_.map as_stmt body, end_) |> G.s )
                |> G.s |> G.stmt_to_expr)
          | _, _ :: _ -> None)
      | Ok _, Error _
      | Error _, _ ->
          None)
  | Some { parts = []; _ }
  | None ->
      None

(* The argument of a here-document of value [value] *)
and heredoc_arg (x : redirect) (value : G.expr) : G.argument =
  G.ArgKwdOptional ((redirection_key x, x.op_pos), value)

(* The key of a redirection, its descriptor and its operator *)
and redirection_key (x : redirect) : string =
  let operator : AST_generic_helpers.shell_redirection_operator =
    match x.op with
    | RdrOut -> Rdr_out
    | AppOut -> Rdr_append
    | RdrIn -> Rdr_in
    | RdrInOut -> Rdr_in_out
    | DplIn -> Rdr_dup_in
    | DplOut -> Rdr_dup_out
    | RdrClob -> Rdr_clobber
    | AppClob -> Rdr_append_clobber
    | Hdoc -> Rdr_heredoc
    | DashHdoc -> Rdr_heredoc_tabs
    | WordHdoc -> Rdr_herestring
    | RdrAll -> Rdr_all
    | RdrAllClob -> Rdr_all_clobber
    | AppAll -> Rdr_append_all
    | AppAllClob -> Rdr_append_all_clobber
  in
  AST_generic_helpers.shell_redirection_key (Option.map fst x.n) operator

(* The tokens of a redirection on the line of its command: those of its
   descriptor, operator and word, which is the delimiter of a
   here-document. *)
and redirect_line_toks (x : redirect) : G.any list =
  let start, end_ = word_toks x.word in
  (Option.to_list x.n |> List_.map (fun ((_, tok) : lit) -> G.Tk tok))
  @ [ G.Tk x.op_pos; G.Tk start; G.Tk end_ ]

(* The key of a redirection is its file descriptor followed by its operator,
   e.g. '2>', and its value is its word or, for a here-document, its body:
   the delimiter of a here-document only ends the body. *)
and redirect (env : env) (x : redirect) : G.argument =
  let key = redirection_key x in
  match x.op with
  | Hdoc
  | DashHdoc ->
      heredoc_arg x (heredoc_body env x)
  (* bash expands a here-string as the value of an assignment *)
  | WordHdoc ->
      G.ArgKwdOptional ((key, x.op_pos), word (in_literal_word env) x.word)
  | RdrOut
  | AppOut
  | RdrIn
  | RdrInOut
  | DplIn
  | DplOut
  | RdrClob
  | AppClob
  | RdrAll
  | RdrAllClob
  | AppAll
  | AppAllClob ->
      G.ArgKwdOptional ((key, x.op_pos), word env x.word)

(* The body of a here-document, with the range of its own lines. In a
   pattern, a body that is the line '...' is an ellipsis, and one that is
   the line of a metavariable is the metavariable. The leading tabs of the
   lines of a '<<-' body are removed. *)
and heredoc_body (env : env) (x : redirect) : G.expr =
  match x.hdoc with
  | None when is_pattern env && Option.is_none x.close_pos ->
      (* a pattern that ends with the line of the operator does not
         constrain the body *)
      let delimiter = snd (word_toks x.word) in
      G.Ellipsis (Tok.fake_tok delimiter "...") |> G.e
  | None -> empty_string_expr (snd (word_toks x.word))
  | Some body ->
      let parts =
        match x.op with
        | DashHdoc -> (
            let stripped =
              List.mapi
                (fun (i : int) (part : word_part) ->
                  strip_leading_tabs (Int.equal i 0) part)
                body.parts
            in
            (* a literal of tabs alone is removed, unless the body is that
               literal, which keeps its token *)
            match
              List.filter
                (fun (part : word_part) ->
                  match part with
                  | Lit ("", _) -> false
                  | _ -> true)
                stripped
            with
            | [] -> stripped
            | parts -> parts)
        | _ -> body.parts
      in
      let value =
        match parts with
        | [ Lit ("...\n", tok) ]
        | [ Ellipsis tok ]
        | [ Ellipsis tok; Lit ("\n", _) ]
          when is_pattern env ->
            G.Ellipsis tok |> G.e
        (* a body that is a metavariable ellipsis is any body; the matcher
           binds no metavariable ellipsis in the position of an
           expression *)
        | [ Named_ellipsis (_, tok) ]
        | [ Named_ellipsis (_, tok); Lit ("\n", _) ]
          when is_pattern env ->
            G.Ellipsis tok |> G.e
        | [ Lit (str, tok) ]
          when is_pattern env
               && String.ends_with ~suffix:"\n" str
               && AST_generic.is_metavar_ellipsis
                    (String.sub str 0 (String.length str - 1)) ->
            G.Ellipsis tok |> G.e
        | [ Metavar mv ]
        | [ Metavar mv; Lit ("\n", _) ]
          when is_pattern env ->
            id_expr mv
        (* the body of a quoted delimiter is one literal, also when it is
           a metavariable *)
        | [ Lit (str, tok) ]
          when is_pattern env
               && String.ends_with ~suffix:"\n" str
               && AST_generic.is_metavar_name
                    (String.sub str 0 (String.length str - 1)) ->
            id_expr (String.sub str 0 (String.length str - 1), tok)
        (* the text of a body is a string, or a quoted concatenation when it
           has expansions, which an ellipsis in it does not match a part of:
           the body of a pattern with one is any text, without or with
           expansions; the text of the adjacent literals is that of the
           body, which the lexer may split at a '$' *)
        | parts
          when is_pattern env
               && (List.exists
                     (fun (part : word_part) ->
                       match part with
                       | Ellipsis _ -> true
                       | _ -> false)
                     parts
                  || List.exists text_has_ellipsis (literal_runs parts)) ->
            let tok = fst (word_toks body) in
            G.DisjExpr
              ( string_expr ("...", tok),
                call (tok, tok) C.quoted_concat [ G.Ellipsis tok |> G.e ] )
            |> G.e
        | parts ->
            (* the body of a quoted delimiter is literal *)
            let quotes =
              if delimiter_quoted x then fun (_ : char) -> false
              else quoted_in_heredoc
            in
            quoted_parts env quotes
              (Tok.unsafe_fake_tok "", Tok.unsafe_fake_tok "")
              parts
      in
      value

and is_ellipsis_word (env : env) (w : word) : bool =
  match w.parts with
  | [ Ellipsis _ ]
  | [ Named_ellipsis _ ] ->
      true
  | [ Lit (str, _) ] -> is_pattern_ellipsis env str
  | _ -> false

and call_expr (env : env) (x : call_expr) : stmt_or_expr =
  match (x.args, x.assigns) with
  | [], assigns ->
      List_.map
        (fun (a : assign) ->
          Expr (assignment env in_literal_word (assign_name a) a))
        assigns
      |> block
  | [ arg ], [] when is_ellipsis_word env arg -> Expr (word env arg)
  | (first :: rest as args), assigns ->
      let args =
        match first.parts with
        | [ Lit ("alias", _) ] ->
            G.Arg (word env first)
            :: List_.map (fun (w : word) -> G.Arg (alias_argument env w)) rest
        | _ -> List_.map (fun (w : word) -> G.Arg (word env w)) args
      in
      let assigns = List_.map (prefix_assign env) assigns in
      Expr
        (call_args (unbracketed (fst (word_toks first))) C.cmd (args @ assigns))

(* An assignment that prefixes a simple command, as 'a=b' in 'a=b cmd',
   sets a variable of the environment of the command only. *)
and prefix_assign (env : env) (x : assign) : G.argument =
  let name, name_tok = assign_name x in
  let value = assign_value (in_literal_word env) name_tok x in
  let value =
    match x.index with
    | None -> value
    | Some index -> indexed_value env index value
  in
  let key = if x.append then name ^ "+" else name in
  G.ArgKwdOptional ((key, name_tok), value)

(*
  The preference between stmt or expr depends on whether the most fitting
  construct of the generic AST is an stmt or an expr. For the todos, it
  may be little arbitrary.
*)
and command (env : env) (next : tok option) (cmd : command) : stmt_or_expr =
  match cmd with
  | CallExpr x -> call_expr env x
  | IfClause x -> Stmt (if_clause env x)
  | WhileClause x ->
      let cond = stmts env x.do_pos x.cond |> block |> as_expr in
      (* 'until' runs the body while its condition fails; a 'while'
         pattern does not match it *)
      let cond =
        if x.until then
          G.OtherCond
            (kind AST_generic_helpers.shell_until_kind x.while_pos, [ G.E cond ])
        else G.Cond cond
      in
      let body = loop_body env x.while_pos x.do_pos x.done_pos x.do_ in
      Stmt (G.While (x.while_pos, cond, body) |> G.s)
  | ForClause x -> for_clause env x
  | CaseClause x ->
      let subject = word (in_literal_word env) x.word in
      let clauses =
        List_.map
          (fun (entry : case_entry) ->
            match entry with
            | Case_ellipsis tok -> G.CaseEllipsis tok
            | Case_item item ->
                let patterns =
                  List_.map
                    (fun (w : word) ->
                      let tok, _ = word_toks w in
                      (* a pattern of bash's pattern matching *)
                      let pat =
                        G.OtherPat
                          ( kind AST_generic_helpers.shell_pattern_kind tok,
                            [ G.E (word (in_pattern_word env) w) ] )
                      in
                      G.Case (tok, pat))
                    item.patterns
                in
                (* ';&' runs the next body, as Go's fallthrough; ';;&' and ';|'
                   go on testing the patterns of the next clauses *)
                let fallthrough =
                  match (item.op, item.op_pos) with
                  | Bash_token.Fallthrough, Some op_tok ->
                      [
                        Stmt
                          (G.OtherStmt (G.OS_Fallthrough, [ G.Tk op_tok ])
                          |> G.s);
                      ]
                  | (Resume | ResumeKorn), Some op_tok ->
                      [
                        Stmt
                          (G.OtherStmt (G.OS_CaseResume, [ G.Tk op_tok ]) |> G.s);
                      ]
                  | (Fallthrough | Resume | ResumeKorn), None
                  | Break, _ ->
                      []
                in
                G.CasesAndBody
                  ( patterns,
                    stmts env
                      (Some (Option.value ~default:x.esac item.op_pos))
                      item.stmts
                    @ fallthrough
                    |> block |> as_stmt ))
          x.items
      in
      Stmt
        (G.Switch (x.case, Some (G.Cond subject), clauses)
        |> G.s |> ending_at x.esac)
  | Block x ->
      stmt_group (x.lbrace, x.rbrace) (stmts env (Some x.rbrace) x.stmts)
  | TryClause x ->
      let try_ = block_stmt env x.try_ in
      let always = block_stmt env x.always in
      Stmt
        (G.Try (x.try_.lbrace, try_, [], None, Some (x.always_pos, always))
        |> G.s)
  | Subshell x ->
      Stmt (subshell (x.lparen, x.rparen) (stmts env (Some x.rparen) x.stmts))
  | BinaryCmd x ->
      let op, flags =
        match x.op with
        | Bash_token.AndStmt -> (G.And, [])
        | OrStmt -> (G.Or, [])
        | Pipe -> (G.Pipe, [])
        (* 'a |& b' is 'a 2>&1 | b': a pipe that also carries the standard
           error of 'a' *)
        | PipeAll -> (G.Pipe, [ token_flag_arg x.op_pos ])
      in
      let left = stmt_expr env (Some x.op_pos) x.x in
      let right = stmt_expr env next x.y in
      Expr
        (G.Call
           ( G.IdSpecial (G.Op op, x.op_pos) |> G.e,
             fb ([ G.Arg left; G.Arg right ] @ flags) )
        |> G.e)
  | FuncDecl x -> func_decl env next x
  | ArithmCmd x ->
      Expr
        (call (x.left, x.right) C.arithm_cmd
           (Option.to_list x.x |> List_.map (arithm env)))
  | TestClause x ->
      Expr
        (call (x.left, x.right) C.test [ test_expr (in_literal_word env) x.x ])
  | DeclClause x ->
      (* The builtin ('declare', 'local', 'export', ...) is a command whose
         arguments are its flags, the names it declares and its assignments,
         as in 'declare -r a=b c'. An assignment is an Assign, which a
         pattern of an assignment matches, and a name is the variable; an
         argument of 'alias' is a word. *)
      let variant, variant_tok = x.variant in
      let arg (a : assign) : G.argument =
        match (a.naked, a.name, a.index, a.value) with
        | _ when String.equal variant "alias" ->
            G.Arg (alias_word env variant_tok a)
        | false, Some name, _, _ ->
            G.Arg (assignment env in_declaration_value name a)
        | true, Some name, None, _ -> G.Arg (id_expr name)
        | true, Some name, Some index, _ -> G.Arg (array_element env name index)
        | _, None, _, Some w -> G.Arg (word env w)
        | _, None, _, None -> G.Arg (empty_string_expr variant_tok)
      in
      let args =
        (G.Arg (string_expr (variant, variant_tok)) :: List_.map arg x.args)
        @ List_.map (prefix_assign env) x.assigns
      in
      Expr (call_args (unbracketed variant_tok) C.cmd args)
  | LetClause x ->
      (* 'let' is a builtin command whose arguments are arithmetic
         expressions. *)
      let args =
        string_expr (Tok.content_of_tok x.let_, x.let_)
        :: List_.map (arithm env) x.exprs
      in
      Expr (call (unbracketed x.let_) C.cmd args)
  | TimeClause x ->
      let args =
        Option.to_list x.stmt
        |> List_.map (fun (st : stmt) -> G.Arg (stmt_expr env next st))
      in
      let flags = if x.posix_format then [ flag_arg x.time "-p" ] else [] in
      Expr (call_args (keyword_bracketed x.time) C.time (args @ flags))
  | CoprocClause x ->
      (* the command runs asynchronously, connected to the shell by pipes
         whose file descriptors are in the array NAME *)
      let args =
        (Option.to_list x.name
        |> List_.map (fun (w : word) -> G.Arg (word env w)))
        @ [ G.Arg (stmt_expr env next x.stmt) ]
      in
      Expr (call_args (keyword_bracketed x.coproc) C.coproc args)
  (* zsh's repeat and bats' @test, which the parser does not build for
     bash *)
  | RepeatClause _
  | TestDecl _ ->
      raise Impossible

and block_stmt (env : env) (x : block) : G.stmt =
  stmt_group (x.lbrace, x.rbrace) (stmts env (Some x.rbrace) x.stmts) |> as_stmt

and if_clause (env : env) (x : if_clause) : G.stmt =
  (* pad: TODO:  use more complex CondDecl when ready? *)
  let cond_expr = stmts env x.then_pos x.cond |> block |> as_expr in
  let then_next =
    match x.else_ with
    | Some else_ -> else_.position
    | None -> x.fi_pos
  in
  let body_stmt = stmts env (Some then_next) x.then_ |> block |> as_stmt in
  let else_stmt =
    match x.else_ with
    | None -> None
    | Some ({ then_pos = None; _ } as else_) ->
        Some (stmts env (Some x.fi_pos) else_.then_ |> block |> as_stmt)
    | Some ({ then_pos = Some _; _ } as elif) -> Some (if_clause env elif)
  in
  G.s (G.If (x.position, G.Cond cond_expr, body_stmt, else_stmt))
  |> ending_at x.fi_pos

(* The body of a loop, between 'do' and 'done', or at the keyword of the loop
   when the parser recovered without them *)
and loop_body (env : env) (keyword : tok) (do_pos : tok option)
    (done_pos : tok option) (body : stmt list) : G.stmt =
  let loc =
    ( Option.value ~default:keyword do_pos,
      Option.value ~default:keyword done_pos )
  in
  stmt_group loc (stmts env done_pos body) |> as_stmt

and for_clause (env : env) (x : for_clause) : stmt_or_expr =
  let body = loop_body env x.for_pos x.do_pos x.done_pos x.do_ in
  match x.loop with
  | WordIter iter ->
      let items () : G.expr =
        G.Container (G.List, fb (List_.map (word env) iter.items)) |> G.e
      in
      let in_tk, expr =
        match (iter.in_pos, iter.lparen) with
        | Some tok, _
        | None, Some tok ->
            (tok, items ())
        | None, None ->
            (* 'for x; do' iterates over the positional parameters, "$@",
               which it does not write: an OtherExpr that a 'for x in "$@"'
               pattern does not match, with the expansion of '@', which
               is not in the source: its range is the name that receives the
               parameters *)
            let tok = Option.value ~default:x.for_pos x.do_pos in
            let name_tok =
              match (iter.name, iter.names) with
              | Some (_, name_tok), _
              | None, (_, name_tok) :: _ ->
                  name_tok
              | None, [] -> x.for_pos
            in
            (* In a program, the token of '@' is a token of the source at
               the name, so that a metavariable bound to '@' has a range; in
               a pattern, it is a fake token. The identifier is hidden: the
               prefilter (Analyze_pattern) does not require it in a
               target. *)
            let at_tok =
              match env.kind with
              | Program -> Tok.rewrap_str "@" name_tok
              | Pattern -> Tok.fake_tok name_tok "@"
            in
            let at =
              G.N (G.Id (("@", at_tok), G.empty_id_info ~hidden:true ())) |> G.e
            in
            let positional =
              call (name_tok, name_tok) C.quoted_concat
                [ call (name_tok, name_tok) C.expand [ at ] ]
            in
            ( Tok.fake_tok tok "in",
              G.OtherExpr (kind "positional_parameters" tok, [ G.E positional ])
              |> G.e )
      in
      let pat_of_name (name : lit) : G.pattern =
        G.PatId (name, G.empty_id_info ()) |> G.p
      in
      let pat =
        match (iter.name, iter.names) with
        | Some name, _ -> pat_of_name name
        | None, [ name ] -> pat_of_name name
        | None, names -> G.PatTuple (fb (List_.map pat_of_name names)) |> G.p
      in
      (* 'select' binds the name to the item that the user chooses, in a
         loop that ends at a 'break' *)
      let expr =
        if x.select then
          G.OtherExpr (kind "select" x.for_pos, [ G.E expr ]) |> G.e
        else expr
      in
      Stmt (G.For (x.for_pos, G.ForEach (pat, in_tk, expr), body) |> G.s)
  | CStyleLoop loop ->
      let header =
        match (loop.init, loop.cond, loop.post) with
        | Some (Word w), None, None when is_ellipsis_word env w ->
            G.ForEllipsis (fst (word_toks w))
        | init, cond, post ->
            let init =
              Option.to_list init
              |> List_.map (fun (e : arithm_expr) ->
                  G.ForInitExpr (arithm env e))
            in
            G.ForClassic
              (init, Option.map (arithm env) cond, Option.map (arithm env) post)
      in
      Stmt (G.For (x.for_pos, header, body) |> G.s)

and func_decl (env : env) (next : tok option) (x : func_decl) : stmt_or_expr =
  (* Each definition converts the body anew, so that no two definitions
     share the nodes of the generic AST. *)
  (* A pattern does not constrain the positional parameters, which the
     source never declares, nor the output of the function, which depends
     on the body. *)
  let fdef () : G.function_definition =
    let fparams, output_attrs =
      match env.kind with
      | Program ->
          ( [
              G.ParamPattern
                ( positional_parameters_pattern x.body,
                  G.implicit_param_classic x.position );
            ],
            [ AST_generic_helpers.command_output_attribute x.position ] )
      | Pattern -> ([ G.ParamEllipsis (Tok.fake_tok x.position "...") ], [])
    in
    {
      G.fkind = (G.Function, x.position);
      fparams = fb fparams;
      frettype = None;
      fbody = G.FBStmt (stmt env next x.body |> as_stmt);
      (* the keyword form 'function f' of a program has the attribute
         'function'; a pattern has none, so that a pattern of either form
         matches both *)
      fattrs =
        (match env.kind with
        | Program when x.rsrv_word ->
            [ G.OtherAttribute (("function", x.position), []) ]
        | Program
        | Pattern ->
            [])
        @ output_attrs;
    }
  in
  (* Function names are in another namespace than ordinary variables.
     They can't be accessed with the '$' notation. No need to prepend
     a '$' to the name like for variables. *)
  let def (name : lit) : stmt_or_expr =
    Stmt (G.DefStmt (G.basic_entity name, G.FuncDef (fdef ())) |> G.s)
  in
  match Option.to_list x.name @ x.names with
  | [ name ] -> def name
  | [] ->
      (* A zsh anonymous function runs at once with its arguments, its
         positional parameters. *)
      let args = G.Container (G.List, fb (List_.map (word env) x.args)) |> G.e in
      Expr (G.Call (G.Lambda (fdef ()) |> G.e, fb [ G.Arg args ]) |> G.e)
  | names -> List_.map def names |> block

(* The definition of an alias 'name=value', OtherExpr ("alias", [name;
   value]), the name an identifier of the namespace of aliases or a
   metavariable *)
and alias_definition (eq_tok : tok) (name : G.expr) (value : G.expr) : G.expr =
  G.OtherExpr (kind "alias" eq_tok, [ G.E name; G.E value ]) |> G.e

(* An argument of 'alias': the definition of an alias when it has a '=',
   else the word, the name of an alias to print *)
and alias_argument (env : env) (w : word) : G.expr =
  (* the parts before and after the first '=' of a literal *)
  let rec split (before : word_part list) (parts : word_part list) :
      (word_part list * tok * word_part list) option =
    match parts with
    | Lit (str, tok) :: rest
      when String.contains str '=' && Tok.is_origintok tok ->
        let i = String.index str '=' in
        let name, rest_tok = Tok.split_tok_at_bytepos i tok in
        let eq_tok, value_tok = Tok.split_tok_at_bytepos 1 rest_tok in
        let name_part =
          if i > 0 then [ Lit (String.sub str 0 i, name) ] else []
        in
        let value_part =
          if i + 1 < String.length str then
            [
              Lit (String.sub str (i + 1) (String.length str - i - 1), value_tok);
            ]
          else []
        in
        Some (List.rev before @ name_part, eq_tok, value_part @ rest)
    | part :: rest -> split (part :: before) rest
    | [] -> None
  in
  match split [] w.parts with
  | Some (name_parts, eq_tok, value_parts) ->
      let name =
        match name_parts with
        | [ Lit name ] -> id_expr name
        | [ Metavar mv ] -> id_expr mv
        | parts -> split_word env { parts }
      in
      let value =
        match value_parts with
        | [] -> empty_string_expr (Tok.empty_tok_after eq_tok)
        | parts -> split_word env { parts }
      in
      alias_definition eq_tok name value
  | None -> word env w

(* An argument of 'alias' that bash reads as a compound assignment, as
   'alias a=(b c)': the definition of the alias 'a' of the value '(b c)',
   whose literals adjacent in the source are one String, '(b', 'c)' *)
and alias_word (env : env) (variant_tok : tok) (x : assign) : G.expr =
  let lit_part ((str, tok) : lit) : word_part = Lit (str, tok) in
  let elem_parts (elem : array_elem) : G.expr list =
    Option.to_list (Option.map (arithm env) elem.index)
    @ Option.to_list (Option.map (word env) elem.value)
  in
  let value_parts : G.expr list =
    match (x.array, x.value) with
    | Some array, _ ->
        word_part env (lit_part ("(", array.lparen))
        :: List.concat_map elem_parts array.elems
        @ [ word_part env (lit_part (")", array.rparen)) ]
    | None, Some w -> [ word env w ]
    | None, None -> []
  in
  let eq_tok = Option.value ~default:variant_tok x.eq_pos in
  let value =
    match adjacent_strings value_parts with
    | [] -> empty_string_expr (Tok.empty_tok_after eq_tok)
    | [ part ] -> part
    | parts -> call (unbracketed eq_tok) C.concat parts
  in
  match x.name with
  | Some name -> alias_definition eq_tok (id_expr name) value
  | None -> value

(* [parts] where a String that ends where the next one starts in the source
   is joined with it *)
and adjacent_strings (parts : G.expr list) : G.expr list =
  List.fold_right
    (fun (part : G.expr) (acc : G.expr list) ->
      match (part.e, acc) with
      | ( G.L (G.String (_, (str1, tok1), _)),
          { e = G.L (G.String (_, (str2, tok2), _)); _ } :: rest )
        when Tok.is_origintok tok1 && Tok.is_origintok tok2
             &&
             (match
                ( Bash_parser_state.tok_span tok1,
                  Bash_parser_state.tok_span tok2 )
              with
             | Some (_, end1), Some (start2, _) -> Int.equal end1 start2
             | _ -> false) ->
          string_expr (str1 ^ str2, Tok.combine_toks tok1 [ tok2 ]) :: rest
      | _ -> part :: acc)
    parts []

(* The value of 'a[i]=v' or of the element '[i]=v' of an array, (i, v) *)
and indexed_value (env : env) (index : arithm_expr) (value : G.expr) : G.expr =
  G.Container (G.Tuple, fb [ arithm env index; value ]) |> G.e

(* The element 'a[i]' of an array *)
and array_element (env : env) (name : lit) (index : arithm_expr) : G.expr =
  G.ArrayAccess (id_expr name, fb (arithm env index)) |> G.e

(* An assignment, whose value is a word of the context [value_context] *)
and assignment (env : env) (value_context : env -> env) (name : lit)
    (x : assign) : G.expr =
  let _, name_tok = name in
  let var =
    match x.index with
    | None -> id_expr name
    | Some index -> array_element env name index
  in
  let value = assign_value (value_context env) name_tok x in
  let eq_tok = assign_tok name_tok x in
  let e =
    if x.append then G.AssignOp (var, (G.Plus, eq_tok), value)
    else G.Assign (var, eq_tok, value)
  in
  G.e e

(* The token of '=' or '+='; a naked assignment has none. *)
and assign_tok (name_tok : tok) (x : assign) : tok =
  match x.eq_pos with
  | Some tok -> tok
  | None -> Tok.fake_tok name_tok (if x.append then "+=" else "=")

and assign_value (env : env) (name_tok : tok) (x : assign) : G.expr =
  match (x.array, x.value) with
  | Some array, _ -> array_expr env array
  | None, Some w ->
      (* a '~' after a ':' of the value is expanded too *)
      let tilde_expansion =
        match env.tilde_expansion with
        | Tilde_none -> Tilde_none
        | Tilde_leading
        | Tilde_assignment
        | Tilde_after_colon ->
            Tilde_assignment
      in
      word { env with tilde_expansion } w
  | None, None ->
      empty_string_expr (Tok.empty_tok_after (assign_tok name_tok x))

(* An array, whose elements are command words *)
and array_expr (env : env) (x : array_expr) : G.expr =
  let env = in_command_word env in
  let elem (elem : array_elem) : G.expr =
    let value =
      match elem.value with
      | Some w -> word env w
      | None -> empty_string_expr (Tok.fake_tok x.rparen "")
    in
    match elem.index with
    | None -> value
    | Some index -> indexed_value env index value
  in
  G.Container (G.Array, (x.lparen, List_.map elem x.elems, x.rparen)) |> G.e

(* A word, whose brace expansions are BraceExp parts where bash performs
   brace expansion *)
and word (env : env) (w : word) : G.expr =
  match env.context with
  | Command_word
  | Declaration_value -> (
      match Bash_braces.split_braces env.src w with
      | Some split -> split_word env split
      | None -> split_word env w)
  | Pattern_word
  | Regex_word
  | Literal_word
  | Quoted_word _ ->
      split_word env w

(* A word whose braces are split *)
and split_word (env : env) (w : word) : G.expr =
  (* a leading '~' starts the word *)
  let later_parts_env =
    match env.tilde_expansion with
    | Tilde_leading -> { env with tilde_expansion = Tilde_none }
    | Tilde_assignment -> { env with tilde_expansion = Tilde_after_colon }
    | Tilde_none
    | Tilde_after_colon ->
        env
  in
  match w.parts with
  | [] -> empty_string_expr (G.fake "")
  | [ part ] -> word_part env part
  | first :: rest ->
      word_part env first :: List_.map (word_part later_parts_env) rest
      |> call (unbracketed (fst (word_toks w))) C.concat

(* A word of the kind [kind_name] of the text [lit]: a glob is the String
   of its text, which a string pattern matches (see the header); a pattern
   of pattern matching, a regular expression and a tilde word carry their
   text as a Str, which is not an expression that a pattern reaches *)
and text_word (kind_name : string) ((_, tok) as lit : lit) : G.expr =
  let text =
    if String.equal kind_name AST_generic_helpers.shell_glob_kind then
      G.E (string_expr lit)
    else G.Str (fb lit)
  in
  G.OtherExpr (kind kind_name tok, [ text ]) |> G.e

and word_part (env : env) (part : word_part) : G.expr =
  match part with
  | Lit (str, tok) when is_pattern_ellipsis env str ->
      (* occurs in unquoted concatenations e.g. ...$x or $x... and, in a
         double-quoted string, '"${foo}...${bar}"' *)
      G.Ellipsis tok |> G.e
  | Lit ((str, tok) as lit) -> (
      (* an unquoted pattern of filename expansion or of pattern matching,
         a regular expression, or a word that starts with a tilde, is not
         the string it is made of; the value of another literal is its
         text without the backslashes that quote *)
      let wrapped (kind_name : string) : G.expr = text_word kind_name lit in
      let tilde () : bool =
        match env.tilde_expansion with
        | Tilde_none -> false
        | Tilde_leading -> String.starts_with ~prefix:"~" str
        | Tilde_assignment ->
            String.starts_with ~prefix:"~" str || colon_tilde str
        | Tilde_after_colon -> colon_tilde str
      in
      (* a word that starts with a tilde is expanded, also when it is a
         glob *)
      match env.context with
      | Command_word when has_glob str && not (tilde ()) ->
          wrapped AST_generic_helpers.shell_glob_kind
      | Pattern_word when has_glob str ->
          wrapped AST_generic_helpers.shell_pattern_kind
      | Regex_word -> wrapped AST_generic_helpers.shell_regex_kind
      | Command_word
      | Declaration_value
      | Pattern_word
      | Literal_word
        when tilde () ->
          wrapped AST_generic_helpers.shell_tilde_kind
      | Command_word
      | Declaration_value
      | Pattern_word
      | Literal_word ->
          string_expr (unquote_backslashes str, tok)
      | Quoted_word quotes ->
          string_expr (remove_quoting_backslashes quotes str, tok))
  | SglQuoted x ->
      (* normalization to enable matching of e.g. 'foo' against foo. The
         value of an ANSI-C string $'...' is the text with its escapes
         decoded. *)
      let value, value_tok = x.value in
      let value = if x.dollar then Bash_lenient.ansi_c_value value else value in
      (* one token from quote to quote, so that the range of the String
         keeps the quotes (see [unquoted_ranges]) *)
      string_expr (value, Tok.combine_toks x.left [ value_tok; x.right ])
  | DblQuoted x when x.dollar ->
      call (unbracketed x.left) C.translate [ dbl_quoted env x ]
  | DblQuoted x -> dbl_quoted env x
  | ParamExp x -> param_exp env x
  | CmdSubst x ->
      let body = stmts env (Some x.right) x.stmts in
      (* '${ cmd;}' and its form that sets REPLY run in the shell itself: a
         variant whose meaning differs from that of the construct has a
         flag and its own shape *)
      let arg =
        if x.temp_file || x.reply_var then block body |> as_expr
        else G.stmt_to_expr (subshell (unbracketed x.left) body)
      in
      let flags =
        match (x.backquotes, x.temp_file, x.reply_var) with
        (* backquotes and '$(' run the same command; a pattern in
           backquotes matches both, as a pattern '$(...)' does *)
        | true, _, _ when is_pattern env -> []
        | true, _, _
        | false, true, _ ->
            [ token_flag_arg x.left ]
        | false, false, true -> [ flag_arg x.left "${|" ]
        | false, false, false -> []
      in
      call_args (x.left, x.right) C.cmd_subst (G.Arg arg :: flags)
  | ArithmExp x ->
      call (x.left, x.right) C.arithm_exp
        (Option.to_list x.x |> List_.map (arithm env))
  | ProcSubst x ->
      let name =
        match x.op with
        | Bash_token.CmdIn -> C.proc_subst
        | CmdOut -> C.proc_subst_out
        | CmdInTemp -> C.proc_subst_temp
      in
      let arg =
        G.stmt_to_expr
          (subshell (unbracketed x.op_pos) (stmts env (Some x.rparen) x.stmts))
      in
      call (x.op_pos, x.rparen) name [ arg ]
  | ExtGlob x -> (
      let tok = ext_glob_tok x in
      let lit = (Tok.content_of_tok tok, tok) in
      match env.context with
      | Command_word -> text_word AST_generic_helpers.shell_glob_kind lit
      | Pattern_word -> text_word AST_generic_helpers.shell_pattern_kind lit
      | Regex_word -> text_word AST_generic_helpers.shell_regex_kind lit
      | Declaration_value
      | Literal_word
      | Quoted_word _ ->
          string_expr lit)
  | BraceExp x ->
      let name = if x.sequence then C.brace_seq else C.brace_exp in
      call (x.lbrace, x.rbrace) name (List_.map (split_word env) x.elems)
  | Ellipsis tok -> G.Ellipsis tok |> G.e
  | Metavar mv -> id_expr mv
  | Named_ellipsis mv -> id_expr mv
  | Deep_ellipsis (open_, w, close) ->
      G.DeepEllipsis (open_, word env w, close) |> G.e

(* The parts of a double-quoted string or of the body of a here-document. *)
and dbl_quoted (env : env) (x : dbl_quoted) : G.expr =
  match x.parts with
  | [ Lit (str, tok) ] when not (is_pattern_ellipsis env str) ->
      (* normalization to enable matching of e.g. "foo" against foo. The
         brackets are the quotes, which [unquoted_ranges] leaves out of the
         range of the String. *)
      G.L
        (G.String
           ( x.left,
             (remove_quoting_backslashes quoted_in_double_quotes str, tok),
             x.right ))
      |> G.e
  | parts -> (
      (* The parser ends a literal at a line continuation, which bash
         removes, and at a '$' that begins no expansion: the String of a
         word of literals only holds their concatenation, with a token over
         the source text from the first literal to the last. *)
      let literal (part : word_part) : (string * (int * int)) option =
        match part with
        | Lit (str, tok)
          when Tok.is_origintok tok && not (is_pattern_ellipsis env str) ->
            Option.map
              (fun (span : int * int) -> (str, span))
              (Bash_parser_state.tok_span tok)
        | _ -> None
      in
      let literals = List.filter_map literal parts in
      match literals with
      | (_, (start, _)) :: second :: rest
        when Int.equal (List.length literals) (List.length parts) ->
          let _, (_, end_) = last_of second rest in
          let value =
            literals
            |> List_.map (fun ((str, _) : string * (int * int)) ->
                   remove_quoting_backslashes quoted_in_double_quotes str)
            |> String.concat ""
          in
          G.L
            (G.String
               (x.left, (value, Bash_source.tok env.src ~start ~end_), x.right))
          |> G.e
      | _ -> quoted_parts env quoted_in_double_quotes (x.left, x.right) parts)

(* The parts of a double-quoted string or of the body of a here-document,
   where a backslash quotes the characters that [quotes] holds of *)
and quoted_parts (env : env) (quotes : char -> bool) (loc : tok * tok)
    (parts : word_part list) : G.expr =
  let env = in_quotes quotes env in
  match parts with
  | [ Lit (str, tok) ] when not (is_pattern_ellipsis env str) ->
      (* normalization to enable matching of e.g. "foo" against foo *)
      string_expr (remove_quoting_backslashes quotes str, tok)
  | parts -> List_.map (word_part env) parts |> call loc C.quoted_concat

(*
   '$' followed by a variable to transform and expand into a list.
   We treat this as a function call.
*)
and param_exp (env : env) (x : param_exp) : G.expr =
  (* zsh's modifiers and '${=a}', '${~a}', '${^a}', which the parser does
     not build for bash *)
  (match (x.modifiers, x.split, x.glob_subst, x.rc_expand) with
  | [], OptUnset, OptUnset, OptUnset -> ()
  | _ :: _, _, _, _
  | _, (OptOn | OptOff), _, _
  | _, _, (OptOn | OptOff), _
  | _, _, _, (OptOn | OptOff) ->
      raise Impossible);
  let start, _ = param_exp_toks x in
  let param =
    match (x.param, x.nested_param) with
    | Some name, _ -> id_expr name
    | None, Some part -> word_part env part
    | None, None -> empty_string_expr (Tok.fake_tok start "")
  in
  let param =
    List.fold_left
      (fun (e : G.expr) (index : arithm_expr) ->
        G.ArrayAccess (e, fb (arithm env index)) |> G.e)
      param
      (Option.to_list x.index @ x.subscripts)
  in
  (* '${#a}' expands to the length of the value of 'a', not to that value.
     The '#' immediately follows the '${'. *)
  let param =
    if x.length then
      let hash_tok =
        match x.dollar with
        | Some dollar -> Tok.tok_add_s "#" (Tok.empty_tok_after dollar)
        | None -> Tok.fake_tok start "#"
      in
      G.opcall (G.Length, hash_tok) [ param ]
    else param
  in
  (* '${!a}' expands to the value of the variable whose name is the value
     of 'a', except in '${!prefix*}', the names of the variables that
     start with 'prefix', and '${!a[@]}', the keys of the array 'a' *)
  let callee, param =
    match (x.names, x.excl, x.param, x.index) with
    | Some _, _, Some name, _ -> (C.var_names, string_expr name)
    | None, true, _, Some (Word { parts = [ Lit (("@" | "*"), _) ] }) ->
        (C.array_keys, param)
    | _, true, _, _ ->
        let bang_tok =
          match x.dollar with
          | Some dollar -> Tok.tok_add_s "!" (Tok.empty_tok_after dollar)
          | None -> Tok.fake_tok start "!"
        in
        (C.expand, G.DeRef (bang_tok, param) |> G.e)
    | _, false, _, _ -> (C.expand, param)
  in
  (* the brackets of the call are '$' or '${' and '}', which are not
     tokens of its arguments *)
  let brackets =
    ( Option.value ~default:(fst (unbracketed start)) x.dollar,
      Option.value ~default:(snd (unbracketed start)) x.rbrace )
  in
  if naked_index x then param
  else call_args brackets callee (G.Arg param :: param_exp_operators env start x)

and param_exp_operators (env : env) (tok : tok) (x : param_exp) :
    G.argument list =
  let flag (set : bool) (key : string) : G.argument list =
    if set then [ flag_arg tok key ] else []
  in
  (* the words of the operators, in which bash performs no brace
     expansion *)
  let opt_word (context : env -> env) (w : word option) : G.expr =
    match w with
    | Some w -> split_word (context env) w
    | None -> empty_string_expr (Tok.fake_tok tok "")
  in
  (* a word that is the value of the expansion, which bash expands as the
     word that the expansion is in: a pattern of filename expansion in an
     unquoted command word, of pattern matching in a pattern *)
  let in_result_word (env : env) : env =
    match env.context with
    | Command_word
    | Pattern_word ->
        env
    | Declaration_value
    | Regex_word
    | Literal_word
    | Quoted_word _ ->
        in_literal_word env
  in
  let opt_arithm (e : arithm_expr option) : G.expr =
    match e with
    | Some e -> arithm env e
    | None -> empty_string_expr (Tok.fake_tok tok "")
  in
  let flags =
    match x.flags with
    | Some (flags, flags_tok) -> [ flag_arg flags_tok ("(" ^ flags ^ ")") ]
    | None -> []
  in
  let slice =
    match x.slice with
    | None -> []
    | Some { offset; length = None } -> [ kwd_arg tok ":" (opt_arithm offset) ]
    | Some { offset; length = Some length } ->
        let value =
          G.Container (G.Tuple, fb [ opt_arithm offset; arithm env length ])
          |> G.e
        in
        [ kwd_arg tok ":" value ]
  in
  let repl =
    match x.repl with
    | None -> []
    | Some { all; orig; with_ } ->
        let value =
          G.Container
            ( G.Tuple,
              fb
                [ opt_word in_pattern_word orig; opt_word in_result_word with_ ]
            )
          |> G.e
        in
        [ kwd_arg tok (if all then "//" else "/") value ]
  in
  let names =
    match x.names with
    | None -> []
    | Some op ->
        [
          flag_arg tok
            (Bash_token.to_string (Bash_token.token_of_par_names_operator op));
        ]
  in
  let exp =
    match x.exp with
    | None -> []
    | Some { op; word } ->
        let key =
          Bash_token.to_string (Bash_token.token_of_par_exp_operator op)
        in
        let context =
          match op with
          | RemSmallSuffix
          | RemLargeSuffix
          | RemSmallPrefix
          | RemLargePrefix
          | MatchEmpty
          | UpperFirst
          | UpperAll
          | LowerFirst
          | LowerAll ->
              in_pattern_word
          | AlternateUnset
          | AlternateUnsetOrNull
          | DefaultUnset
          | DefaultUnsetOrNull
          | AssignUnset
          | AssignUnsetOrNull ->
              in_result_word
          | ErrorUnset
          | ErrorUnsetOrNull
          | ArrayExclude
          | ArrayIntersect
          | OtherParamOps
          | Star ->
              in_literal_word
        in
        [ kwd_arg tok key (opt_word context word) ]
  in
  flags @ flag x.width "%" @ flag x.is_set "+" @ slice @ repl @ names @ exp

and arithm (env : env) (x : arithm_expr) : G.expr =
  match x with
  | BinaryArithm b -> binary_arithm env b
  | UnaryArithm u -> (
      let operand = arithm env u.x in
      let incr_decr (kind : G.incr_decr) : G.expr =
        let fix = if u.post then G.Postfix else G.Prefix in
        G.Call
          ( G.IdSpecial (G.IncrDecr (kind, fix), u.op_pos) |> G.e,
            fb [ G.Arg operand ] )
        |> G.e
      in
      match u.op with
      | Bash_token.Not -> G.opcall (G.Not, u.op_pos) [ operand ]
      | BitNegation -> G.opcall (G.BitNot, u.op_pos) [ operand ]
      | Inc -> incr_decr G.Incr
      | Dec -> incr_decr G.Decr
      | Plus -> G.opcall (G.Plus, u.op_pos) [ operand ]
      | Minus -> G.opcall (G.Minus, u.op_pos) [ operand ])
  | ParenArithm p -> arithm env p.x
  (* zsh's subscript flags, which the parser does not build for bash *)
  | FlagsArithm _ -> raise Impossible
  | CallArithm c ->
      let args =
        List_.map (fun (e : arithm_expr) -> G.Arg (arithm env e)) c.args
      in
      G.Call (id_expr c.name, (c.lparen, args, c.rparen)) |> G.e
  | Word w -> arithm_word env w

(* In an arithmetic expression, a bare word is a variable or a number. *)
and arithm_word (env : env) (w : word) : G.expr =
  match w.parts with
  | [ Lit (str, tok) ]
    when (not (String.equal str ""))
         && Char.Ascii.is_digit str.[0] ->
      (* 'base#n' has no generic representation of its value. *)
      let value =
        if String.contains str '#' then (None, tok)
        else Parsed_int.parse_c_octal (str, tok)
      in
      G.L (G.Int value) |> G.e
  | [ Lit ((str, _) as name) ] when Bash_parser_state.valid_name str ->
      id_expr name
  | _ -> word env w

and binary_arithm (env : env) (b : binary_arithm) : G.expr =
  let x = arithm env b.x in
  let assign_op (op : G.operator) : G.expr =
    G.AssignOp (x, (op, b.op_pos), arithm env b.y) |> G.e
  in
  let binary (op : G.operator) : G.expr =
    G.opcall (op, b.op_pos) [ x; arithm env b.y ]
  in
  match b.op with
  | Bash_token.Add -> binary G.Plus
  | Sub -> binary G.Minus
  | Mul -> binary G.Mult
  | Quo -> binary G.Div
  | Rem -> binary G.Mod
  | Pow -> binary G.Pow
  | Eql -> binary G.Eq
  | Gtr -> binary G.Gt
  | Lss -> binary G.Lt
  | Neq -> binary G.NotEq
  | Leq -> binary G.LtE
  | Geq -> binary G.GtE
  | And -> binary G.BitAnd
  | Or -> binary G.BitOr
  | Xor -> binary G.BitXor
  | Shr -> binary G.ASR
  | Shl -> binary G.LSL
  | AndArit -> binary G.And
  | OrArit -> binary G.Or
  | XorBool -> binary G.Xor
  | Comma -> G.Seq [ x; arithm env b.y ] |> G.e
  (* 'a ? b : c' is a '?' whose right operand is a ':' *)
  | TernQuest -> (
      match b.y with
      | BinaryArithm { op = TernColon; x = y1; y = y2; _ } ->
          G.Conditional (x, arithm env y1, arithm env y2) |> G.e
      | y -> G.OtherExpr (("?", b.op_pos), [ G.E x; G.E (arithm env y) ]) |> G.e
      )
  | TernColon ->
      G.OtherExpr ((":", b.op_pos), [ G.E x; G.E (arithm env b.y) ]) |> G.e
  | Assgn -> G.Assign (x, b.op_pos, arithm env b.y) |> G.e
  | AddAssgn -> assign_op G.Plus
  | SubAssgn -> assign_op G.Minus
  | MulAssgn -> assign_op G.Mult
  | QuoAssgn -> assign_op G.Div
  | RemAssgn -> assign_op G.Mod
  | AndAssgn -> assign_op G.BitAnd
  | OrAssgn -> assign_op G.BitOr
  | XorAssgn -> assign_op G.BitXor
  | ShlAssgn -> assign_op G.LSL
  | ShrAssgn -> assign_op G.ASR
  | AndBoolAssgn -> assign_op G.And
  | OrBoolAssgn -> assign_op G.Or
  | XorBoolAssgn -> assign_op G.Xor
  | PowAssgn -> assign_op G.Pow

(* The logical operators and '=~' have a generic equivalent. The other
   operators of a test are carried as the kind of an OtherExpr. *)
and test_expr (env : env) (x : test_expr) : G.expr =
  match x with
  | BinaryTest b -> (
      let left = test_expr env b.x in
      let right =
        match b.op with
        | Bash_token.TsMatch
        | TsMatchShort
        | TsNoMatch ->
            test_expr (in_pattern_word env) b.y
        | TsReMatch -> test_expr (in_regex_word env) b.y
        | TsNewer
        | TsOlder
        | TsDevIno
        | TsEql
        | TsNeq
        | TsLeq
        | TsGeq
        | TsLss
        | TsGtr
        | AndTest
        | OrTest
        | TsBefore
        | TsAfter ->
            test_expr env b.y
      in
      match b.op with
      | Bash_token.AndTest -> G.opcall (G.And, b.op_pos) [ left; right ]
      | OrTest -> G.opcall (G.Or, b.op_pos) [ left; right ]
      | TsReMatch -> G.opcall (G.RegexpMatch, b.op_pos) [ left; right ]
      | op ->
          let kind =
            Bash_token.to_string (Bash_token.token_of_bin_test_operator op)
          in
          G.OtherExpr ((kind, b.op_pos), [ G.E left; G.E right ]) |> G.e)
  | UnaryTest u -> (
      let operand = test_expr env u.x in
      match u.op with
      | Bash_token.TsNot -> negate_expr u.op_pos operand
      | op ->
          let kind =
            Bash_token.to_string (Bash_token.token_of_un_test_operator op)
          in
          G.OtherExpr ((kind, u.op_pos), [ G.E operand ]) |> G.e)
  | ParenTest p -> test_expr env p.x
  | Word w -> word env w

(* A double-quoted word without expansions is a String whose brackets are
   its quotes, and only such a String has brackets that are tokens of the
   source. The range of each statement and expression is computed, with the
   quotes, before the traversal reaches the nodes below it; the range of
   each such String is then set to the text between its quotes. A
   metavariable bound to the word has that text, and the statements and
   expressions around the word keep the quotes in their ranges. A span of
   arguments, which has no range of its own, starts or ends at the text
   between the quotes of a word at its edge. *)
let unquoted_ranges (program : G.program) : unit =
  let visitor =
    object
      inherit [_] G.iter_no_id_info as super

      method! visit_stmt (env : unit) (st : G.stmt) =
        ignore (AST_generic_helpers.range_of_any_opt (G.S st));
        super#visit_stmt env st

      method! visit_expr (env : unit) (e : G.expr) =
        ignore (AST_generic_helpers.range_of_any_opt (G.E e));
        (match e.e with
        | G.L (G.String (open_, (_, tok), close))
          when Tok.is_origintok open_ && Tok.is_origintok close
               && Tok.is_origintok tok ->
            let loc = Tok.unsafe_loc_of_tok tok in
            e.e_range <- Some (loc, loc)
        | _ -> ());
        super#visit_expr env e
    end
  in
  visitor#visit_program () program

let program_with_env (kind : AST_bash.input_kind) (src : Bash_source.t)
    (x : file) : G.program =
  let program =
    stmts
      {
        kind;
        context = Command_word;
        tilde_expansion = Tilde_leading;
        src;
        variables = lazy (variables_of_stmts no_variables x.stmts);
      }
      None x.stmts
    |> List_.map as_stmt
  in
  (match kind with
  | Program -> unquoted_ranges program
  | Pattern -> ());
  program

(*****************************************************************************)
(* Entry points *)
(*****************************************************************************)

(*
   Unwrap the pattern tree as much as possible to maximize matches.

   For example, 'echo' is parsed as a list of statements but occurs
   in the target program as a single stmt ('If' branch) or as an expr
   ('If' condition). Unwrapping into an expr allows the expr to match those
   cases.
*)
let any (src : Bash_source.t) (x : file) : G.any =
  let env =
    {
      kind = Pattern;
      context = Command_word;
      tilde_expansion = Tilde_leading;
      src;
      variables = Lazy.from_val no_variables;
    }
  in
  match x.stmts with
  | [
   {
     cmd = Some (CallExpr { assigns = []; args = [ w ] });
     redirs = [];
     negated = false;
     background = false;
     coprocess = false;
     disown = false;
     semicolon = None;
     _;
   };
  ] ->
      (* This is necessary so that a pattern 'foo' is not translated into
         a function/command call. *)
      G.E (word env w)
  | _ -> (
      match program_with_env env.kind src x with
      | [ { G.s = G.ExprStmt (e, _semicolon); _ } ] -> G.E e
      | [ stmt ] -> G.S stmt
      | stmts -> G.Ss stmts)

let program (src : Bash_source.t) (x : file) : G.program =
  program_with_env Program src x
