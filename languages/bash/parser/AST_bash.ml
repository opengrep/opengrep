(* Port of mvdan/sh syntax/nodes.go. See README.md in this directory.

   Each Go struct is a record and each Go interface is a variant with one
   constructor per implementing struct, in upstream order. A Go [Pos]
   field is a [tok] covering the source bytes of the token at that
   position, or a [tok option] when upstream allows the position to be
   invalid. A position that upstream recovers after a syntax error is a
   fake token. A Go [*Lit] is a [lit]: the literal's value and a token
   covering its source bytes, which differ when the literal contains
   removed line continuations. Comments are not kept. *)

[@@@warning "-30"]

type tok = Tok.t [@@deriving show]
type 'a wrap = 'a * tok [@@deriving show]

(* A Go [*Lit]: [Value], and a token from [ValuePos] to [ValueEnd]. *)
type lit = string wrap [@@deriving show]

(* Input kinds. A pattern adds the opengrep pattern constructs below. *)
type input_kind = Program | Pattern [@@deriving show { with_path = false }]

type opt_state = OptUnset | OptOn | OptOff
[@@deriving show { with_path = false }]

type file = { stmts : stmt list }

and stmt = {
  position : tok;
  mutable semicolon : tok option; (* ';', '&', or '|&', if any *)
  mutable negated : bool; (* ! stmt *)
  mutable repeated_negations : tok list;
      (* the [!] after the first, with Lenient, as in [! ! stmt] *)
  mutable background : bool; (* stmt & *)
  mutable coprocess : bool; (* mksh's |& *)
  mutable disown : bool; (* zsh's &| or &! *)
  mutable cmd : command option;
  mutable redirs : redirect list; (* stmt >a <b *)
}

and command =
  | CallExpr of call_expr
  | IfClause of if_clause
  | WhileClause of while_clause
  | ForClause of for_clause
  | RepeatClause of repeat_clause
  | CaseClause of case_clause
  | Block of block
  | TryClause of try_clause
  | Subshell of subshell
  | BinaryCmd of binary_cmd
  | FuncDecl of func_decl
  | ArithmCmd of arithm_cmd
  | TestClause of test_clause
  | DeclClause of decl_clause
  | LetClause of let_clause
  | TimeClause of time_clause
  | CoprocClause of coproc_clause
  | TestDecl of test_decl

and assign = {
  append : bool; (* += *)
  naked : bool; (* without '=' *)
  eq_pos : tok option; (* '=' or '+='; unset if naked *)
  name : lit option;
  index : arithm_expr option; (* [i], ["k"] *)
  value : word option; (* =val *)
  array : array_expr option; (* =(arr) *)
}

and redirect = {
  op_pos : tok;
  mutable close_pos : tok option;
      (* closing word of a here-document; unset if it ended at EOF or a
         backquote *)
  op : Bash_token.redir_operator;
  n : lit option; (* fd>, or {varname}> *)
  word : word; (* >word *)
  mutable hdoc : word option; (* here-document body *)
}

and call_expr = {
  assigns : assign list; (* a=x b=y args *)
  mutable args : word list;
}

and subshell = { lparen : tok; rparen : tok; stmts : stmt list }
and block = { lbrace : tok; rbrace : tok; stmts : stmt list }
and try_clause = { try_ : block; always_pos : tok; always : block }

and if_clause = {
  position : tok; (* the starting "if", "elif", or "else" token *)
  then_pos : tok option; (* "then", unset if this is an "else" *)
  fi_pos : tok; (* "fi", shared with [else_] if any *)
  cond : stmt list;
  then_ : stmt list;
  else_ : if_clause option; (* an "elif" or an "else" *)
}

and while_clause = {
  while_pos : tok;
  do_pos : tok option;
  done_pos : tok option;
  until : bool;
  braces : bool; (* zsh's form with { } instead of do/done *)
  short : bool; (* zsh's form with a single statement and no do/done *)
  cond : stmt list;
  do_ : stmt list;
}

and for_clause = {
  for_pos : tok;
  do_pos : tok option;
  done_pos : tok option;
  select : bool;
  foreach : bool; (* zsh's form `foreach name (words) list end` *)
  braces : bool; (* form with { } instead of do/done *)
  short : bool; (* zsh's form with a single statement and no do/done *)
  loop : loop;
  do_ : stmt list;
}

and repeat_clause = {
  repeat_pos : tok;
  do_pos : tok option;
  done_pos : tok option;
  braces : bool;
  short : bool;
  count : word;
  do_ : stmt list;
}

and loop = WordIter of word_iter | CStyleLoop of c_style_loop

and word_iter = {
  (* Only one of [name] and [names] is set. *)
  name : lit option;
  names : lit list; (* many names with zsh *)
  in_pos : tok option; (* "in" *)
  lparen : tok option; (* zsh's form `for name (words)`, without "in" *)
  rparen : tok option;
  items : word list;
}

and c_style_loop = {
  lparen : tok;
  rparen : tok;
  init : arithm_expr option;
  cond : arithm_expr option;
  post : arithm_expr option;
}

and binary_cmd = {
  op_pos : tok;
  op : Bash_token.bin_cmd_operator;
  x : stmt;
  y : stmt;
}

and func_decl = {
  position : tok;
  rsrv_word : bool; (* non-posix "function f" style *)
  parens : bool; (* with () parentheses *)
  (* Only one of [name] and [names] is set; neither for a zsh anonymous
     function. *)
  name : lit option;
  names : lit list;
  body : stmt;
  args : word list; (* arguments to a zsh anonymous function *)
}

and word = { parts : word_part list }

and word_part =
  | Lit of lit
  | SglQuoted of sgl_quoted
  | DblQuoted of dbl_quoted
  | ParamExp of param_exp
  | CmdSubst of cmd_subst
  | ArithmExp of arithm_exp
  | ProcSubst of proc_subst
  | ExtGlob of ext_glob
  | BraceExp of brace_exp
  (* Pattern constructs of opengrep, only produced with [Pattern]. *)
  | Ellipsis of tok (* ... *)
  | Metavar of string wrap (* $X *)
  | Named_ellipsis of string wrap (* $...X *)
  | Deep_ellipsis of tok * word * tok (* <... x ...> *)

and sgl_quoted = {
  left : tok;
  right : tok;
  dollar : bool; (* $'' *)
  value : string wrap; (* the token covers the bytes between the quotes *)
}

and dbl_quoted = {
  left : tok;
  right : tok;
  dollar : bool; (* $"" *)
  parts : word_part list;
}

and cmd_subst = {
  left : tok;
  right : tok;
  stmts : stmt list;
  backquotes : bool; (* deprecated `foo` *)
  temp_file : bool; (* ${ foo;} *)
  reply_var : bool; (* ${ followed by a pipe, foo;} *)
}

and param_exp = {
  dollar : tok option; (* unset for a naked index inside arithmetic *)
  mutable rbrace : tok option;
  short : bool; (* $a instead of ${a} *)
  mutable flags : lit option; (* ${(flags)a} with zsh *)
  (* Only one of these is set. *)
  mutable excl : bool; (* ${!a} *)
  mutable length : bool; (* ${#a} *)
  mutable width : bool; (* mksh's ${%a} *)
  mutable is_set : bool; (* ${+a} with zsh *)
  split : opt_state; (* ${=a} / ${==a} with zsh *)
  glob_subst : opt_state; (* ${~a} / ${~~a} with zsh *)
  rc_expand : opt_state; (* ${^a} / ${^^a} with zsh *)
  (* Only one of [param] and [nested_param] is set, or neither with zsh
     when the name is omitted. *)
  mutable param : lit option;
  mutable nested_param : word_part option;
  mutable index : arithm_expr option; (* ${a[i]}, ${a["k"]} *)
  mutable subscripts : arithm_expr list;
  (* further zsh subscripts, ${a[1][2]} *)
  (* Only one of these is set. *)
  modifiers : lit list; (* ${a:h2} with zsh *)
  mutable slice : slice option; (* ${a:x:y} *)
  mutable repl : replace option; (* ${a/x/y} *)
  mutable names : Bash_token.par_names_operator option;
      (* ${!prefix*} or ${!prefix@} *)
  mutable exp : expansion option; (* ${a:-b}, ${a#b}, etc *)
}

and slice = { offset : arithm_expr option; length : arithm_expr option }
and replace = { all : bool; orig : word option; with_ : word option }
and expansion = { op : Bash_token.par_exp_operator; word : word option }

and arithm_exp = {
  left : tok;
  right : tok;
  bracket : bool; (* deprecated $[expr] form *)
  unsigned : bool; (* mksh's $((# expr)) *)
  x : arithm_expr option; (* unset for $(( )), which bash allows *)
}

and arithm_cmd = {
  left : tok;
  right : tok;
  unsigned : bool; (* mksh's ((# expr)) *)
  x : arithm_expr option; (* unset for (( )), which bash allows *)
}

and arithm_expr =
  | BinaryArithm of binary_arithm
  | UnaryArithm of unary_arithm
  | ParenArithm of paren_arithm
  | FlagsArithm of flags_arithm
  | CallArithm of call_arithm
  | Word of word

and binary_arithm = {
  op_pos : tok;
  op : Bash_token.bin_arit_operator;
  x : arithm_expr;
  y : arithm_expr;
}

and unary_arithm = {
  op_pos : tok;
  op : Bash_token.un_arit_operator;
  post : bool;
  x : arithm_expr;
}

and paren_arithm = { lparen : tok; rparen : tok; x : arithm_expr }
and flags_arithm = { flags : lit; x : arithm_expr option }

and call_arithm = {
  name : lit;
  lparen : tok;
  rparen : tok;
  args : arithm_expr list;
}

and case_clause = {
  case : tok;
  in_ : tok;
  esac : tok;
  braces : bool; (* deprecated mksh form with braces instead of in/esac *)
  word : word;
  items : case_entry list;
}

and case_item = {
  op : Bash_token.case_operator;
  op_pos : tok option; (* unset if it was finished by "esac" *)
  lparen : tok option; (* unset if the patterns have no opening "(" *)
  patterns : word list;
  stmts : stmt list;
}

and case_entry =
  | Case_item of case_item
  (* Pattern: an ellipsis in place of case items, as in
     [case $X in ... esac] *)
  | Case_ellipsis of tok

and test_clause = { left : tok; right : tok; x : test_expr }

and test_expr =
  | BinaryTest of binary_test
  | UnaryTest of unary_test
  | ParenTest of paren_test
  | Word of word

and binary_test = {
  op_pos : tok;
  op : Bash_token.bin_test_operator;
  x : test_expr;
  y : test_expr;
}

and unary_test = {
  op_pos : tok;
  op : Bash_token.un_test_operator;
  x : test_expr;
}

and paren_test = { lparen : tok; rparen : tok; x : test_expr }

and decl_clause = {
  variant : lit;
      (* "declare", "local", "export", "readonly", "typeset", or "nameref" *)
  args : assign list;
  assigns : assign list; (* prefix assignments, "a=x declare b=y" *)
}

and array_expr = { lparen : tok; rparen : tok; elems : array_elem list }
and array_elem = { index : arithm_expr option; value : word option }
and ext_glob = { op_pos : tok; op : Bash_token.glob_operator; pattern : lit }

and proc_subst = {
  op_pos : tok;
  rparen : tok;
  op : Bash_token.proc_operator;
  stmts : stmt list;
}

and time_clause = { time : tok; posix_format : bool; stmt : stmt option }
and coproc_clause = { coproc : tok; name : word option; stmt : stmt }
and let_clause = { let_ : tok; exprs : arithm_expr list }

and brace_exp = {
  lbrace : tok;
  rbrace : tok;
  sequence : bool; (* {x..y[..incr]} instead of {x,y[,...]} *)
  elems : word list;
}

and test_decl = { position : tok; description : word; body : stmt }
[@@deriving show { with_path = false }]

(* A parameter expansion which holds no parameter, operator or flag yet: a
   new record each time, as its fields are mutable. *)
let new_param_exp ~(dollar : tok option) ~(short : bool) : param_exp =
  {
    dollar;
    rbrace = None;
    short;
    flags = None;
    excl = false;
    length = false;
    width = false;
    is_set = false;
    split = OptUnset;
    glob_subst = OptUnset;
    rc_expand = OptUnset;
    param = None;
    nested_param = None;
    index = None;
    subscripts = [];
    modifiers = [];
    slice = None;
    repl = None;
    names = None;
    exp = None;
  }

(* nakedIndex: arr[x] inside arithmetic, without a leading '$'. *)
let naked_index (pe : param_exp) : bool =
  pe.short && Option.is_some pe.index && Option.is_none pe.dollar
