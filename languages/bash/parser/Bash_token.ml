(* Port of mvdan/sh syntax/tokens.go. See README.md in this directory. *)

type token =
  | IllegalTok
  | EOF
  | Newl
  | Lit
  | LitWord
  | LitRedir
  (* Token values beyond this point stringify as exact source. *)
  | SglQuote (* ' *)
  | DblQuote (* double quote *)
  | BckQuote (* ` *)
  | And (* & *)
  | AndAnd (* && *)
  | OrOr (* || *)
  | Or (* | *)
  | OrAnd (* |& *)
  | AndPipe (* &| *)
  | AndBang (* &! *)
  | Dollar (* $ *)
  | DollSglQuote (* $' *)
  | DollDblQuote (* dollar and double quote *)
  | DollBrace (* ${ *)
  | DollBrack (* $[ *)
  | DollParen (* $( *)
  | DollDblParen (* $(( *)
  | LeftBrace (* { *)
  | LeftBrack (* [ *)
  | DblLeftBrack (* [[ *)
  | LeftParen (* ( *)
  | DblLeftParen (* (( *)
  | RightBrace (* } *)
  | RightBrack (* ] *)
  | DblRightBrack (* ]] *)
  | RightParen (* ) *)
  | DblRightParen (* )) *)
  | Semicolon (* ; *)
  | DblSemicolon (* ;; *)
  | SemiAnd (* ;& *)
  | DblSemiAnd (* ;;& *)
  | SemiOr (* ;| *)
  | ExclMark (* ! *)
  | Tilde (* ~ *)
  | AddAdd (* ++ *)
  | SubSub (* -- *)
  | Star (* * *)
  | Power (* ** *)
  | Equal (* == *)
  | Nequal (* != *)
  | Lequal (* <= *)
  | Gequal (* >= *)
  | AddAssgn (* += *)
  | SubAssgn (* -= *)
  | MulAssgn (* *= *)
  | QuoAssgn (* /= *)
  | RemAssgn (* %= *)
  | AndAssgn (* &= *)
  | OrAssgn (* |= *)
  | XorAssgn (* ^= *)
  | ShlAssgn (* <<= *)
  | ShrAssgn (* >>= *)
  | AndBoolAssgn (* &&= *)
  | OrBoolAssgn (* ||= *)
  | XorBoolAssgn (* ^^= *)
  | PowAssgn (* **= *)
  | RdrOut (* > *)
  | AppOut (* >> *)
  | RdrIn (* < *)
  | RdrInOut (* <> *)
  | DplIn (* <& *)
  | DplOut (* >& *)
  | RdrClob (* >| *)
  | AppClob (* >>| *)
  | Hdoc (* << *)
  | DashHdoc (* <<- *)
  | WordHdoc (* <<< *)
  | RdrAll (* &> *)
  | RdrAllClob (* &>| *)
  | AppAll (* &>> *)
  | AppAllClob (* &>>| *)
  | CmdIn (* <( *)
  | AssgnParen (* =( *)
  | CmdOut (* >( *)
  | Plus (* + *)
  | ColPlus (* :+ *)
  | Minus (* - *)
  | ColMinus (* :- *)
  | Quest (* ? *)
  | ColQuest (* :? *)
  | Assgn (* = *)
  | ColAssgn (* := *)
  | Perc (* % *)
  | DblPerc (* %% *)
  | Hash (* # *)
  | DblHash (* ## *)
  | ColHash (* :# *)
  | ColPipe (* :| *)
  | ColStar (* :* *)
  | Caret (* ^ *)
  | DblCaret (* ^^ *)
  | Comma (* , *)
  | DblComma (* ,, *)
  | At (* @ *)
  | Slash (* / *)
  | DblSlash (* // *)
  | Period (* . *)
  | Colon (* : *)
  | TsExists (* -e *)
  | TsRegFile (* -f *)
  | TsDirect (* -d *)
  | TsCharSp (* -c *)
  | TsBlckSp (* -b *)
  | TsNmPipe (* -p *)
  | TsSocket (* -S *)
  | TsSmbLink (* -L *)
  | TsSticky (* -k *)
  | TsGIDSet (* -g *)
  | TsUIDSet (* -u *)
  | TsGrpOwn (* -G *)
  | TsUsrOwn (* -O *)
  | TsModif (* -N *)
  | TsRead (* -r *)
  | TsWrite (* -w *)
  | TsExec (* -x *)
  | TsNoEmpty (* -s *)
  | TsFdTerm (* -t *)
  | TsEmpStr (* -z *)
  | TsNempStr (* -n *)
  | TsOptSet (* -o *)
  | TsVarSet (* -v *)
  | TsRefVar (* -R *)
  | TsReMatch (* =~ *)
  | TsNewer (* -nt *)
  | TsOlder (* -ot *)
  | TsDevIno (* -ef *)
  | TsEql (* -eq *)
  | TsNeq (* -ne *)
  | TsLeq (* -le *)
  | TsGeq (* -ge *)
  | TsLss (* -lt *)
  | TsGtr (* -gt *)
  | GlobQuest (* ?( *)
  | GlobStar (* *( *)
  | GlobPlus (* +( *)
  | GlobAt (* @( *)
  | GlobExcl (* !( *)
[@@deriving show { with_path = false }, eq]

let is_lit (t : token) : bool =
  match t with
  | Lit
  | LitWord
  | LitRedir ->
      true
  | _ -> false

(* The tokens which start a word, as the cases of [gotStmtPipe] and
   [callExpr] which read one; a [BckQuote] may end a command substitution
   instead. *)
let starts_word (t : token) : bool =
  match t with
  | BckQuote
  | Lit
  | DollBrace
  | DollDblParen
  | DollParen
  | Dollar
  | CmdIn
  | AssgnParen
  | CmdOut
  | SglQuote
  | DollSglQuote
  | DblQuote
  | DollDblQuote
  | DollBrack
  | GlobQuest
  | GlobStar
  | GlobPlus
  | GlobAt
  | GlobExcl ->
      true
  | _ -> false

(* The source text of a token, as printed by upstream's generated
   token_string.go. *)
let to_string (t : token) : string =
  match t with
  | IllegalTok -> "illegalTok"
  | EOF -> "EOF"
  | Newl -> "Newl"
  | Lit -> "Lit"
  | LitWord -> "LitWord"
  | LitRedir -> "LitRedir"
  | SglQuote -> "'"
  | DblQuote -> "\""
  | BckQuote -> "`"
  | And -> "&"
  | AndAnd -> "&&"
  | OrOr -> "||"
  | Or -> "|"
  | OrAnd -> "|&"
  | AndPipe -> "&|"
  | AndBang -> "&!"
  | Dollar -> "$"
  | DollSglQuote -> "$'"
  | DollDblQuote -> "$\""
  | DollBrace -> "${"
  | DollBrack -> "$["
  | DollParen -> "$("
  | DollDblParen -> "$(("
  | LeftBrace -> "{"
  | LeftBrack -> "["
  | DblLeftBrack -> "[["
  | LeftParen -> "("
  | DblLeftParen -> "(("
  | RightBrace -> "}"
  | RightBrack -> "]"
  | DblRightBrack -> "]]"
  | RightParen -> ")"
  | DblRightParen -> "))"
  | Semicolon -> ";"
  | DblSemicolon -> ";;"
  | SemiAnd -> ";&"
  | DblSemiAnd -> ";;&"
  | SemiOr -> ";|"
  | ExclMark -> "!"
  | Tilde -> "~"
  | AddAdd -> "++"
  | SubSub -> "--"
  | Star -> "*"
  | Power -> "**"
  | Equal -> "=="
  | Nequal -> "!="
  | Lequal -> "<="
  | Gequal -> ">="
  | AddAssgn -> "+="
  | SubAssgn -> "-="
  | MulAssgn -> "*="
  | QuoAssgn -> "/="
  | RemAssgn -> "%="
  | AndAssgn -> "&="
  | OrAssgn -> "|="
  | XorAssgn -> "^="
  | ShlAssgn -> "<<="
  | ShrAssgn -> ">>="
  | AndBoolAssgn -> "&&="
  | OrBoolAssgn -> "||="
  | XorBoolAssgn -> "^^="
  | PowAssgn -> "**="
  | RdrOut -> ">"
  | AppOut -> ">>"
  | RdrIn -> "<"
  | RdrInOut -> "<>"
  | DplIn -> "<&"
  | DplOut -> ">&"
  | RdrClob -> ">|"
  | AppClob -> ">>|"
  | Hdoc -> "<<"
  | DashHdoc -> "<<-"
  | WordHdoc -> "<<<"
  | RdrAll -> "&>"
  | RdrAllClob -> "&>|"
  | AppAll -> "&>>"
  | AppAllClob -> "&>>|"
  | CmdIn -> "<("
  | AssgnParen -> "=("
  | CmdOut -> ">("
  | Plus -> "+"
  | ColPlus -> ":+"
  | Minus -> "-"
  | ColMinus -> ":-"
  | Quest -> "?"
  | ColQuest -> ":?"
  | Assgn -> "="
  | ColAssgn -> ":="
  | Perc -> "%"
  | DblPerc -> "%%"
  | Hash -> "#"
  | DblHash -> "##"
  | ColHash -> ":#"
  | ColPipe -> ":|"
  | ColStar -> ":*"
  | Caret -> "^"
  | DblCaret -> "^^"
  | Comma -> ","
  | DblComma -> ",,"
  | At -> "@"
  | Slash -> "/"
  | DblSlash -> "//"
  | Period -> "."
  | Colon -> ":"
  | TsExists -> "-e"
  | TsRegFile -> "-f"
  | TsDirect -> "-d"
  | TsCharSp -> "-c"
  | TsBlckSp -> "-b"
  | TsNmPipe -> "-p"
  | TsSocket -> "-S"
  | TsSmbLink -> "-L"
  | TsSticky -> "-k"
  | TsGIDSet -> "-g"
  | TsUIDSet -> "-u"
  | TsGrpOwn -> "-G"
  | TsUsrOwn -> "-O"
  | TsModif -> "-N"
  | TsRead -> "-r"
  | TsWrite -> "-w"
  | TsExec -> "-x"
  | TsNoEmpty -> "-s"
  | TsFdTerm -> "-t"
  | TsEmpStr -> "-z"
  | TsNempStr -> "-n"
  | TsOptSet -> "-o"
  | TsVarSet -> "-v"
  | TsRefVar -> "-R"
  | TsReMatch -> "=~"
  | TsNewer -> "-nt"
  | TsOlder -> "-ot"
  | TsDevIno -> "-ef"
  | TsEql -> "-eq"
  | TsNeq -> "-ne"
  | TsLeq -> "-le"
  | TsGeq -> "-ge"
  | TsLss -> "-lt"
  | TsGtr -> "-gt"
  | GlobQuest -> "?("
  | GlobStar -> "*("
  | GlobPlus -> "+("
  | GlobAt -> "@("
  | GlobExcl -> "!("

(* Upstream defines each operator type as a range of token values and
   converts between them with casts; here each operator type is a variant,
   with the conversions between it and the tokens which the parser uses:
   [X_of_token] returns the operator of a token, if the token is one, and
   [token_of_X] the token of an operator. *)

type redir_operator =
  | RdrOut (* > *)
  | AppOut (* >> *)
  | RdrIn (* < *)
  | RdrInOut (* <> *)
  | DplIn (* <& *)
  | DplOut (* >& *)
  | RdrClob (* >| *)
  | AppClob (* >>| *)
  | Hdoc (* << *)
  | DashHdoc (* <<- *)
  | WordHdoc (* <<< *)
  | RdrAll (* &> *)
  | RdrAllClob (* &>| *)
  | AppAll (* &>> *)
  | AppAllClob (* &>>| *)
[@@deriving show { with_path = false }, eq]

let redir_operator_of_token (t : token) : redir_operator option =
  match t with
  | RdrOut -> Some RdrOut
  | AppOut -> Some AppOut
  | RdrIn -> Some RdrIn
  | RdrInOut -> Some RdrInOut
  | DplIn -> Some DplIn
  | DplOut -> Some DplOut
  | RdrClob -> Some RdrClob
  | AppClob -> Some AppClob
  | Hdoc -> Some Hdoc
  | DashHdoc -> Some DashHdoc
  | WordHdoc -> Some WordHdoc
  | RdrAll -> Some RdrAll
  | RdrAllClob -> Some RdrAllClob
  | AppAll -> Some AppAll
  | AppAllClob -> Some AppAllClob
  | _ -> None

let token_of_redir_operator (o : redir_operator) : token =
  match o with
  | RdrOut -> RdrOut
  | AppOut -> AppOut
  | RdrIn -> RdrIn
  | RdrInOut -> RdrInOut
  | DplIn -> DplIn
  | DplOut -> DplOut
  | RdrClob -> RdrClob
  | AppClob -> AppClob
  | Hdoc -> Hdoc
  | DashHdoc -> DashHdoc
  | WordHdoc -> WordHdoc
  | RdrAll -> RdrAll
  | RdrAllClob -> RdrAllClob
  | AppAll -> AppAll
  | AppAllClob -> AppAllClob

type proc_operator =
  | CmdIn
  (* <( *)
  | CmdInTemp
  (* =( *)
  | CmdOut (* >( *)
[@@deriving show { with_path = false }, eq]

let token_of_proc_operator (o : proc_operator) : token =
  match o with
  | CmdIn -> CmdIn
  | CmdInTemp -> AssgnParen
  | CmdOut -> CmdOut

type glob_operator =
  | GlobZeroOrOne (* ?( *)
  | GlobZeroOrMore (* *( *)
  | GlobOneOrMore (* +( *)
  | GlobOne (* @( *)
  | GlobExcept (* !( *)
[@@deriving show { with_path = false }, eq]

let glob_operator_of_token (t : token) : glob_operator option =
  match t with
  | GlobQuest -> Some GlobZeroOrOne
  | GlobStar -> Some GlobZeroOrMore
  | GlobPlus -> Some GlobOneOrMore
  | GlobAt -> Some GlobOne
  | GlobExcl -> Some GlobExcept
  | _ -> None

let token_of_glob_operator (o : glob_operator) : token =
  match o with
  | GlobZeroOrOne -> GlobQuest
  | GlobZeroOrMore -> GlobStar
  | GlobOneOrMore -> GlobPlus
  | GlobOne -> GlobAt
  | GlobExcept -> GlobExcl

type bin_cmd_operator =
  | AndStmt (* && *)
  | OrStmt (* || *)
  | Pipe (* | *)
  | PipeAll (* |& *)
[@@deriving show { with_path = false }, eq]

let token_of_bin_cmd_operator (o : bin_cmd_operator) : token =
  match o with
  | AndStmt -> AndAnd
  | OrStmt -> OrOr
  | Pipe -> Or
  | PipeAll -> OrAnd

type case_operator =
  | Break (* ;; *)
  | Fallthrough (* ;& *)
  | Resume (* ;;& *)
  | ResumeKorn (* ;| *)
[@@deriving show { with_path = false }, eq]

let token_of_case_operator (o : case_operator) : token =
  match o with
  | Break -> DblSemicolon
  | Fallthrough -> SemiAnd
  | Resume -> DblSemiAnd
  | ResumeKorn -> SemiOr

let case_operator_of_token (t : token) : case_operator option =
  match t with
  | DblSemicolon -> Some Break
  | SemiAnd -> Some Fallthrough
  | DblSemiAnd -> Some Resume
  | SemiOr -> Some ResumeKorn
  | _ -> None

type par_names_operator =
  | NamesPrefix
  (* * *)
  | NamesPrefixWords (* @ *)
[@@deriving show { with_path = false }, eq]

let token_of_par_names_operator (o : par_names_operator) : token =
  match o with
  | NamesPrefix -> Star
  | NamesPrefixWords -> At

type par_exp_operator =
  | AlternateUnset (* + *)
  | AlternateUnsetOrNull (* :+ *)
  | DefaultUnset (* - *)
  | DefaultUnsetOrNull (* :- *)
  | ErrorUnset (* ? *)
  | ErrorUnsetOrNull (* :? *)
  | AssignUnset (* = *)
  | AssignUnsetOrNull (* := *)
  | RemSmallSuffix (* % *)
  | RemLargeSuffix (* %% *)
  | RemSmallPrefix (* # *)
  | RemLargePrefix (* ## *)
  | MatchEmpty (* :# *)
  | ArrayExclude (* :| *)
  | ArrayIntersect (* :* *)
  | UpperFirst (* ^ *)
  | UpperAll (* ^^ *)
  | LowerFirst (* , *)
  | LowerAll (* ,, *)
  | OtherParamOps (* @ *)
  (* Upstream's [ParExpOperator(star)], which has no constant and which
     [paramExp] produces for [${!name*word}]. *)
  | Star (* * *)
[@@deriving show { with_path = false }, eq]

let par_exp_operator_of_token (t : token) : par_exp_operator option =
  match t with
  | Plus -> Some AlternateUnset
  | ColPlus -> Some AlternateUnsetOrNull
  | Minus -> Some DefaultUnset
  | ColMinus -> Some DefaultUnsetOrNull
  | Quest -> Some ErrorUnset
  | ColQuest -> Some ErrorUnsetOrNull
  | Assgn -> Some AssignUnset
  | ColAssgn -> Some AssignUnsetOrNull
  | Perc -> Some RemSmallSuffix
  | DblPerc -> Some RemLargeSuffix
  | Hash -> Some RemSmallPrefix
  | DblHash -> Some RemLargePrefix
  | ColHash -> Some MatchEmpty
  | ColPipe -> Some ArrayExclude
  | ColStar -> Some ArrayIntersect
  | Caret -> Some UpperFirst
  | DblCaret -> Some UpperAll
  | Comma -> Some LowerFirst
  | DblComma -> Some LowerAll
  | At -> Some OtherParamOps
  | Star -> Some Star
  | _ -> None

let token_of_par_exp_operator (o : par_exp_operator) : token =
  match o with
  | AlternateUnset -> Plus
  | AlternateUnsetOrNull -> ColPlus
  | DefaultUnset -> Minus
  | DefaultUnsetOrNull -> ColMinus
  | ErrorUnset -> Quest
  | ErrorUnsetOrNull -> ColQuest
  | AssignUnset -> Assgn
  | AssignUnsetOrNull -> ColAssgn
  | RemSmallSuffix -> Perc
  | RemLargeSuffix -> DblPerc
  | RemSmallPrefix -> Hash
  | RemLargePrefix -> DblHash
  | MatchEmpty -> ColHash
  | ArrayExclude -> ColPipe
  | ArrayIntersect -> ColStar
  | UpperFirst -> Caret
  | UpperAll -> DblCaret
  | LowerFirst -> Comma
  | LowerAll -> DblComma
  | OtherParamOps -> At
  | Star -> Star

type un_arit_operator =
  | Not (* ! *)
  | BitNegation (* ~ *)
  | Inc (* ++ *)
  | Dec (* -- *)
  | Plus (* + *)
  | Minus (* - *)
[@@deriving show { with_path = false }, eq]

let un_arit_operator_of_token (t : token) : un_arit_operator option =
  match t with
  | ExclMark -> Some Not
  | Tilde -> Some BitNegation
  | AddAdd -> Some Inc
  | SubSub -> Some Dec
  | Plus -> Some Plus
  | Minus -> Some Minus
  | _ -> None

let token_of_un_arit_operator (o : un_arit_operator) : token =
  match o with
  | Not -> ExclMark
  | BitNegation -> Tilde
  | Inc -> AddAdd
  | Dec -> SubSub
  | Plus -> Plus
  | Minus -> Minus

type bin_arit_operator =
  | Add (* + *)
  | Sub (* - *)
  | Mul (* * *)
  | Quo (* / *)
  | Rem (* % *)
  | Pow (* ** *)
  | Eql (* == *)
  | Gtr (* > *)
  | Lss (* < *)
  | Neq (* != *)
  | Leq (* <= *)
  | Geq (* >= *)
  | And (* & *)
  | Or (* | *)
  | Xor (* ^ *)
  | Shr (* >> *)
  | Shl (* << *)
  | AndArit (* && *)
  | OrArit (* || *)
  | XorBool (* ^^ *)
  | Comma (* , *)
  | TernQuest (* ? *)
  | TernColon (* : *)
  | Assgn (* = *)
  | AddAssgn (* += *)
  | SubAssgn (* -= *)
  | MulAssgn (* *= *)
  | QuoAssgn (* /= *)
  | RemAssgn (* %= *)
  | AndAssgn (* &= *)
  | OrAssgn (* |= *)
  | XorAssgn (* ^= *)
  | ShlAssgn (* <<= *)
  | ShrAssgn (* >>= *)
  | AndBoolAssgn (* &&= *)
  | OrBoolAssgn (* ||= *)
  | XorBoolAssgn (* ^^= *)
  | PowAssgn (* **= *)
[@@deriving show { with_path = false }, eq]

let bin_arit_operator_of_token (t : token) : bin_arit_operator option =
  match t with
  | Plus -> Some Add
  | Minus -> Some Sub
  | Star -> Some Mul
  | Slash -> Some Quo
  | Perc -> Some Rem
  | Power -> Some Pow
  | Equal -> Some Eql
  | RdrOut -> Some Gtr
  | RdrIn -> Some Lss
  | Nequal -> Some Neq
  | Lequal -> Some Leq
  | Gequal -> Some Geq
  | And -> Some And
  | Or -> Some Or
  | Caret -> Some Xor
  | AppOut -> Some Shr
  | Hdoc -> Some Shl
  | AndAnd -> Some AndArit
  | OrOr -> Some OrArit
  | DblCaret -> Some XorBool
  | Comma -> Some Comma
  | Quest -> Some TernQuest
  | Colon -> Some TernColon
  | Assgn -> Some Assgn
  | AddAssgn -> Some AddAssgn
  | SubAssgn -> Some SubAssgn
  | MulAssgn -> Some MulAssgn
  | QuoAssgn -> Some QuoAssgn
  | RemAssgn -> Some RemAssgn
  | AndAssgn -> Some AndAssgn
  | OrAssgn -> Some OrAssgn
  | XorAssgn -> Some XorAssgn
  | ShlAssgn -> Some ShlAssgn
  | ShrAssgn -> Some ShrAssgn
  | AndBoolAssgn -> Some AndBoolAssgn
  | OrBoolAssgn -> Some OrBoolAssgn
  | XorBoolAssgn -> Some XorBoolAssgn
  | PowAssgn -> Some PowAssgn
  | _ -> None

let token_of_bin_arit_operator (o : bin_arit_operator) : token =
  match o with
  | Add -> Plus
  | Sub -> Minus
  | Mul -> Star
  | Quo -> Slash
  | Rem -> Perc
  | Pow -> Power
  | Eql -> Equal
  | Gtr -> RdrOut
  | Lss -> RdrIn
  | Neq -> Nequal
  | Leq -> Lequal
  | Geq -> Gequal
  | And -> And
  | Or -> Or
  | Xor -> Caret
  | Shr -> AppOut
  | Shl -> Hdoc
  | AndArit -> AndAnd
  | OrArit -> OrOr
  | XorBool -> DblCaret
  | Comma -> Comma
  | TernQuest -> Quest
  | TernColon -> Colon
  | Assgn -> Assgn
  | AddAssgn -> AddAssgn
  | SubAssgn -> SubAssgn
  | MulAssgn -> MulAssgn
  | QuoAssgn -> QuoAssgn
  | RemAssgn -> RemAssgn
  | AndAssgn -> AndAssgn
  | OrAssgn -> OrAssgn
  | XorAssgn -> XorAssgn
  | ShlAssgn -> ShlAssgn
  | ShrAssgn -> ShrAssgn
  | AndBoolAssgn -> AndBoolAssgn
  | OrBoolAssgn -> OrBoolAssgn
  | XorBoolAssgn -> XorBoolAssgn
  | PowAssgn -> PowAssgn

type un_test_operator =
  | TsExists (* -e *)
  | TsRegFile (* -f *)
  | TsDirect (* -d *)
  | TsCharSp (* -c *)
  | TsBlckSp (* -b *)
  | TsNmPipe (* -p *)
  | TsSocket (* -S *)
  | TsSmbLink (* -L *)
  | TsSticky (* -k *)
  | TsGIDSet (* -g *)
  | TsUIDSet (* -u *)
  | TsGrpOwn (* -G *)
  | TsUsrOwn (* -O *)
  | TsModif (* -N *)
  | TsRead (* -r *)
  | TsWrite (* -w *)
  | TsExec (* -x *)
  | TsNoEmpty (* -s *)
  | TsFdTerm (* -t *)
  | TsEmpStr (* -z *)
  | TsNempStr (* -n *)
  | TsOptSet (* -o *)
  | TsVarSet (* -v *)
  | TsRefVar (* -R *)
  | TsNot (* ! *)
  | TsParen (* ( *)
[@@deriving show { with_path = false }, eq]

let un_test_operator_of_token (t : token) : un_test_operator option =
  match t with
  | TsExists -> Some TsExists
  | TsRegFile -> Some TsRegFile
  | TsDirect -> Some TsDirect
  | TsCharSp -> Some TsCharSp
  | TsBlckSp -> Some TsBlckSp
  | TsNmPipe -> Some TsNmPipe
  | TsSocket -> Some TsSocket
  | TsSmbLink -> Some TsSmbLink
  | TsSticky -> Some TsSticky
  | TsGIDSet -> Some TsGIDSet
  | TsUIDSet -> Some TsUIDSet
  | TsGrpOwn -> Some TsGrpOwn
  | TsUsrOwn -> Some TsUsrOwn
  | TsModif -> Some TsModif
  | TsRead -> Some TsRead
  | TsWrite -> Some TsWrite
  | TsExec -> Some TsExec
  | TsNoEmpty -> Some TsNoEmpty
  | TsFdTerm -> Some TsFdTerm
  | TsEmpStr -> Some TsEmpStr
  | TsNempStr -> Some TsNempStr
  | TsOptSet -> Some TsOptSet
  | TsVarSet -> Some TsVarSet
  | TsRefVar -> Some TsRefVar
  | ExclMark -> Some TsNot
  | LeftParen -> Some TsParen
  | _ -> None

let token_of_un_test_operator (o : un_test_operator) : token =
  match o with
  | TsExists -> TsExists
  | TsRegFile -> TsRegFile
  | TsDirect -> TsDirect
  | TsCharSp -> TsCharSp
  | TsBlckSp -> TsBlckSp
  | TsNmPipe -> TsNmPipe
  | TsSocket -> TsSocket
  | TsSmbLink -> TsSmbLink
  | TsSticky -> TsSticky
  | TsGIDSet -> TsGIDSet
  | TsUIDSet -> TsUIDSet
  | TsGrpOwn -> TsGrpOwn
  | TsUsrOwn -> TsUsrOwn
  | TsModif -> TsModif
  | TsRead -> TsRead
  | TsWrite -> TsWrite
  | TsExec -> TsExec
  | TsNoEmpty -> TsNoEmpty
  | TsFdTerm -> TsFdTerm
  | TsEmpStr -> TsEmpStr
  | TsNempStr -> TsNempStr
  | TsOptSet -> TsOptSet
  | TsVarSet -> TsVarSet
  | TsRefVar -> TsRefVar
  | TsNot -> ExclMark
  | TsParen -> LeftParen

type bin_test_operator =
  | TsReMatch (* =~ *)
  | TsNewer (* -nt *)
  | TsOlder (* -ot *)
  | TsDevIno (* -ef *)
  | TsEql (* -eq *)
  | TsNeq (* -ne *)
  | TsLeq (* -le *)
  | TsGeq (* -ge *)
  | TsLss (* -lt *)
  | TsGtr (* -gt *)
  | AndTest (* && *)
  | OrTest (* || *)
  | TsMatchShort (* = *)
  | TsMatch (* == *)
  | TsNoMatch (* != *)
  | TsBefore (* < *)
  | TsAfter (* > *)
[@@deriving show { with_path = false }, eq]

let token_of_bin_test_operator (o : bin_test_operator) : token =
  match o with
  | TsReMatch -> TsReMatch
  | TsNewer -> TsNewer
  | TsOlder -> TsOlder
  | TsDevIno -> TsDevIno
  | TsEql -> TsEql
  | TsNeq -> TsNeq
  | TsLeq -> TsLeq
  | TsGeq -> TsGeq
  | TsLss -> TsLss
  | TsGtr -> TsGtr
  | AndTest -> AndAnd
  | OrTest -> OrOr
  | TsMatchShort -> Assgn
  | TsMatch -> Equal
  | TsNoMatch -> Nequal
  | TsBefore -> RdrIn
  | TsAfter -> RdrOut

(* Whether a token is real shell syntax, printed quoted in error messages;
   upstream's [_realTokenBoundary]. *)
let is_real_token (t : token) : bool =
  match t with
  | IllegalTok
  | EOF
  | Newl
  | Lit
  | LitWord
  | LitRedir ->
      false
  | _ -> true
