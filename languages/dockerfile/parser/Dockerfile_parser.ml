(* The reading of a Dockerfile into instructions: the parser directives, the
   logical lines, the keyword, flags and arguments of each instruction, and
   the bodies of its here-documents. See README.md in this directory. *)

open Dockerfile_tree
module Chars = Dockerfile_chars
module Lines = Dockerfile_lines
module Logical = Dockerfile_logical
module Words = Dockerfile_words

(* An error of an instruction: its text and the span of the logical line
   that it concerns. *)
type instruction_error = { error_kind : error_kind; error_span : span }

(* The parser directives that docker build reads. *)
let directive_names = [ "syntax"; "escape"; "check" ]

(* The name, in lowercase, and the value of the directive that the line
   holds, if any: '#', Unicode whitespace, a name of ASCII letters and
   digits that starts with a letter, '=' between whitespace, and a value
   which is the rest without its leading and trailing whitespace, or, when
   the rest is only whitespace, its last byte. *)
let directive (text : string) (line : Lines.line) : (string * string) option =
  let end_ = line.content_end in
  let rec skip (pred : char -> bool) (i : int) : int =
    if i < end_ && pred text.[i] then skip pred (i + 1) else i
  in
  let i = Chars.skip_unicode_spaces text line.start ~end_ in
  if i < end_ && Char.equal text.[i] '#' then
    let name_start = Chars.skip_unicode_spaces text (i + 1) ~end_ in
    if name_start < end_ && Char.Ascii.is_letter text.[name_start] then
      let name_end = skip Char.Ascii.is_alphanum name_start in
      let equal = skip Chars.is_directive_space name_end in
      if equal < end_ && Char.equal text.[equal] '=' then
        let rest = equal + 1 in
        let value_start = skip Chars.is_directive_space rest in
        let rec value_end (j : int) : int =
          if j > value_start && Chars.is_directive_space text.[j - 1] then
            value_end (j - 1)
          else j
        in
        let value =
          if value_start < end_ then
            String.sub text value_start (value_end end_ - value_start)
          else if rest < end_ then String.make 1 text.[end_ - 1]
          else ""
        in
        let name =
          String.lowercase_ascii
            (String.sub text name_start (name_end - name_start))
        in
        if (not (String.equal value "")) && List.exists (String.equal name) directive_names then
          Some (name, value)
        else None
      else None
    else None
  else None

(* The text [start, end_) of the logical line as a word. *)
let word (line : logical_line) (start : int) (end_ : int) : word =
  { span = { start; end_ }; value = String.sub line.text start (end_ - start) }

let error (kind : error_kind) (span : span) : instruction_error =
  { error_kind = kind; error_span = span }

(* The arguments in the JSON form, or [other] when the text is not a JSON
   array of strings; [other] also when an element is not a string, which is
   an error. *)
let json_or ~(input_kind : AST_bash.input_kind) (line : logical_line)
    (start : int) (end_ : int) (other : unit -> arguments) :
    arguments * instruction_error list =
  let open_ = Chars.skip_unicode_spaces line.text start ~end_ in
  if open_ < end_ && Char.equal line.text.[open_] '[' then
    match Dockerfile_json.parse ~input_kind line.text ~start:open_ ~end_ with
    | Strings array -> (Json array, [])
    | Not_strings _ ->
        ( other (),
          [
            error Json_element_not_string { start; end_ };
          ] )
    | Invalid -> (other (), [])
  else (other (), [])

(* The pairs of ENV or LABEL in [start, end_), and the errors of the words
   that are not pairs. *)
let pairs ~(input_kind : AST_bash.input_kind) ~(keyword : string)
    ~(escape : char) (line : logical_line) (start : int) (end_ : int) :
    arguments * instruction_error list =
  let s = line.text in
  let is_ellipsis (w : word) : bool =
    match input_kind with
    | Pattern -> String.equal w.value "..."
    | Program -> false
  in
  let words = Words.names s ~escape ~start ~end_ in
  let ellipses (ws : word list) : pair_or_ellipsis list =
    List.map (fun (w : word) -> Pair_ellipsis w.span) ws
  in
  match List.partition is_ellipsis words with
  | [], [] -> (No_arguments, [])
  | only_ellipses, [] -> (Pairs (ellipses only_ellipses), [])
  | _, first :: _ when not (String.contains first.value '=') -> (
      let leading =
        List.filter (fun (w : word) -> w.span.start < first.span.start) words
      in
      let rec blank (i : int) : int option =
        if i >= end_ then None
        else if Chars.is_ascii_blank s.[i] then Some i
        else blank (i + 1)
      in
      match blank first.span.start with
      | Some b ->
          let rec value_start (i : int) : int =
            if i < end_ && Chars.is_ascii_blank s.[i] then value_start (i + 1)
            else i
          in
          ( Pairs
              (ellipses leading
              @ [
                  Pair
                    {
                      key = word line first.span.start b;
                      equal = None;
                      value = word line (value_start b) end_;
                    };
                ]),
            [] )
      | None ->
          ( Pairs (ellipses leading),
            [
              error
                (Key_without_value (String.uppercase_ascii keyword))
                { start; end_ };
            ] ))
  | _ ->
      let pairs, errors =
        List.fold_left
          (fun ((pairs, errors) :
                 pair_or_ellipsis list * instruction_error list) (w : word) ->
            match
              Chars.index_between s '=' ~start:w.span.start ~end_:w.span.end_
            with
            | _ when is_ellipsis w -> (Pair_ellipsis w.span :: pairs, errors)
            | Some equal ->
                ( Pair
                    {
                      key = word line w.span.start equal;
                      equal = Some equal;
                      value = word line (equal + 1) w.span.end_;
                    }
                  :: pairs,
                  errors )
            | _ ->
                ( pairs,
                  error (Pair_without_equal w.value) w.span
                  :: errors ))
          ([], []) words
      in
      (Pairs (List.rev pairs), List.rev errors)

(* Whether a flag of ENV or LABEL selects the names: the first flag that is
   '--unset' or '--unset=V', with V other than 'false' ignoring case. *)
let unset (flags : flag list) : bool =
  List.find_map
    (fun (f : flag) ->
      if String.equal f.value "--unset" then Some true
      else if String.starts_with ~prefix:"--unset=" f.value then
        Some
          (not
             (String.equal
                (String.lowercase_ascii
                   (String.sub f.value 8 (String.length f.value - 8)))
                "false"))
      else None)
    flags
  |> Option.value ~default:false

let can_have_here_documents (keyword : string) : bool =
  match keyword with
  | "add"
  | "copy"
  | "run" ->
      true
  | _ -> false

(* The instruction that the text [start, end_) of the logical line holds,
   and its errors. *)
let rec instruction ~(strictness : strictness)
    ~(input_kind : AST_bash.input_kind) ~(escape : char) (line : logical_line)
    ~(start : int) ~(end_ : int) ~(first_line : int) ~(last_line : int) :
    instruction * instruction_error list =
  let s = line.text in
  let start = Chars.skip_unicode_spaces s start ~end_ in
  let end_ = Chars.trim_unicode_spaces_end s ~start end_ in
  let k = Chars.keyword_end s start ~end_ in
  let rec blanks_end (i : int) : int =
    if i < end_ && Chars.is_ascii_blank s.[i] then blanks_end (i + 1) else i
  in
  let keyword = word line start k in
  let flags, rest =
    Words.flags ~strictness ~escape s ~start:(blanks_end k) ~end_
  in
  let ra = Chars.skip_unicode_spaces s rest ~end_ in
  let lower = Chars.lowercase_keyword keyword.value in
  let text () = Text (word line ra end_) in
  let list () = Words (Words.list s ~start:ra ~end_) in
  let arguments, errors =
    if ra >= end_ then
      if Chars.is_instruction_keyword lower then (No_arguments, [])
      else (Unknown, [])
    else
      match lower with
      | "add"
      | "copy"
      | "volume" ->
          json_or ~input_kind line ra end_ list
      | "cmd"
      | "entrypoint"
      | "run"
      | "shell" ->
          json_or ~input_kind line ra end_ text
      | "expose"
      | "from" ->
          (list (), [])
      | "maintainer"
      | "stopsignal"
      | "user"
      | "workdir" ->
          (text (), [])
      | "arg" -> (Words (Words.names s ~escape ~start:ra ~end_), [])
      | "env"
      | "label" ->
          if unset flags then (Words (Words.names s ~escape ~start:ra ~end_), [])
          else pairs ~input_kind ~keyword:lower ~escape line ra end_
      | "healthcheck" ->
          let rec type_end (i : int) : int =
            if i < end_ && not (Chars.is_flag_space s.[i]) then type_end (i + 1)
            else i
          in
          let t = type_end ra in
          let kind = word line ra t in
          let c = Words.skip_flag_spaces s t ~end_ in
          if c >= end_ then (Health_check (kind, No_arguments), [])
          else
            let command, errors =
              json_or ~input_kind line c end_ (fun () ->
                  Text (word line c end_))
            in
            (Health_check (kind, command), errors)
      | "onbuild" ->
          let nested, errors =
            instruction ~strictness ~input_kind ~escape line ~start:ra ~end_
              ~first_line:0 ~last_line:0
          in
          (Nested nested, errors)
      | _ -> (Unknown, [])
  in
  ( {
      line;
      span = { start; end_ };
      keyword;
      flags;
      arguments_start = ra;
      arguments;
      here_documents = [];
      first_line;
      last_line;
    },
    errors )

let rec is_json (arguments : arguments) : bool =
  match arguments with
  | Json _ -> true
  | Health_check (_, command) -> is_json command
  | No_arguments
  | Text _
  | Words _
  | Pairs _
  | Nested _
  | Unknown ->
      false

(* The instruction whose markers are those of its line: ADD, COPY and RUN,
   and ONBUILD of one of them, not in the JSON form. *)
let marker_holder (instr : instruction) : instruction option =
  let holds (i : instruction) : bool =
    can_have_here_documents (Chars.lowercase_keyword i.keyword.value)
    && not (is_json i.arguments)
  in
  match instr.arguments with
  | Nested nested when holds nested -> Some nested
  | _ when holds instr -> Some instr
  | _ -> None

(* The markers of the instruction, which are read in its whole logical line,
   and the errors of the markers whose names do not parse. *)
let instruction_markers (instr : instruction) :
    Dockerfile_heredoc.marker list * instruction_error list =
  match marker_holder instr with
  | Some _ ->
      let s = instr.line.text in
      let start = 0 and end_ = String.length s in
      let rec contains_markers (i : int) : bool =
        i + 1 < end_
        && ((Char.equal s.[i] '<' && Char.equal s.[i + 1] '<')
           || contains_markers (i + 1))
      in
      if contains_markers start then
        let markers, errs = Dockerfile_heredoc.markers s ~start ~end_ in
        ( markers,
          List.map
            (fun ((span, kind) : span * error_kind) -> error kind span)
            errs )
      else ([], [])
  | None -> ([], [])

(******************************************************************************)
(* The reading of the input *)
(******************************************************************************)

exception Stop of error

type state = {
  cursor : Lines.cursor;
  escape : char;
  (* whether the next line can be a directive *)
  recognising : bool;
  directives : string list;
  instructions : instruction list;
  warnings : warning list;
  errors : error list;
}

(* Reads the body of the marker from the cursor: the here-document and the
   cursor after its terminator. *)
let body (reader : Lines.reader) (cursor : Lines.cursor)
    (marker : Dockerfile_heredoc.marker) (span : span) :
    here_document * Lines.cursor * bool =
  let text = reader.text in
  let body_start =
    if cursor.next < Lines.count reader then reader.lines.(cursor.next).start
    else String.length text
  in
  let is_terminator (line : Lines.line) : bool =
    let rec tabs_end (i : int) : int =
      if i < line.content_end && Char.equal text.[i] '\t' then tabs_end (i + 1)
      else i
    in
    let from =
      if marker.marker_chomp then tabs_end line.start else line.start
    in
    String.equal
      (String.sub text from (line.content_end - from))
      marker.marker_name
  in
  let rec lines (cursor : Lines.cursor) : here_document * Lines.cursor * bool =
    let make (body_end : int) (terminator : Bash_source.segment option) :
        here_document =
      {
        marker = span;
        name = marker.marker_name;
        descriptor = marker.digits;
        expands = marker.marker_expands;
        chomp = marker.marker_chomp;
        body = { start = body_start; end_ = body_end };
        terminator;
      }
    in
    match Lines.read reader Body cursor with
    | Some line, cursor when is_terminator line ->
        ( make line.start (Some { start = line.start; end_ = line.content_end }),
          cursor,
          true )
    | Some _, cursor -> lines cursor
    | None, cursor -> (make (String.length text) None, cursor, false)
  in
  lines cursor

let range_of_line (line : Lines.line) : Bash_source.segment =
  { start = line.start; end_ = line.content_end }

(* Whether the argument of the instruction is shell text: RUN, CMD,
   ENTRYPOINT and HEALTHCHECK in the shell form, and ONBUILD of one of
   them. *)
let rec takes_shell_text (instr : instruction) : bool =
  match (Chars.lowercase_keyword instr.keyword.value, instr.arguments) with
  | ("run" | "cmd" | "entrypoint"), Text _
  | "healthcheck", Health_check (_, Text _) ->
      true
  | "onbuild", Nested nested -> takes_shell_text nested
  | _ -> false

(* Reads the instruction that starts at the physical line [first]. *)
let read_instruction ~(strictness : strictness)
    ~(input_kind : AST_bash.input_kind) (reader : Lines.reader) (st : state)
    (first : Lines.line) (cursor : Lines.cursor) : state =
  let read (continuation : Logical.lenient_continuation) =
    let line, empty_continuation, cursor =
      Logical.read ~continuation reader ~escape:st.escape first cursor
    in
    let instr, errors =
      instruction ~strictness ~input_kind ~escape:st.escape line ~start:0
        ~end_:(String.length line.text) ~first_line:line.first_line
        ~last_line:line.last_line
    in
    let markers, marker_errors = instruction_markers instr in
    (line, empty_continuation, cursor, instr, errors, markers, marker_errors)
  in
  (* With [Lenient], an instruction of a program without here-documents,
     whose body lines would follow it, takes the lines after it up to the
     next instruction, which docker build rejects: all of them after shell
     text, else those after a line that ends with escaped escape characters.
     A reading that takes a here-document marker is not kept, as the body
     would start after the lines it took. A line of a pattern that is not
     an instruction is an ellipsis or a metavariable. *)
  let line, empty_continuation, cursor, instr, errors, markers, marker_errors =
    match (strictness, input_kind, read Docker_continuations) with
    | Lenient, Program, ((_, _, cursor, instr, _, [], _) as first_reading)
      when Logical.continued_by_text reader ~escape:st.escape cursor -> (
        match
          read (if takes_shell_text instr then All_lines else Escaped_escapes)
        with
        | (_, _, _, _, _, [], _) as joined -> joined
        | _, _, _, _, _, _ :: _, _ -> first_reading)
    | Lenient, (Program | Pattern), first_reading
    | Upstream, _, first_reading ->
        first_reading
  in
  let to_error (last_line : int) (e : instruction_error) : error =
    {
      kind = e.error_kind;
      error_lines = (line.first_line, last_line);
      range = Logical.source_range line e.error_span;
    }
  in
  let errors = errors @ marker_errors in
  (match (strictness, errors) with
  | Upstream, e :: _ -> raise (Stop (to_error line.last_line e))
  | _ -> ());
  let here_documents, cursor, body_errors =
    List.fold_left
      (fun ((docs, cursor, errs) :
             here_document list * Lines.cursor * error list)
           (m : Dockerfile_heredoc.marker) ->
        let doc, cursor, terminated = body reader cursor m m.marker_span in
        let errs =
          if terminated then errs
          else
            let err =
              {
                kind = Unterminated_here_document;
                error_lines = (line.first_line, cursor.last_read);
                range = Logical.source_range line m.marker_span;
              }
            in
            match strictness with
            | Upstream -> raise (Stop err)
            | Lenient -> err :: errs
        in
        (doc :: docs, cursor, errs))
      ([], cursor, []) markers
  in
  let instr =
    {
      instr with
      here_documents = List.rev here_documents;
      last_line = cursor.last_read;
    }
  in
  {
    st with
    cursor;
    instructions = instr :: st.instructions;
    warnings =
      (if empty_continuation then
         Empty_continuation_line line.text :: st.warnings
       else st.warnings);
    errors =
      List.rev_append body_errors
        (List.rev_append (List.map (to_error line.last_line) errors) st.errors);
  }

(* Handles the directive [name] with [value] on the line. *)
let handle_directive ~(strictness : strictness) (st : state) (line : Lines.line)
    (name : string) (value : string) : state =
  let fail (kind : error_kind) : state =
    let err =
      {
        kind;
        error_lines = (line.number - 1, line.number - 1);
        range = range_of_line line;
      }
    in
    match strictness with
    | Upstream -> raise (Stop err)
    | Lenient -> { st with errors = err :: st.errors }
  in
  if List.exists (String.equal name) st.directives then
    fail (Repeated_directive name)
  else
    let st = { st with directives = name :: st.directives } in
    if String.equal name "escape" then
      match value with
      | "`" -> { st with escape = '`' }
      | "\\" -> { st with escape = '\\' }
      | _ ->
          fail (Invalid_escape value)
    else st

let parse ~(strictness : strictness) ~(input_kind : AST_bash.input_kind)
    (text : string) : result =
  let reader = Lines.make strictness text in
  let rec loop (st : state) : state =
    match Lines.read reader Instruction_start st.cursor with
    | None, cursor -> { st with cursor }
    | Some line, cursor -> (
        let st = { st with cursor } in
        match if st.recognising then directive text line else None with
        | Some (name, value) ->
            loop (handle_directive ~strictness st line name value)
        | None ->
            let st = { st with recognising = false } in
            if Logical.is_comment text line || Logical.is_blank text line then
              loop st
            else
              loop
                (read_instruction ~strictness ~input_kind reader st line cursor)
        )
  in
  let initial =
    {
      cursor = Lines.start;
      escape = '\\';
      recognising = true;
      directives = [];
      instructions = [];
      warnings = [];
      errors = [];
    }
  in
  match loop initial with
  | st -> (
      let at_end (kind : error_kind) : error =
        let at = String.length text in
        {
          kind;
          error_lines = (st.cursor.last_read, st.cursor.last_read);
          range = { start = at; end_ = at };
        }
      in
      let result =
        {
          escape = st.escape;
          instructions = List.rev st.instructions;
          warnings = List.rev st.warnings;
          errors = List.rev st.errors;
        }
      in
      match strictness with
      | Lenient -> result
      | Upstream -> (
          match result.instructions with
          | [] ->
              { result with errors = [ at_end No_instructions ] }
          | _ :: _ when Lines.reached_limit st.cursor ->
              {
                result with
                errors =
                  [
                    at_end (Line_too_long Lines.max_line_length);
                  ];
              }
          | _ :: _ -> result))
  | exception Stop err ->
      { escape = '\\'; instructions = []; warnings = []; errors = [ err ] }
