(* Tests of the AST of Dockerfiles: the structure of the arguments, the
   positions of their parts in the source, the shell programs, the pattern
   constructs, and the instructions that docker build rejects. *)

open AST_dockerfile

let source (text : string) : Dockerfile_source.t =
  Dockerfile_source.make ~file:(Fpath.v "Dockerfile") text

let program ?(input_kind : AST_bash.input_kind = Program) (text : string) :
    program * Parse_dockerfile.error list =
  Parse_dockerfile.parse_source input_kind (source text)

(* The instructions of [text], which parses without an error. *)
let instructions ?(input_kind : AST_bash.input_kind = Program) (text : string) :
    program =
  match program ~input_kind text with
  | p, [] -> p
  | _, e :: _ ->
      failwith ("unexpected error: " ^ Option.value ~default:"" e.message)

let last (text : string) : instruction =
  match List.rev (instructions text) with
  | i :: _ -> i
  | [] -> failwith "no instruction"

(* The offset and the text of a token. *)
let at (t : Tok.t) : int * string = (Tok.bytepos_of_tok t, Tok.content_of_tok t)

let at_equal ((o1, s1) : int * string) ((o2, s2) : int * string) : bool =
  Int.equal o1 o2 && String.equal s1 s2

(* Positions *)

let%test "the keyword, the flag parts and the value of a flag" =
  match last "FROM a\nCOPY --chown=a:b x y\n" with
  | Copy (_, name, [ CopyParam (_, (dashdash, (n, nt), eq, (v, vt))) ], _, _) ->
      at_equal (at (snd name)) (7, "COPY")
      && at_equal (at dashdash) (12, "--")
      && String.equal n "chown"
      && at_equal (at nt) (14, "chown")
      && at_equal (at eq) (19, "=")
      && String.equal v "a:b"
      && at_equal (at vt) (20, "a:b")
  | _ -> false

let%test "a quoted flag value covers the bytes between its quotes" =
  match last "FROM a\nRUN --x=\"a b\" c\n" with
  | Run (_, _, [ Param (_, (_, _, _, ("a b", t))) ], _) ->
      at_equal (at t) (16, "a b")
  | _ -> false

let%test "the brackets and the strings of a JSON array" =
  match last "FROM a\nCMD [\"a\", \"b\\n\"]\n" with
  | Cmd
      ( _,
        _,
        [],
        Argv
          ( _,
            ( o,
              [
                Arr_string (_, (q1, (c1, _), _));
                Arr_string (_, (_, (c2, t2), q4));
              ],
              c ) ) ) ->
      at_equal (at o) (11, "[")
      && at_equal (at c) (22, "]")
      && at_equal (at q1) (12, "\"")
      && String.equal c1 "a" && String.equal c2 "b\\n"
      && at_equal (at t2) (18, "b\\n")
      && at_equal (at q4) (21, "\"")
  | _ -> false

let%test "a word that spans a continuation keeps the continuation in its token"
    =
  match last "FROM a\nVOLUME a\\\nb\n" with
  | Volume (_, _, Paths (_, [ Str_str (_, [ Unquoted (v, t) ]) ])) ->
      String.equal v "ab" && at_equal (at t) (14, "a\\\nb")
  | _ -> false

let%test "the marker, the body and the terminator of a here-document" =
  let text = "FROM a\nCOPY <<EOF /d\nx\ny\nEOF\n" in
  match last text with
  | Copy (_, _, _, [ Str_template { opening; closing; body = b, bt } ], _) ->
      at_equal (at opening) (12, "<<EOF")
      && String.equal b "x\ny\n"
      && at_equal (at bt) (21, "x\ny\n")
      && at_equal (at closing) (25, "EOF")
  | _ -> false

let%test
    "the shell program of a command spans its continuations, comments and \
     empty lines" =
  let text = "FROM a\nRUN echo a \\\n  # c\n\n  && echo b\n" in
  match last text with
  | Run (_, _, _, Sh_command (_, { source; program; errors = [] })) ->
      Int.equal (List.length program.stmts) 1
      && Int.equal (Array.length source.segments) 2
      && Int.equal source.segments.(0).start 11
      && Int.equal source.segments.(0).end_ 18
      && Int.equal source.segments.(1).start 27
  | _ -> false

let%test
    "the shell program of RUN with a here-document reads the body as its input"
    =
  match last "FROM a\nRUN cat <<EOF > /f\nx\nEOF\n" with
  | Run (_, _, _, Sh_command (_, { source; _ })) ->
      Int.equal (Array.length source.segments) 2
      && Int.equal source.segments.(1).start 25
  | _ -> false

let%test "a here-document alone is the script of the shell" =
  match last "FROM a\nRUN <<EOF\necho a\necho b\nEOF\n" with
  | Run (_, _, _, Sh_command (_, { program; source; _ })) ->
      Int.equal (List.length program.stmts) 2
      && Int.equal (Array.length source.segments) 1
  | _ -> false

let%test "a script of another interpreter is not parsed" =
  match last "FROM a\nRUN <<EOF\n#!/usr/bin/env python3\nprint(1)\nEOF\n" with
  | Run (_, _, _, Other_shell_command (Other "python3", _)) -> true
  | _ -> false

let%test "a SHELL instruction changes the shell of the commands after it" =
  match
    instructions "FROM a\nSHELL [\"powershell\", \"-c\"]\nRUN Get-Item x\n"
  with
  | [ _; Shell _; Run (_, _, _, Other_shell_command (Powershell, _)) ] -> true
  | _ -> false

let%test "the escape directive applies to the continuations of a shell program"
    =
  match last "# escape=`\nFROM a\nRUN echo a `\n  b\n" with
  | Run (_, _, _, Sh_command (_, { program; source; errors = [] })) ->
      Int.equal (List.length program.stmts) 1
      && Int.equal (Array.length source.segments) 2
  | _ -> false

(* Arguments *)

let%test "an image with a registry port, a tag and a digest" =
  match last "FROM localhost:5000/img:1.0@sha256:ab AS b\n" with
  | From
      ( _,
        _,
        [],
        {
          name = _, [ Unquoted (n, _) ];
          tag = Some (_, (_, [ Unquoted (t, _) ]));
          digest = Some (_, (_, [ Unquoted (d, _) ]));
          _;
        },
        Some _ ) ->
      String.equal n "localhost:5000/img"
      && String.equal t "1.0" && String.equal d "sha256:ab"
  | _ -> false

let%test "a colon inside an expansion of an image does not start the tag" =
  match last "FROM ${REG:-r}/img\n" with
  | From (_, _, _, { tag = None; _ }, None) -> true
  | _ -> false

let%test "user and group" =
  match last "FROM a\nUSER ${U:-u}:g\n" with
  | User (_, _, (_, [ Expansion _ ]), Some (_, (_, [ Unquoted ("g", _) ]))) ->
      true
  | _ -> false

let%test "the quoted parts and the expansions of an ENV value" =
  match last "FROM a\nENV a=x'y'\"z$B\"${C}\n" with
  | Env
      ( _,
        _,
        [
          Env_pair
            ( _,
              Ident ("a", _),
              _,
              ( _,
                [
                  Unquoted ("x", _);
                  Single_quoted _;
                  Double_quoted
                    ( _,
                      ( _,
                        [
                          Dbl_string_content ("z", _);
                          Dbl_expansion (_, Expand_var ("B", _));
                        ],
                        _ ) );
                  Expansion (_, Expand_var ("C", _));
                ] ) );
        ] ) ->
      true
  | _ -> false

let%test "each name of ARG is an instruction" =
  match instructions "FROM a\nARG a=1 b\n" with
  | [ _; Arg (_, _, Ident ("a", _), Some _); Arg (_, _, Ident ("b", _), None) ]
    ->
      true
  | _ -> false

let%test "the words of a here-document marker are one source" =
  match last "FROM a\nCOPY << EOF /d\nx\nEOF\n" with
  | Copy (_, _, _, [ Str_template _ ], (_, [ Unquoted ("/d", _) ])) -> true
  | _ -> false

let%test "the mount items of RUN" =
  match last "FROM a\nRUN --mount=type=cache,target=/c,ro x\n" with
  | Run
      ( _,
        _,
        [
          Mount_param
            ( _,
              ("mount", _),
              [
                (_, ("type", _), ("cache", _));
                (_, ("target", _), ("/c", t));
                (_, ("ro", _), ("", _));
              ] );
        ],
        _ ) ->
      at_equal (at t) (37, "/c")
  | _ -> false

let%test "ports and protocols" =
  match last "FROM a\nEXPOSE 80/tcp 8000-8010 $P\n" with
  | Expose
      ( _,
        _,
        [
          Expose_port (("80", _), Some ("/tcp", _));
          Expose_port (("8000-8010", _), None);
          Expose_fragment (Expansion _);
        ] ) ->
      true
  | _ -> false

(* Instructions that docker build rejects *)

let rejected (text : string) : (string * string) list =
  let _, errors = program text in
  List.map
    (fun (e : Parse_dockerfile.error) ->
      (Option.value ~default:"" e.message, e.loc.str))
    errors

let%test "an unknown instruction is left out with an error at its text" =
  match rejected "FROM a\nFOO bar\nRUN x\n" with
  | [ ("FOO is not a Dockerfile instruction", "FOO bar") ] ->
      Int.equal (List.length (fst (program "FROM a\nFOO bar\nRUN x\n"))) 2
  | _ -> false

let%test
    "instructions without the arguments that docker build requires are left out"
    =
  List.for_all
    (fun (text : string) -> Int.equal (List.length (rejected text)) 1)
    [
      "FROM\n";
      "FROM a b\n";
      "FROM a\nCOPY a\n";
      "FROM a\nSHELL sh\n";
      "FROM a\nONBUILD\n";
      "FROM a\nHEALTHCHECK FOO bar\n";
      "FROM a\nARG\n";
    ]

(* Lenient: HEALTHCHECK with another type and no command is kept. *)
let%test "HEALTHCHECK with another type and no command is kept" =
  List.for_all
    (fun (text : string) ->
      match program text with
      | [ _; Healthcheck (_, _, Healthcheck_other_type _) ], [] -> true
      | _ -> false)
    [ "FROM a\nHEALTHCHECK FOO\n"; "FROM a\nHEALTHCHECK $X\n" ]

(* Patterns *)

let pattern (text : string) : program = Parse_dockerfile.parse_pattern text

let%test "the pattern constructs of instructions" =
  match pattern "FROM $IMAGE:$TAG\n...\n$INSTR\n" with
  | [
   From
     ( _,
       _,
       _,
       {
         name = _, [ Frag_semgrep_metavar _ ];
         tag = Some (_, (_, [ Frag_semgrep_metavar _ ]));
         _;
       },
       None );
   Instr_semgrep_ellipsis _;
   Instr_semgrep_metavar ("$INSTR", _);
  ] ->
      true
  | _ -> false

let%test "the pattern constructs of commands" =
  match pattern "RUN ...\nCMD $...ARGS\nRUN [\"a\", ..., $X]\n" with
  | [
   Run (_, _, _, Command_semgrep_ellipsis _);
   Cmd (_, _, _, Command_semgrep_named_ellipsis ("$...ARGS", _));
   Run
     ( _,
       _,
       _,
       Argv (_, (_, [ Arr_string _; Arr_ellipsis _; Arr_metavar ("$X", _) ], _))
     );
  ] ->
      true
  | _ -> false

let%test "the pattern constructs of pairs, ports, paths and health checks" =
  match
    pattern
      "ENV ... A=$V ...\n\
       LABEL $K=$V\n\
       EXPOSE ... 22\n\
       COPY ... $DST\n\
       HEALTHCHECK ... CMD echo\n"
  with
  | [
   Env
     ( _,
       _,
       [
         Env_semgrep_ellipsis _;
         Env_pair (_, Ident ("A", _), _, (_, [ Frag_semgrep_metavar _ ]));
         Env_semgrep_ellipsis _;
       ] );
   Label (_, _, [ Label_pair (_, Semgrep_metavar _, _, _) ]);
   Expose (_, _, [ Expose_semgrep_ellipsis _; Expose_port _ ]);
   Copy (_, _, _, [ Str_semgrep_ellipsis _ ], (_, [ Frag_semgrep_metavar _ ]));
   Healthcheck (_, _, Healthcheck_cmd (_, [ ParamEllipsis _ ], _));
  ] ->
      true
  | _ -> false

let%test "a pattern that is not a Dockerfile is a shell pattern" =
  match Parse_dockerfile.parse_docker_or_bash_pattern "foo ... 5\n" with
  | AST_generic.Ss _
  | AST_generic.S _
  | AST_generic.E _ ->
      true
  | _ -> false

let%test "a metavariable instruction with arguments is not an instruction" =
  match pattern "$CMD foo bar\n" with
  | _ -> false
  | exception Parsing_error.Syntax_error _ -> true
