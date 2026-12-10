(* The source of a Dockerfile or of a pattern, and the tokens of its
   parts. *)

open Dockerfile_tree

type t = {
  file : Fpath.t;
  text : string;
  converters : Pos.bytepos_linecol_converters;
}

let make ~(file : Fpath.t) (text : string) : t =
  { file; text; converters = Pos.full_converters_str text }

(* The token of the bytes [start, end_) of the source. *)
let token (src : t) (r : Bash_source.segment) : Tok.t =
  let line, column = src.converters.bytepos_to_linecol_fun r.start in
  Tok.tok_of_loc
    {
      Tok.str = String.sub src.text r.start (r.end_ - r.start);
      pos = Pos.make ~line ~column src.file r.start;
    }

(* The token of the bytes of the source that the span of the logical line
   covers, including the gaps between its segments. *)
let span_token (src : t) (line : logical_line) (span : span) : Tok.t =
  token src (Dockerfile_logical.source_range line span)

(* The text of the span in the logical line, and its token. *)
let span_wrap (src : t) (line : logical_line) (span : span) :
    string AST_dockerfile.wrap =
  ( String.sub line.text span.start (span.end_ - span.start),
    span_token src line span )

(* The empty token at the byte [at] of the source. *)
let empty_token (src : t) (at : int) : Tok.t =
  token src { start = at; end_ = at }

let bash_source (src : t) (segments : Bash_source.segment list) : Bash_source.t
    =
  Bash_source.make ~file:src.file ~text:src.text ~converters:src.converters
    ~segments:(Array.of_list segments)
