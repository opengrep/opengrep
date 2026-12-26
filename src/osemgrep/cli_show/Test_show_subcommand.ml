(* Yoann Padioleau
 *
 * Copyright (C) 2024 Semgrep, Inc.
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Lesser General Public License
 * version 2.1 as published by the Free Software Foundation, with the
 * special exception on linking described in file LICENSE.
 *
 * This library is distributed in the hope that it will be useful, but
 * WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the file
 * LICENSE for more details.
 *)
module F = Testutil_files

let t = Testo.create

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* Testing end-to-end (e2e) the show subcommand.
 *)

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)
(* alt: define Show_subcommand.caps *)
type caps = < Cap.stdout ; Cap.network ; Cap.tmp ; Cap.fork >

(* for dump-config test *)
let eqeq_basic_content =
  {|
rules:
  - id: eqeq-bad
    patterns:
      - pattern: $X == $X
    message: "useless comparison"
    languages: [python]
    severity: ERROR
|}

(* for dump-rule-v2 test *)
let eqeq_basic_content_v2 =
  {|
rules:
  - id: eqeq-bad
    match: $X == $X
    message: "useless comparison"
    languages: [python]
    severity: ERROR
|}

let foo_py_content = {|
def foo():
    return 42
|}

(*****************************************************************************)
(* Tests *)
(*****************************************************************************)
let test_error_no_arguments (caps : caps) : Testo.t =
  t __FUNCTION__ (fun () ->
      try
        let _exit = Show_subcommand.main caps [| "opengrep-show" |] in
        failwith "opengrep show should return an exn and not reached here"
      with
      | Error.Semgrep_error
          ( "'opengrep show' expects a subcommand. Try 'opengrep show --help'.",
            None ) ->
          ())

(* TODO: how to just check that the ouptut matches Semgrep.version?
 * I don't want to create a snapshot file for it that anyway I will
 * have to mask.
 *)
(*
let test_version (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      let exit_code =
        Show_subcommand.main caps [| "opengrep-show"; "version" |]
      in
      Exit_code.Check.ok exit_code)
*)

(* similar to test_misc.py test_cli_test_show_supported_languages *)
let test_supported_languages (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      let exit_code =
        Show_subcommand.main caps [| "opengrep-show"; "supported-languages" |]
      in
      Exit_code.Check.ok exit_code)

let test_dump_config (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ())
    ~normalize:
      [
        (* because of the use of Xpattern.count global for pattern id *)
        Testo.mask_line ~after:"pid = " ~before:" }" ();
        Testo.mask_line ~after:"id_info_id = " ~before:" }" ();
        Testo.mask_line ~after:"parse_time = " ~before:" }" ();
      ]
    __FUNCTION__
    (fun () ->
      let files = [ F.File ("rule.yml", eqeq_basic_content) ] in
      let exit_code =
        Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
          (fun _cwd ->
            Show_subcommand.main caps
              [| "opengrep-show"; "dump-config"; "rule.yml" |])
      in
      Exit_code.Check.ok exit_code)

let dump_rule_v2 (caps : caps) (options : string) : Exit_code.t =
  let files = [ F.File ("rule.yml", eqeq_basic_content_v2 ^ options) ] in
  Testutil_files.with_tempfiles ~chdir:true ~verbose:true files (fun _cwd ->
      Show_subcommand.main caps
        [| "opengrep-show"; "dump-rule-v2"; "rule.yml" |])

let test_dump_rule_v2 (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      let options =
        {|    options:
      taint_match_on: source
      taint_focus_on: sink
      taint_intrafile: true
      guarded_taint_signatures: true
      taint_interfile: true
      taint_interfile_depth: 3
      symmetric_eq: true
      unify_ids_strictly: false
      implicit_return: false
      max_match_per_file: 10
      taint_fixpoint_timeout: 0.5
      timeout: 1.5
      dynamic_timeout: true
      dynamic_timeout_unit_kb: 32
      dynamic_timeout_max_multiplier: 4
|}
      in
      Exit_code.Check.ok (dump_rule_v2 caps options))

let test_dump_rule_v2_unknown_option (caps : caps) : Testo.t =
  t __FUNCTION__ (fun () ->
      match dump_rule_v2 caps "    options:\n      effect_guards: true\n" with
      | exception Failure _ -> ()
      | _ -> failwith "The v2 schema accepted the internal field effect_guards")

(* less: could also test the dump-ast -json *)
let test_dump_ast (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ())
    ~normalize:
      [
        (* because of the use of GenSym.MkId.
         * TODO? note that it may not be enough to make the test
         * stable across multiple runs because if the id counter vary a lot,
         * and takes lots of integers, this could cause a reindentation
         * of the AST
         *)
        Testo.mask_line ~after:"id_info_id=" ~before:";" ();
      ]
    __FUNCTION__
    (fun () ->
      let files = [ F.File ("foo.py", foo_py_content) ] in
      let exit_code =
        Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
          (fun _cwd ->
            Show_subcommand.main caps
              [| "opengrep-show"; "dump-ast"; "python"; "foo.py" |])
      in
      Exit_code.Check.ok exit_code)

let test_dump_ast_when_error (caps : caps) : Testo.t =
  t ~checked_output:(Testo.split_stdout_stderr ())
    ~normalize:[ Testutil_logs.mask_time ]
    __FUNCTION__ (fun () ->
      let files = [ F.File ("error.js", "function (") ] in
      let exit_code =
        Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
          (fun _cwd ->
            Show_subcommand.main caps
              [| "opengrep-show"; "dump-ast"; "error.js" |])
      in
      Exit_code.Check.invalid_code exit_code)

let test_dump_pattern (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ())
    ~normalize:
      [
        (* because of the use of GenSym.MkId *)
        Testo.mask_line ~after:"id_info_id=" ~before:";" ();
      ]
    __FUNCTION__
    (fun () ->
      let exit_code =
        Show_subcommand.main caps
          [| "opengrep-show"; "dump-pattern"; "python"; "foo(..., $X == $X)" |]
      in
      Exit_code.Check.ok exit_code)

(* A file whose name holds a comma and double quotes, and whose call graph
   holds [<top_level>], so that each format escapes them. *)
let graph_file = {|graph, "one".py|}

let graph_py_content = {|
def helper(a):
    return a

def entry(x):
    return helper(x)

def caller(y):
    entry(y)
    entry(y)
|}

let test_dump_intrafile_graph_format (caps : caps) (format : string) : Testo.t =
  t ~checked_output:(Testo.stdout ())
    (Printf.sprintf "%s %s" __FUNCTION__ format)
    (fun () ->
      let files = [ F.File (graph_file, graph_py_content) ] in
      let exit_code =
        Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
          (fun (_cwd : Fpath.t) ->
            Show_subcommand.main caps
              [| "opengrep-show"; "dump-intrafile-graph"; graph_file; "--format";
                 format |])
      in
      Exit_code.Check.ok exit_code)

let test_dump_intrafile_graph_csv (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      let files = [ F.File (graph_file, graph_py_content); F.Dir ("out", []) ] in
      Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
        (fun (_cwd : Fpath.t) ->
          let exit_code =
            Show_subcommand.main caps
              [| "opengrep-show"; "dump-intrafile-graph"; graph_file; "--format";
                 "csv"; "--output"; "out" |]
          in
          Exit_code.Check.ok exit_code;
          [ "nodes.csv"; "edges.csv" ]
          |> List.iter (fun (table : string) ->
                 print_string (UFile.read_file Fpath.(v "out" / table)))))

(* A project whose structure has a class with a parent, methods, a
   function, an import of a class and of a function, and calls that the
   call graph has no edge for. *)
let shapes_py_content = {|
class Shape:
    def area(self):
        return 0


class Square(Shape):
    def __init__(self, side):
        self.side = side

    def area(self):
        return self.side * self.side


def total(shapes):
    return sum(s.area() for s in shapes)
|}

let main_py_content = {|
from shapes import Square, total


def build(n):
    return [Square(i) for i in range(n)]


def report(n):
    print(total(build(n)))
|}

let test_dump_interfile_graph_structure (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      let files =
        [ F.File ("shapes.py", shapes_py_content);
          F.File ("main.py", main_py_content) ]
      in
      let exit_code =
        Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
          (fun (_cwd : Fpath.t) ->
            Show_subcommand.main caps
              [| "opengrep-show"; "dump-interfile-graph"; "python"; ".";
                 "--format"; "networkx" |])
      in
      Exit_code.Check.ok exit_code)

(* The edge from a method to its class is added by the engine, without a
   call in the source: it has no site. *)
let test_dump_intrafile_graph_no_site (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      let files =
        [ F.File ("shape.py", "class Shape:\n    def area(self):\n        return 0\n") ]
      in
      let exit_code =
        Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
          (fun (_cwd : Fpath.t) ->
            Show_subcommand.main caps
              [| "opengrep-show"; "dump-intrafile-graph"; "shape.py";
                 "--format"; "dot" |])
      in
      Exit_code.Check.ok exit_code)

(* A definition and a call site carry the same file when the file is given
   as [./a.py]. *)
let test_dump_intrafile_graph_dot_path (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      let files =
        [ F.File ("a.py", "def g():\n    return 0\n\ndef f():\n    return g()\n") ]
      in
      let exit_code =
        Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
          (fun (_cwd : Fpath.t) ->
            Show_subcommand.main caps
              [| "opengrep-show"; "dump-intrafile-graph"; "./a.py"; "--format";
                 "dot" |])
      in
      Exit_code.Check.ok exit_code)

(* A call in a lambda has one call edge, from the lambda, when the file is
   given as [./sub/lam.py]. *)
let test_dump_intrafile_graph_lambda_dot_path (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      let files =
        [
          F.Dir
            ( "sub",
              [
                F.File
                  ( "lam.py",
                    "def util():\n    return 1\n\ndef outer():\n    f = lambda: util()\n    return f\n"
                  );
              ] );
        ]
      in
      let exit_code =
        Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
          (fun (_cwd : Fpath.t) ->
            Show_subcommand.main caps
              [| "opengrep-show"; "dump-intrafile-graph"; "./sub/lam.py";
                 "--format"; "dot" |])
      in
      Exit_code.Check.ok exit_code)

(* A call in a lambda passed to a higher-order function outside every
   function has one call edge, from the lambda. *)
let test_dump_intrafile_graph_toplevel_callback (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      let files =
        [ F.File
            ( "hof.py",
              "def util(x):\n    return x\n\nys = list(map(lambda x: util(x), [1]))\n"
            ) ]
      in
      let exit_code =
        Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
          (fun (_cwd : Fpath.t) ->
            Show_subcommand.main caps
              [| "opengrep-show"; "dump-intrafile-graph"; "hof.py"; "--format";
                 "dot" |])
      in
      Exit_code.Check.ok exit_code)

(* In DOT, a backslash in a path is written as is in [file], which Graphviz
   reads without escapes. *)
let test_dump_intrafile_graph_dot_backslash (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      let files =
        [ F.File ("a\\b.py", "def g():\n    return 0\n\ndef f():\n    return g()\n") ]
      in
      let exit_code =
        Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
          (fun (_cwd : Fpath.t) ->
            Show_subcommand.main caps
              [| "opengrep-show"; "dump-intrafile-graph"; "a\\b.py";
                 "--format"; "dot" |])
      in
      Exit_code.Check.ok exit_code)

(* The [tables] of the interfile export of the project [files], as CSV *)
let interfile_project_tables (caps : caps) (lang : string) (files : F.t list)
    (tables : string list) : unit =
  Testutil_files.with_tempfiles ~chdir:true ~verbose:true
    (files @ [ F.Dir ("out", []) ])
    (fun (_cwd : Fpath.t) ->
      let exit_code =
        Show_subcommand.main caps
          [| "opengrep-show"; "dump-interfile-graph"; lang; "."; "--format";
             "csv"; "--output"; "out" |]
      in
      Exit_code.Check.ok exit_code;
      List.iter
        (fun (table : string) ->
          print_string (UFile.read_file Fpath.(v "out" / table)))
        tables)

(* The [tables] of the interfile export of a project of one file, as CSV *)
let interfile_tables (caps : caps) (lang : string) (file : string)
    (content : string) (tables : string list) : unit =
  interfile_project_tables caps lang [ F.File (file, content) ] tables

let interfile_nodes (caps : caps) (lang : string) (file : string)
    (content : string) : unit =
  interfile_tables caps lang file content [ "nodes.csv" ]

(* A call of the parent constructor that the graph does not resolve is an
   unresolved call. *)
let test_unresolved_super_call (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_nodes caps "javascript" "a.js"
        "class A extends B {\n  constructor(x) {\n    super(x);\n  }\n}\n")

(* A call of a parent constructor of the project has an edge. *)
let test_resolved_super_call (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_nodes caps "javascript" "a.js"
        "class B {\n  constructor(x) {}\n}\n\
         class A extends B {\n  constructor(x) {\n    super(x);\n  }\n}\n")

(* A Ruby construction [K.new] of a class of the project has an edge at the
   class token, and is not an unresolved call. *)
let test_resolved_ruby_new (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "ruby" "a.rb"
        "class K\n  def initialize\n  end\nend\n\
         def f\n  K.new\nend\n"
        [ "nodes.csv"; "edges.csv" ])

(* A Ruby construction [K.new] outside every function has an edge at [new],
   and is not an unresolved call. *)
let test_resolved_ruby_toplevel_new (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "ruby" "a.rb"
        "class K\n  def initialize\n  end\nend\nK.new\n"
        [ "nodes.csv"; "edges.csv" ])

(* A Ruby construction [K.new] of a class of the project without
   [initialize] is not an unresolved call. *)
let test_ruby_new_without_initialize (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "ruby" "a.rb"
        "class K\nend\n\ndef f\n  K.new\nend\n"
        [ "nodes.csv"; "edges.csv" ])

(* A Ruby construction [Missing.new] of a class outside the project is an
   unresolved call. *)
let test_ruby_new_of_missing_class (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "ruby" "a.rb"
        "class K\nend\n\ndef f\n  Missing.new\nend\n"
        [ "nodes.csv"; "edges.csv" ])

(* A module included twice is one parent. *)
let test_ruby_parent_included_twice (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "ruby" "a.rb"
        "module M\nend\n\nclass K\n  include M\n  include M\nend\n"
        [ "edges.csv" ])

(* A spread and a template string are operations, not calls. *)
let test_unresolved_operation (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_nodes caps "javascript" "a.js"
        "function f(a) {\n  const b = [...a];\n  return `x${b}`;\n}\n")

(* The callee text of an unresolved call holds each token once, in source
   order. *)
let test_unresolved_callee_text (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_nodes caps "ruby" "a.rb"
        "class C\n  def m\n    @r.notify\n  end\nend\n")

(* An unresolved call in a Python lambda bound to a variable has an edge
   from the lambda. *)
let test_unresolved_call_in_lambda (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "python" "a.py"
        "def f():\n    g = lambda x: unknown(x)\n    return g\n"
        [ "nodes.csv"; "edges.csv" ])

(* A resolved call in a Python lambda bound to a variable is not an
   unresolved call, and has an edge from the lambda only. *)
let test_resolved_call_in_lambda (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "python" "a.py"
        "def known(x):\n    return x\n\n\
         def f():\n    g = lambda x: known(x)\n    return g\n"
        [ "nodes.csv"; "edges.csv" ])

(* An unresolved call in a nested Python function has an edge from the
   nested function only, which the enclosing function contains. *)
let test_unresolved_call_in_nested_def (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "python" "a.py"
        "def f():\n    def g():\n        unknown()\n    return g\n"
        [ "nodes.csv"; "edges.csv" ])

(* A Go method is contained in its receiver type. *)
let test_go_method_in_struct (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "go" "a.go"
        "package a\n\ntype S struct{}\n\nfunc (s S) M() {}\n\nfunc F() {}\n"
        [ "nodes.csv"; "edges.csv" ])

(* A call in an anonymous Python lambda, which the call graph has no vertex
   for, belongs to the function around it. *)
let test_unresolved_call_in_anonymous_lambda (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "python" "a.py"
        "def f(xs):\n    return map(lambda x: unknown(x), xs)\n"
        [ "nodes.csv"; "edges.csv" ])

(* A Go composite literal, which the generic AST carries as a construction,
   runs no constructor and is not an unresolved call. *)
let test_go_composite_literal_not_a_call (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "go" "a.go"
        "package a\n\ntype K struct{}\n\nfunc F() *K {\n\treturn &K{}\n}\n"
        [ "nodes.csv"; "edges.csv" ])

(* A Java array allocation runs no constructor and is not an unresolved
   call. *)
let test_java_array_allocation_not_a_call (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "java" "A.java"
        "class A {\n  int[] f() {\n    return new int[3];\n  }\n}\n"
        [ "nodes.csv"; "edges.csv" ])

(* A Go interface type contains its methods. *)
let test_go_interface_method (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "go" "a.go"
        "package a\n\ntype I interface {\n\tM()\n}\n"
        [ "nodes.csv"; "edges.csv" ])

(* A method of a Go alias of an interface type is a function node, with no
   interface node: the documented limit. *)
let test_go_interface_alias_method (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "go" "a.go"
        "package a\n\ntype I = interface {\n\tM()\n}\n"
        [ "nodes.csv"; "edges.csv" ])

(* A Python class inherits from the binding of its parent that precedes it,
   not from a later import of the same name. *)
let test_inherits_import_order (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_project_tables caps "python"
        [ F.Dir
            ( "pkg",
              [ F.File ("first.py", "class Base:\n    def run(self):\n        return 1\n");
                F.File ("second.py", "class Base:\n    def run(self):\n        return 2\n") ] );
          F.File
            ( "main.py",
              "from pkg.first import Base\n\nclass C(Base):\n    pass\n\n\
               from pkg.second import Base\n" ) ]
        [ "nodes.csv"; "edges.csv" ])

(* An import of a class that a package re-exports goes to the class; an
   import of a module outside the project goes to an external node. *)
let test_import_through_reexport (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_project_tables caps "python"
        [ F.Dir
            ( "pkg",
              [ F.File ("__init__.py", "from .mod import X\n");
                F.File ("mod.py", "class X:\n    pass\n") ] );
          F.File ("main.py", "import os\nfrom pkg import X\n") ]
        [ "nodes.csv"; "edges.csv" ])

(* The class of the [on] clause of a Dart mixin is a superclass constraint,
   and the superclass of a class is a parent. *)
let test_dart_superclass_constraint (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "dart" "a.dart"
        "class B {}\n\nmixin M on B {}\n\nclass C extends B {}\n"
        [ "nodes.csv"; "edges.csv" ])

(* A callee text that is not UTF-8 is written as U+FFFD. *)
let test_export_not_utf8 (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_nodes caps "python" "a.py"
        "def f():\n    getattr(1, \"\xe9\xff\")()\n")

(* [args] fail with [expected], in a directory of [a.py] and [files] *)
let test_error_with_files (caps : caps) (title : string) (files : F.t list)
    (args : string array) (expected : string) : Testo.t =
  t title (fun () ->
      let files = F.File ("a.py", "def f():\n    return 0\n") :: files in
      Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
        (fun (_cwd : Fpath.t) ->
          try
            let _exit = Show_subcommand.main caps args in
            failwith "opengrep show should fail"
          with
          | Error.Semgrep_error (msg, None) when String.equal msg expected -> ()))

let test_error (caps : caps) (title : string) (args : string array)
    (expected : string) : Testo.t =
  test_error_with_files caps title [] args expected

let test_error_missing_root (caps : caps) : Testo.t =
  test_error caps __FUNCTION__
    [| "opengrep-show"; "dump-interfile-graph"; "python"; "missing";
       "--format"; "dot" |]
    "the project root missing is not a directory"

let test_error_unwritable_output (caps : caps) : Testo.t =
  test_error caps __FUNCTION__
    [| "opengrep-show"; "dump-intrafile-graph"; "a.py"; "--format"; "dot";
       "--output"; "missing/graph.dot" |]
    "cannot write the graph: missing/graph.dot: No such file or directory"

let test_error_output_without_format (caps : caps) : Testo.t =
  test_error caps __FUNCTION__
    [| "opengrep-show"; "dump-intrafile-graph"; "a.py"; "--output";
       "graph.dot" |]
    "--output writes an exported graph: add --format with one of dot, \
     graphml, networkx, csv"

let test_error_intrafile_exclude (caps : caps) : Testo.t =
  test_error caps __FUNCTION__
    [| "opengrep-show"; "dump-intrafile-graph"; "a.py"; "--format"; "dot";
       "--exclude"; "vendor" |]
    "--include and --exclude select the files of a project: give them to \
     dump-interfile-graph"

(* The nodes of the interfile export of a project of [app/a.py] and
   [vendor/b.py], with the extra arguments [args] *)
let vendored_project_nodes (caps : caps) (args : string list) : unit =
  let files =
    [ F.Dir ("app", [ F.File ("a.py", "def a():\n    return 0\n") ]);
      F.Dir ("vendor", [ F.File ("b.py", "def b():\n    return 0\n") ]);
      F.Dir ("out", []) ]
  in
  Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
    (fun (_cwd : Fpath.t) ->
      let exit_code =
        Show_subcommand.main caps
          (Array.of_list
             ([ "opengrep-show"; "dump-interfile-graph"; "python"; ".";
                "--format"; "csv"; "--output"; "out" ]
             @ args))
      in
      Exit_code.Check.ok exit_code;
      print_string (UFile.read_file Fpath.(v "out" / "nodes.csv")))

let test_error_output_is_directory (caps : caps) : Testo.t =
  t __FUNCTION__ (fun () ->
      let files =
        [ F.File ("a.py", "def f():\n    return 0\n"); F.Dir ("out", []) ]
      in
      Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
        (fun (_cwd : Fpath.t) ->
          try
            let _exit =
              Show_subcommand.main caps
                [| "opengrep-show"; "dump-intrafile-graph"; "a.py"; "--format";
                   "dot"; "--output"; "out" |]
            in
            failwith "opengrep show should fail"
          with
          | Error.Semgrep_error (msg, None)
            when String.equal msg "cannot write the graph: out: Is a directory" ->
              ()))

(* The dot export of [a.py] written to [output], in a directory that also
   holds [files] *)
let write_dot_export (caps : caps) (files : F.t list) (output : string)
    (prepare : unit -> unit) (check : unit -> unit) : unit =
  Testutil_files.with_tempfiles ~chdir:true ~verbose:true
    (F.File ("a.py", "def f():\n    return 0\n") :: files)
    (fun (_cwd : Fpath.t) ->
      prepare ();
      let exit_code =
        Show_subcommand.main caps
          [| "opengrep-show"; "dump-intrafile-graph"; "a.py"; "--format"; "dot";
             "--output"; output |]
      in
      Exit_code.Check.ok exit_code;
      check ())

(* The dot export of [a.py] to [output], in a directory that also holds
   [files], fails with the message of an output that is a link, and leaves
   [target.txt] as it was. *)
let refused_dot_export (caps : caps) (files : F.t list) (output : string)
    (prepare : unit -> unit) : unit =
  Testutil_files.with_tempfiles ~chdir:true ~verbose:true
    (F.File ("a.py", "def f():\n    return 0\n")
    :: F.File ("target.txt", "kept") :: files)
    (fun (_cwd : Fpath.t) ->
      prepare ();
      (try
         let _exit =
           Show_subcommand.main caps
             [| "opengrep-show"; "dump-intrafile-graph"; "a.py"; "--format";
                "dot"; "--output"; output |]
         in
         failwith "opengrep show should fail"
       with
      | Error.Semgrep_error (msg, None)
        when String.equal msg
               (Printf.sprintf
                  "cannot write the graph: %s is a symbolic link or has other \
                   hard links"
                  output) ->
          ());
      if not (String.equal (UFile.read_file (Fpath.v "target.txt")) "kept")
      then failwith "the file was written through the link")

(* An output path that is a symbolic link is refused, as scan refuses it. *)
let test_output_symlink_not_followed (caps : caps) : Testo.t =
  t __FUNCTION__ (fun () ->
      refused_dot_export caps [ F.Symlink ("out.dot", "target.txt") ] "out.dot"
        Fun.id)

(* The export has the mode the umask gives a new file. *)
let test_output_mode_follows_umask (caps : caps) : Testo.t =
  t __FUNCTION__ (fun () ->
      List.iter
        (fun ((umask, expected) : int * int) ->
          let previous = Unix.umask umask in
          Fun.protect
            ~finally:(fun () -> ignore (Unix.umask previous : int))
            (fun () ->
              write_dot_export caps [] "out.dot" Fun.id (fun () ->
                  let mode = (Unix.stat "out.dot").Unix.st_perm in
                  if not (Int.equal mode expected) then
                    failwith
                      (Printf.sprintf "umask %o gives mode %o, not %o" umask
                         mode expected))))
        [ (0o022, 0o644); (0o077, 0o600) ])

(* A csv table that replaces a regular file keeps the mode of that file; a
   new table has the mode the umask gives a new file. *)
let test_csv_table_keeps_mode (caps : caps) : Testo.t =
  t __FUNCTION__ (fun () ->
      let files =
        [ F.File ("a.py", "def f():\n    return 0\n");
          F.Dir ("out", [ F.File ("nodes.csv", "previous") ]) ]
      in
      let previous = Unix.umask 0o022 in
      Fun.protect
        ~finally:(fun () -> ignore (Unix.umask previous : int))
        (fun () ->
          Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
            (fun (_cwd : Fpath.t) ->
              Unix.chmod "out/nodes.csv" 0o600;
              let exit_code =
                Show_subcommand.main caps
                  [| "opengrep-show"; "dump-intrafile-graph"; "a.py";
                     "--format"; "csv"; "--output"; "out" |]
              in
              Exit_code.Check.ok exit_code;
              List.iter
                (fun ((table, expected) : string * int) ->
                  let mode = (Unix.stat table).Unix.st_perm in
                  if not (Int.equal mode expected) then
                    failwith
                      (Printf.sprintf "%s has mode %o, not %o" table mode
                         expected))
                [ ("out/nodes.csv", 0o600); ("out/edges.csv", 0o644) ])))

(* An output path that is a hard link is refused; the other name of the
   file keeps its contents. *)
let test_output_hard_link_not_written (caps : caps) : Testo.t =
  t __FUNCTION__ (fun () ->
      refused_dot_export caps [] "out.dot" (fun () ->
          Unix.link "target.txt" "out.dot"))

(* A csv output directory reached through a symbolic link receives the
   tables. *)
let test_csv_symlinked_directory (caps : caps) : Testo.t =
  t __FUNCTION__ (fun () ->
      let files =
        [ F.File ("a.py", "def f():\n    return 0\n"); F.Dir ("real", []);
          F.Symlink ("out", "real") ]
      in
      Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
        (fun (_cwd : Fpath.t) ->
          let exit_code =
            Show_subcommand.main caps
              [| "opengrep-show"; "dump-intrafile-graph"; "a.py"; "--format";
                 "csv"; "--output"; "out" |]
          in
          Exit_code.Check.ok exit_code;
          if
            not
              (Sys.file_exists "real/nodes.csv"
              && Sys.file_exists "real/edges.csv")
          then failwith "the tables are not in the directory the link points to"))

(* An output file in a directory reached through a symbolic link is
   written. *)
let test_output_under_symlinked_directory (caps : caps) : Testo.t =
  t __FUNCTION__ (fun () ->
      write_dot_export caps
        [ F.Dir ("real", []); F.Symlink ("linked", "real") ]
        "linked/graph.dot" Fun.id
        (fun () ->
          if not (Sys.file_exists "real/graph.dot") then
            failwith "the export is not in the directory the link points to"))

let test_error_include_outside_root (caps : caps) : Testo.t =
  test_error_with_files caps __FUNCTION__
    [ F.Dir ("proj", [ F.File ("b.py", "def b():\n    return 0\n") ]) ]
    [| "opengrep-show"; "dump-interfile-graph"; "python"; "proj"; "--include";
       "../a.py"; "--format"; "dot" |]
    "--include and --exclude take a path under the project root proj: \
     ../a.py is not"

let test_error_include_symlink_outside_root (caps : caps) : Testo.t =
  test_error_with_files caps __FUNCTION__
    [ F.Dir ("outside", [ F.File ("b.py", "def b():\n    return 0\n") ]);
      F.Dir ("proj", [ F.Symlink ("linked", "../outside") ]) ]
    [| "opengrep-show"; "dump-interfile-graph"; "python"; "proj"; "--include";
       "linked"; "--format"; "dot" |]
    "--include and --exclude take a path under the project root proj: \
     linked is not"

(* A csv table that is a symbolic link is refused, as scan refuses it,
   before either table is written. *)
let test_csv_table_symlink_refused (caps : caps) : Testo.t =
  t __FUNCTION__ (fun () ->
      let files =
        [ F.File ("a.py", "def f():\n    return 0\n");
          F.File ("target.txt", "kept");
          F.Dir ("out", [ F.Symlink ("nodes.csv", "../target.txt") ]) ]
      in
      Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
        (fun (_cwd : Fpath.t) ->
          (try
             let _exit =
               Show_subcommand.main caps
                 [| "opengrep-show"; "dump-intrafile-graph"; "a.py";
                    "--format"; "csv"; "--output"; "out" |]
             in
             failwith "opengrep show should fail"
           with
          | Error.Semgrep_error (msg, None)
            when String.equal msg
                   "cannot write the graph: out/nodes.csv is a symbolic link \
                    or has other hard links" ->
              ());
          if not (String.equal (UFile.read_file (Fpath.v "target.txt")) "kept")
          then failwith "the file was written through the link";
          if Sys.file_exists "out/edges.csv" then
            failwith "edges.csv was written"))

(* A csv export whose second table cannot be written leaves the first
   table as it was. *)
let test_csv_pair_not_mixed (caps : caps) : Testo.t =
  t __FUNCTION__ (fun () ->
      let files =
        [ F.File ("a.py", "def f():\n    return 0\n");
          F.Dir
            ("out", [ F.File ("nodes.csv", "previous"); F.Dir ("edges.csv", []) ])
        ]
      in
      Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
        (fun (_cwd : Fpath.t) ->
          (try
             let _exit =
               Show_subcommand.main caps
                 [| "opengrep-show"; "dump-intrafile-graph"; "a.py";
                    "--format"; "csv"; "--output"; "out" |]
             in
             failwith "opengrep show should fail"
           with
          | Error.Semgrep_error (msg, None)
            when String.equal msg
                   "cannot write the graph: out/edges.csv is a directory" ->
              ());
          if
            not
              (String.equal (UFile.read_file Fpath.(v "out" / "nodes.csv"))
                 "previous")
          then failwith "nodes.csv was replaced";
          if
            List.exists
              (fun (name : string) -> String.starts_with ~prefix:".opengrep" name)
              (Array.to_list (Sys.readdir "out"))
          then failwith "a temporary file is left in out"))

(* A Ruby call with a block that does not resolve is one unresolved call. *)
let test_unresolved_block_call (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "ruby" "a.rb"
        "def f\n  missing(1) do |x|\n    x\n  end\nend\n"
        [ "nodes.csv"; "edges.csv" ])

(* Outside every function too. *)
let test_unresolved_top_level_block_call (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "ruby" "a.rb" "missing(1) do |x|\n  x\nend\n"
        [ "nodes.csv"; "edges.csv" ])

let test_error_graph_option_elsewhere (caps : caps) : Testo.t =
  test_error caps __FUNCTION__
    [| "opengrep-show"; "dump-ast"; "a.py"; "--output"; "out" |]
    "--format, --output, --include and --exclude apply to \
     dump-intrafile-graph and dump-interfile-graph only"

(* A csv field carries the value the other formats carry, also when it
   starts with a character that a spreadsheet reads as a formula. *)
let test_csv_formula_field (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_nodes caps "python" "=a.py" "def f():\n    return 0\n")

(* A child class inherits from every class node of its parent's qualified
   name: a Ruby class reopened in two files has two. *)
let test_inherits_reopened_class (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_project_tables caps "ruby"
        [ F.File ("a.rb", "class A\n  def x\n  end\nend\n");
          F.File ("b.rb", "class A\n  def y\n  end\nend\n");
          F.File ("c.rb", "class C < A\nend\n") ]
        [ "nodes.csv"; "edges.csv" ])

(* A method that implements two interfaces has a dispatch edge from each
   interface method, at one site. *)
let test_dispatch_from_two_interfaces (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_project_tables caps "java"
        [ F.File ("A.java", "interface A { void run(); }\n");
          F.File ("B.java", "interface B { void run(); }\n");
          F.File ("C.java", "class C implements A, B {\n  public void run() {}\n}\n") ]
        [ "nodes.csv"; "edges.csv" ])

(* A call of an imported project class without an explicit constructor is
   not an unresolved call; a call of an unknown name is. *)
let test_class_without_constructor (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_project_tables caps "python"
        [ F.Dir
            ("pkg",
             [ F.File ("__init__.py", "from .mod import X\n");
               F.File ("mod.py", "class X:\n    def run(self):\n        return 0\n") ]);
          F.File ("main.py", "from pkg import X\n\ndef go():\n    X().run()\n    Missing()\n") ]
        [ "nodes.csv"; "edges.csv" ])

(* Each file without a token, empty or comments only, has its own
   [<top_level>] node, at the start of the file. *)
let test_top_level_of_tokenless_files (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_project_tables caps "python"
        [ F.File ("a.py", ""); F.File ("b.py", "# a comment\n") ]
        [ "nodes.csv"; "edges.csv" ])

(* A C1 control character in a path is written as U+FFFD. *)
let test_export_c1_character (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_nodes caps "python" "a\xc2\x85b.py" "def f():\n    return 0\n")

(* A control character in a path is written as U+FFFD. *)
let test_export_control_character (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_nodes caps "python" "a\x01b.py" "def f():\n    return 0\n")

(* A project root given through a symbolic link gives paths relative to
   the root, as the root itself does. *)
let test_interfile_symlinked_root (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      let files =
        [ F.Dir ("p", [ F.File ("a.py", "def a():\n    return 0\n") ]);
          F.Symlink ("link", "p"); F.Dir ("out", []) ]
      in
      Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
        (fun (_cwd : Fpath.t) ->
          let exit_code =
            Show_subcommand.main caps
              [| "opengrep-show"; "dump-interfile-graph"; "python"; "link";
                 "--format"; "csv"; "--output"; "out" |]
          in
          Exit_code.Check.ok exit_code;
          print_string (UFile.read_file Fpath.(v "out" / "nodes.csv"))))

(* Without --format, dump-intrafile-graph prints the dot export. *)
let test_dump_intrafile_graph_default (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      let files =
        [ F.File ("a.py", "def g():\n    return 0\n\ndef f():\n    return g()\n") ]
      in
      let exit_code =
        Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
          (fun (_cwd : Fpath.t) ->
            Show_subcommand.main caps
              [| "opengrep-show"; "dump-intrafile-graph"; "a.py" |])
      in
      Exit_code.Check.ok exit_code)

(* --exclude leaves the files under a path out of the graph. *)
let test_interfile_exclude (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      vendored_project_nodes caps [ "--exclude"; "vendor" ])

(* An --exclude written [./vendor] or [vendor/] selects [vendor]. *)
let test_interfile_exclude_dot_slash (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      vendored_project_nodes caps [ "--exclude"; "./vendor" ])

let test_interfile_exclude_trailing_slash (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      vendored_project_nodes caps [ "--exclude"; "vendor/" ])

(* Without --exclude, the graph holds every file. *)
let test_interfile_no_exclude (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      vendored_project_nodes caps [])

(* An --exclude written as a glob that starts with [./] selects as the glob
   without it does. *)
let test_interfile_exclude_dot_slash_glob (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      vendored_project_nodes caps [ "--exclude"; "./vendor/*" ])

(* An --exclude written as an absolute path under the root selects as the
   path relative to the root does. *)
let test_interfile_exclude_absolute (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      let files =
        [ F.Dir ("app", [ F.File ("a.py", "def a():\n    return 0\n") ]);
          F.Dir ("vendor", [ F.File ("b.py", "def b():\n    return 0\n") ]);
          F.Dir ("out", []) ]
      in
      Testutil_files.with_tempfiles ~chdir:true ~verbose:true files
        (fun (_cwd : Fpath.t) ->
          let exit_code =
            Show_subcommand.main caps
              [| "opengrep-show"; "dump-interfile-graph"; "python"; ".";
                 "--format"; "csv"; "--output"; "out"; "--exclude";
                 Filename.concat (Sys.getcwd ()) "vendor" |]
          in
          Exit_code.Check.ok exit_code;
          print_string (UFile.read_file Fpath.(v "out" / "nodes.csv"))))

(* A call in a nested function that resolves in the scope of the enclosing
   function has its edge from the enclosing function, and is not an
   unresolved call. *)
let test_call_resolved_by_enclosing_function (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "python" "a.py"
        "def outer():\n    def helper(x): return x\n\
        \    def inner(x): return helper(x)\n    return inner(1)\n"
        [ "nodes.csv"; "edges.csv" ])

(* A call of an element of the result of a resolved call is an unresolved
   call, though it starts at the token of the resolved call. *)
let test_unresolved_call_of_element_of_resolved_call (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "python" "a.py"
        "def g():\n    return []\n\ndef main():\n    g()[0](1)\n"
        [ "nodes.csv"; "edges.csv" ])

(* A Kotlin call with a trailing lambda is one call: resolved, it has one
   edge; unresolved, it is one unresolved call. *)
let test_kotlin_trailing_lambda_call (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "kotlin" "a.kt"
        "fun run1(x: Int, f: () -> Unit) {}\n\
         fun main() {\n    run1(1) { }\n    absent(2) { }\n}\n"
        [ "nodes.csv"; "edges.csv" ])

(* The receiver call of a call with a trailing lambda is one unresolved
   call. *)
let test_kotlin_receiver_of_trailing_lambda_call_once (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "kotlin" "a.kt"
        "fun main(f: File) {\n    f.open().use { }\n}\n"
        [ "nodes.csv"; "edges.csv" ])

(* A class whose parent, outside the project, has the name of the class
   does not inherit from itself. *)
let test_class_not_its_own_parent (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "python" "a.py"
        "import lib\n\nclass Foo(lib.Foo):\n    pass\n"
        [ "nodes.csv"; "edges.csv" ])

(* A Ruby call with a block outside every function is one [call] edge. *)
let test_ruby_top_level_block_call_one_edge (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "ruby" "a.rb"
        "class W\n  def self.ign(x)\n  end\nend\nW.ign(1) do\nend\n"
        [ "nodes.csv"; "edges.csv" ])

(* The construction of a Java anonymous class is not an unresolved call. *)
let test_java_anonymous_class_not_a_call (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_tables caps "java" "A.java"
        "class A {\n  Object f() {\n    return new Object() { };\n  }\n}\n"
        [ "nodes.csv"; "edges.csv" ])

(* An import statement of two constants of a module is one [imports] edge
   to the module. *)
let test_import_of_two_constants_one_edge (caps : caps) : Testo.t =
  t ~checked_output:(Testo.stdout ()) __FUNCTION__ (fun () ->
      interfile_project_tables caps "python"
        [ F.File ("c.py", "A = 1\nB = 2\n");
          F.File ("d.py", "from c import A, B\n") ]
        [ "edges.csv" ])

(* A file parsed in part is exported with a warning. *)
let test_partially_parsed_file_warning (caps : caps) : Testo.t =
  t ~checked_output:(Testo.split_stdout_stderr ())
    ~normalize:[ Testutil_logs.mask_time ]
    __FUNCTION__ (fun () ->
      interfile_nodes caps "python" "a.py"
        "def f():\n    return 1\n\ntry:\n    pass\nexcept* ValueError:\n    pass\n")

(*****************************************************************************)
(* Entry point *)
(*****************************************************************************)

let tests (caps : caps) =
  Testo.categorize "Osemgrep Show (e2e)"
    ([
      test_error_no_arguments caps;
      (* This follows the same order than that the cases in
       * Show_CLI.show_kind (Version | SupportedLanguages | Identity | ...)
       *)
      (*      test_version caps; *)
      test_supported_languages caps;
      test_dump_pattern caps;
      test_dump_ast caps;
      test_dump_ast_when_error caps;
      test_dump_config caps;
      test_dump_rule_v2 caps;
      test_dump_rule_v2_unknown_option caps;
      test_dump_intrafile_graph_csv caps;
      test_dump_interfile_graph_structure caps;
      test_dump_intrafile_graph_no_site caps;
      test_dump_intrafile_graph_dot_path caps;
      test_dump_intrafile_graph_lambda_dot_path caps;
      test_dump_intrafile_graph_toplevel_callback caps;
      test_dump_intrafile_graph_dot_backslash caps;
      test_unresolved_super_call caps;
      test_resolved_super_call caps;
      test_resolved_ruby_new caps;
      test_resolved_ruby_toplevel_new caps;
      test_ruby_new_without_initialize caps;
      test_ruby_new_of_missing_class caps;
      test_ruby_parent_included_twice caps;
      test_unresolved_operation caps;
      test_unresolved_callee_text caps;
      test_unresolved_call_in_lambda caps;
      test_resolved_call_in_lambda caps;
      test_unresolved_call_in_nested_def caps;
      test_go_method_in_struct caps;
      test_import_through_reexport caps;
      test_dart_superclass_constraint caps;
      test_export_not_utf8 caps;
      test_error_missing_root caps;
      test_error_unwritable_output caps;
      test_error_output_without_format caps;
      test_error_intrafile_exclude caps;
      test_interfile_exclude caps;
      test_interfile_exclude_dot_slash caps;
      test_interfile_exclude_trailing_slash caps;
      test_interfile_no_exclude caps;
      test_error_output_is_directory caps;
      test_output_symlink_not_followed caps;
      test_output_hard_link_not_written caps;
      test_output_mode_follows_umask caps;
      test_csv_table_keeps_mode caps;
      test_csv_symlinked_directory caps;
      test_export_control_character caps;
      test_export_c1_character caps;
      test_output_under_symlinked_directory caps;
      test_error_graph_option_elsewhere caps;
      test_error_include_outside_root caps;
      test_unresolved_call_in_anonymous_lambda caps;
      test_go_composite_literal_not_a_call caps;
      test_java_array_allocation_not_a_call caps;
      test_go_interface_method caps;
      test_go_interface_alias_method caps;
      test_inherits_import_order caps;
      test_error_include_symlink_outside_root caps;
      test_unresolved_block_call caps;
      test_unresolved_top_level_block_call caps;
      test_csv_pair_not_mixed caps;
      test_csv_table_symlink_refused caps;
      test_csv_formula_field caps;
      test_inherits_reopened_class caps;
      test_top_level_of_tokenless_files caps;
      test_class_without_constructor caps;
      test_dispatch_from_two_interfaces caps;
      test_interfile_symlinked_root caps;
      test_dump_intrafile_graph_default caps;
      test_interfile_exclude_dot_slash_glob caps;
      test_interfile_exclude_absolute caps;
      test_call_resolved_by_enclosing_function caps;
      test_unresolved_call_of_element_of_resolved_call caps;
      test_kotlin_trailing_lambda_call caps;
      test_kotlin_receiver_of_trailing_lambda_call_once caps;
      test_class_not_its_own_parent caps;
      test_ruby_top_level_block_call_one_edge caps;
      test_java_anonymous_class_not_a_call caps;
      test_import_of_two_constants_one_edge caps;
      test_partially_parsed_file_warning caps;
      (* TODO? engine_path and command_for_core *)
    ]
    @ List.filter_map
        (fun ((name, format) : string * Graph_export.format) ->
          match format with
          | Graph_export.Csv -> None
          | Dot | Graphml | Networkx ->
              Some (test_dump_intrafile_graph_format caps name))
        Graph_export.formats)
