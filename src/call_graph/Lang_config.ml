(* Per-language taint/call-graph settings (HOF configs, constructor patterns). *)

type hof_kind =
  | MethodHOF of {
      methods : string list;
      arity : int;
      taint_arg_index : int;
    }
  | FunctionHOF of {
      functions : string list;
      arity : int;
      callback_index : int;
      data_index : int;
      taint_arg_index : int;
    }
  | ReturningFunctionHOF of {
      methods : string list;
    }

type collection_model_kind =
  | ArgTaintsThis of {
      methods : string list;
      arity : int;
      taint_arg_index : int;
      returns_this : bool;
    }
  | ThisTaintsReturn of {
      methods : string list;
      arity : int;
    }
  (* The receiver and one argument taint the return value: the argument is
     the default value that a read returns when the key is absent. *)
  | ThisAndArgTaintReturn of {
      methods : string list;
      arity : int;
      taint_arg_index : int;
    }

type construction_form =
  | Bare_call
  | New_keyword
  | New_method of string

type method_sets =
  | Shared_by_class_and_instance
  | Separate_for_class_and_instance

type t = {
  hof_configs : hof_kind list;
  collection_configs : collection_model_kind list;
  constructor_names : string list;
  construction : construction_form;
  method_sets : method_sets;
  callables_written_as_literals : bool;
  block_pass_operator : bool;
  (* Methods invoking `self` as a function (Runnable.run, Proc#call): a Fun-shaped receiver call becomes a direct lambda invocation. *)
  invoke_methods : string list;
  dynamic_send_methods : string list;
  class_accessor_methods : string list;
  (* [true] makes [extract_calls] skip nested fdefs/lambdas; unsafe where they need the enclosing scope ([self] in Python methods). The call graph then also records each call of a nested lambda as a call of its enclosing function. *)
  skip_nested_in_extract_calls : bool;
}

let empty = {
  hof_configs = [];
  collection_configs = [];
  constructor_names = [];
  construction = Bare_call;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = [];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let python = {
  hof_configs = [
    FunctionHOF { functions = ["map"; "filter"]; arity = 2; callback_index = 0; data_index = 1; taint_arg_index = 0 };
  ];
  collection_configs = [
    ArgTaintsThis { methods = ["append"; "add"]; arity = 1; taint_arg_index = 0; returns_this = false };
    ArgTaintsThis { methods = ["insert"]; arity = 2; taint_arg_index = 1; returns_this = false };
    ArgTaintsThis { methods = ["extend"; "update"]; arity = 1; taint_arg_index = 0; returns_this = false };
    ThisTaintsReturn { methods = ["pop"]; arity = 0 };
    ThisTaintsReturn { methods = ["get"; "pop"; "setdefault"]; arity = 1 };
    (* A read with a default takes the second model, which also returns the
       default's taint; the first applies where the class of the receiver
       is known and is not one of [dictionary_classes], and to a receiver
       marked as a type or a module where default propagation is off (see
       Dataflow_tainting.try_builtin_fallback_on_receiver). *)
    ThisTaintsReturn { methods = ["get"; "pop"; "setdefault"]; arity = 2 };
    ThisAndArgTaintReturn { methods = ["get"; "pop"; "setdefault"]; arity = 2; taint_arg_index = 1 };
    ThisTaintsReturn { methods = ["copy"; "keys"; "values"; "items"]; arity = 0 };
  ];
  constructor_names = ["__init__"];
  construction = Bare_call;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = [];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let ruby = {
  hof_configs = [
    MethodHOF {
      methods = ["map"; "each"; "select"; "filter"; "flat_map"; "collect"; "find"; "detect"];
      arity = 1;
      taint_arg_index = 0;
    };
    ReturningFunctionHOF {
      methods = ["map"; "each"; "select"; "filter"; "flat_map"; "collect"; "find"; "detect"];
    };
  ];
  collection_configs = [
    ArgTaintsThis { methods = ["push"; "append"; "unshift"; "prepend"]; arity = 1; taint_arg_index = 0; returns_this = true };
    ArgTaintsThis { methods = ["merge!"; "update"]; arity = 1; taint_arg_index = 0; returns_this = true };
    ThisTaintsReturn { methods = ["pop"; "shift"; "first"; "last"]; arity = 0 };
    ThisTaintsReturn { methods = ["fetch"; "dig"; "slice"]; arity = 1 };
    ThisTaintsReturn { methods = ["fetch"; "dig"]; arity = 2 };
    ThisTaintsReturn { methods = ["to_s"; "join"; "flatten"]; arity = 0 };
    ThisTaintsReturn { methods = ["join"]; arity = 1 };
  ];
  constructor_names = ["initialize"];
  construction = New_method "new";
  method_sets = Separate_for_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = true;
  invoke_methods = ["call"];
  dynamic_send_methods = ["send"; "public_send"];
  class_accessor_methods = ["class"];
  (* Safe: RSpec specs are anonymous-lambda nests with no [self.X] inheritance. *)
  skip_nested_in_extract_calls = true;
}

let crystal = ruby

let javascript = {
  hof_configs = [
    MethodHOF {
      methods = ["map"; "flatMap"; "filter"; "forEach"; "find"; "findIndex"; "some"; "every"];
      arity = 1;
      taint_arg_index = 0;
    };
    MethodHOF { methods = ["reduce"; "reduceRight"]; arity = 2; taint_arg_index = 1 };
  ];
  collection_configs = [
    ArgTaintsThis { methods = ["set"]; arity = 2; taint_arg_index = 1; returns_this = true };
    ArgTaintsThis { methods = ["push"; "unshift"]; arity = 1; taint_arg_index = 0; returns_this = false };
    ArgTaintsThis { methods = ["add"]; arity = 1; taint_arg_index = 0; returns_this = true };
    ThisTaintsReturn { methods = ["get"]; arity = 1 };
    ThisTaintsReturn { methods = ["pop"; "shift"]; arity = 0 };
    ThisTaintsReturn { methods = ["at"]; arity = 1 };
    ThisTaintsReturn { methods = ["toString"; "valueOf"; "join"]; arity = 0 };
    ThisTaintsReturn { methods = ["join"]; arity = 1 };
  ];
  constructor_names = ["constructor"];
  construction = New_keyword;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = [];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let typescript = {
  javascript with
  hof_configs = javascript.hof_configs;
}

let java = {
  hof_configs = [
    MethodHOF { methods = ["map"; "filter"; "forEach"; "flatMap"]; arity = 1; taint_arg_index = 0 };
  ];
  collection_configs = [
    ArgTaintsThis { methods = ["put"; "putIfAbsent"]; arity = 2; taint_arg_index = 1; returns_this = false };
    ArgTaintsThis { methods = ["add"; "addFirst"; "addLast"; "push"; "offer"]; arity = 1; taint_arg_index = 0; returns_this = false };
    ArgTaintsThis { methods = ["add"; "set"]; arity = 2; taint_arg_index = 1; returns_this = false };
    ArgTaintsThis { methods = ["append"]; arity = 1; taint_arg_index = 0; returns_this = true };
    ArgTaintsThis { methods = ["insert"]; arity = 2; taint_arg_index = 1; returns_this = true };
    ThisTaintsReturn { methods = ["get"; "getFirst"; "getLast"; "peek"; "poll"; "pop"; "remove"]; arity = 1 };
    ThisTaintsReturn { methods = ["toString"; "getFirst"; "getLast"; "peek"; "poll"; "pop"]; arity = 0 };
    ThisTaintsReturn { methods = ["next"]; arity = 0 };
  ];
  constructor_names = ["<init>"];
  construction = New_keyword;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = ["run"; "call"; "apply"; "accept"; "invoke"];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let kotlin = {
  hof_configs = [
    MethodHOF {
      methods = ["map"; "filter"; "forEach"; "flatMap"; "find"; "any"; "all"];
      arity = 0;
      taint_arg_index = 0;
    };
    MethodHOF {
      methods = ["map"; "filter"; "forEach"; "flatMap"; "find"; "any"; "all"];
      arity = 1;
      taint_arg_index = 0;
    };
  ];
  collection_configs = [
    ArgTaintsThis { methods = ["add"; "addFirst"; "addLast"]; arity = 1; taint_arg_index = 0; returns_this = false };
    ArgTaintsThis { methods = ["put"; "putIfAbsent"]; arity = 2; taint_arg_index = 1; returns_this = false };
    ArgTaintsThis { methods = ["append"]; arity = 1; taint_arg_index = 0; returns_this = true };
    ThisTaintsReturn { methods = ["get"; "getOrNull"]; arity = 1 };
    ThisTaintsReturn { methods = ["getOrDefault"]; arity = 2 };
    ThisTaintsReturn { methods = ["first"; "last"; "removeFirst"; "removeLast"]; arity = 0 };
    ThisTaintsReturn { methods = ["toString"]; arity = 0 };
  ];
  constructor_names = ["<init>"; "init"; "constructor"];
  construction = Bare_call;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = ["invoke"];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let scala = {
  hof_configs = [
    MethodHOF {
      methods = ["map"; "filter"; "foreach"; "flatMap"; "find"; "exists"; "forall"];
      arity = 1;
      taint_arg_index = 0;
    };
  ];
  collection_configs = [
    ArgTaintsThis { methods = ["append"; "prepend"; "addOne"; "add"]; arity = 1; taint_arg_index = 0; returns_this = true };
    ArgTaintsThis { methods = ["put"; "update"; "addOne"]; arity = 2; taint_arg_index = 1; returns_this = false };
    ThisTaintsReturn { methods = ["head"; "last"]; arity = 0 };
    ThisTaintsReturn { methods = ["apply"; "get"; "getOrElse"]; arity = 1 };
    ThisTaintsReturn { methods = ["mkString"; "toString"]; arity = 0 };
  ];
  constructor_names = ["<init>"];
  construction = Bare_call;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = [];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let csharp = {
  hof_configs = [
    MethodHOF {
      methods = ["Select"; "Where"; "ForEach"; "SelectMany"; "First"; "Any"; "All"];
      arity = 1;
      taint_arg_index = 0;
    };
  ];
  collection_configs = [
    ArgTaintsThis { methods = ["Add"; "Push"; "Enqueue"]; arity = 1; taint_arg_index = 0; returns_this = false };
    ArgTaintsThis { methods = ["Insert"]; arity = 2; taint_arg_index = 1; returns_this = false };
    ArgTaintsThis { methods = ["Add"; "TryAdd"]; arity = 2; taint_arg_index = 1; returns_this = false };
    ThisTaintsReturn { methods = ["Pop"; "Dequeue"; "Peek"]; arity = 0 };
    ThisTaintsReturn { methods = ["ElementAt"; "GetValueOrDefault"]; arity = 1 };
    ThisTaintsReturn { methods = ["ToString"]; arity = 0 };
  ];
  constructor_names = [".ctor"];
  construction = New_keyword;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = ["Invoke"];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let go = {
  (* Go declares no bare-name HOF configuration, because a bare name would match unrelated calls across the whole corpus.
     Auto-detection handles a function reference passed as an argument. *)
  hof_configs = [];
  collection_configs = [
    ArgTaintsThis { methods = ["Store"]; arity = 2; taint_arg_index = 1; returns_this = false };
    ThisTaintsReturn { methods = ["Load"]; arity = 1 };
  ];
  constructor_names = [];
  construction = Bare_call;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = [];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let rust = {
  hof_configs = [
    MethodHOF {
      methods = ["map"; "for_each"; "filter"; "flat_map"; "find"; "any"; "all"];
      arity = 1;
      taint_arg_index = 0;
    };
  ];
  collection_configs = [
    ArgTaintsThis { methods = ["push"; "push_front"; "push_back"]; arity = 1; taint_arg_index = 0; returns_this = false };
    ArgTaintsThis { methods = ["insert"]; arity = 2; taint_arg_index = 1; returns_this = false };
    ThisTaintsReturn { methods = ["pop"; "pop_front"; "pop_back"]; arity = 0 };
    ThisTaintsReturn { methods = ["get"; "get_mut"; "remove"]; arity = 1 };
    ThisTaintsReturn { methods = ["into_iter"; "iter"; "iter_mut"]; arity = 0 };
  ];
  constructor_names = ["new"];
  construction = Bare_call;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = [];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let swift = {
  hof_configs = [
    MethodHOF {
      methods = ["map"; "filter"; "forEach"; "flatMap"; "compactMap"; "first"; "contains"];
      arity = 1;
      taint_arg_index = 0;
    };
  ];
  collection_configs = [
    ArgTaintsThis { methods = ["append"]; arity = 1; taint_arg_index = 0; returns_this = false };
    ArgTaintsThis { methods = ["insert"]; arity = 2; taint_arg_index = 0; returns_this = false };
    ArgTaintsThis { methods = ["updateValue"]; arity = 2; taint_arg_index = 0; returns_this = false };
    ThisTaintsReturn { methods = ["popLast"; "removeFirst"; "removeLast"; "first"; "last"]; arity = 0 };
    ThisTaintsReturn { methods = ["remove"]; arity = 1 };
  ];
  constructor_names = ["init"];
  construction = Bare_call;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = [];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let php = {
  hof_configs = [
    FunctionHOF { functions = ["array_map"]; arity = 2; callback_index = 0; data_index = 1; taint_arg_index = 0 };
    FunctionHOF { functions = ["array_filter"; "array_walk"]; arity = 2; callback_index = 1; data_index = 0; taint_arg_index = 0 };
  ];
  collection_configs = [];
  constructor_names = ["__construct"];
  construction = New_keyword;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = true;
  block_pass_operator = false;
  invoke_methods = [];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let cpp = {
  hof_configs = [
    FunctionHOF { functions = ["for_each"]; arity = 3; callback_index = 2; data_index = 0; taint_arg_index = 0 };
    FunctionHOF { functions = ["transform"]; arity = 4; callback_index = 3; data_index = 0; taint_arg_index = 0 };
  ];
  collection_configs = [];
  constructor_names = [];
  construction = Bare_call;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = [];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let c = {
  cpp with
  hof_configs = cpp.hof_configs;
}

let ocaml_lang = {
  hof_configs = [];
  collection_configs = [];
  constructor_names = [];
  construction = Bare_call;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = [];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let lua = {
  hof_configs = [];
  collection_configs = [];
  constructor_names = [];
  construction = Bare_call;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = [];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let dart = {
  hof_configs = [
    MethodHOF {
      methods = ["map"; "where"; "forEach"; "expand"; "firstWhere";
                 "lastWhere"; "any"; "every"; "removeWhere"; "retainWhere"];
      arity = 1;
      taint_arg_index = 0;
    };
    (* reduce(combine) - combine(value, element), the element (arg 1) comes
       from the collection *)
    MethodHOF { methods = ["reduce"]; arity = 1; taint_arg_index = 1 };
  ];
  collection_configs = [
    (* List.add, Set.add, List.addAll, Map.addEntries - item taints this *)
    ArgTaintsThis { methods = ["add"; "addAll"; "addEntries"]; arity = 1; taint_arg_index = 0; returns_this = false };
    (* List.insert(index, item) - item taints this *)
    ArgTaintsThis { methods = ["insert"; "insertAll"]; arity = 2; taint_arg_index = 1; returns_this = false };
    (* StringBuffer.write/writeln/writeAll - str taints this *)
    ArgTaintsThis { methods = ["write"; "writeln"; "writeAll"]; arity = 1; taint_arg_index = 0; returns_this = false };
    (* accessors - this taints return *)
    ThisTaintsReturn { methods = ["removeLast"; "toString"; "join"; "toList"; "toSet"]; arity = 0 };
    ThisTaintsReturn { methods = ["removeAt"; "elementAt"; "remove"; "join"]; arity = 1 };
  ];
  (* Dart constructors are class-named (User.User), which is_constructor
     covers via the class-name equality check *)
  constructor_names = [];
  construction = Bare_call;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  (* Function objects: f.call(args) invokes the closure f *)
  invoke_methods = ["call"];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let elixir = {
  hof_configs = [
    FunctionHOF {
      functions = ["Enum.map"; "Enum.each"; "Enum.filter"; "Enum.flat_map"; "Enum.find"];
      arity = 2;
      callback_index = 1;
      data_index = 0;
      taint_arg_index = 0;
    };
  ];
  collection_configs = [];
  constructor_names = [];
  construction = Bare_call;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = [];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let julia = {
  hof_configs = [
    FunctionHOF { functions = ["map"; "foreach"; "filter"]; arity = 2; callback_index = 0; data_index = 1; taint_arg_index = 0 };
  ];
  collection_configs = [];
  constructor_names = [];
  construction = Bare_call;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = [];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let clojure = {
  hof_configs = [
    FunctionHOF {
      functions = ["map"; "filter"; "keep"; "remove"; "some"; "every?";
                   "mapv"; "filterv"; "mapcat"];
      arity = 2; callback_index = 0; data_index = 1; taint_arg_index = 0;
    };
    FunctionHOF {
      functions = ["reduce"];
      arity = 3; callback_index = 0; data_index = 2; taint_arg_index = 1;
    };
    FunctionHOF {
      functions = ["reduce"];
      arity = 2; callback_index = 0; data_index = 1; taint_arg_index = 1;
    };
  ];
  collection_configs = [];
  constructor_names = [];
  construction = Bare_call;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = [];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let apex = {
  hof_configs = [];
  collection_configs = [];
  constructor_names = ["<init>"];
  construction = New_keyword;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = [];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let vb = {
  hof_configs = [];
  collection_configs = [];
  constructor_names = ["New"];
  construction = New_keyword;
  method_sets = Shared_by_class_and_instance;
  callables_written_as_literals = false;
  block_pass_operator = false;
  invoke_methods = [];
  dynamic_send_methods = [];
  class_accessor_methods = [];
  skip_nested_in_extract_calls = false;
}

let get (lang : Lang.t) : t =
  match lang with
  | Lang.Python | Lang.Python2 | Lang.Python3 -> python
  | Lang.Ruby -> ruby
  | Lang.Crystal -> crystal
  | Lang.Js -> javascript
  | Lang.Ts -> typescript
  | Lang.Java -> java
  | Lang.Kotlin -> kotlin
  | Lang.Scala -> scala
  | Lang.Csharp -> csharp
  | Lang.Go -> go
  | Lang.Rust -> rust
  | Lang.Swift -> swift
  | Lang.Php -> php
  | Lang.Cpp -> cpp
  | Lang.C -> c
  | Lang.Ocaml -> ocaml_lang
  | Lang.Lua -> lua
  | Lang.Dart -> dart
  | Lang.Elixir -> elixir
  | Lang.Julia -> julia
  | Lang.Clojure -> clojure
  | Lang.Apex -> apex
  | Lang.Vb -> vb
  | _ -> empty

let uses_new_keyword (lang : Lang.t) : bool =
  match (get lang).construction with
  | New_keyword -> true
  | Bare_call
  | New_method _ -> false

let constructs_by_bare_call (lang : Lang.t) : bool =
  match (get lang).construction with
  | Bare_call -> true
  | New_keyword
  | New_method _ -> false

let construction_method (lang : Lang.t) : string option =
  match (get lang).construction with
  | New_method (name : string) -> Some name
  | Bare_call
  | New_keyword -> None

(* Languages where a constructor is declared with the name of its class. In
   every other language a method with that name is an ordinary method. PHP
   and Solidity are in the list for the constructors of their versions
   before 8 and before 0.5, Visual Basic because its front end gives
   [Sub New] the name of the class, and C because a C++ header is a target
   of a C rule. *)
let constructor_has_class_name (lang : Lang.t) : bool =
  match lang with
  | Lang.Java
  | Lang.Csharp
  | Lang.Cpp
  | Lang.C
  | Lang.Dart
  | Lang.Apex
  | Lang.Php
  | Lang.Solidity
  | Lang.Vb -> true
  | _ -> false

(* Languages where [super.f] in a class resolves to the next class after it
   in the linearisation of the receiver's class, not of the class that holds
   the call: Solidity, and Dart, where [super] in a mixin refers to the
   superclass of the mixin application, the class after the mixin in the
   linearisation of the class that applies it. *)
let super_follows_most_derived_order (lang : Lang.t) : bool =
  match lang with
  | Lang.Solidity
  | Lang.Dart -> true
  | _ -> false

(* Languages where a class inherits the overloads of a name that it does not
   override beside its own (Solidity). [Func_lookup.with_inherited_overloads]
   lets a nearer function hide an inherited one of the same arity: an
   override has the parameter types, so the arity, of the function it
   overrides, and an inherited overload of the same arity and other
   parameter types is hidden too. Elsewhere a class's own function of a
   name hides the inherited ones. *)
let inherited_overloads_merge (lang : Lang.t) : bool =
  match lang with
  | Lang.Solidity -> true
  | _ -> false

(* Languages where one scope holds several concrete functions of one name
   and arity told apart by parameter types. Elsewhere such definitions are
   pattern clauses (Elixir, Clojure) or redefinitions, never a group. *)
let overloads_by_type (lang : Lang.t) : bool =
  match lang with
  | Lang.Java
  | Lang.Kotlin
  | Lang.Scala
  | Lang.Csharp
  | Lang.Swift
  | Lang.Cpp
  | Lang.Dart
  | Lang.Apex
  | Lang.Solidity ->
      true
  | _ -> false

(* The canonical names of the generic types whose arguments are the members
   of a union: in Python, [typing.Optional[X]] is [X | None] and
   [typing.Union[X, Y]] is [X | Y]. *)
let union_type_constructors (lang : Lang.t) : string list list =
  match lang with
  | Lang.Python
  | Lang.Python2
  | Lang.Python3 ->
      [ [ "typing"; "Optional" ]; [ "typing"; "Union" ] ]
  | _ -> []

(* The classes of the mappings whose read with a default, as [get(k, d)],
   returns the default when the key is absent: the [dict] subclasses and the
   [Mapping] classes of the standard library, by canonical name. *)
let dictionary_classes (lang : Lang.t) : string list list =
  match lang with
  | Lang.Python
  | Lang.Python2
  | Lang.Python3 ->
      [
        [ "dict" ];
        [ "typing"; "Dict" ];
        [ "typing"; "DefaultDict" ];
        [ "typing"; "OrderedDict" ];
        [ "typing"; "Counter" ];
        [ "typing"; "ChainMap" ];
        [ "typing"; "Mapping" ];
        [ "typing"; "MutableMapping" ];
        [ "collections"; "defaultdict" ];
        [ "collections"; "OrderedDict" ];
        [ "collections"; "Counter" ];
        [ "collections"; "ChainMap" ];
        [ "collections"; "UserDict" ];
        [ "collections"; "Mapping" ];
        [ "collections"; "MutableMapping" ];
        [ "collections"; "abc"; "Mapping" ];
        [ "collections"; "abc"; "MutableMapping" ];
        [ "UserDict"; "UserDict" ];
        [ "UserDict"; "IterableUserDict" ];
        [ "types"; "MappingProxyType" ];
        [ "weakref"; "WeakKeyDictionary" ];
        [ "weakref"; "WeakValueDictionary" ];
        [ "shelve"; "Shelf" ];
      ]
  | _ -> []

(* Whether a named argument binds a parameter: in PHP the argument 'ids: $v'
   binds the parameter '$ids', whose name carries the sigil. Elsewhere the
   argument binds the parameter of the same name. In Swift and Crystal a label
   can differ from the parameter it binds, and the front ends keep only the
   parameter, so a labelled argument binds a parameter only when the two are
   written alike. *)
let named_argument_binds (lang : Lang.t) ~(argument : string)
    ~(parameter : string) : bool =
  match lang with
  | Lang.Php ->
      Int.equal (String.length parameter) (String.length argument + 1)
      && Char.equal parameter.[0] '$'
      && String.ends_with ~suffix:argument parameter
  | _ -> String.equal argument parameter

(* Whether the rest parameter also collects the named arguments that bind no
   parameter: PHP 8.1 collects them into the variadic parameter under their
   names. *)
let rest_collects_unbound_named_arguments (lang : Lang.t) : bool =
  match lang with
  | Lang.Php -> true
  | _ -> false

(* The languages for which cross-function (intrafile) taint analysis is
   fully supported; in the others it runs, but the call graph may miss calls
   and the scan warns that results may be incomplete.
   coupling: the help text of --taint-intrafile in CLI_common *)
let supports_intrafile (lang : Lang.t) : bool =
  match lang with
  | Lang.Apex
  | Lang.C
  | Lang.Clojure
  | Lang.Cpp
  | Lang.Crystal
  | Lang.Csharp
  | Lang.Dart
  | Lang.Elixir
  | Lang.Go
  | Lang.Java
  | Lang.Js
  | Lang.Julia
  | Lang.Kotlin
  | Lang.Lua
  | Lang.Php
  | Lang.Python
  | Lang.Python2
  | Lang.Python3
  | Lang.Ruby
  | Lang.Rust
  | Lang.Scala
  | Lang.Swift
  | Lang.Ts
  | Lang.Vb ->
      true
  | _ -> false

(* A Scala XML literal is data: an element is not a call of the function
   with its tag. *)
let xml_elements_are_calls (lang : Lang.t) : bool =
  match lang with
  | Lang.Scala -> false
  | _ -> true

(* Languages whose import specifiers refer to files relative to the importing
   file or to project module paths, so a per-file resolved import does not
   carry a project-qualified module path. *)
let import_specifiers_refer_to_files (lang : Lang.t) : bool =
  match lang with
  | Lang.Js
  | Lang.Ts
  | Lang.Lua
  | Lang.Bash
  | Lang.Circom
  | Lang.Solidity
  | Lang.Dart ->
      true
  | _ -> false

let hof_method_names (lang : Lang.t) : string list =
  (get lang).hof_configs |> List.concat_map (function
    | MethodHOF { methods; _ }
    | ReturningFunctionHOF { methods; _ } -> methods
    | FunctionHOF _ -> [])

let hof_function_specs (lang : Lang.t) : (string list * int) list =
  (get lang).hof_configs |> List.filter_map (function
    | FunctionHOF { functions; callback_index; _ } ->
      Some (functions, callback_index)
    | MethodHOF _ | ReturningFunctionHOF _ -> None)
