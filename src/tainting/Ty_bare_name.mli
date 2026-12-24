(* These functions extract the bare class name of a [G.type_]. *)

module G = AST_generic

val bare_name_of_name : G.name -> string option

val instance_or_declared_type : G.id_info -> G.type_ option

(* The package qualifier of a name: [pkg] in [pkg.Foo]; [None] for bare [Id]. *)
val qualifier_of_name : G.name -> string option

(* Keeps the qualifier; strips pointer/ref but not generic application. *)
val qualified_class_name_of_ty : G.type_ -> G.name option

(* The canonical name of a name or a dotted name: an imported identifier
   refers to the canonical name of its import, an unbound one to its text;
   [None] for an identifier bound in the file and for any other expression. *)
val canonical_name_of_expr : G.expr -> string list option

(* The members of a union or optional type ([A | B], [A?], [Optional[A]],
   [Union[A, B]]), left to right; any other type is its only member. *)
val union_members_of_ty : Lang.t -> G.type_ -> G.type_ list

(* The classes of a class type, or of the members of a union or optional
   type ([A | B], [A?], [Optional[A]], [Union[A, B]]), left to right. *)
val class_names_of_ty : Lang.t -> G.type_ -> G.name list

(* The qualified name of a type written as a dotted expression; [None] for
   every other shape. *)
val dotted_class_name_of_ty : G.type_ -> G.name option

val class_name_of_ty : G.type_ -> G.name option

(* Like [class_name_of_ty] but also unwraps generics/pointer-ref;
   [~through_funty:true] walks function types to their return. *)
val inner_class_name_of_ty :
  ?through_funty:bool -> G.type_ -> G.name option

val inner_qualified_class_name_of_ty :
  ?through_funty:bool -> G.type_ -> G.name option
