(* Copyright (C) 2020-2023 r2c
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

open Common

(* In Angular JS, we have some "Injectable" classes, which are marked with an
   @Injectable decorator.
   https://angular.io/guide/dependency-injection-in-action
   These classes may reference parameters to the constructor of the class, outside
   of the actual code of the constructor itself.
   So we must add them to the scope, should we find the decorator and a constructor's
   parameters.
   This also works for `@Component`.
*)
let is_js_angular_decorator s =
  match s with
  | "Injectable"
  | "Component" ->
      true
  | _else_ -> false

(* This extracts package aliases from Go import specifiers that users may find
 * convenient for rule-writing purposes. *)
let go_package_alias s =
  let pkgpath, pkgbase =
    match
      List_.init_and_last_opt
        (Import_string.path_segments ~separators:Import_string.slash s)
    with
    | Some (pkgpath, pkgbase) -> (pkgpath, pkgbase)
    | None -> ([], s)
  in
  if pkgbase =~ "v[0-9]+" then
    (* e.g. google.golang.org/api/youtube/v3 *)
    match pkgpath with
    | [] -> pkgbase
    | _else_ -> Common2.list_last pkgpath
  else if pkgbase =~ "\\(.+\\)-go" then
    (* e.g. github.com/dgrijalva/jwt-go *)
    matched1 pkgbase
  else (* default convention *)
    pkgbase

let module_of_import_string ~(drop_extension : bool) (lang : Lang.t)
    ((str, tok) : string AST_generic.wrap) : AST_generic.ident list =
  let module_ =
    match lang with
    | Lang.Js
    | Lang.Ts ->
        Js_import_specifier.(module_name ~drop_extension (of_string str))
    | Lang.Go -> [ go_package_alias str ]
    | Lang.Solidity ->
        [
          Import_string.without_extension
            ~extensions:(Lang.ext_of_lang Lang.Solidity)
            (Import_string.last_segment ~separators:Import_string.slash str);
        ]
    | _ -> [ Import_string.last_segment ~separators:Import_string.slash str ]
  in
  List.map (fun (identifier : string) -> (identifier, tok)) module_

let module_of_require_string ((str, tok) : string AST_generic.wrap) :
    AST_generic.ident list =
  List.map
    (fun (identifier : string) -> (identifier, tok))
    (Js_import_specifier.require_module_name str)
