(* Austin Theriault
 *
 * Copyright (C) 2019-2023 Semgrep, Inc.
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

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)

let t = Testo.create

(*****************************************************************************)
(* Code *)
(*****************************************************************************)

let real_fetch_tests caps =
  let fetch_ocaml_rules () =
    match
      Rule_fetching.rules_from_dashdash_config ~rewrite_rule_ids:false
        caps (Rules_config.R (Pack "ocaml"))
    with
    | [ { rules; _ } ], [] ->
        Alcotest.(check bool) "fetch ocaml rules" true (not @@ List_.null rules)
    | _ -> Alcotest.fail "fetch ocaml rules; got no rules or got rule errors"
  in
  Testo.categorize "fetch tests"
    [
      t "fetch ocaml rules 1" fetch_ocaml_rules;
      t "fetch ocaml rules 2" fetch_ocaml_rules;
      t "fetch ocaml rules 3" fetch_ocaml_rules;
      t "fetch ocaml rules 4" fetch_ocaml_rules;
      t "fetch ocaml rules 5" fetch_ocaml_rules;
    ]

(* The registry endpoint that each shortcut accepted by --config asks for.
   No request is made; only the URL is built. *)
let registry_url_tests () =
  let base : string = "https://registry.invalid" in
  let check (name : string) (kind : Rules_config.registry_config_kind)
      (path : string) : unit =
    let url : string =
      Semgrep_envvars.with_envvar "SEMGREP_URL" base (fun () ->
          Uri.to_string (Semgrep_Registry.url_of_registry_config_kind kind))
    in
    Alcotest.(check string) name (base ^ path) url
  in
  check "auto" Rules_config.Auto "/c/p/default";
  check "r2c" Rules_config.R2c "/c/p/r2c";
  check "a pack" (Rules_config.Pack "default") "/c/p/default";
  check "a ruleset" (Rules_config.Registry "python") "/c/r/python";
  check "a snippet" (Rules_config.Snippet "aBcDeF") "/c/s/aBcDeF"

let registry_tests =
  Testo.categorize "registry tests"
    [ t "the url of each registry shortcut" registry_url_tests ]

(* The request that a client sends for an https destination through the proxy
   [http://<proxy_userinfo>127.0.0.1:<port>], as received by a local proxy that
   answers every request with 407. *)
let request_received_by_proxy (proxy_userinfo : string) : Cohttp.Request.t =
  Lwt_platform.run
    (let socket = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
     let%lwt () =
       Lwt_unix.bind socket (Unix.ADDR_INET (Unix.inet_addr_loopback, 0))
     in
     Lwt_unix.listen socket 1;
     let port : int =
       match Lwt_unix.getsockname socket with
       | Unix.ADDR_INET (_, port) -> port
       | Unix.ADDR_UNIX _ -> Alcotest.fail "the proxy socket is not a TCP socket"
     in
     let received, receive = Lwt.wait () in
     let stop, stop_server = Lwt.wait () in
     let callback (_connection : Cohttp_lwt_unix.Server.conn)
         (request : Cohttp.Request.t) (_body : Cohttp_lwt.Body.t) :
         Cohttp_lwt_unix.Server.response Lwt.t =
       Lwt.wakeup_later receive request;
       Cohttp_lwt_unix.Server.respond_string
         ~status:`Proxy_authentication_required ~body:"" ()
     in
     let server =
       Cohttp_lwt_unix.Server.create ~stop ~mode:(`TCP (`Socket socket))
         (Cohttp_lwt_unix.Server.make ~callback ())
     in
     let proxy : Uri.t =
       Uri.of_string (Printf.sprintf "http://%s127.0.0.1:%d" proxy_userinfo port)
     in
     let connection_cache =
       Cohttp_lwt_unix.Connection_proxy.create
         ~scheme_proxy:[ ("https", proxy) ]
         ~proxy_headers:(Http_helpers.proxy_headers proxy)
         ()
     in
     (* cohttp raises [Failure] when the proxy refuses the CONNECT. *)
     let%lwt tunnel_refused : bool =
       Lwt.catch
         (fun () ->
           let%lwt _response =
             Cohttp_lwt_unix.Connection_proxy.call connection_cache `GET
               (Uri.of_string "https://rules.invalid/")
           in
           Lwt.return false)
         (function
           | Failure _ -> Lwt.return true
           | exn -> Lwt.reraise exn)
     in
     Lwt.wakeup_later stop_server ();
     let%lwt () = server in
     Alcotest.(check bool) "the proxy refused the tunnel" true tunnel_refused;
     match Lwt.state received with
     | Lwt.Return request -> Lwt.return request
     | Lwt.Sleep
     | Lwt.Fail _ ->
         Alcotest.fail "the proxy received no request")

let check_proxy_authorization (proxy_userinfo : string)
    (expected : string option) () : unit =
  let request : Cohttp.Request.t = request_received_by_proxy proxy_userinfo in
  Alcotest.(check string)
    "method" "CONNECT"
    (Cohttp.Code.string_of_method (Cohttp.Request.meth request));
  Alcotest.(check (option string))
    "Proxy-Authorization" expected
    (Cohttp.Header.get (Cohttp.Request.headers request) "proxy-authorization")

let check_proxy_uri (value : string) ~(userinfo : string option)
    ~(host : string) ~(port : int option) () : unit =
  let proxy : Uri.t = Http_helpers.proxy_uri value in
  Alcotest.(check (option string)) "userinfo" userinfo (Uri.userinfo proxy);
  Alcotest.(check (option string)) "host" (Some host) (Uri.host proxy);
  Alcotest.(check (option int)) "port" port (Uri.port proxy)

let test_proxy_scheme_is_read_at_the_start () : unit =
  Alcotest.(check (option string))
    "scheme" (Some "http")
    (Uri.scheme (Http_helpers.proxy_uri "user:pa://ss@proxy.invalid:3128"))

(* The error that [Http_helpers.call_client] returns when the client raises
   [Invalid_argument message]. *)
let error_of_client_exception (message : string) : string =
  let raising_client (_request : Cohttp.Request.t) (_body : Cohttp_lwt.Body.t) :
      Http_mock_client.test_response Lwt.t =
    invalid_arg message
  in
  let call () : (Cohttp.Response.t * string, string) result =
    Lwt_platform.run
      (Http_helpers.call_client `GET (Uri.of_string "https://rules.invalid/"))
  in
  match Http_mock_client.with_testing_client raising_client call () with
  | Error error -> error
  | Ok _ -> Alcotest.fail "the request succeeded"

let test_client_exception_is_redacted () : unit =
  let error : string =
    error_of_client_exception
      "No host was provided in URI http://user:secretpw@proxy.invalid:3128."
  in
  Alcotest.(check bool)
    "the userinfo is redacted" true
    (String_.contains ~term:"URI http://***@proxy.invalid:3128." error);
  Alcotest.(check bool)
    "the password is absent" false
    (String_.contains ~term:"secretpw" error);
  Alcotest.(check bool)
    "a URI without userinfo is unchanged" true
    (String_.contains ~term:"URI http://proxy.invalid:3128."
       (error_of_client_exception
          "No host was provided in URI http://proxy.invalid:3128."))

let proxy_tests =
  Testo.categorize "proxy tests"
    [
      t "a proxy value with a login and without a scheme is an http proxy"
        (check_proxy_uri "user:pass@proxy.invalid:3128"
           ~userinfo:(Some "user:pass") ~host:"proxy.invalid" ~port:(Some 3128));
      t "a proxy value without a scheme is an http proxy"
        (check_proxy_uri "proxy.invalid:3128" ~userinfo:None
           ~host:"proxy.invalid" ~port:(Some 3128));
      t "a proxy value with a scheme is parsed as it is"
        (check_proxy_uri "https://user:pass@proxy.invalid" ~userinfo:(Some "user:pass")
           ~host:"proxy.invalid" ~port:None);
      t "a proxy value with \"://\" after its start has no scheme"
        test_proxy_scheme_is_read_at_the_start;
      t "the text of a client exception is redacted in the error"
        test_client_exception_is_redacted;
      t "the user and password of the proxy URL are sent on the CONNECT"
        (check_proxy_authorization "user:pass@" (Some "Basic dXNlcjpwYXNz"));
      t "no Proxy-Authorization is sent when the proxy URL has no user"
        (check_proxy_authorization "" None);
      t "no Proxy-Authorization is sent when the proxy URL has no password"
        (check_proxy_authorization "user@" None);
    ]

let tests caps =
  Testo.categorize_suites "OSemgrep Fetch"
    [ real_fetch_tests caps; registry_tests; proxy_tests ]
