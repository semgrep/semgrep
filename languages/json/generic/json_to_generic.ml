(* Yoann Padioleau
 *
 * Copyright (C) 2020 Semgrep Inc.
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
open AST_json
module G = AST_generic

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* Conversions from JSON ASTs to the generic AST *)

(*****************************************************************************)
(* Helpers *)
(*****************************************************************************)

let fb = Tok.unsafe_fake_bracket

(*****************************************************************************)
(* AST_json.program (= AST_js.expr) -> AST_generic  *)
(*****************************************************************************)

let parse_json_string json =
  try
    Some
      (Yojson.Safe.read_string
         (Yojson.init_lexer ~buf:(Buffer.create 128) ())
         (Lexing.from_string json))
  with
  | Yojson.Json_error _ -> None

(* This is not very efficient but yojson doesn't provide a function to parse
   the string contents without quotes. *)
let unescape_json_string_contents data = parse_json_string ("\"" ^ data ^ "\"")

(* The JS parser strips quotes from the name but preserves them in the
 * token. Keep "$KEY" as a string so the matcher binds only its contents.
 * A bare $KEY must still match the entire key expression. *)
let key_expr ((name, tok) as id) =
  if
    AST_generic.is_metavar_name name
    && String.equal name (Tok.content_of_tok tok)
  then G.N (G.Id (id, G.empty_id_info ())) |> G.e
  else G.L (G.String (fb id)) |> G.e

let expr ?(unescape_strings = false) x =
  let e = Js_to_generic.expr x in

  let visitor =
    object (_self : 'self)
      inherit [_] AST_generic.map_legacy as super

      method! visit_expr env e =
        (* apply on children *)
        let e = super#visit_expr env e in
        match e.G.e with
        | Record (lp, xs, rp) ->
            let ys =
              xs
              |> List.map (function
                | G.F
                    {
                      s =
                        G.DefStmt
                          ( { G.name = G.EN (G.Id (id, _)); _ },
                            FieldDefColon { vinit = Some e; _ } );
                      _;
                    } ->
                    Either.Left (id, e)
                | G.F { s = ExprStmt ({ e = Ellipsis t; _ }, _); _ } ->
                    Either.Right t
                | x -> failwith (spf "not a JSON field: %s" (G.show_field x)))
            in
            let zs =
              ys
              |> List.map (function
                | Either.Left (id, e) ->
                    let key = key_expr id in
                    G.Container (G.Tuple, Tok.unsafe_fake_bracket [ key; e ])
                    |> G.e
                | Either.Right t -> G.Ellipsis t |> G.e)
            in
            G.Container (G.Dict, (lp, zs, rp)) |> G.e
        | G.L (G.String (_, (escaped, t), _)) when unescape_strings ->
            let unescaped =
              match unescape_json_string_contents escaped with
              | Some s -> s
              | None ->
                  (* This really should not happen, but this is also
                     decent error recovery.
                     Compare with: assert false *)
                  escaped
            in
            G.L (G.String (fb (unescaped, t))) |> G.e
        | _ -> e
    end
  in
  visitor#visit_expr () e

let program ?unescape_strings ast =
  ignore unescape_strings;
  let e = expr ?unescape_strings ast in
  [ G.exprstmt e ]

let any x =
  match x with
  | E e -> G.E (expr e)
  | PartialSingleField (v1, _v2, v3) ->
      let key = key_expr v1 in
      G.E
        (G.Container (G.Tuple, Tok.unsafe_fake_bracket [ key; expr v3 ]) |> G.e)

(*****************************************************************************)
(* AST_json.value  -> AST_generic.expr  *)
(*****************************************************************************)

let rec value_to_generic (x : value) : G.expr =
  match x with
  | Null tok -> G.L (G.Null tok) |> G.e
  | Bool (b, tok) -> G.L (G.Bool (b, tok)) |> G.e
  | Number (fopt, tok) -> G.L (G.Float (fopt, tok)) |> G.e
  (* TODO? apply also the special string treatment above ? *)
  | String (s, tok) -> G.L (G.String (fb (s, tok))) |> G.e
  | Array (l, xs, r) ->
      G.Container (G.Array, (l, List.map value_to_generic xs, r)) |> G.e
  | Object (l, kvs, r) ->
      let kvs' =
        List.map
          (fun ((k, tok), v) ->
            let key = G.L (G.String (fb (k, tok))) |> G.e in
            let value = value_to_generic v in
            G.Container (G.Tuple, fb [ key; value ]) |> G.e)
          kvs
      in
      G.Container (G.Dict, (l, kvs', r)) |> G.e
