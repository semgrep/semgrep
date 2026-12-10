(* Emma Jin
 *
 * Copyright (C) 2021, 2025 Semgrep Inc.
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
module Y = Yaml
module S = Yaml.Stream
module E = Yaml.Stream.Event
module M = Yaml.Stream.Mark
module A = AST_yaml

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* Parsing YAML using the ocaml-yaml lib (https://github.com/avsm/ocaml-yaml)
 * and returning an AST_yaml document.
 *
 * We're not using tree-sitter this time because the tree-sitter-yaml grammar is
 * complicated (see https://github.com/tree-sitter-grammars/tree-sitter-yaml).
 * This is partly because YAML is whitespace sensitive and this does fit very
 * well with parser generators like tree-sitter.
 *
 * This is why instead of using tree-sitter-yaml to parse YAML files we use
 * the OCaml library ocaml-yaml (which itself relies on a C library). We
 * also use this parser to parse YAML rules for semgrep. To get positions, we
 * use the low-level ocaml-yaml Stream API, which we now parse into AST_yaml
 * (we used to go directly to the generic AST).
 *
 * Before we parse a YAML file, we first need to replace ellipses with valid
 * YAML. All ellipses are replaced with
                 __sgrep_ellipses__ : __sgrep_ellipses__
 * This means - ... becomes - __sgrep_ellipses__ : __sgrep_ellipses__, which
 * is a little awkward, since this looks like a dictionary. However, we will
 * recognize this as a single ellipsis in parse
 *
 * It is unfortunately impossible to simply replace every ellipsis with that
 * because we need to add dashes to match other list items
 *
 * alternatives:
 *  - tree-sitter-yaml: https://github.com/tree-sitter-grammars/tree-sitter-yaml
 *    forked from the unmaintained https://github.com/ikatyang/tree-sitter-yaml
 *    but really hard to read grammar.
 *  - kit-ty-kate yaml parser using menhir https://github.com/kit-ty-kate/yummy
 *    but toy project
 *
 * history: the code in this file used to be in yaml_to_generic.ml but with
 * the introduction of the intermediate AST_yaml.ml the code is now split in
 * two.
 *)

(*****************************************************************************)
(* Types *)
(*****************************************************************************)

(* right now we just pass down the filename in the environment, but
 * we could need to pass more information later.
 *)
type env = {
  (* when we parse a pattern, the filename is fake ("<pattern_file>") *)
  file : Fpath.t;
  (* This is the literal text of the program.
     We will use this to help us find the proper content of a metavariable
     matching a "folded" or "literal" style string.
     Essentially, a string using "|" or ">".
  *)
  text : string;
  (* function *)
  bytepos_to_pos : (int -> int * int) option;
  (* From yaml.mli: "[parser] tracks the state of generating {!Event.t}
   * values" *)
  parser : S.parser;
  anchors : (string, A.value * E.pos) Base.Hashtbl.t;
  mutable last_event : (E.t * E.pos) option;
  is_target : bool;
}

(*****************************************************************************)
(* Helper functions *)
(*****************************************************************************)

(* TODO: get rid of, could be handle by using Result.t in make_alias *)
exception UnrecognizedAlias of Tok.t

(* TODO: should export in .mli as it is not captured in this module *)
exception UnreachableList

let sgrep_ellipses_inline = "__sgrep_ellipses__"
let sgrep_ellipses = "__sgrep_ellipses__: __sgrep_ellipses__"

let p_token = function
  | E.Stream_start _ -> "stream start"
  | E.Stream_end -> "stream end"
  | E.Document_start _ -> "document start"
  | E.Document_end _ -> "document end"
  | E.Sequence_start _ -> "sequence start"
  | E.Sequence_end -> "sequence end"
  | E.Mapping_start _ -> "mapping start"
  | E.Mapping_end -> "mapping end"
  | E.Alias _ -> "alias"
  | E.Scalar { value; _ } -> "scalar " ^ value
  | E.Nothing -> "nothing"

let _pos_str
    {
      E.start_mark = { M.index = s_index; M.line = s_line; M.column = s_column };
      E.end_mark = { M.index = e_index; M.line = e_line; M.column = e_column };
    } =
  Printf.sprintf "index: %d line: %d col %d -> index: %d line: %d col %d"
    s_index (s_line + 1) s_column e_index (e_line + 1) e_column

let tok (index, line, column) (str : string) (env : env) : Tok.t =
  let pos = Pos.make env.file ~line:(line + 1) ~column index in
  Tok.OriginTok { str; pos }

let mk_tok ?(style : Y.scalar_style = `Plain)
    {
      E.start_mark = { M.index; M.line; M.column };
      E.end_mark = { M.index = e_index; _ };
      _;
    } (str : string) (env : env) : Tok.t =
  let index, line, column, str =
    match style with
    (* This is for strings that use `|`, `>` and strip markers `+`, `-`
     *)
    | `Literal
    | `Folded ->
        let s = String.sub env.text (index + 1) (e_index - index - 1) in
        let l = String.length s in
        if String.starts_with "+" s then
          (index + 2, line, column + 2, String.sub s 1 (l - 1))
        else if String.starts_with "-" s then
          (index + 2, line, column + 2, String.sub s 1 (l - 1))
        else (index + 1, line, column + 1, s)
    (* This is for strings that use quotes.
     *)
    | `Double_quoted
    | `Single_quoted ->
        (index, line, column, String.sub env.text index (e_index - index))
    | `Plain
    | `Any ->
        (index, line, column, str)
  in
  (* their tokens are 0 indexed for line and column, AST_generic's are 1
   * indexed for line, 0 for column *)
  tok (index, line, column) str env

let mk_bracket
    ( {
        E.start_mark =
          { M.index = s_index; M.line = s_line; M.column = s_column };
        _;
      },
      {
        E.end_mark = { M.index = e_index; M.line = e_line; M.column = e_column };
        _;
      } ) v env =
  (* The end index needs to be adjusted by one because the token is off *)
  let e_index' = e_index - 1 in
  let e_line, e_column =
    match env.bytepos_to_pos with
    | None -> (e_line, e_column)
    | Some f ->
        let e_line, e_column = f e_index' in
        (* e_line - 1 because tok expects e_line 0-indexed *)
        (e_line - 1, e_column)
  in
  ( tok (s_index, s_line, s_column) "(" env,
    v,
    tok (e_index', e_line, e_column) ")" env )

(*****************************************************************************)
(* Error management *)
(*****************************************************************************)

exception ImpossibleDots

let error str v pos env =
  let t = mk_tok pos (p_token v) env in
  raise (Parsing_error.Other_error (str, t))

let get_res (file : Fpath.t) = function
  | Result.Error (`Msg str) ->
      let loc = Loc.first_loc_of_file file in
      let tok = Tok.tok_of_loc loc in
      raise (Parsing_error.Other_error (str, tok))
  | Result.Ok v -> v

let do_parse (env : env) : E.t * E.pos =
  match S.do_parse env.parser with
  (* like get_res, but with better error location *)
  | Result.Error (`Msg str) ->
      let prefix, tok =
        match env.last_event with
        | None ->
            let loc = Loc.first_loc_of_file env.file in
            ("(incorrect error location) ", Tok.tok_of_loc loc)
        | Some (v, pos) ->
            ( "(approximate error location; error nearby after) ",
              mk_tok pos (p_token v) env )
      in
      raise (Parsing_error.Other_error (prefix ^ str, tok))
  | Result.Ok (ev, pos) ->
      env.last_event <- Some (ev, pos);
      (ev, pos)

(*****************************************************************************)
(* Parser functions *)
(*****************************************************************************)

let make_node f anchor args env =
  let node_expr = f args env in
  (match anchor with
  | Some anchor -> Base.Hashtbl.set env.anchors ~key:anchor ~data:node_expr
  | None -> ());
  node_expr

let make_alias anchor pos env =
  let t = mk_tok pos anchor env in
  match Base.Hashtbl.find env.anchors anchor with
  | Some (expr, _p) -> (A.Alias ((anchor, t), expr), pos)
  | None -> raise (UnrecognizedAlias t)

(*
   A tag is a sort of type annotation e.g. '!number 42' tags the value
   '42' with the tag 'number'.
*)
let apply_optional_tag (tag : string option) (tag_pos : E.pos) (e : A.value) env
    : A.value =
  match tag with
  | None -> e
  | Some tag_str ->
      let tag_name =
        if String.starts_with "!" tag_str then
          (* "!foo" -> "foo", "!$X" -> "$X"
             Removing the exclamation mark is necessary for the metavariable
             to be identified during matching. *)
          String_.safe_sub tag_str 1 (String.length tag_str - 1)
        else (* invalid but safer than an exception *)
          tag_str
      in
      let tok = mk_tok tag_pos tag_str env in
      A.Tag ((tag_name, tok), e)

(*
   Parse a regular int or float literal that is known to not be a
   NaN or an infinity.

   YAML spec: https://yaml.org/spec/1.2.2/#10214-floating-point
   OCaml spec: https://ocaml.org/manual/5.3/api/Stdlib.html

   The YAML spec isn't very clear. An online YAML validator comes in
   handy: https://www.yamllint.com/

   alt: check the string against two regexps:
   - one matching YAML float/int literals that can be converted with
     float_of_string;
   - another matching YAML float/int literals can only be converted with
     int_of_string, namely octal int literals.
*)
let parse_yaml_number str : float option =
  match float_of_string_opt str with
  | Some _ as res ->
      (* Hack hack hack
         Exclude the following valid OCaml float literals:
         - literals starting with whitespace: "  42"
         - literals containing underscores: "1_000"
         - NaNs: "nan", "nAn", ... with optional sign and leading spaces
         - infinities: "inf", "inF", "infinity", ... with optional sign
           and leading spaces
         - hexadecimal floats: "0x1.2"
         But preserve the following:
         - ordinary decimal notation: "1", "1.", "1.2", "-1", ...
         - power notation: "1e10", "-1.2E10"
         - integers: "42", "0xabcDEF", "0o42", "0x1e2"
      *)
      if
        String.exists
          (function
            | ' '
            | '\t'
            | '\n'
            | '_'
            | 'n'
            | 'N' (* NaNs and inf(inity) *) ->
                true
            | _ -> false)
          str
      then None
      else if
        (* exclude hexadecimal floats containing a period *)
        String.contains str '.'
        && String.exists
             (function
               | 'x'
               | 'X' ->
                   true
               | _ -> false)
             str
      then None
      else
        (* intersection of valid YAML numbers and valid OCaml
             float literals *)
        res
  | None ->
      (* Check for valid YAML numbers that are not valid OCaml floats.
         We need to accept octal int literals such as "0o644".
         OCaml ints may contain underscores but not YAML ints. *)
      if
        String.exists
          (function
            | 'o'
            | 'O' ->
                true
            | _ -> false)
          str
        && not (String.contains str '_')
      then int_of_string_opt str |> Option.map float
      else None

(* Scalars must first be checked for sgrep patterns *)
(* Then, they may need to be converted from a string to a value *)
let scalar (tag, pos, value, (style : Y.scalar_style)) env : A.value * E.pos =
  (* If it's a target, then we don't want to parse it like a metavariable,
     or else matching will mess up when it attempts to match a pattern
     metavariable to target YAML code which looks like a metavariable
     (but ought to be interpreted as a string)
  *)
  let quoted =
    match style with
    | `Double_quoted
    | `Single_quoted ->
        true
    | `Folded
    | `Literal
    | `Plain
    | `Any ->
        false
  in
  let expr =
    if AST_generic.is_metavar_name value && (not env.is_target) && not quoted
    then A.Metavar (value, mk_tok pos "" env)
    else
      let token = mk_tok ~style pos value env in
      if quoted then A.S (value, token)
      else
        match value with
        | "__sgrep_ellipses__" -> A.Ellipsis (Tok.fake_tok token "...")
        (* TODO: emma: I will put "" back to Null and have either a warning or
         * an error when we try to parse a string and get Null in another PR.
         *)
        | "null"
        | "NULL"
        | "Null"
        | "~" ->
            A.Null token
        | "y"
        | "Y"
        | "yes"
        | "Yes"
        | "YES"
        | "true"
        | "True"
        | "TRUE"
        | "on"
        | "On"
        | "ON" ->
            A.Bool (true, token)
        | "n"
        | "N"
        | "no"
        | "No"
        | "NO"
        | "false"
        | "False"
        | "FALSE"
        | "off"
        | "Off"
        | "OFF" ->
            A.Bool (false, token)
        | "-.inf" -> A.Float (Some neg_infinity, token)
        | ".inf"
        | "+.inf" ->
            A.Float (Some infinity, token)
        | ".nan"
        | "+.nan"
        | "-.nan"
        | ".NaN"
        | "-.NaN"
        | "+.NaN"
        | ".NAN"
        | "-.NAN"
        | "+.NAN" ->
            A.Float (Some nan, token)
        | str -> (
            match parse_yaml_number str with
            | Some _ as num -> A.Float (num, token)
            | None -> A.S (str, token))
  in

  let expr = apply_optional_tag tag pos expr env in
  (expr, pos)

(* Sequences are arrays in the generic AST *)
let sequence (tag, start_pos, (es, end_pos)) env : A.value * E.pos =
  let expr = A.Sequence (mk_bracket (start_pos, end_pos) es env) in
  let expr = apply_optional_tag tag start_pos expr env in
  (expr, end_pos)

(* Mappings are dictionaries in the generic AST *)
let mappings (tag, start_pos, (es, end_pos)) env : A.value * E.pos =
  let expr =
    match es with
    | [ A.Ellipsis t ] -> A.Ellipsis t
    | _ -> A.Mapping (mk_bracket (start_pos, end_pos) es env)
  in
  let expr = apply_optional_tag tag start_pos expr env in
  (expr, end_pos)

let make_mapping (pos1, pos2) ((key, value) : A.value * A.value) env :
    A.value * E.pos =
  match (key, value) with
  | A.Ellipsis _, A.Ellipsis _ ->
      let tok = mk_tok pos1 "..." env in
      (A.Ellipsis (Tok.fake_tok tok "..."), pos2)
  | _ -> (A.KV (key, value), pos2)

let make_doc start_pos (doc, end_pos) env : A.value list =
  match doc with
  | [] -> []
  | [ x ] -> [ x ]
  | xs -> [ A.Sequence (mk_bracket (start_pos, end_pos) xs env) ]

let parse_with_env (env : env) : A.value list =
  (* Parse states *)
  let rec read_stream () : A.value list =
    match do_parse env with
    | E.Stream_start _, pos -> make_doc pos (read_documents []) env
    | v, pos -> error "Expected start of string, got" v pos env
  and read_documents acc : A.value list * E.pos =
    match do_parse env with
    | E.Document_start _, _pos ->
        let docs, _ = read_document () in
        let rest, end_pos = read_documents acc in
        (docs :: rest, end_pos)
    | E.Stream_end, pos -> (acc, pos)
    | v, pos ->
        error "Expected start of document or end of stream, got" v pos env
  and read_document () : A.value * E.pos =
    let node_ast, _ = read_node () in
    match do_parse env with
    | E.Document_end _, pos -> (node_ast, pos)
    | v, pos -> error "Expected end of document, got" v pos env
  and read_node ?node_val:(res = None) () : A.value * E.pos =
    let res =
      match res with
      | None -> do_parse env
      | Some r -> r
    in
    match res with
    | E.Alias { anchor }, pos -> (
        try make_alias anchor pos env with
        | UnrecognizedAlias _ ->
            (error "Unrecognized alias" (E.Alias { anchor }) pos env, pos))
    | E.Scalar { anchor; tag; value; style; _ }, pos ->
        make_node scalar anchor (tag, pos, value, style) env
    | E.Sequence_start { anchor; tag; _ }, pos ->
        make_node sequence anchor (tag, pos, read_sequence []) env
    | E.Mapping_start { anchor; tag; _ }, pos ->
        make_node mappings anchor (tag, pos, read_mappings []) env
    | v, pos ->
        error "Expected a valid YAML element or end of sequence, got" v pos env
  and read_sequence acc : A.value list * E.pos =
    (* Capture the mutable `last_event` field prior to parsing, as the *)
    (* `Sequence_end` event needs to make use of it. *)
    let last_ev = env.last_event in
    match do_parse env with
    | E.Sequence_end, pos ->
        (* The `Sequence_end` event position is inaccurate: it specifies the *)
        (* position immediately prior to the next token. This causes comments *)
        (* and the leading whitespace of the next yaml element to be chomped on *)
        (* autofix. *)
        let pos' = Option.fold ~none:pos ~some:(fun (_, pos) -> pos) last_ev in
        (* Important: we mess with the pos, we need to propagate it for consumers *)
        (* of env.last_ev. *)
        env.last_event <- Some (E.Sequence_end, pos');
        (acc, pos')
    | v, pos ->
        let seq = fst (read_node ~node_val:(Some (v, pos)) ()) in
        let rest, end_pos = read_sequence acc in
        (seq :: rest, end_pos)
  and read_mappings acc : A.value list * E.pos =
    (* Capture the mutable `last_event` field prior to parsing, as the *)
    (* `Mapping_end` event needs to make use of it. *)
    let last_ev = env.last_event in
    match do_parse env with
    | E.Mapping_end, pos ->
        (* The `Mapping_end` event position is inaccurate: it specifies the *)
        (* position immediately prior to the next token. This causes comments *)
        (* and the leading whitespace of the next yaml element to be chomped on *)
        (* autofix. *)
        let pos' = Option.fold ~none:pos ~some:(fun (_, pos) -> pos) last_ev in
        (* Important: we mess with the pos, we need to propagate it for consumers *)
        (* of env.last_ev. *)
        env.last_event <- Some (E.Mapping_end, pos');
        (acc, pos')
    | v, pos ->
        let map = read_mapping (v, pos) in
        let rest, end_pos = read_mappings acc in
        (map :: rest, end_pos)
  and read_mapping first_node : A.value =
    let key, pos1 =
      match first_node with
      | E.Scalar { anchor; tag; value; style; _ }, pos ->
          make_node scalar anchor (tag, pos, value, style) env
      (* ???? *)
      | E.Mapping_start _, start_pos ->
          let _mappings, end_pos = read_mappings [] in
          ( A.OtherMapping (mk_tok start_pos "" env, mk_tok end_pos "" env),
            end_pos )
      | v, pos -> error "Expected a valid scalar, got" v pos env
    in
    let value, pos2 = read_node () in
    let value, _ = make_mapping (pos1, pos2) (key, value) env in
    value
  in
  read_stream ()

(*****************************************************************************)
(* Preprocess the file to replace ellipses with a standin value *)
(*****************************************************************************)

let substring str first last = String.sub str first (last - first)

(* Match ellipses to previous line with same indentation *)
let last_same_whitespace whitespace context =
  let target_len = String.length whitespace in
  let rec find_last_whitespace context =
    match context with
    | [] -> None
    | (ws_len, ws) :: xs ->
        if ws_len = target_len then Some ws else find_last_whitespace xs
  in
  find_last_whitespace context

(* Used for '- ...' when the '...' is being replaced by
 * '- __sgrep_ellipses__' and we want to keep both dashes.
 * We expect that |e_sp| <= |w_sp| because we match ' ...'
 * with ' - foo', but in that case would take ' ' as e_sp
 * ' and ' - ' as w_sp
 *)
let union_whitespace e_sp w_sp =
  let esp_len = String.length e_sp in
  let check_esp i c =
    if i < esp_len then
      match e_sp.[i] with
      | ' ' -> c
      | c1 -> c1
    else c
  in
  String.mapi check_esp w_sp

(* Ellipses will not be immediately replaced in the case of
 * ...
 * - foo
 * so when '- foo' has been read we check for whether there
 * is an ellipsis that can now be resolved
 *)
let convert_leftover_ellipses (prev_space_len, prev_space) ~is_line ellipses =
  let rec convert_ellipses ellipses =
    match ellipses with
    | [] -> ([], ellipses)
    | (ellipses_space_len, ellipses_space) :: rest ->
        let converted_ellipses, _ = convert_ellipses rest in
        (* Don't convert when you see
         *    ...
         *    ...
         *)
        if is_line && ellipses_space_len = prev_space_len then
          ( (union_whitespace ellipses_space prev_space ^ sgrep_ellipses)
            :: converted_ellipses,
            rest ) (* Do convert when you see
                    *    ...
                    *  ...
                    *)
        else if ellipses_space_len > prev_space_len then
          ((ellipses_space ^ sgrep_ellipses) :: converted_ellipses, rest)
        else ([], ellipses)
  in
  convert_ellipses ellipses

(* Given "  - foo", return 2, "  - ", so that if you have
 *   ...
 *   - foo
 * This converts to
 *   - __sgrep_ellipses__
 *   - foo
 * recognizing the ... as aligned with - foo but using its -
 *)
let split_whitespace line =
  let line_len = String.length line in
  let rec read_string i =
    if i = line_len then (line, "")
    else
      match line.[i] with
      | ' '
      | '\t'
      | '-' ->
          read_string (i + 1)
      | _ -> (substring line 0 i, substring line i line_len)
  in
  let whitespace, line = read_string 0 in
  if String.contains whitespace '-' then
    (String.index whitespace '-', whitespace, line)
  else (String.length whitespace, whitespace, line)

(* Split a line by the ellipses *)
let split_on_ellipses line =
  let rec split line i ellipses_start num_dots =
    let line_length = String.length line in
    if i = line_length then [ line ]
    else
      match line.[i] with
      | '.' -> (
          match num_dots with
          | 0 -> split line (i + 1) i 1
          | 1 -> split line (i + 1) ellipses_start 2
          | 2 ->
              substring line 0 ellipses_start
              :: split (substring line (i + 1) line_length) 0 0 0
          | _ -> raise ImpossibleDots)
      | _ -> split line (i + 1) 0 0
  in
  let pieces = split line 0 0 0 in
  pieces

(* Pop child lines when the pattern exits *)
let rec exit_context whitespace_len context =
  match context with
  | [] -> []
  | (prev_len, _) :: rest ->
      if prev_len > whitespace_len then exit_context whitespace_len rest
      else context

(***** Preprocess the yaml *****)

let preprocess_yaml (str : string) : string =
  let lines = String.split_on_char '\n' str in
  (* Main processing function *)
  let rec process_lines lines context ellipses =
    match lines with
    | [] -> []
    | line :: rest ->
        let hyphen_loc, ws, str = split_whitespace line in
        let context', line', ellipses' =
          match String.trim str with
          | "..." -> (
              let ws_len = String.length ws in
              let conv, ellipses' =
                convert_leftover_ellipses (ws_len, ws) ~is_line:false ellipses
              in
              match last_same_whitespace ws context with
              | Some ws -> (context, conv @ [ ws ^ sgrep_ellipses ], ellipses')
              | None -> (context, conv, (ws_len, ws) :: ellipses'))
          | _ ->
              let conv, ellipses' =
                convert_leftover_ellipses (hyphen_loc, ws) ~is_line:true
                  ellipses
              in
              ( (hyphen_loc, ws) :: exit_context hyphen_loc context,
                conv
                @ [
                    String.concat sgrep_ellipses_inline (split_on_ellipses line);
                  ],
                ellipses' )
        in
        line' @ process_lines rest context' ellipses'
  in
  String.concat "\n" (process_lines lines [] [])

(* The YAML parser returns the charpos as the number of unicode (not 8-bit)
   characters. However, the bytepos_to_pos function expects the bytepos
   to be the number of 8-bit characters. This difference causes incorrect
   line/col to be assigned to the end tokens of mappings after unicode
   characters. *)
(* Note that the YAML parser does return a correct line and col, which we
   use everywhere else. However, it gives an exclusive end when returning
   the token that ends a mapping/sequence/other bracket, whereas Semgrep
   expects an inclusive end. To adjust this, we currently need the bytepos *)
(* To make the two agree, each byte of a non-ASCII character is replaced
   with one ASCII character before parsing. The replacements are letters,
   digits, '+' and '/': none of them is a YAML indicator, a quote,
   a backslash or a blank, so masking can't turn text into an anchor,
   an alias, a tag, a directive, a comment, a quoted scalar or an escape
   sequence. *)

(* The first byte of a multibyte character (0xC0-0xFF) becomes one of these
   letters. They occur in no boolean, null, number, metavariable or
   ellipsis, so a scalar containing a non-ASCII character remains
   a string. *)
let lead_byte_masks = "hjkmqvwz"

(* Each continuation byte (0x80-0xBF) gets its own character, so that
   two characters starting with the same byte remain different. *)
let continuation_byte_masks =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let mask_unicode (str : string) : string =
  String.map
    (fun c ->
      let code = Char.code c in
      if code < 0x80 then c
      else if code < 0xC0 then continuation_byte_masks.[code - 0x80]
      else lead_byte_masks.[code mod String.length lead_byte_masks])
    str

(*****************************************************************************)
(* Entry points *)
(*****************************************************************************)

let parse_yaml_file ~is_target (file : Fpath.t) (str : string) : A.document =
  (* we do not preprocess the yaml here; ellipsis should be transformed
   * only in the pattern *)
  let bytepos_to_pos =
    Some (Pos.full_converters_large file).bytepos_to_linecol_fun
  in
  let parser = get_res file (S.parser str) in
  let env =
    {
      file;
      text = str;
      bytepos_to_pos;
      parser;
      anchors = Base.Hashtbl.Poly.create ~size:1 ();
      last_event = None;
      is_target;
    }
  in
  parse_with_env env

let make_pattern_expr (e : A.value list) : A.any =
  match e with
  (* If the user creates a pattern with a single field, assume they just want *
   * to match the field, not the whole enclosing container *)
  | [ A.Mapping (_lp, [ x ], _rp) ] -> A.V x
  | [ A.Sequence (_lp, [ x ], _rp) ] -> A.V x
  | [ x ] -> A.V x
  | _ -> raise UnreachableList

let any ?(src_path = Fpath.v "<pattern_file>") (str : string) : A.any =
  let str = preprocess_yaml (mask_unicode str) in
  let parser = get_res src_path (S.parser str) in
  let env =
    {
      file = src_path;
      text = str;
      bytepos_to_pos = None;
      parser;
      anchors = Base.Hashtbl.Poly.create ~size:1 ();
      last_event = None;
      is_target = false;
    }
  in
  let xs = parse_with_env env in
  make_pattern_expr xs

let parse (file : Fpath.t) : AST_yaml.document =
  let str = mask_unicode (UFile.read_file file) in
  parse_yaml_file ~is_target:true file str
