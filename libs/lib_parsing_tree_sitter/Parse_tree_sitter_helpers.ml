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
open Fpath_.Operators

(* alt: could also use Log_lib_parsing.Log *)
module Log = Log_tree_sitter.Log

(*****************************************************************************)
(* Prelude *)
(*****************************************************************************)
(* A few helpers to help factorize code between the different
 * Parse_xxx_tree_sitter.ml files.
 *)

(*****************************************************************************)
(* Types *)
(*****************************************************************************)
type 'a env = {
  file : Fpath.t;
  (* get the charpos (offset) in file given a line x col.
     Raises Not_found! *)
  conv : int * int -> int;
  extra : 'a;
}

(*****************************************************************************)
(* API *)
(*****************************************************************************)

(* O(num_lines) lookup table mapping 1-based (line, 0-based col) to byte offset.
   Stores each line's starting byte offset in [line_starts], plus a trailing
   [eof] sentinel at index [num_lines] so line lengths are derived without a
   second array. Scans raw binary chunks instead of [input_line] to avoid
   allocating per-line strings (notably large minified lines). *)
let line_col_to_pos file =
  let line_starts = Dynarray.create () in
  (* <= 256 words on 64-bit so the scratch buffer stays on the minor heap *)
  let buf = Bytes.make 2040 '\000' in
  (* Record every line ending in [buf.[0 .. chunk_len - 1]], where [chunk_pos]
     is the file byte offset of [buf.[0]] and [line_start] is where the current
     unterminated line began. Returns the updated [line_start] after the chunk. *)
  let rec scan_newlines chunk_pos i chunk_len line_start =
    if i >= chunk_len then line_start
    else
      match Bytes.index_from_opt buf i '\n' with
      | Some nl when nl < chunk_len ->
          Dynarray.add_last line_starts line_start;
          scan_newlines chunk_pos (nl + 1) chunk_len (chunk_pos + nl + 1)
      (* Ignore any stale '\n' left past [chunk_len] from an earlier read *)
      | Some _
      | None ->
          line_start
  in
  let eof =
    UFile.with_open_in file (fun chan ->
        let rec loop chunk_pos line_start =
          let chunk_len = In_channel.input chan buf 0 (Bytes.length buf) in
          if Int.equal chunk_len 0 then
            if line_start < chunk_pos then (
              (* Final line lacks a trailing '\n'; add +1 so the sentinel still
                 encodes [len = next_start - start - 1]. *)
              Dynarray.add_last line_starts line_start;
              chunk_pos + 1)
            else chunk_pos
          else
            let line_start = scan_newlines chunk_pos 0 chunk_len line_start in
            loop (chunk_pos + chunk_len) line_start
        in
        loop 0 0)
  in
  Dynarray.add_last line_starts eof;
  let num_lines = Dynarray.length line_starts - 1 in
  fun (line, col) ->
    if line >= 1 && line <= num_lines then
      let start = Dynarray.get line_starts (line - 1) in
      (* Subtract 1 for the '\n' (or virtual sentinel byte on the last line) *)
      let len = Dynarray.get line_starts line - start - 1 in
      (* [col = len] is valid: points at the line's '\n' / end-of-line *)
      if col >= 0 && col <= len then start + col else raise Not_found
    else if Int.equal line (num_lines + 1) && Int.equal col 0 then
      (* EOF position after the last line (or (1, 0) -> 0 for an empty file) *)
      eof
    else raise Not_found

(* Patterns are given as a one line string with '\n' characters (huh?)
   TODO: Explain the desired behavior *)
let line_col_to_pos_pattern _str (_line, col) = col

let token env (tok : Tree_sitter_run.Token.t) =
  let loc, str = tok in
  let start = loc.Tree_sitter_run.Loc.start in
  (* Parse_info is 1-line based and 0-column based, like Emacs *)
  let line = start.Tree_sitter_run.Loc.row + 1 in
  let column = start.Tree_sitter_run.Loc.column in
  let file = env.file in
  let bytepos =
    match env.conv (line, column) with
    | x -> x
    | exception Not_found ->
        raise
          (Tok.NoTokenLocation
             (spf
                "Could not convert (line %d, column %d) into a byte offset in \
                 file %s. Invalid location for token %S."
                line column !!file str))
  in
  let pos = Pos.make ~line ~column file bytepos in
  let tok_loc = { Loc.str; pos } in
  Tok.tok_of_loc tok_loc

let str env (tok : Tree_sitter_run.Token.t) =
  let _, s = tok in
  (s, token env tok)

let debug_sexp_cst_after_error sexp_cst =
  let s = Printexc.get_backtrace () in
  Log.warn (fun m -> m "Some constructs are not handled yet. CST was: ");
  (* bugfix: do not use CST.dump_tree because it prints on stdout
   * and will mess up our interaction with semgrep python wrapper and
   * also for the parsing_stat CI job.
   *
   * alt: Use Print_sexp.to_stderr of martin
   *)
  Log.warn (fun m ->
      m "%s\nOriginal backtrace:\n %s" (Sexplib.Sexp.to_string_hum sexp_cst) s)

let wrap_parser tree_sitter_parser ast_mapper =
  let res : ('program, 'extra) Tree_sitter_run.Parsing_result.t =
    tree_sitter_parser ()
  in
  let program =
    match res.program with
    | Some cst ->
        (if res.errors <> [] then
           let error_strs =
             List.map
               (fun err -> err.Tree_sitter_run.Tree_sitter_error.msg)
               res.errors
           in
           let error_str = String.concat "\n" error_strs in
           Log.warn (fun m ->
               m "Partial errors returned by Tree-sitter parser\n%s" error_str));
        Some (ast_mapper cst res.extras)
    | None -> None
  in
  { res with program; extras = [] }

(* Stuff to put in entry point at the beginning:
   let todo _env _x = failwith "not implemented"

   let todo_any str t any =
     pr2 (AST.show_any any);
     raise (Parse_info.Ast_builder_error (str, t))

   let program =
   ...
   try
     program ...
   with
    (Failure "not implemented") as exn ->
      H.debug_sexp_cst_after_error (CST.sexp_of_program cst);
      raise exn
*)
