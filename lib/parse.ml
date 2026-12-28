(* SPDX-License-Identifier: MPL-2.0 *)
(* Copyright (c) 2026 Jonathan D.A. Jewell *)

(** Parser integration module

    Connects the lexer and Menhir parser together.
*)

open Errors

(** Where the lexer is, in the form menhir passes to semantic actions *)
let lexing_position file (lexbuf : Lexer.lexbuf) : Lexing.position =
  { pos_fname = file;
    pos_lnum = lexbuf.line;
    pos_bol = lexbuf.pos - (lexbuf.col - 1);
    pos_cnum = lexbuf.pos }

(** Parse a string into a program AST, or say what is wrong and where *)
let parse_located ?(file = "<input>") source =
  let lexer_state = Lexer.create_lexbuf source in
  (* Menhir reads the position of each token from this buffer. *)
  let positions = Lexing.from_string "" in
  let next_token (positions : Lexing.lexbuf) =
    Lexer.skip_ws_and_comments lexer_state;
    positions.lex_start_p <- lexing_position file lexer_state;
    let token = Lexer.next_token lexer_state in
    positions.lex_curr_p <- lexing_position file lexer_state;
    token
  in
  try Ok (Parser.program next_token positions) with
  | Lexer.LexError (msg, loc) ->
    Error ("Lexical error: " ^ msg, { loc with loc_file = file })
  | Parser.Error ->
    Error ("Parse error: syntax error",
           Location.of_lexing (positions.lex_start_p, positions.lex_curr_p))

(** Parse a string into a program AST *)
let parse_string ?file source =
  Result.map_error (fun (msg, loc) -> format_error "error" msg loc)
    (parse_located ?file source)

(** Parse a file into a program AST *)
let parse_file filename =
  try
    let ic = open_in filename in
    let source = really_input_string ic (in_channel_length ic) in
    close_in ic;
    parse_string ~file:filename source
  with
  | Sys_error msg ->
    Error (Printf.sprintf "File error: %s" msg)
