(* SPDX-License-Identifier: MPL-2.0 *)
(* Copyright (c) 2026 Jonathan D.A. Jewell *)

(** Convert oblibeny compiler errors to LSP diagnostics *)

open Lsp_protocol

(** Convert a position in [text] to an LSP one.  The lexer counts lines and
    columns from 1 and columns in bytes; LSP counts from 0 and, unless another
    encoding is negotiated, in UTF-16 code units. *)
let lsp_position text (pos : Location.position) : position =
  let rec units_until offset i units =
    if i >= offset then units
    else
      let char = String.get_utf_8_uchar text i in
      units_until offset (i + Uchar.utf_decode_length char)
        (units + Uchar.utf_16_byte_length (Uchar.utf_decode_uchar char) / 2)
  in
  let line_start = pos.pos_offset - (pos.pos_col - 1) in
  { line = pos.pos_line - 1;
    character = units_until pos.pos_offset line_start 0 }

(** Convert oblibeny location to LSP range *)
let location_to_range text (loc : Location.t) : range =
  { start_pos = lsp_position text loc.loc_start;
    end_pos = lsp_position text loc.loc_end }

(** Convert oblibeny error to LSP diagnostic *)
let error_to_diagnostic text (err : Errors.diagnostic) : lsp_diagnostic =
  {
    range = location_to_range text err.location;
    severity = (match err.severity with
      | Errors.Error -> LspError
      | Errors.Warning -> LspWarning
      | Errors.Note -> LspInformation);
    message = err.message;
    source = Some "oblibeny";
  }

(** Get diagnostics for a file by parsing and type-checking *)
let get_diagnostics (_uri : string) (text : string) : lsp_diagnostic list =
  let diagnostics = ref [] in

  (* Try parsing *)
  (match Parse.parse_located text with
   | Error (msg, loc) ->
     diagnostics := {
       range = location_to_range text loc;
       severity = LspError;
       message = msg;
       source = Some "oblibeny-parser";
     } :: !diagnostics
   | Ok program ->
     (* Try type checking *)
     (match Typecheck.typecheck_program program with
      | Ok () -> ()
      | Error type_errors ->
        let type_diags = List.map (error_to_diagnostic text) type_errors.items in
        diagnostics := type_diags @ !diagnostics);

     (* Try constrained form validation *)
     let violations = Constrained_check.validate_program program in
     let violation_diags = List.filter_map (fun v ->
       let loc_opt = match v with
         | Ast.WhileLoopFound loc -> Some loc
         | Ast.LoopKeywordFound loc -> Some loc
         | Ast.RecursiveCall { loc; _ } -> Some loc
         | Ast.DynamicForBound { loc; _ } -> Some loc
         | Ast.CyclicCallGraph _ -> None  (* No specific location *)
       in
       match loc_opt with
       | None -> None
       | Some loc ->
         Some {
           range = location_to_range text loc;
           severity = LspWarning;
           message = Constrained_check.format_violation v;
           source = Some "oblibeny-constrained";
         }
     ) violations in
     diagnostics := violation_diags @ !diagnostics
  );

  List.rev !diagnostics

(** Publish diagnostics notification *)
let publish_diagnostics uri diagnostics =
  let diag_json = `List (List.map lsp_diagnostic_to_json diagnostics) in
  let params = `Assoc [
    ("uri", `String uri);
    ("diagnostics", diag_json);
  ] in
  create_notification "textDocument/publishDiagnostics" params
