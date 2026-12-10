(** LSP server: documents, diagnostics, hover. *)

type doc_state = { text : string }
type send = Yojson.Safe.t -> unit

let log fmt = Printf.eprintf ("minml-lsp: " ^^ fmt ^^ "\n%!")

let filename_of_uri uri =
  let prefix = "file://" in
  let n = String.length prefix in
  if String.length uri >= n && String.sub uri 0 n = prefix then
    String.sub uri n (String.length uri - n)
  else uri

let parse_user ~uri ~text =
  let filename = filename_of_uri uri in
  Minml.Parse.program_recovering ~filename text

let analyze ~prelude ~uri ~text =
  let user, parse_errors = parse_user ~uri ~text in
  let has_syntax =
    List.exists
      (fun (e : Minml.Error.t) ->
        e.kind = Minml.Error.Syntax_error || e.kind = Minml.Error.Lex_error)
      parse_errors
  in
  if has_syntax then (parse_errors, [])
  else
    match Minml.Infer.program ~builtins:true (prelude @ user) with
    | Error err -> (parse_errors @ [ err ], [])
    | Ok (_tys, warnings) -> (parse_errors, warnings)

(** Hover side table: only [Infer.program_hover] fills it. *)
let hover_spans ~prelude ~uri ~text =
  let user, parse_errors = parse_user ~uri ~text in
  let has_syntax =
    List.exists
      (fun (e : Minml.Error.t) ->
        e.kind = Minml.Error.Syntax_error || e.kind = Minml.Error.Lex_error)
      parse_errors
  in
  if has_syntax then []
  else
    match Minml.Infer.program_hover ~builtins:true (prelude @ user) with
    | Error _ -> []
    | Ok (_tys, _warnings, spans) ->
        (* The prelude is checked in the same run; its spans must not answer
           a hover in the user's file. *)
        let file = filename_of_uri uri in
        List.filter
          (fun ((loc : Minml.Syntax.location), _) -> loc.file = file)
          spans

let diagnostic_of_error (err : Minml.Error.t) =
  `Assoc
    [
      ("range", Pos.lsp_of_loc err.loc);
      ("severity", `Int 1);
      ("source", `String "minml");
      ("message", `String (Minml.Error.message err));
    ]

let diagnostic_of_warning (w : Minml.Error.warning) =
  `Assoc
    [
      ("range", Pos.lsp_of_loc w.loc);
      ("severity", `Int 2);
      ("source", `String "minml");
      ("message", `String (Minml.Error.warning_message w));
    ]

let publish_diagnostics (send : send) ~uri errors warnings =
  let diags =
    List.map diagnostic_of_error errors
    @ List.map diagnostic_of_warning warnings
  in
  send
    (`Assoc
       [
         ("jsonrpc", `String "2.0");
         ("method", `String "textDocument/publishDiagnostics");
         ( "params",
           `Assoc [ ("uri", `String uri); ("diagnostics", `List diags) ] );
       ])

let hover_at spans ~line ~character =
  let candidates =
    List.filter (fun (loc, _) -> Pos.contains loc ~line ~character) spans
  in
  match candidates with
  | [] -> None
  | first :: rest ->
      let _loc, ty =
        List.fold_left
          (fun (best_loc, best_ty) (loc, ty) ->
            if Pos.span_size loc < Pos.span_size best_loc then (loc, ty)
            else (best_loc, best_ty))
          first rest
      in
      Some ty

let member name = function
  | `Assoc fields -> List.assoc_opt name fields
  | _ -> None

let string_field obj name =
  match member name obj with Some (`String s) -> Some s | _ -> None

let int_field obj name =
  match member name obj with Some (`Int i) -> Some i | _ -> None

let doc_uri_text params =
  match member "textDocument" params with
  | Some doc -> (
      match string_field doc "uri" with
      | None -> None
      | Some uri ->
          let text =
            match string_field doc "text" with Some t -> t | None -> ""
          in
          Some (uri, text))
  | None -> None

let change_text params uri docs =
  match member "contentChanges" params with
  | Some (`List (`Assoc fields :: _)) -> (
      match List.assoc_opt "text" fields with
      | Some (`String t) -> t
      | _ -> (
          match Hashtbl.find_opt docs uri with Some d -> d.text | None -> ""))
  | _ -> ( match Hashtbl.find_opt docs uri with Some d -> d.text | None -> "")

let position_from_params params =
  match member "position" params with
  | Some pos -> (
      match (int_field pos "line", int_field pos "character") with
      | Some line, Some character -> Some (line, character)
      | _ -> None)
  | None -> None

let capabilities =
  `Assoc
    [
      ( "capabilities",
        `Assoc [ ("textDocumentSync", `Int 1); ("hoverProvider", `Bool true) ]
      );
      ( "serverInfo",
        `Assoc [ ("name", `String "minml"); ("version", `String "0.1") ] );
    ]

let respond_ok (send : send) ~id result =
  send (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ])

let respond_null send ~id = respond_ok send ~id `Null

let respond_error (send : send) ~id ~code ~message =
  send
    (`Assoc
       [
         ("jsonrpc", `String "2.0");
         ("id", id);
         ("error", `Assoc [ ("code", `Int code); ("message", `String message) ]);
       ])

type runtime = {
  prelude : Minml.Syntax.program;
  docs : (string, doc_state) Hashtbl.t;
  mutable exit_requested : bool;
}

let refresh runtime send uri text =
  let errors, warnings =
    try analyze ~prelude:runtime.prelude ~uri ~text
    with exn ->
      log "analyze crashed: %s" (Printexc.to_string exn);
      ([], [])
  in
  Hashtbl.replace runtime.docs uri { text };
  publish_diagnostics send ~uri errors warnings

let handle runtime (send : send) (msg : Rpc.message) =
  try
    match msg with
    | Rpc.Invalid text -> log "invalid message: %s" text
    | Rpc.Response _ -> ()
    | Rpc.Notification { method_; params } -> (
        match method_ with
        | "initialized" -> ()
        | "exit" -> runtime.exit_requested <- true
        | "textDocument/didOpen" -> (
            match doc_uri_text params with
            | Some (uri, text) -> refresh runtime send uri text
            | None -> log "didOpen: bad params")
        | "textDocument/didChange" -> (
            match member "textDocument" params with
            | Some doc -> (
                match string_field doc "uri" with
                | Some uri ->
                    let text = change_text params uri runtime.docs in
                    refresh runtime send uri text
                | None -> log "didChange: no uri")
            | None -> log "didChange: no textDocument")
        | "textDocument/didClose" -> (
            match member "textDocument" params with
            | Some doc -> (
                match string_field doc "uri" with
                | Some uri ->
                    Hashtbl.remove runtime.docs uri;
                    publish_diagnostics send ~uri [] []
                | None -> ())
            | None -> ())
        | "$/cancelRequest" -> ()
        | other -> log "ignored notification %s" other)
    | Rpc.Request { id; method_; params } -> (
        match method_ with
        | "initialize" -> respond_ok send ~id capabilities
        | "shutdown" -> respond_null send ~id
        | "textDocument/hover" -> (
            let uri =
              match member "textDocument" params with
              | Some doc -> string_field doc "uri"
              | None -> None
            in
            match (uri, position_from_params params) with
            | Some uri, Some (line, character) -> (
                match Hashtbl.find_opt runtime.docs uri with
                | None -> respond_null send ~id
                | Some doc -> (
                    let spans =
                      try
                        hover_spans ~prelude:runtime.prelude ~uri ~text:doc.text
                      with exn ->
                        log "hover crashed: %s" (Printexc.to_string exn);
                        []
                    in
                    match hover_at spans ~line ~character with
                    | None -> respond_null send ~id
                    | Some ty ->
                        let value = Printf.sprintf "```minml\n%s\n```" ty in
                        respond_ok send ~id
                          (`Assoc
                             [
                               ( "contents",
                                 `Assoc
                                   [
                                     ("kind", `String "markdown");
                                     ("value", `String value);
                                   ] );
                             ])))
            | _ -> respond_null send ~id)
        | other ->
            log "ignored request %s" other;
            respond_error send ~id ~code:(-32601)
              ~message:("Method not found: " ^ other))
  with exn -> log "handler exception: %s" (Printexc.to_string exn)

let load_prelude () =
  match Minml.Parse.program ~filename:"prelude.mml" Minml.Prelude.source with
  | Ok p -> p
  | Error err ->
      log "prelude failed: %s"
        (Minml.Error.render ~source:Minml.Prelude.source err);
      []

let run ?(input = stdin) ?(output = stdout) () =
  try
    let runtime =
      {
        prelude = load_prelude ();
        docs = Hashtbl.create 8;
        exit_requested = false;
      }
    in
    let send json = Rpc.write_message output json in
    let rec loop () =
      if runtime.exit_requested then ()
      else
        match Rpc.read_message input with
        | None -> ()
        | Some msg ->
            handle runtime send msg;
            if runtime.exit_requested then () else loop ()
    in
    loop ()
  with exn -> log "server exit: %s" (Printexc.to_string exn)

let handle_for_test ~prelude ~docs ~out msg =
  let runtime = { prelude; docs; exit_requested = false } in
  let send json =
    Buffer.add_string out (Yojson.Safe.to_string json);
    Buffer.add_char out '\n'
  in
  handle runtime send msg
