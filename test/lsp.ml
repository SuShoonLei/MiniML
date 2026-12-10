(** Language server: framed protocol tests without an editor. *)

open Minml

let prelude =
  match Parse.program ~filename:"prelude.mml" Prelude.source with
  | Ok p -> p
  | Error _ -> []

let json_lines buf =
  let text = Buffer.contents buf in
  let rec split acc i =
    match String.index_from_opt text i '\n' with
    | None ->
        if i < String.length text then
          List.rev (String.sub text i (String.length text - i) :: acc)
        else List.rev acc
    | Some j -> split (String.sub text i (j - i) :: acc) (j + 1)
  in
  split [] 0
  |> List.filter (fun s -> String.trim s <> "")
  |> List.map Yojson.Safe.from_string

let find_method name messages =
  List.find_opt
    (function
      | `Assoc fields -> (
          match List.assoc_opt "method" fields with
          | Some (`String m) -> m = name
          | _ -> false)
      | _ -> false)
    messages

let find_response_with_id id messages =
  List.find_opt
    (function
      | `Assoc fields -> (
          match List.assoc_opt "id" fields with
          | Some (`Int i) when i = id -> true
          | _ -> false)
      | _ -> false)
    messages

let%expect_test "initialize advertises full sync and hover" =
  let docs = Hashtbl.create 4 in
  let out = Buffer.create 256 in
  Minml_lsp.Server.handle_for_test ~prelude ~docs ~out
    (Minml_lsp.Rpc.Request
       { id = `Int 1; method_ = "initialize"; params = `Assoc [] });
  (match find_response_with_id 1 (json_lines out) with
  | None -> print_endline "no response"
  | Some (`Assoc fields) -> (
      match List.assoc_opt "result" fields with
      | Some (`Assoc result) -> (
          match List.assoc_opt "capabilities" result with
          | Some (`Assoc caps) ->
              let sync = List.assoc_opt "textDocumentSync" caps in
              let hover = List.assoc_opt "hoverProvider" caps in
              Printf.printf "sync=%s hover=%s\n"
                (Yojson.Safe.to_string (Option.value sync ~default:`Null))
                (Yojson.Safe.to_string (Option.value hover ~default:`Null))
          | _ -> print_endline "no capabilities")
      | _ -> print_endline "no result")
  | Some _ -> print_endline "bad response");
  [%expect {| sync=1 hover=true |}]

let%expect_test "didOpen type error then didChange clears it" =
  let docs = Hashtbl.create 4 in
  let uri = "file:///tmp/t.mml" in
  let out = Buffer.create 512 in
  let open_msg text =
    Minml_lsp.Rpc.Notification
      {
        method_ = "textDocument/didOpen";
        params =
          `Assoc
            [
              ( "textDocument",
                `Assoc
                  [
                    ("uri", `String uri);
                    ("languageId", `String "minml");
                    ("version", `Int 1);
                    ("text", `String text);
                  ] );
            ];
      }
  in
  let change_msg text =
    Minml_lsp.Rpc.Notification
      {
        method_ = "textDocument/didChange";
        params =
          `Assoc
            [
              ( "textDocument",
                `Assoc [ ("uri", `String uri); ("version", `Int 2) ] );
              ("contentChanges", `List [ `Assoc [ ("text", `String text) ] ]);
            ];
      }
  in
  Buffer.clear out;
  Minml_lsp.Server.handle_for_test ~prelude ~docs ~out (open_msg "1 + true");
  let diags1 =
    match find_method "textDocument/publishDiagnostics" (json_lines out) with
    | Some (`Assoc fields) -> (
        match List.assoc_opt "params" fields with
        | Some (`Assoc p) -> (
            match List.assoc_opt "diagnostics" p with
            | Some (`List ds) -> List.length ds
            | _ -> -1)
        | _ -> -1)
    | _ -> -1
  in
  Buffer.clear out;
  Minml_lsp.Server.handle_for_test ~prelude ~docs ~out (change_msg "1 + 2");
  let diags2 =
    match find_method "textDocument/publishDiagnostics" (json_lines out) with
    | Some (`Assoc fields) -> (
        match List.assoc_opt "params" fields with
        | Some (`Assoc p) -> (
            match List.assoc_opt "diagnostics" p with
            | Some (`List ds) -> List.length ds
            | _ -> -1)
        | _ -> -1)
    | _ -> -1
  in
  Printf.printf "error_diags=%d fixed_diags=%d\n" diags1 diags2;
  [%expect {| error_diags=1 fixed_diags=0 |}]

let%expect_test "hover on id shows 'a -> 'a" =
  let docs = Hashtbl.create 4 in
  let uri = "file:///tmp/id.mml" in
  let text = "let id = fun x -> x" in
  let out = Buffer.create 256 in
  Minml_lsp.Server.handle_for_test ~prelude ~docs ~out
    (Minml_lsp.Rpc.Notification
       {
         method_ = "textDocument/didOpen";
         params =
           `Assoc
             [
               ( "textDocument",
                 `Assoc [ ("uri", `String uri); ("text", `String text) ] );
             ];
       });
  Buffer.clear out;
  (* "id" starts at column 5 (1-based) → LSP character 4 *)
  Minml_lsp.Server.handle_for_test ~prelude ~docs ~out
    (Minml_lsp.Rpc.Request
       {
         id = `Int 2;
         method_ = "textDocument/hover";
         params =
           `Assoc
             [
               ("textDocument", `Assoc [ ("uri", `String uri) ]);
               ("position", `Assoc [ ("line", `Int 0); ("character", `Int 4) ]);
             ];
       });
  (match find_response_with_id 2 (json_lines out) with
  | None -> print_endline "no hover"
  | Some (`Assoc fields) -> (
      match List.assoc_opt "result" fields with
      | Some (`Assoc result) -> (
          match List.assoc_opt "contents" result with
          | Some (`Assoc contents) -> (
              match List.assoc_opt "value" contents with
              | Some (`String v) -> print_endline v
              | _ -> print_endline "no value")
          | _ -> print_endline "no contents")
      | Some `Null -> print_endline "null hover"
      | _ -> print_endline "bad hover")
  | Some _ -> print_endline "bad json");
  [%expect {|
    ```minml
    'a -> 'a
    ```
    |}]

let%expect_test "garbage input does not crash the reader" =
  let path_in = Filename.temp_file "minml-lsp" ".in" in
  let path_out = Filename.temp_file "minml-lsp" ".out" in
  let oc = open_out_bin path_in in
  let init = {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}|} in
  let exit_msg = {|{"jsonrpc":"2.0","method":"exit","params":null}|} in
  output_string oc "not a framed message at all\r\n";
  output_string oc "Content-Length: 5\r\n\r\n?????";
  Printf.fprintf oc "Content-Length: %d\r\n\r\n%s" (String.length init) init;
  Printf.fprintf oc "Content-Length: %d\r\n\r\n%s" (String.length exit_msg)
    exit_msg;
  close_out oc;
  let saved_err = Unix.dup Unix.stderr in
  let null_fd = Unix.openfile Filename.null [ Unix.O_WRONLY ] 0 in
  Unix.dup2 null_fd Unix.stderr;
  Unix.close null_fd;
  let ic = open_in_bin path_in in
  let oc = open_out_bin path_out in
  (try Minml_lsp.Server.run ~input:ic ~output:oc ()
   with exn -> Printf.printf "CRASH %s\n" (Printexc.to_string exn));
  close_in ic;
  close_out oc;
  Unix.dup2 saved_err Unix.stderr;
  Unix.close saved_err;
  let ic = open_in_bin path_out in
  let data = really_input_string ic (in_channel_length ic) in
  close_in ic;
  let needle = "hoverProvider" in
  let ok =
    let n = String.length data in
    let m = String.length needle in
    let rec find i =
      if i + m > n then false
      else if String.sub data i m = needle then true
      else find (i + 1)
    in
    find 0
  in
  Printf.printf "survived garbage; saw initialize reply=%b\n" ok;
  Sys.remove path_in;
  Sys.remove path_out;
  [%expect {| survived garbage; saw initialize reply=true |}]

let%expect_test "analyze range for type error is 0-based" =
  let errors, _ =
    Minml_lsp.Server.analyze ~prelude ~uri:"file:///t.mml" ~text:"1 + true"
  in
  (match errors with
  | err :: _ ->
      let loc = err.loc in
      Printf.printf "mini %d:%d-%d:%d\n" loc.start_line loc.start_col
        loc.end_line loc.end_col;
      print_endline (Yojson.Safe.to_string (Minml_lsp.Pos.lsp_of_loc loc))
  | [] -> print_endline "no error");
  [%expect
    {|
    mini 1:5-1:9
    {"start":{"line":0,"character":4},"end":{"line":0,"character":8}}
    |}]

(* ---------- Stretch 18: more language-server cases ---------- *)

let notification method_ params = Minml_lsp.Rpc.Notification { method_; params }

let open_doc ~docs ~out uri text =
  Minml_lsp.Server.handle_for_test ~prelude ~docs ~out
    (notification "textDocument/didOpen"
       (`Assoc
          [
            ( "textDocument",
              `Assoc [ ("uri", `String uri); ("text", `String text) ] );
          ]))

let hover ~docs ~out ~id uri ~line ~character =
  Buffer.clear out;
  Minml_lsp.Server.handle_for_test ~prelude ~docs ~out
    (Minml_lsp.Rpc.Request
       {
         id = `Int id;
         method_ = "textDocument/hover";
         params =
           `Assoc
             [
               ("textDocument", `Assoc [ ("uri", `String uri) ]);
               ( "position",
                 `Assoc [ ("line", `Int line); ("character", `Int character) ]
               );
             ];
       });
  match find_response_with_id id (json_lines out) with
  | Some (`Assoc fields) -> (
      match List.assoc_opt "result" fields with
      | Some (`Assoc r) -> (
          match List.assoc_opt "contents" r with
          | Some (`Assoc c) -> (
              match List.assoc_opt "value" c with
              | Some (`String v) ->
                  String.concat " " (String.split_on_char '\n' v)
              | _ -> "no value")
          | _ -> "no contents")
      | Some `Null -> "null"
      | _ -> "bad result")
  | _ -> "no response"

let diagnostics_in out =
  match find_method "textDocument/publishDiagnostics" (json_lines out) with
  | Some (`Assoc fields) -> (
      match List.assoc_opt "params" fields with
      | Some (`Assoc p) -> (
          match List.assoc_opt "diagnostics" p with
          | Some (`List ds) -> ds
          | _ -> [])
      | _ -> [])
  | _ -> []

let%expect_test "hover picks the smallest span, and nothing outside any span" =
  let docs = Hashtbl.create 4 and out = Buffer.create 256 in
  let uri = "file:///tmp/h.mml" in
  open_doc ~docs ~out uri "let n = 1 + 2\nlet f = fun x -> x";
  let at ~line ~character = hover ~docs ~out ~id:7 uri ~line ~character in
  Printf.printf "1 in 1 + 2: %s\n" (at ~line:0 ~character:8);
  Printf.printf "n: %s\n" (at ~line:0 ~character:4);
  Printf.printf "past the end of line 0: %s\n" (at ~line:0 ~character:60);
  Printf.printf "past the last line: %s\n" (at ~line:9 ~character:0);
  Printf.printf "negative line: %s\n" (at ~line:(-1) ~character:0);
  Printf.printf "the fun: %s\n" (at ~line:1 ~character:8);
  Printf.printf "x in the body: %s\n" (at ~line:1 ~character:17);
  Printf.printf "unknown document: %s\n"
    (hover ~docs ~out ~id:8 "file:///nope.mml" ~line:0 ~character:0);
  [%expect
    {|
    1 in 1 + 2: ```minml int ```
    n: ```minml int ```
    past the end of line 0: null
    past the last line: null
    negative line: null
    the fun: ```minml 'a -> 'a ```
    x in the body: ```minml 'a ```
    unknown document: null
    |}]

(* The prelude is type-checked in the same run. A hover on a place the user's
   file has no expression for must not answer with a prelude type. *)
let%expect_test "hover never answers with a prelude span" =
  let docs = Hashtbl.create 4 and out = Buffer.create 256 in
  let uri = "file:///tmp/p.mml" in
  open_doc ~docs ~out uri "let n = 1";
  for line = 0 to 12 do
    let answer = hover ~docs ~out ~id:line uri ~line ~character:8 in
    if answer <> "null" then Printf.printf "line %d: %s\n" line answer
  done;
  [%expect {| line 0: ```minml int ``` |}]

let%expect_test "didClose clears the diagnostics and forgets the document" =
  let docs = Hashtbl.create 4 and out = Buffer.create 256 in
  let uri = "file:///tmp/c.mml" in
  open_doc ~docs ~out uri "1 + true";
  Printf.printf "after open: %d diagnostic(s)\n"
    (List.length (diagnostics_in out));
  Buffer.clear out;
  Minml_lsp.Server.handle_for_test ~prelude ~docs ~out
    (notification "textDocument/didClose"
       (`Assoc [ ("textDocument", `Assoc [ ("uri", `String uri) ]) ]));
  Printf.printf "after close: %d diagnostic(s)\n"
    (List.length (diagnostics_in out));
  Printf.printf "hover after close: %s\n"
    (hover ~docs ~out ~id:3 uri ~line:0 ~character:0);
  [%expect
    {|
    after open: 1 diagnostic(s)
    after close: 0 diagnostic(s)
    hover after close: null
    |}]

let%expect_test "a warning is severity 2 and a syntax error is severity 1" =
  let severities text =
    let docs = Hashtbl.create 4 and out = Buffer.create 256 in
    open_doc ~docs ~out "file:///tmp/s.mml" text;
    List.map
      (function
        | `Assoc f -> (
            match List.assoc_opt "severity" f with
            | Some (`Int n) -> string_of_int n
            | _ -> "?")
        | _ -> "?")
      (diagnostics_in out)
    |> String.concat ","
  in
  Printf.printf "non-exhaustive match: %s\n"
    (severities "match Some 1 with Some x -> x");
  Printf.printf "syntax error: %s\n" (severities "let = 1");
  Printf.printf "unbound name: %s\n" (severities "undefined_name");
  Printf.printf "clean: [%s]\n" (severities "let id = fun x -> x");
  [%expect
    {|
    non-exhaustive match: 2
    syntax error: 1
    unbound name: 1
    clean: []
    |}]

(* Run the real executable: stdout must hold only framed messages. *)
let frame text =
  Printf.sprintf "Content-Length: %d\r\n\r\n%s" (String.length text) text

let split_frames data =
  let rec go i acc =
    if i >= String.length data then Ok (List.rev acc)
    else if
      String.length data - i < 16 || String.sub data i 16 <> "Content-Length: "
    then Error (Printf.sprintf "stray bytes at offset %d" i)
    else
      match String.index_from_opt data i '\r' with
      | None -> Error "unterminated header"
      | Some j -> (
          match int_of_string_opt (String.sub data (i + 16) (j - i - 16)) with
          | None -> Error "bad length"
          | Some n ->
              let body_start = j + 4 in
              if body_start + n > String.length data then Error "short body"
              else go (body_start + n) (String.sub data body_start n :: acc))
  in
  go 0 []

let%expect_test "minml lsp writes only framed JSON to stdout" =
  let input =
    String.concat ""
      [
        "this is not a frame\r\n";
        frame {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}|};
        frame {|{"jsonrpc":"2.0","method":"initialized","params":{}}|};
        frame
          {|{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"file:///t.mml","text":"1 + true"}}}|};
        frame
          {|{"jsonrpc":"2.0","id":2,"method":"textDocument/hover","params":{"textDocument":{"uri":"file:///t.mml"},"position":{"line":0,"character":0}}}|};
        frame {|{"jsonrpc":"2.0","id":3,"method":"nonsense","params":{}}|};
        frame {|{"jsonrpc":"2.0","id":4,"method":"shutdown","params":null}|};
        frame {|{"jsonrpc":"2.0","method":"exit","params":null}|};
      ]
  in
  let in_r, in_w = Unix.pipe () and out_r, out_w = Unix.pipe () in
  let err_null = Unix.openfile Filename.null [ Unix.O_WRONLY ] 0 in
  let pid =
    Unix.create_process "../bin/main.exe" [| "main.exe"; "lsp" |] in_r out_w
      err_null
  in
  Unix.close in_r;
  Unix.close out_w;
  Unix.close err_null;
  let oc = Unix.out_channel_of_descr in_w in
  output_string oc input;
  close_out oc;
  let ic = Unix.in_channel_of_descr out_r in
  let data = In_channel.input_all ic in
  close_in ic;
  let _, status = Unix.waitpid [] pid in
  Printf.printf "exit: %s\n"
    (match status with Unix.WEXITED n -> string_of_int n | _ -> "signal");
  (match split_frames data with
  | Error msg -> Printf.printf "BAD STDOUT: %s\n" msg
  | Ok bodies ->
      List.iter
        (fun body ->
          match Yojson.Safe.from_string body with
          | `Assoc f ->
              let get k = Option.value (List.assoc_opt k f) ~default:`Null in
              Printf.printf "%s %s\n"
                (match get "method" with `String m -> m | _ -> "response")
                (match get "id" with `Int i -> string_of_int i | _ -> "-")
          | _ -> print_endline "not an object"
          | exception _ -> print_endline "not json")
        bodies);
  [%expect
    {|
    exit: 0
    response 1
    textDocument/publishDiagnostics -
    response 2
    response 3
    response 4
    |}]
