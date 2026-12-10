(** Framed JSON-RPC I/O. All protocol bytes go to the given channels; this
    module never writes diagnostics to stdout itself. *)

type message =
  | Request of { id : Yojson.Safe.t; method_ : string; params : Yojson.Safe.t }
  | Notification of { method_ : string; params : Yojson.Safe.t }
  | Response of {
      id : Yojson.Safe.t;
      result : Yojson.Safe.t option;
      error : Yojson.Safe.t option;
    }
  | Invalid of string

let log fmt = Printf.eprintf ("minml-lsp: " ^^ fmt ^^ "\n%!")

let read_headers ic =
  (* Skip junk until we see a real header field, then read until the blank
     line that ends the header block. *)
  let rec skip_junk () =
    match input_line ic with
    | exception End_of_file -> None
    | line -> (
        let line =
          let n = String.length line in
          if n > 0 && line.[n - 1] = '\r' then String.sub line 0 (n - 1)
          else line
        in
        if line = "" then skip_junk ()
        else
          match String.index_opt line ':' with
          | None -> skip_junk ()
          | Some i ->
              let name = String.lowercase_ascii (String.sub line 0 i) in
              let value =
                String.trim
                  (String.sub line (i + 1) (String.length line - i - 1))
              in
              Some [ (name, value) ])
  in
  let rec loop headers =
    match input_line ic with
    | exception End_of_file -> if headers = [] then None else Some headers
    | line -> (
        let line =
          let n = String.length line in
          if n > 0 && line.[n - 1] = '\r' then String.sub line 0 (n - 1)
          else line
        in
        if line = "" then Some headers
        else
          match String.index_opt line ':' with
          | None -> loop headers
          | Some i ->
              let name = String.lowercase_ascii (String.sub line 0 i) in
              let value =
                String.trim
                  (String.sub line (i + 1) (String.length line - i - 1))
              in
              loop ((name, value) :: headers))
  in
  match skip_junk () with None -> None | Some headers -> loop headers

let content_length headers =
  match List.assoc_opt "content-length" headers with
  | None -> None
  | Some s -> ( try Some (int_of_string s) with Failure _ -> None)

let read_body ic n =
  try
    let buf = Bytes.create n in
    let rec fill off =
      if off >= n then Ok (Bytes.unsafe_to_string buf)
      else
        let got = input ic buf off (n - off) in
        if got = 0 then Error "unexpected EOF in body" else fill (off + got)
    in
    fill 0
  with exn -> Error (Printexc.to_string exn)

let parse_json text =
  try Ok (Yojson.Safe.from_string text)
  with exn -> Error (Printexc.to_string exn)

let classify (json : Yojson.Safe.t) =
  match json with
  | `Assoc fields -> (
      let method_ = List.assoc_opt "method" fields in
      let id = List.assoc_opt "id" fields in
      let params =
        match List.assoc_opt "params" fields with
        | Some p -> p
        | None -> `Assoc []
      in
      match (method_, id) with
      | Some (`String m), Some id -> Request { id; method_ = m; params }
      | Some (`String m), None -> Notification { method_ = m; params }
      | None, Some id ->
          let result = List.assoc_opt "result" fields in
          let error = List.assoc_opt "error" fields in
          Response { id; result; error }
      | _ -> Invalid "not a JSON-RPC request/notification/response")
  | _ -> Invalid "JSON-RPC message must be an object"

let read_message ic =
  try
    match read_headers ic with
    | None -> None
    | Some headers -> (
        match content_length headers with
        | None -> Some (Invalid "missing Content-Length")
        | Some n when n < 0 || n > 10_000_000 ->
            Some (Invalid "absurd Content-Length")
        | Some n -> (
            match read_body ic n with
            | Error msg -> Some (Invalid msg)
            | Ok body -> (
                match parse_json body with
                | Error msg -> Some (Invalid msg)
                | Ok json -> Some (classify json))))
  with exn ->
    log "read_message: %s" (Printexc.to_string exn);
    None

let write_message oc (json : Yojson.Safe.t) =
  let body = Yojson.Safe.to_string json in
  let n = String.length body in
  Printf.fprintf oc "Content-Length: %d\r\n\r\n%s%!" n body

let respond_ok oc ~id result =
  write_message oc
    (`Assoc [ ("jsonrpc", `String "2.0"); ("id", id); ("result", result) ])

let respond_null oc ~id = respond_ok oc ~id `Null

let respond_error oc ~id ~code ~message =
  write_message oc
    (`Assoc
       [
         ("jsonrpc", `String "2.0");
         ("id", id);
         ("error", `Assoc [ ("code", `Int code); ("message", `String message) ]);
       ])

let notify oc ~method_ params =
  write_message oc
    (`Assoc
       [
         ("jsonrpc", `String "2.0");
         ("method", `String method_);
         ("params", params);
       ])
