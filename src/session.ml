(** Load the prelude and run, check, or answer one REPL phrase. *)

open Syntax

type config = { strict : bool; dump_ast : bool; dump_types : bool }

let default = { strict = false; dump_ast = false; dump_types = false }

type request =
  | Run of config * string
  | Check of config * string
  | Repl of config

let usage =
  "Usage: minml run [--strict] [--dump-ast] [--dump-types] <file.mml>\n\
   minml check [--strict] [--dump-ast] [--dump-types] <file.mml>\n\
   minml repl [--strict] [--dump-ast] [--dump-types]\n"

let parse_args args =
  let rec split cfg files = function
    | [] -> Ok (cfg, List.rev files)
    | "--strict" :: rest -> split { cfg with strict = true } files rest
    | "--dump-ast" :: rest -> split { cfg with dump_ast = true } files rest
    | "--dump-types" :: rest -> split { cfg with dump_types = true } files rest
    | arg :: _ when String.length arg >= 2 && String.sub arg 0 2 = "--" ->
        Error usage
    | arg :: rest -> split cfg (arg :: files) rest
  in
  match split default [] args with
  | Error _ as err -> err
  | Ok (cfg, [ "run"; path ]) -> Ok (Run (cfg, path))
  | Ok (cfg, [ "check"; path ]) -> Ok (Check (cfg, path))
  | Ok (cfg, [ "repl" ]) -> Ok (Repl cfg)
  | Ok _ -> Error usage

type answer = { status : int; stdout : string; stderr : string; quit : bool }

type state = {
  prelude : program;
  history : program;
  world : Eval.world;
  next_id : int;
}

let read_file path =
  try Ok (In_channel.with_open_text path In_channel.input_all)
  with Sys_error msg -> Error msg

let prelude_ast () = Parse.program ~filename:"prelude.mml" Prelude.source

let boot () =
  match prelude_ast () with
  | Error _ as err -> err
  | Ok prelude -> (
      match Eval.exec Eval.initial prelude with
      | Error _ as err -> err
      | Ok (world, _) -> Ok { prelude; history = []; world; next_id = 1 })

let source_for file user = if file = "prelude.mml" then Prelude.source else user

let render_error user (err : Error.t) =
  Error.render ~source:(source_for err.loc.file user) err

let strict_error cfg (warning : Error.warning) =
  cfg.strict
  &&
  match warning.issue with
  | Error.Non_exhaustive _ -> true
  | Error.Redundant_arm -> false

let rec any_strict cfg = function
  | [] -> false
  | warning :: rest -> strict_error cfg warning || any_strict cfg rest

let render_one cfg user (warning : Error.warning) =
  if strict_error cfg warning then
    Error.render
      ~source:(source_for warning.loc.file user)
      (Error.make (Error.Match_issue warning.issue) warning.loc)
  else Error.render_warning ~source:(source_for warning.loc.file user) warning

let rec render_warnings cfg user = function
  | [] -> ""
  | warning :: rest ->
      render_one cfg user warning ^ render_warnings cfg user rest

let rec keep_file file = function
  | [] -> []
  | (warning : Error.warning) :: rest ->
      let tail = keep_file file rest in
      if warning.loc.file = file then warning :: tail else tail

let rec expr_count = function
  | [] -> 0
  | decl :: rest ->
      let here = match decl.value with DExpr _ -> 1 | _ -> 0 in
      here + expr_count rest

let rec drop n xs =
  if n <= 0 then xs
  else match xs with [] -> [] | _ :: rest -> drop (n - 1) rest

let rec show_decls = function
  | [] -> ""
  | decl :: rest -> Pretty.type_decl decl ^ "\n" ^ show_decls rest

let rec show_values = function
  | [] -> ""
  | (entry : Infer.binding_view) :: rest ->
      entry.name ^ " : " ^ entry.ty ^ "\n" ^ show_values rest

let show_environment entries decls = show_decls decls ^ show_values entries

let dump_types cfg types =
  if not cfg.dump_types then ""
  else
    let rec lines = function
      | [] -> ""
      | ty :: rest -> Types.show ty ^ "\n" ^ lines rest
    in
    lines types

let dump_ast cfg decls =
  if (not cfg.dump_ast) || decls = [] then "" else Pretty.program decls ^ "\n"

let rec show_results = function
  | [] -> ""
  | value :: rest -> Pretty.value value ^ "\n" ^ show_results rest

let pack status stdout stderr quit = { status; stdout; stderr; quit }

let check_text cfg ~filename source ~execute =
  let out_ast = dump_ast cfg in
  match prelude_ast () with
  | Error err -> pack 1 "" (Error.render ~source:Prelude.source err) false
  | Ok prelude -> (
      match Parse.program ~filename source with
      | Error err -> pack 1 (out_ast []) (Error.render ~source err) false
      | Ok user -> (
          match Infer.program ~builtins:true (prelude @ user) with
          | Error err -> pack 1 (out_ast user) (render_error source err) false
          | Ok (types, warnings) -> (
              let stderr = render_warnings cfg source warnings in
              if any_strict cfg warnings then pack 1 (out_ast user) stderr false
              else
                let stdout = out_ast user ^ dump_types cfg types in
                if not execute then pack 0 stdout stderr false
                else
                  let printed = Buffer.create 64 in
                  let status =
                    Eval.with_output (Buffer.add_string printed) (fun () ->
                        match Eval.exec Eval.initial (prelude @ user) with
                        | Error err -> Error (stderr ^ render_error source err)
                        | Ok (_, values) ->
                            Buffer.add_string printed (show_results values);
                            Ok ())
                  in
                  match status with
                  | Ok () ->
                      pack 0 (stdout ^ Buffer.contents printed) stderr false
                  | Error stderr -> pack 1 stdout stderr false)))

let run_source cfg ~filename source =
  check_text cfg ~filename source ~execute:true

let check_source cfg ~filename source =
  check_text cfg ~filename source ~execute:false

let run_file cfg path =
  match read_file path with
  | Error msg -> pack 1 "" ("Error: " ^ msg ^ "\n") false
  | Ok source -> run_source cfg ~filename:path source

let check_file cfg path =
  match read_file path with
  | Error msg -> pack 1 "" ("Error: " ^ msg ^ "\n") false
  | Ok source -> check_source cfg ~filename:path source

let ready text =
  let n = String.length text in
  let rec scan i depth =
    if i >= n then false
    else if i + 1 < n && depth = 0 && text.[i] = ';' && text.[i + 1] = ';' then
      true
    else if i + 1 < n && text.[i] = '(' && text.[i + 1] = '*' then
      scan (i + 2) (depth + 1)
    else if i + 1 < n && depth > 0 && text.[i] = '*' && text.[i + 1] = ')' then
      scan (i + 2) (depth - 1)
    else scan (i + 1) depth
  in
  scan 0 0

let command name text =
  let n = String.length name in
  let m = String.length text in
  if m < n || String.sub text 0 n <> name then None
  else if m = n then Some ""
  else
    match text.[n] with
    | ' ' | '\t' | '\n' | '\r' -> Some (String.trim (String.sub text n (m - n)))
    | _ -> None

let closed_type arg =
  match String.trim arg with
  | "" -> false
  | arg -> (
      match Parse.expr ~filename:"repl" arg with
      | Ok _ -> true
      | Error err -> (
          match err.payload with Error.Unexpected_end -> false | _ -> true))

let immediate line =
  let text = String.trim line in
  match command ":type" text with
  | Some arg -> closed_type arg
  | None -> String.length text > 0 && text.[0] = ':'

let strip_trailer text =
  let text = String.trim text in
  let n = String.length text in
  if n >= 2 && text.[n - 1] = ';' && text.[n - 2] = ';' then
    String.trim (String.sub text 0 (n - 2))
  else text

let same state answer = (state, answer)

let commit cfg state filename source decls =
  let full = state.prelude @ state.history @ decls in
  match Infer.program ~builtins:true full with
  | Error err -> same state (pack 1 "" (render_error source err) false)
  | Ok (types, warnings) -> (
      let warnings = keep_file filename warnings in
      let stderr = render_warnings cfg source warnings in
      if any_strict cfg warnings then same state (pack 1 "" stderr false)
      else
        let earlier = expr_count (state.prelude @ state.history) in
        let stdout = dump_ast cfg decls ^ dump_types cfg (drop earlier types) in
        let printed = Buffer.create 64 in
        match
          Eval.with_output (Buffer.add_string printed) (fun () ->
              Eval.exec state.world decls)
        with
        | Error err ->
            same state (pack 1 stdout (stderr ^ render_error source err) false)
        | Ok (world, values) ->
            Buffer.add_string printed (show_results values);
            ( {
                state with
                history = state.history @ decls;
                world;
                next_id = state.next_id + 1;
              },
              pack 0 (stdout ^ Buffer.contents printed) stderr false ))

let type_phrase cfg state arg =
  let filename = Printf.sprintf "repl-%d" state.next_id in
  match Parse.expr ~filename arg with
  | Error err -> same state (pack 1 "" (Error.render ~source:arg err) false)
  | Ok expr -> (
      let decl = { loc = expr.loc; value = DExpr expr } in
      let full = state.prelude @ state.history @ [ decl ] in
      match Infer.program ~builtins:true full with
      | Error err -> same state (pack 1 "" (render_error arg err) false)
      | Ok (types, warnings) ->
          let warnings = keep_file filename warnings in
          let stderr = render_warnings cfg arg warnings in
          if any_strict cfg warnings then same state (pack 1 "" stderr false)
          else
            let ty =
              match drop (expr_count (state.prelude @ state.history)) types with
              | ty :: _ -> Types.show ty ^ "\n"
              | [] -> ""
            in
            same state (pack 0 ty stderr false))

let env_phrase state =
  match Infer.environment ~builtins:true (state.prelude @ state.history) with
  | Error err -> same state (pack 1 "" (render_error Prelude.source err) false)
  | Ok (entries, decls) ->
      same state (pack 0 (show_environment entries decls) "" false)

let load_phrase cfg state path =
  match String.trim path with
  | "" -> same state (pack 1 "" "Error: :load expects a file name\n" false)
  | path -> (
      match read_file path with
      | Error msg -> same state (pack 1 "" ("Error: " ^ msg ^ "\n") false)
      | Ok source -> (
          match Parse.program ~filename:path source with
          | Error err -> same state (pack 1 "" (Error.render ~source err) false)
          | Ok decls -> commit cfg state path source decls))

let phrase cfg state text =
  let trimmed = strip_trailer text in
  match command ":quit" trimmed with
  | Some _ -> same state (pack 0 "" "" true)
  | None -> (
      match command ":env" trimmed with
      | Some _ -> env_phrase state
      | None -> (
          match command ":load" trimmed with
          | Some path -> load_phrase cfg state path
          | None -> (
              match command ":type" trimmed with
              | Some arg -> type_phrase cfg state arg
              | None -> (
                  if String.length trimmed > 0 && trimmed.[0] = ':' then
                    same state
                      (pack 1 ""
                         ("Error: unknown command " ^ trimmed ^ "\n")
                         false)
                  else
                    let filename = Printf.sprintf "repl-%d" state.next_id in
                    match Parse.program ~filename text with
                    | Error err ->
                        same state
                          (pack 1 "" (Error.render ~source:text err) false)
                    | Ok decls -> commit cfg state filename text decls))))
