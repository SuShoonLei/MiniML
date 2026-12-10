(** Load the prelude and run, check, or answer one REPL phrase. *)

open Syntax

type backend = Interpreter | Vm

type config = {
  strict : bool;
  dump_ast : bool;
  dump_types : bool;
  color : Error.color_mode;
  backend : backend;
  dump_bytecode : bool;
  dump_core : bool;
  opt : bool;
  max_frames : int;
}

let default =
  {
    strict = false;
    dump_ast = false;
    dump_types = false;
    color = Error.Auto;
    backend = Interpreter;
    dump_bytecode = false;
    dump_core = false;
    opt = false;
    max_frames = Vm.default_max_frames;
  }

type request =
  | Run of config * string
  | Check of config * string
  | Repl of config
  | Lsp

let usage =
  "Usage: minml run [--strict] [--dump-ast] [--dump-types] [--dump-bytecode] \
   [--dump-core] [--opt] [--backend=interpreter|vm] \
   [--color=auto|always|never] <file.mml>\n\
   minml check [--strict] [--dump-ast] [--dump-types] \
   [--color=auto|always|never] <file.mml>\n\
   minml repl [--strict] [--dump-ast] [--dump-types] [--color=auto|always|never]\n\
   minml lsp\n"

let parse_color = function
  | "auto" -> Some Error.Auto
  | "always" -> Some Error.Always
  | "never" -> Some Error.Never
  | _ -> None

let parse_backend = function
  | "interpreter" -> Some Interpreter
  | "vm" -> Some Vm
  | _ -> None

let parse_args args =
  let rec split cfg files = function
    | [] -> Ok (cfg, List.rev files)
    | "--strict" :: rest -> split { cfg with strict = true } files rest
    | "--dump-ast" :: rest -> split { cfg with dump_ast = true } files rest
    | "--dump-types" :: rest -> split { cfg with dump_types = true } files rest
    | "--dump-bytecode" :: rest ->
        split { cfg with dump_bytecode = true } files rest
    | "--dump-core" :: rest -> split { cfg with dump_core = true } files rest
    | "--opt" :: rest -> split { cfg with opt = true } files rest
    | "--backend" :: value :: rest -> (
        match parse_backend value with
        | Some backend -> split { cfg with backend } files rest
        | None -> Error usage)
    | arg :: rest
      when String.length arg > 10 && String.sub arg 0 10 = "--backend=" -> (
        match parse_backend (String.sub arg 10 (String.length arg - 10)) with
        | Some backend -> split { cfg with backend } files rest
        | None -> Error usage)
    | "--color" :: value :: rest -> (
        match parse_color value with
        | Some color -> split { cfg with color } files rest
        | None -> Error usage)
    | arg :: rest when String.length arg > 8 && String.sub arg 0 8 = "--color="
      -> (
        match parse_color (String.sub arg 8 (String.length arg - 8)) with
        | Some color -> split { cfg with color } files rest
        | None -> Error usage)
    | arg :: _ when String.length arg >= 2 && String.sub arg 0 2 = "--" ->
        Error usage
    | arg :: rest -> split cfg (arg :: files) rest
  in
  match split default [] args with
  | Error _ as err -> err
  | Ok (cfg, [ "run"; path ]) -> Ok (Run (cfg, path))
  | Ok (cfg, [ "check"; path ]) -> Ok (Check (cfg, path))
  | Ok (cfg, [ "repl" ]) -> Ok (Repl cfg)
  | Ok (_, [ "lsp" ]) -> Ok Lsp
  | Ok _ -> Error usage

let with_color cfg f =
  let previous = Error.color_mode () in
  Error.set_color_mode cfg.color;
  Fun.protect ~finally:(fun () -> Error.set_color_mode previous) f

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
  | Error.Redundant_arm | Error.Non_unit_sequence -> false

let rec any_strict cfg = function
  | [] -> false
  | warning :: rest -> strict_error cfg warning || any_strict cfg rest

let render_one cfg user (warning : Error.warning) =
  if strict_error cfg warning then
    let payload =
      match warning.issue with
      | Error.Non_exhaustive text ->
          Error.Match_issue (Error.Non_exhaustive text)
      | Error.Redundant_arm -> Error.Match_issue Error.Redundant_arm
      | Error.Non_unit_sequence -> Error.Match_issue Error.Redundant_arm
    in
    Error.render
      ~source:(source_for warning.loc.file user)
      (Error.make payload warning.loc)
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

let render_errors source errors =
  String.concat "" (List.map (Error.render ~source) errors)

let has_syntax_error (errors : Error.t list) =
  List.exists (fun (err : Error.t) -> err.kind = Error.Syntax_error) errors

let check_text cfg ~filename source ~execute =
  with_color cfg @@ fun () ->
  let out_ast = dump_ast cfg in
  match prelude_ast () with
  | Error err -> pack 1 "" (Error.render ~source:Prelude.source err) false
  | Ok prelude -> (
      let user, parse_errors = Parse.program_recovering ~filename source in
      (* Syntax errors: report them (and any lex errors) and skip type-checking.
         Lex-only recovery: still type-check the partial AST, then fail. *)
      if has_syntax_error parse_errors then
        pack 1 (out_ast user) (render_errors source parse_errors) false
      else
        match Infer.program ~builtins:true (prelude @ user) with
        | Error err ->
            pack 1 (out_ast user)
              (render_errors source parse_errors ^ render_error source err)
              false
        | Ok (types, warnings) -> (
            let stderr =
              render_errors source parse_errors
              ^ render_warnings cfg source warnings
            in
            let stdout = out_ast user ^ dump_types cfg types in
            if any_strict cfg warnings then pack 1 stdout stderr false
            else if parse_errors <> [] && not execute then
              pack 1 stdout stderr false
            else if not execute then pack 0 stdout stderr false
            else
              let printed = Buffer.create 64 in
              let full = prelude @ user in
              let full, core_dump =
                if cfg.opt || cfg.dump_core then
                  let core = Lower.program full in
                  let core = if cfg.opt then Optimize.program core else core in
                  let dump =
                    if cfg.dump_core then Core.show_program core else ""
                  in
                  (Lower.to_syntax core, dump)
                else (full, "")
              in
              let dump_bc =
                if cfg.dump_bytecode && cfg.backend = Vm then
                  match Compile.program full with
                  | Ok chunk -> Bytecode.show chunk
                  | Error _ -> ""
                else ""
              in
              let dump = core_dump ^ dump_bc in
              let status =
                match cfg.backend with
                | Interpreter ->
                    Eval.with_output (Buffer.add_string printed) (fun () ->
                        match Eval.exec Eval.initial full with
                        | Error err -> Error (stderr ^ render_error source err)
                        | Ok (_, values) ->
                            Buffer.add_string printed (show_results values);
                            Ok ())
                | Vm -> (
                    match Compile.program full with
                    | Error err -> Error (stderr ^ render_error source err)
                    | Ok chunk ->
                        Eval.with_output (Buffer.add_string printed) (fun () ->
                            match
                              Vm.run ~max_frames:cfg.max_frames
                                ~output:(Buffer.add_string printed)
                                chunk
                            with
                            | Error err ->
                                Error (stderr ^ render_error source err)
                            | Ok values ->
                                List.iter
                                  (fun v ->
                                    Buffer.add_string printed
                                      (Vm.show_value v ^ "\n"))
                                  values;
                                Ok ()))
              in
              match status with
              | Ok () ->
                  pack
                    (if parse_errors <> [] then 1 else 0)
                    (stdout ^ dump ^ Buffer.contents printed)
                    stderr false
              | Error stderr -> pack 1 (stdout ^ dump) stderr false))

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
          match err.payload with
          | Error.Unexpected_end -> false
          (* Per-state messages report EOF as a zero-width span. *)
          | Error.Syntax_message _
            when err.loc.start_col = err.loc.end_col
                 && err.loc.start_line = err.loc.end_line ->
              false
          | _ -> true))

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
      | Ok source ->
          let decls, errs = Parse.program_recovering ~filename:path source in
          if errs <> [] then
            same state (pack 1 "" (render_errors source errs) false)
          else commit cfg state path source decls)

let phrase cfg state text =
  with_color cfg @@ fun () ->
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
              | None ->
                  if String.length trimmed > 0 && trimmed.[0] = ':' then
                    same state
                      (pack 1 ""
                         ("Error: unknown command " ^ trimmed ^ "\n")
                         false)
                  else
                    let filename = Printf.sprintf "repl-%d" state.next_id in
                    let decls, errs = Parse.program_recovering ~filename text in
                    if errs <> [] then
                      same state (pack 1 "" (render_errors text errs) false)
                    else commit cfg state filename text decls)))
