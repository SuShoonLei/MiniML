(** [minml run], [minml check], and [minml repl]. Interactive REPLs use
    linenoise for editing and ~/.minml_history; pipes keep plain [input_line].
*)

let history_path =
  match Sys.getenv_opt "HOME" with
  | Some home -> Filename.concat home ".minml_history"
  | None -> ".minml_history"

let interactive = Unix.isatty Unix.stdin

let setup_linenoise () =
  ignore (LNoise.history_set ~max_length:1000);
  ignore (LNoise.history_load ~filename:history_path)

let read_line prompt =
  if interactive then (
    match LNoise.linenoise prompt with
    | None -> None
    | Some line ->
        ignore (LNoise.history_add line);
        ignore (LNoise.history_save ~filename:history_path);
        Some line)
  else (
    print_string prompt;
    flush stdout;
    match input_line stdin with
    | line -> Some line
    | exception End_of_file -> None)

let read_chunk () =
  let buf = Buffer.create 128 in
  let rec loop continued =
    let prompt = if continued then "... " else "minml> " in
    match read_line prompt with
    | None -> if Buffer.length buf = 0 then None else Some (Buffer.contents buf)
    | Some line ->
        if (not continued) && Minml.Session.immediate line then Some line
        else (
          Buffer.add_string buf line;
          Buffer.add_char buf '\n';
          if Minml.Session.ready (Buffer.contents buf) then
            Some (Buffer.contents buf)
          else loop true)
  in
  loop false

let rec repl cfg state =
  match read_chunk () with
  | None -> 0
  | Some text ->
      let state, answer = Minml.Session.phrase cfg state text in
      print_string answer.stdout;
      flush stdout;
      prerr_string answer.stderr;
      flush stderr;
      if answer.quit then 0 else repl cfg state

let report answer =
  print_string answer.Minml.Session.stdout;
  prerr_string answer.stderr;
  answer.status

let () =
  let argv = match Array.to_list Sys.argv with [] -> [] | _ :: rest -> rest in
  let status =
    match Minml.Session.parse_args argv with
    | Error usage ->
        prerr_string usage;
        2
    | Ok (Minml.Session.Run (cfg, path)) ->
        report (Minml.Session.run_file cfg path)
    | Ok (Minml.Session.Check (cfg, path)) ->
        report (Minml.Session.check_file cfg path)
    | Ok (Minml.Session.Repl cfg) -> (
        match Minml.Session.boot () with
        | Error err ->
            prerr_string (Minml.Error.render ~source:Minml.Prelude.source err);
            1
        | Ok state ->
            if interactive then setup_linenoise ();
            repl cfg state)
    | Ok Minml.Session.Lsp ->
        Minml_lsp.Server.run ();
        0
  in
  exit status
