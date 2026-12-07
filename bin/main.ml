(** [minml run], [minml check], and [minml repl]. *)

let read_chunk () =
  let buf = Buffer.create 128 in
  let rec loop continued =
    print_string (if continued then "... " else "minml> ");
    flush stdout;
    match input_line stdin with
    | exception End_of_file ->
        if Buffer.length buf = 0 then None else Some (Buffer.contents buf)
    | line ->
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
        | Ok state -> repl cfg state)
  in
  exit status
