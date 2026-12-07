(** Run a MiniML source file: [minml run file.mml]. *)

let read_file path =
  try Ok (In_channel.with_open_text path In_channel.input_all)
  with Sys_error msg -> Error msg

let run path =
  match read_file path with
  | Error msg ->
      Printf.eprintf "Error: %s\n" msg;
      1
  | Ok source -> (
      match Minml.Parse.program ~filename:path source with
      | Error err ->
          prerr_string (Minml.Error.render ~source err);
          1
      | Ok prog -> (
          match Minml.Eval.program prog with
          | Error err ->
              prerr_string (Minml.Error.render ~source err);
              1
          | Ok values ->
              List.iter (fun v -> print_endline (Minml.Pretty.value v)) values;
              0))

let () =
  let status =
    match Array.to_list Sys.argv with
    | [ _; "run"; path ] -> run path
    | _ ->
        prerr_endline "Usage: minml run <file.mml>";
        2
  in
  exit status
