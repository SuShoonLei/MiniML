(** The two speed limits from the specification. *)

let time f =
  let start = Sys.time () in
  let result = f () in
  (Sys.time () -. start, result)

let fail label seconds limit =
  if seconds > limit then
    Printf.printf "%s %.3fs over %.3fs\n" label seconds limit
  else print_endline (label ^ " ok")

let%expect_test "fib 30 finishes within five seconds" =
  let source =
    "let rec fib n = if n <= 1 then n else fib (n - 1) + fib (n - 2) in\nfib 30"
  in
  let seconds, result =
    time (fun () ->
        match Minml.Parse.expr ~filename:"bench.mml" source with
        | Error err -> Error (Minml.Error.render ~source err)
        | Ok expr -> (
            match Minml.Eval.expr expr with
            | Error err -> Error (Minml.Error.render ~source err)
            | Ok value -> Ok (Minml.Pretty.value value)))
  in
  (match result with
  | Ok "832040" -> ()
  | Ok other -> Printf.printf "value %s\n" other
  | Error text -> print_string text);
  fail "fib" seconds 5.;
  [%expect {| fib ok |}]

let thousand_lines () =
  let buf = Buffer.create 24000 in
  for i = 1 to 999 do
    Printf.bprintf buf "let v%d = %d;;\n" i i
  done;
  Buffer.add_string buf "v999\n";
  Buffer.contents buf

let%expect_test "one thousand lines type-check within 100 milliseconds" =
  let source = thousand_lines () in
  let seconds, result =
    time (fun () ->
        match Minml.Parse.program ~filename:"bench.mml" source with
        | Error err -> Error (Minml.Error.render ~source err)
        | Ok prog -> (
            match Minml.Infer.program prog with
            | Error err -> Error (Minml.Error.render ~source err)
            | Ok (tys, _) ->
                Ok (match tys with ty :: _ -> Minml.Types.show ty | [] -> "")))
  in
  (match result with
  | Ok "int" -> ()
  | Ok other -> Printf.printf "type %s\n" other
  | Error text -> print_string text);
  fail "lines" seconds 0.1;
  [%expect {| lines ok |}]
