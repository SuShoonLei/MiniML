(** Quick agree-checks for both backends. Full timings:
    [dune exec bin/bench.exe -- docs/benchmarks.md]. *)

open Minml

let time_s f =
  let start = Unix.gettimeofday () in
  let result = f () in
  (Unix.gettimeofday () -. start, result)

let interp_cfg = Session.default
let vm_cfg = { Session.default with backend = Session.Vm }

let time_exec_only ~vm source =
  match Parse.program ~filename:"bench.mml" source with
  | Error err -> (0., Error (Error.render ~source err))
  | Ok user -> (
      match Parse.program ~filename:"prelude.mml" Prelude.source with
      | Error err -> (0., Error (Error.render ~source:Prelude.source err))
      | Ok prelude -> (
          let full = prelude @ user in
          match Infer.program ~builtins:true full with
          | Error err -> (0., Error (Error.render ~source err))
          | Ok _ -> (
              if vm then
                match Compile.program full with
                | Error err -> (0., Error (Error.render ~source err))
                | Ok chunk -> (
                    let seconds, result = time_s (fun () -> Vm.run chunk) in
                    ( seconds,
                      match result with
                      | Ok vs ->
                          Ok
                            (String.concat ""
                               (List.map (fun v -> Vm.show_value v ^ "\n") vs))
                      | Error err -> Error (Error.render ~source err) ))
              else
                let seconds, result =
                  time_s (fun () -> Eval.exec Eval.initial full)
                in
                ( seconds,
                  match result with
                  | Ok (_, vs) ->
                      Ok
                        (String.concat ""
                           (List.map (fun v -> Pretty.value v ^ "\n") vs))
                  | Error err -> Error (Error.render ~source err) ))))

(** Merge sort so we can sort hundreds of elements in the expect test. *)
let sort_n n =
  Printf.sprintf
    {|
let rec length xs =
  match xs with
  | Nil -> 0
  | Cons (_, t) -> 1 + length t
;;
let rec take n xs =
  if n = 0 then Nil
  else
    match xs with
    | Nil -> Nil
    | Cons (h, t) -> Cons (h, take (n - 1) t)
;;
let rec drop n xs =
  if n = 0 then xs
  else
    match xs with
    | Nil -> Nil
    | Cons (_, t) -> drop (n - 1) t
;;
let rec merge xs ys =
  match (xs, ys) with
  | (Nil, ys) -> ys
  | (xs, Nil) -> xs
  | (Cons (x, xt), Cons (y, yt)) ->
      if x <= y then Cons (x, merge xt ys) else Cons (y, merge xs yt)
;;
let rec sort xs =
  match xs with
  | Nil -> Nil
  | Cons (_, Nil) -> xs
  | _ ->
      let n = length xs in
      let half = n / 2 in
      merge (sort (take half xs)) (sort (drop half xs))
;;
let rec range n =
  if n = 0 then Nil else Cons (n, range (n - 1))
;;
length (sort (range %d))
|}
    n

let queens n =
  Printf.sprintf
    {|
let rec safe col placed =
  let rec check placed diag =
    match placed with
    | Nil -> true
    | Cons (p, rest) ->
        if p = col || p = col + diag || p = col - diag then false
        else check rest (diag + 1)
  in
  check placed 1
in
let queens n =
  let rec place row cols =
    if row = n then 1
    else
      let rec try_col col =
        if col = n then 0
        else
          let here =
            if safe col cols then place (row + 1) (Cons (col, cols)) else 0
          in
          here + try_col (col + 1)
      in
      try_col 0
  in
  place 0 Nil
in
queens %d
|}
    n

let out_of = function Ok s -> s | Error e -> e

let measure name source =
  let _ei, oi = time_exec_only ~vm:false source in
  let _ev, ov = time_exec_only ~vm:true source in
  (name, out_of oi, out_of ov)

let%expect_test "backend benchmarks (fib / loop / sort / queens)" =
  let quick =
    [
      ( "fib 20",
        "let rec fib n = if n <= 1 then n else fib (n - 1) + fib (n - 2) in \
         fib 20" );
      ( "loop 100k",
        {|
let rec loop n = if n = 0 then 0 else let m = n - 1 in loop m in loop 100000
|}
      );
      ("sort 200", sort_n 200);
      ("queens 5", queens 5);
    ]
  in
  List.iter
    (fun (n, s) ->
      let name, i, v = measure n s in
      let agree = String.trim i = String.trim v in
      Printf.printf "%s agree=%b\n" name agree)
    quick;
  print_endline "(full numbers: dune exec bin/bench.exe -- docs/benchmarks.md)";
  [%expect
    {|
    fib 20 agree=true
    loop 100k agree=true
    sort 200 agree=true
    queens 5 agree=true
    (full numbers: dune exec bin/bench.exe -- docs/benchmarks.md)
    |}]
