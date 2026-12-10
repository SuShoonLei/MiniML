(** Stretch 18 fuzzing: the new syntax (records, refs, [and] groups, [;], [:=],
    [!]), every backend with and without [--opt], and the language server.
    Nothing may raise. [MINML_FUZZ_COUNT] and [MINML_FUZZ_SEED] enlarge or shift
    the campaign; the defaults are 10,000 cases per property. *)

open Minml
module Rpc = Minml_lsp.Rpc

let env_int name default ~min =
  match Sys.getenv_opt name with
  | Some s -> (
      match int_of_string_opt s with Some n when n >= min -> n | _ -> default)
  | None -> default

let count = env_int "MINML_FUZZ_COUNT" 10_000 ~min:1
let seed_shift = env_int "MINML_FUZZ_SEED" 0 ~min:0

let check name seed arb prop =
  QCheck.Test.check_exn
    ~rand:(Random.State.make [| seed + seed_shift |])
    (QCheck.Test.make ~count ~name arb prop)

(* Protocol logs go to stderr. Keep them out of the test output. *)
let with_silenced_stderr f =
  let saved = Unix.dup Unix.stderr in
  let null = Unix.openfile Filename.null [ Unix.O_WRONLY ] 0 in
  Unix.dup2 null Unix.stderr;
  Unix.close null;
  Fun.protect
    ~finally:(fun () ->
      Unix.dup2 saved Unix.stderr;
      Unix.close saved)
    f

(* ---------- source generators ---------- *)

(* Valid, terminating programs that use the stretch syntax. Mutating these
   reaches parser and checker states the original seeds never did. None
   recurses, so no mutant can loop forever. *)
let new_syntax_seeds =
  [
    "type point = { x : int; y : int };;\nlet p = { x = 1; y = 2 };;\np.x + p.y";
    "type point = { x : int; y : int };;\n\
     let p = { x = 1; y = 2 };;\n\
     { p with x = 3 }";
    "type 'a box = { value : 'a; label : int };;\n\
     let b = { label = 1; value = true };;\n\
     b.value";
    "let r = ref 0 in r := !r + 1; !r";
    "let r = ref Nil;;\nr := Cons (1, Nil);;\n!r";
    "let a = ref 1 and b = ref 2 in a := !b; (!a, !b)";
    "type 'a tree = Leaf | Node of 'a * 'a forest\n\
     and 'a forest = Empty | Trees of 'a tree * 'a forest;;\n\
     Node (1, Empty)";
    "type t = A | B and u = C of t | D;;\nC A";
    "let f x y = x + y;;\nf 1 2";
    "match Cons (1, Nil) with Nil -> 0 | Cons (x, _) -> x";
    "1 +\n true;;\n2";
    "let = 1;;\nlet y = 2;;\ny";
    "let x = 1;;\nlet y = x +;;\nlet z = 3;;\nz";
    "let s = ref 0 in (fun x -> s := x; !s) 5";
  ]

let all_seeds = Property.seeds @ new_syntax_seeds

let mutated_new =
  let open QCheck.Gen in
  oneof_list all_seeds >>= Property.mutate

let vocabulary =
  [
    "let";
    "rec";
    "in";
    "fun";
    "if";
    "then";
    "else";
    "match";
    "with";
    "type";
    "of";
    "and";
    "true";
    "false";
    "mod";
    "->";
    "=";
    "<>";
    "<";
    "<=";
    ">";
    ">=";
    "&&";
    "||";
    "+";
    "-";
    "*";
    "/";
    ",";
    ";";
    ";;";
    ":=";
    "!";
    ".";
    ":";
    "|";
    "(";
    ")";
    "{";
    "}";
    "_";
    "x";
    "y";
    "f";
    "p";
    "r";
    "t";
    "A";
    "B";
    "Nil";
    "Cons";
    "Some";
    "None";
    "0";
    "1";
    "42";
    "'a";
    "'b";
    "ref";
    "map";
    "(*";
    "*)";
    "\n";
    "\r\n";
    "\t";
    "\xc3\xa9";
    "\xff";
    "99999999999999999999";
  ]

let token_soup =
  let open QCheck.Gen in
  int_range 0 60 >>= fun n ->
  list_size (return n) (oneof_list vocabulary) >>= fun tokens ->
  oneof_list [ " "; ""; "\n" ] >|= fun sep -> String.concat sep tokens

let configs =
  let base = Session.default in
  [
    base;
    { base with opt = true };
    { base with backend = Session.Vm };
    { base with backend = Session.Vm; opt = true };
    { base with strict = true; opt = true };
  ]

let survives_all_configs source =
  try
    List.iter
      (fun cfg -> ignore (Session.run_source cfg ~filename:"fuzz.mml" source))
      configs;
    ignore (Session.check_source Session.default ~filename:"fuzz.mml" source);
    true
  with _ -> false

let source_arb gen = QCheck.make ~print:String.escaped gen

let%expect_test "token soup never raises on any backend, with or without --opt"
    =
  check "token soup" 1 (source_arb token_soup) survives_all_configs;
  [%expect {||}]

let%expect_test "mutated stretch-syntax programs never raise on any backend" =
  check "mutated new syntax" 2 (source_arb mutated_new) survives_all_configs;
  [%expect {||}]

let%expect_test "random bytes never raise on any backend, with --opt" =
  check "random bytes" 3
    (source_arb Property.random_source)
    survives_all_configs;
  [%expect {||}]

let%expect_test "the seed programs themselves run on every backend" =
  List.iter
    (fun source ->
      if not (survives_all_configs source) then
        Printf.printf "RAISED: %s\n" (String.escaped source))
    all_seeds;
  Printf.printf "%d seeds ok\n" (List.length all_seeds);
  [%expect {| 23 seeds ok |}]

let%expect_test "the recovering parser never raises and caps its errors" =
  let ok source =
    try
      let _, errors = Parse.program_recovering ~filename:"fuzz.mml" source in
      List.length errors <= 20
    with _ -> false
  in
  check "recovery" 4 (source_arb token_soup) ok;
  check "recovery mutated" 5 (source_arb mutated_new) ok;
  [%expect {||}]

(* ---------- language server ---------- *)

let prelude =
  match Parse.program ~filename:"prelude.mml" Prelude.source with
  | Ok p -> p
  | Error _ -> []

let json_gen : Yojson.Safe.t QCheck.Gen.t =
  let open QCheck.Gen in
  let key =
    oneof_list
      [
        "textDocument";
        "uri";
        "text";
        "position";
        "line";
        "character";
        "contentChanges";
        "x";
        "";
      ]
  in
  let leaf =
    oneof
      [
        return `Null;
        map (fun b -> `Bool b) bool;
        map
          (fun i -> `Int i)
          (oneof [ int_range (-5) 30; return max_int; return min_int ]);
        map (fun s -> `String s) (string_size ~gen:printable (int_range 0 8));
      ]
  in
  sized_size (int_range 0 3)
  @@ fix (fun self n ->
      if n = 0 then leaf
      else
        oneof_weighted
          [
            (3, leaf);
            ( 1,
              map (fun l -> `List l) (list_size (int_range 0 3) (self (n - 1)))
            );
            ( 2,
              map
                (fun l -> `Assoc l)
                (list_size (int_range 0 4) (pair key (self (n - 1)))) );
          ])

let method_names =
  [
    "initialize";
    "initialized";
    "shutdown";
    "textDocument/didOpen";
    "textDocument/didChange";
    "textDocument/didClose";
    "textDocument/hover";
    "$/cancelRequest";
    "bogus";
    "";
  ]

let uris = [ "file:///a.mml"; "file:///b.mml"; ""; "untitled:x" ]

let position_gen =
  let open QCheck.Gen in
  let n = oneof [ int_range (-5) 30; return max_int ] in
  map2 (fun l c -> `Assoc [ ("line", `Int l); ("character", `Int c) ]) n n

(* A message with a plausible shape but hostile contents. *)
let structured_gen text_gen =
  let open QCheck.Gen in
  oneof_list uris >>= fun uri ->
  text_gen >>= fun text ->
  position_gen >>= fun position ->
  let doc fields =
    `Assoc [ ("textDocument", `Assoc (("uri", `String uri) :: fields)) ]
  in
  oneof
    [
      return
        (Rpc.Notification
           {
             method_ = "textDocument/didOpen";
             params = doc [ ("text", `String text) ];
           });
      return
        (Rpc.Notification
           {
             method_ = "textDocument/didChange";
             params =
               `Assoc
                 [
                   ("textDocument", `Assoc [ ("uri", `String uri) ]);
                   ( "contentChanges",
                     `List [ `Assoc [ ("text", `String text) ] ] );
                 ];
           });
      return
        (Rpc.Notification { method_ = "textDocument/didClose"; params = doc [] });
      return
        (Rpc.Request
           {
             id = `Int 1;
             method_ = "textDocument/hover";
             params =
               `Assoc
                 [
                   ("textDocument", `Assoc [ ("uri", `String uri) ]);
                   ("position", position);
                 ];
           });
    ]

let random_message_gen =
  let open QCheck.Gen in
  oneof_list method_names >>= fun method_ ->
  json_gen >>= fun params ->
  json_gen >>= fun id ->
  oneof
    [
      return (Rpc.Request { id; method_; params });
      return (Rpc.Notification { method_; params });
      return (Rpc.Response { id; result = Some params; error = None });
      return (Rpc.Invalid "garbage");
    ]

let session_gen =
  let open QCheck.Gen in
  list_size (int_range 1 8)
    (oneof_weighted
       [
         ( 3,
           structured_gen
             (oneof [ token_soup; mutated_new; return "let id = fun x -> x" ])
         );
         (1, random_message_gen);
       ])

let show_message = function
  | Rpc.Request { method_; _ } -> "request " ^ method_
  | Rpc.Notification { method_; _ } -> "notification " ^ method_
  | Rpc.Response _ -> "response"
  | Rpc.Invalid s -> "invalid " ^ s

let session_arb =
  QCheck.make
    ~print:(fun ms -> String.concat "; " (List.map show_message ms))
    session_gen

(* Every line the server writes must be valid JSON, and nothing may raise. *)
let server_survives messages =
  try
    let docs = Hashtbl.create 4 in
    let out = Buffer.create 256 in
    List.iter
      (fun msg -> Minml_lsp.Server.handle_for_test ~prelude ~docs ~out msg)
      messages;
    String.split_on_char '\n' (Buffer.contents out)
    |> List.for_all (fun line ->
        String.trim line = ""
        ||
        match Yojson.Safe.from_string line with
        | _ -> true
        | exception _ -> false)
  with _ -> false

let%expect_test "the server handles hostile messages and sessions" =
  with_silenced_stderr (fun () ->
      check "lsp sessions" 6 session_arb server_survives);
  [%expect {||}]

let frame_gen =
  let open QCheck.Gen in
  let body = string_size ~gen:char (int_range 0 60) in
  let header len =
    oneof_list
      [
        Printf.sprintf "Content-Length: %d\r\n\r\n" len;
        Printf.sprintf "content-length: %d\n\n" len;
        Printf.sprintf "Content-Length: %d\r\nContent-Type: x\r\n\r\n" len;
        "Content-Length: -1\r\n\r\n";
        "Content-Length: 99999999999\r\n\r\n";
        "Content-Length: abc\r\n\r\n";
        "\r\n";
        "no colon here\r\n\r\n";
      ]
  in
  let frame =
    body >>= fun b ->
    int_range (-2) 70 >>= fun delta ->
    header (max 0 (String.length b + delta)) >|= fun h -> h ^ b
  in
  oneof
    [
      string_size ~gen:char (int_range 0 200);
      list_size (int_range 1 5) frame >|= String.concat "";
    ]

let reader_survives bytes =
  let path = Filename.temp_file "minml-fuzz" ".in" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove path with _ -> ())
    (fun () ->
      let oc = open_out_bin path in
      output_string oc bytes;
      close_out oc;
      let ic = open_in_bin path in
      Fun.protect
        ~finally:(fun () -> close_in ic)
        (fun () ->
          try
            let rec drain n =
              if n > 1000 then false
              else
                match Minml_lsp.Rpc.read_message ic with
                | None -> true
                | Some _ -> drain (n + 1)
            in
            drain 0
          with _ -> false))

let%expect_test "the framing reader terminates and never raises on any bytes" =
  with_silenced_stderr (fun () ->
      check "lsp framing" 7
        (QCheck.make ~print:String.escaped frame_gen)
        reader_survives);
  [%expect {||}]
