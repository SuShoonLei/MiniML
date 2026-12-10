(** Stretch 17/18: the VS Code extension is only data and a few lines of
    JavaScript. These checks keep it from drifting away from the language. *)

let read path = In_channel.with_open_bin path In_channel.input_all
let json path = Yojson.Safe.from_string (read path)

let member name = function
  | `Assoc fields -> Option.value (List.assoc_opt name fields) ~default:`Null
  | _ -> `Null

let strings = function
  | `List items ->
      List.filter_map (function `String s -> Some s | _ -> None) items
  | _ -> []

let contains haystack needle =
  let n = String.length needle in
  let rec go i =
    i + n <= String.length haystack
    && (String.sub haystack i n = needle || go (i + 1))
  in
  go 0

let root = "../editors/vscode"

let%expect_test
    "package.json declares the language, activation, and server path" =
  let pkg = json (root ^ "/package.json") in
  let contrib = member "contributes" pkg in
  let lang =
    match member "languages" contrib with `List (l :: _) -> l | _ -> `Null
  in
  Printf.printf "language id: %s\n"
    (match member "id" lang with `String s -> s | _ -> "?");
  Printf.printf "extensions: %s\n"
    (String.concat "," (strings (member "extensions" lang)));
  Printf.printf "activation: %s\n"
    (String.concat "," (strings (member "activationEvents" pkg)));
  let setting =
    member "minml.serverPath"
      (member "properties" (member "configuration" contrib))
  in
  Printf.printf "serverPath default: %s\n"
    (match member "default" setting with `String s -> s | _ -> "?");
  Printf.printf "main exists: %b\n"
    (match member "main" pkg with
    | `String p -> Sys.file_exists (Filename.concat root p)
    | _ -> false);
  [%expect
    {|
    language id: miniml
    extensions: .mml
    activation: onLanguage:miniml
    serverPath default: minml
    main exists: true
    |}]

let%expect_test "the language configuration has comments and brackets" =
  let cfg = json (root ^ "/language-configuration.json") in
  Printf.printf "block comment: %s\n"
    (String.concat " "
       (strings (member "blockComment" (member "comments" cfg))));
  Printf.printf "bracket pairs: %d\n"
    (match member "brackets" cfg with `List l -> List.length l | _ -> 0);
  [%expect {|
    block comment: (* *)
    bracket pairs: 2
    |}]

let%expect_test "the grammar mentions every keyword of the language" =
  let grammar = read (root ^ "/syntaxes/miniml.tmLanguage.json") in
  ignore (Yojson.Safe.from_string grammar);
  let keywords =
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
    ]
  in
  List.iter
    (fun k ->
      if not (contains grammar k) then Printf.printf "missing keyword %s\n" k)
    keywords;
  List.iter
    (fun scope ->
      if not (contains grammar scope) then
        Printf.printf "missing scope %s\n" scope)
    [
      "comment.block.miniml";
      "constant.numeric";
      "entity.name.type.constructor";
      "variable.other.type";
      "string.quoted";
    ];
  print_endline "grammar ok";
  [%expect {| grammar ok |}]
