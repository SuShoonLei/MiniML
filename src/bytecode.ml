(** Stack VM instructions.

    Const_* / Load / Store / Pop / arithmetic / Jump* / closures / Call /
    Tail_call / Return / Halt — as in part 1.

    Make_tuple n              — pop n values, push tuple
    Get_field i               — pop tuple/record, push field i
    Make_constr {tag;name;ar} — pop ar args, push constructor
    Constr_arg                — pop constructor, push its payload
    Is_constr tag             — pop value, push (tag matches)
    Switch_constr {cases;def} — peek constr; relative jump by tag
    Switch_int {cases;def}    — peek int; relative jump by literal
    Switch_bool {t;f}         — peek bool; relative jump
    Match_fail                — Match_failure at this location
    Make_record fields        — pop |fields| values, push named record
    Ref / Deref / Assign      — allocate / read / write a ref
    Const_string / Const_char — push string or char
    String_len / String_get / Char_code / Char_chr — string/char built-ins *)

type instr =
  | Const_int of int
  | Const_bool of bool
  | Const_unit
  | Const_string of string
  | Const_char of char
  | Load of int
  | Load_free of int
  | Store of int
  | Pop
  | Neg
  | Add
  | Sub
  | Mul
  | Div
  | Mod
  | Eq
  | Ne
  | Lt
  | Le
  | Gt
  | Ge
  | Jump of int
  | Jump_if_false of int
  | Make_closure of { entry : int; frees : int; locals : int }
  | Set_free of int
  | Call
  | Tail_call
  | Return
  | Halt
  | Make_tuple of int
  | Get_field of int
  | Make_constr of { tag : int; name : string; arity : int }
  | Constr_arg
  | Is_constr of int
  | Switch_constr of { cases : (int * int) list; default_off : int }
  | Switch_int of { cases : (int * int) list; default_off : int }
  | Switch_bool of { true_off : int; false_off : int }
  | Match_fail
  | Make_record of string array
  | Ref
  | Deref
  | Assign
  | String_len
  | String_get
  | Char_code
  | Char_chr

type chunk = {
  code : instr array;
  locs : Syntax.location array;
  main_locals : int;
}

let show_instr = function
  | Const_int n -> Printf.sprintf "CONST_INT %d" n
  | Const_bool true -> "CONST_BOOL true"
  | Const_bool false -> "CONST_BOOL false"
  | Const_unit -> "CONST_UNIT"
  | Const_string s -> Printf.sprintf "CONST_STRING %S" s
  | Const_char c -> Printf.sprintf "CONST_CHAR %C" c
  | Load n -> Printf.sprintf "LOAD %d" n
  | Load_free n -> Printf.sprintf "LOAD_FREE %d" n
  | Store n -> Printf.sprintf "STORE %d" n
  | Pop -> "POP"
  | Neg -> "NEG"
  | Add -> "ADD"
  | Sub -> "SUB"
  | Mul -> "MUL"
  | Div -> "DIV"
  | Mod -> "MOD"
  | Eq -> "EQ"
  | Ne -> "NE"
  | Lt -> "LT"
  | Le -> "LE"
  | Gt -> "GT"
  | Ge -> "GE"
  | Jump off -> Printf.sprintf "JUMP %d" off
  | Jump_if_false off -> Printf.sprintf "JUMP_IF_FALSE %d" off
  | Make_closure { entry; frees; locals } ->
      Printf.sprintf "MAKE_CLOSURE entry=%d frees=%d locals=%d" entry frees
        locals
  | Set_free i -> Printf.sprintf "SET_FREE %d" i
  | Call -> "CALL"
  | Tail_call -> "TAIL_CALL"
  | Return -> "RETURN"
  | Halt -> "HALT"
  | Make_tuple n -> Printf.sprintf "MAKE_TUPLE %d" n
  | Get_field i -> Printf.sprintf "GET_FIELD %d" i
  | Make_constr { tag; name; arity } ->
      Printf.sprintf "MAKE_CONSTR tag=%d name=%s arity=%d" tag name arity
  | Constr_arg -> "CONSTR_ARG"
  | Is_constr tag -> Printf.sprintf "IS_CONSTR %d" tag
  | Switch_constr { cases; default_off } ->
      let cs =
        String.concat ","
          (List.map (fun (t, o) -> Printf.sprintf "%d->%d" t o) cases)
      in
      Printf.sprintf "SWITCH_CONSTR [%s] default=%d" cs default_off
  | Switch_int { cases; default_off } ->
      let cs =
        String.concat ","
          (List.map (fun (t, o) -> Printf.sprintf "%d->%d" t o) cases)
      in
      Printf.sprintf "SWITCH_INT [%s] default=%d" cs default_off
  | Switch_bool { true_off; false_off } ->
      Printf.sprintf "SWITCH_BOOL t=%d f=%d" true_off false_off
  | Match_fail -> "MATCH_FAIL"
  | Make_record fields ->
      Printf.sprintf "MAKE_RECORD [%s]"
        (String.concat ";" (Array.to_list fields))
  | Ref -> "REF"
  | Deref -> "DEREF"
  | Assign -> "ASSIGN"
  | String_len -> "STRING_LEN"
  | String_get -> "STRING_GET"
  | Char_code -> "CHAR_CODE"
  | Char_chr -> "CHAR_CHR"

let show chunk =
  let buf = Buffer.create 256 in
  Printf.bprintf buf "main_locals %d\n" chunk.main_locals;
  Array.iteri
    (fun i instr -> Printf.bprintf buf "%4d  %s\n" i (show_instr instr))
    chunk.code;
  Buffer.contents buf
