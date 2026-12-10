(** Stack VM: growable value stack and call-frame stack; main loop never uses
    OCaml recursion for MiniML calls. *)

open Bytecode

type prim = Print_int | Print_bool | Ref

type value =
  | VInt of int
  | VBool of bool
  | VUnit
  | VString of string
  | VChar of char
  | VTuple of value list
  | VConstr of { name : string; tag : int; arg : value option }
  | VRecord of (string * value) list
  | VRef of value ref
  | VClosure of { entry : int; frees : value array; locals_needed : int }
  | VPrim of prim

type frame = { mutable ip : int; closure : value option; locals : value array }

let default_max_frames = 1_000_000

let rec show_value = function
  | VInt n -> string_of_int n
  | VBool true -> "true"
  | VBool false -> "false"
  | VUnit -> "()"
  | VString s -> Printf.sprintf "%S" s
  | VChar c -> Printf.sprintf "%C" c
  | VTuple vs -> "(" ^ String.concat ", " (List.map show_value vs) ^ ")"
  | VConstr { name; arg = None; _ } -> name
  | VConstr { name; arg = Some arg; _ } -> name ^ " " ^ constr_arg arg
  | VRecord fields ->
      "{ "
      ^ String.concat "; "
          (List.map (fun (n, v) -> n ^ " = " ^ show_value v) fields)
      ^ " }"
  | VRef cell -> "ref " ^ ref_arg !cell
  | VClosure _ | VPrim _ -> "<fun>"

and constr_arg arg =
  match arg with
  | VTuple _ -> show_value arg
  | VConstr { arg = Some _; _ } | VRecord _ | VRef _ ->
      "(" ^ show_value arg ^ ")"
  | VClosure _ | VPrim _ -> "(<fun>)"
  | _ -> show_value arg

and ref_arg arg =
  match arg with
  | VTuple _
  | VConstr { arg = Some _; _ }
  | VRecord _ | VRef _ | VClosure _ | VPrim _ ->
      "(" ^ show_value arg ^ ")"
  | _ -> show_value arg

let internal loc msg = Error.make (Error.Unexpected_failure ("vm: " ^ msg)) loc

let grow_stack (stack : value array ref) (sp : int ref) v =
  let i = !sp in
  if i >= Array.length !stack then (
    let n = max 8 (Array.length !stack * 2) in
    let neu = Array.make n VUnit in
    Array.blit !stack 0 neu 0 (Array.length !stack);
    stack := neu);
  !stack.(i) <- v;
  sp := i + 1

let pop stack sp loc =
  if !sp <= 0 then Error (internal loc "value stack underflow")
  else (
    sp := !sp - 1;
    Ok !stack.(!sp))

let peek stack sp loc =
  if !sp <= 0 then Error (internal loc "value stack underflow")
  else Ok !stack.(!sp - 1)

(* [depth] mirrors the length of [frames]. Measuring the list on every call
   made each call cost as much as the current recursion depth. *)
let push_frame frames depth max_frames loc frame =
  if !depth >= max_frames then Error (Error.make Error.Stack_overflow loc)
  else (
    frames := frame :: !frames;
    incr depth;
    Ok ())

let rec equal loc left right =
  match (left, right) with
  | VInt a, VInt b -> Ok (a = b)
  | VBool a, VBool b -> Ok (a = b)
  | VUnit, VUnit -> Ok true
  | VString a, VString b -> Ok (a = b)
  | VChar a, VChar b -> Ok (a = b)
  | VTuple xs, VTuple ys -> equal_list loc xs ys
  | VConstr { name = n1; arg = a1; _ }, VConstr { name = n2; arg = a2; _ } -> (
      if n1 <> n2 then Ok false
      else
        match (a1, a2) with
        | None, None -> Ok true
        | Some x, Some y -> equal loc x y
        | _ -> Ok false)
  | VRecord fs, VRecord gs -> equal_fields loc fs gs
  | VRef a, VRef b -> equal loc !a !b
  | (VClosure _ | VPrim _), (VClosure _ | VPrim _) ->
      Error (Error.make Error.Bad_primitive loc)
  | _, _ -> Ok false

and equal_list loc xs ys =
  match (xs, ys) with
  | [], [] -> Ok true
  | x :: xs, y :: ys -> (
      match equal loc x y with
      | Error _ as e -> e
      | Ok false -> Ok false
      | Ok true -> equal_list loc xs ys)
  | _, _ -> Ok false

and equal_fields loc fs gs =
  match (fs, gs) with
  | [], [] -> Ok true
  | (n1, v1) :: fs, (n2, v2) :: gs -> (
      if n1 <> n2 then Ok false
      else
        match equal loc v1 v2 with
        | Error _ as e -> e
        | Ok false -> Ok false
        | Ok true -> equal_fields loc fs gs)
  | _, _ -> Ok false

let ints loc op a b =
  match op with
  | Add -> Ok (VInt (a + b))
  | Sub -> Ok (VInt (a - b))
  | Mul -> Ok (VInt (a * b))
  | Div -> (
      if b = 0 then Error (Error.make Error.Division_by_zero loc)
      else
        try Ok (VInt (a / b))
        with Division_by_zero -> Error (Error.make Error.Division_by_zero loc))
  | Mod -> (
      if b = 0 then Error (Error.make Error.Division_by_zero loc)
      else
        try Ok (VInt (a mod b))
        with Division_by_zero -> Error (Error.make Error.Division_by_zero loc))
  | _ -> Error (internal loc "not an arithmetic op")

let compare_ints op a b =
  let r =
    match op with
    | Eq -> a = b
    | Ne -> a <> b
    | Lt -> a < b
    | Le -> a <= b
    | Gt -> a > b
    | Ge -> a >= b
    | _ -> false
  in
  Ok (VBool r)

let bin_op loc op x y =
  match (op, x, y) with
  | (Add | Sub | Mul | Div | Mod), VInt a, VInt b -> ints loc op a b
  | (Eq | Ne), _, _ -> (
      match equal loc x y with
      | Error _ as e -> e
      | Ok same -> Ok (VBool (if op = Eq then same else not same)))
  | (Lt | Le | Gt | Ge), VInt a, VInt b -> compare_ints op a b
  | _ -> Error (Error.make Error.Bad_primitive loc)

let apply_prim output prim arg loc =
  match (prim, arg) with
  | Print_int, VInt n ->
      output (string_of_int n);
      Ok VUnit
  | Print_bool, VBool true ->
      output "true";
      Ok VUnit
  | Print_bool, VBool false ->
      output "false";
      Ok VUnit
  | Ref, v -> Ok (VRef (ref v))
  | Print_int, _ | Print_bool, _ -> Error (Error.make Error.Bad_primitive loc)

let find_case tag cases default_off =
  let rec go = function
    | [] -> default_off
    | (t, off) :: _ when t = tag -> off
    | _ :: rest -> go rest
  in
  go cases

let field_at loc fields i =
  let rec go j = function
    | [] -> Error (internal loc "Get_field out of range")
    | v :: _ when j = i -> Ok v
    | _ :: rest -> go (j + 1) rest
  in
  go 0 fields

let run ?(max_frames = default_max_frames) ?(output = print_string) chunk =
  let code = chunk.code in
  let locs = chunk.locs in
  let n = Array.length code in
  let stack = ref (Array.make 64 VUnit) in
  let sp = ref 0 in
  let frames = ref [] in
  let main_locals = Array.make (max 3 chunk.main_locals) VUnit in
  main_locals.(0) <- VPrim Print_int;
  main_locals.(1) <- VPrim Print_bool;
  main_locals.(2) <- VPrim Ref;
  let main = { ip = 0; closure = None; locals = main_locals } in
  frames := [ main ];
  let depth = ref 1 in
  (* A malformed chunk may have fewer locations than instructions, or none. *)
  let no_loc : Syntax.location =
    { file = ""; start_line = 1; start_col = 1; end_line = 1; end_col = 1 }
  in
  let loc_at ip =
    if ip >= 0 && ip < Array.length locs then locs.(ip)
    else if Array.length locs > 0 then locs.(0)
    else no_loc
  in
  let rec loop () =
    match !frames with
    | [] ->
        let rec collect i acc =
          if i >= !sp then List.rev acc else collect (i + 1) (!stack.(i) :: acc)
        in
        Ok (collect 0 [])
    | frame :: _ -> (
        if frame.ip < 0 || frame.ip >= n then
          Error (internal (loc_at 0) "ip out of range")
        else
          let ip = frame.ip in
          let loc = loc_at ip in
          let instr = code.(ip) in
          frame.ip <- ip + 1;
          let step =
            match instr with
            | Const_int i ->
                grow_stack stack sp (VInt i);
                Ok ()
            | Const_bool b ->
                grow_stack stack sp (VBool b);
                Ok ()
            | Const_unit ->
                grow_stack stack sp VUnit;
                Ok ()
            | Const_string s ->
                grow_stack stack sp (VString s);
                Ok ()
            | Const_char c ->
                grow_stack stack sp (VChar c);
                Ok ()
            | Load i ->
                if i < 0 || i >= Array.length frame.locals then
                  Error (internal loc "bad local")
                else (
                  grow_stack stack sp frame.locals.(i);
                  Ok ())
            | Load_free i -> (
                match frame.closure with
                | Some (VClosure { frees; _ }) ->
                    if i < 0 || i >= Array.length frees then
                      Error (internal loc "bad free")
                    else (
                      grow_stack stack sp frees.(i);
                      Ok ())
                | _ -> Error (internal loc "Load_free without closure"))
            | Store i -> (
                match pop stack sp loc with
                | Error _ as e -> e
                | Ok v ->
                    if i < 0 || i >= Array.length frame.locals then
                      Error (internal loc "bad local store")
                    else (
                      frame.locals.(i) <- v;
                      Ok ()))
            | Pop -> (
                match pop stack sp loc with Error _ as e -> e | Ok _ -> Ok ())
            | Neg -> (
                match pop stack sp loc with
                | Error _ as e -> e
                | Ok (VInt x) ->
                    grow_stack stack sp (VInt (-x));
                    Ok ()
                | Ok _ -> Error (Error.make Error.Bad_primitive loc))
            | (Add | Sub | Mul | Div | Mod | Eq | Ne | Lt | Le | Gt | Ge) as op
              -> (
                match pop stack sp loc with
                | Error _ as e -> e
                | Ok y -> (
                    match pop stack sp loc with
                    | Error _ as e -> e
                    | Ok x -> (
                        match bin_op loc op x y with
                        | Error _ as e -> e
                        | Ok v ->
                            grow_stack stack sp v;
                            Ok ())))
            | Jump off ->
                frame.ip <- frame.ip + off;
                Ok ()
            | Jump_if_false off -> (
                match pop stack sp loc with
                | Error _ as e -> e
                | Ok (VBool false) ->
                    frame.ip <- frame.ip + off;
                    Ok ()
                | Ok (VBool true) -> Ok ()
                | Ok _ -> Error (Error.make Error.Bad_primitive loc))
            | Make_closure { entry; frees; locals } -> (
                if frees < 0 then Error (internal loc "negative frees")
                else
                  let arr = Array.make frees VUnit in
                  let rec fill i =
                    if i < 0 then Ok ()
                    else
                      match pop stack sp loc with
                      | Error _ as e -> e
                      | Ok v ->
                          arr.(i) <- v;
                          fill (i - 1)
                  in
                  match fill (frees - 1) with
                  | Error _ as e -> e
                  | Ok () ->
                      grow_stack stack sp
                        (VClosure { entry; frees = arr; locals_needed = locals });
                      Ok ())
            | Set_free i -> (
                match pop stack sp loc with
                | Error _ as e -> e
                | Ok v -> (
                    match pop stack sp loc with
                    | Error _ as e -> e
                    | Ok (VClosure ({ frees; _ } as c)) ->
                        if i < 0 || i >= Array.length frees then
                          Error (internal loc "Set_free index")
                        else (
                          frees.(i) <- v;
                          grow_stack stack sp (VClosure c);
                          Ok ())
                    | Ok _ -> Error (internal loc "Set_free on non-closure")))
            | Call | Tail_call -> (
                match pop stack sp loc with
                | Error _ as e -> e
                | Ok arg -> (
                    match pop stack sp loc with
                    | Error _ as e -> e
                    | Ok (VPrim prim) -> (
                        match apply_prim output prim arg loc with
                        | Error _ as e -> e
                        | Ok v ->
                            grow_stack stack sp v;
                            Ok ())
                    | Ok (VClosure { entry; frees; locals_needed }) ->
                        let nloc = max 1 locals_needed in
                        let locals = Array.make nloc VUnit in
                        locals.(0) <- arg;
                        let clos =
                          Some (VClosure { entry; frees; locals_needed = nloc })
                        in
                        if instr = Tail_call then (
                          let nf = { ip = entry; closure = clos; locals } in
                          (frames :=
                             match !frames with
                             | _ :: rest -> nf :: rest
                             | [] -> [ nf ]);
                          Ok ())
                        else
                          let nf = { ip = entry; closure = clos; locals } in
                          push_frame frames depth max_frames loc nf
                    | Ok _ -> Error (Error.make Error.Applied_non_function loc))
                )
            | Return -> (
                match pop stack sp loc with
                | Error _ as e -> e
                | Ok result -> (
                    match !frames with
                    | [] -> Error (internal loc "Return with no frame")
                    | _ :: rest ->
                        frames := rest;
                        decr depth;
                        grow_stack stack sp result;
                        Ok ()))
            | Halt ->
                frames := [];
                depth := 0;
                Ok ()
            | Make_tuple n -> (
                if n < 0 then Error (internal loc "negative tuple")
                else
                  let rec take i acc =
                    if i <= 0 then Ok acc
                    else
                      match pop stack sp loc with
                      | Error _ as e -> e
                      | Ok v -> take (i - 1) (v :: acc)
                  in
                  (* pops top-first; v::acc yields bottom..top = push order *)
                  match take n [] with
                  | Error _ as e -> e
                  | Ok items ->
                      grow_stack stack sp (VTuple items);
                      Ok ())
            | Get_field i -> (
                match pop stack sp loc with
                | Error _ as e -> e
                | Ok (VTuple items) -> (
                    match field_at loc items i with
                    | Error _ as e -> e
                    | Ok v ->
                        grow_stack stack sp v;
                        Ok ())
                | Ok (VRecord fields) -> (
                    let rec go j = function
                      | [] -> Error (internal loc "Get_field out of range")
                      | (_, v) :: _ when j = i -> Ok v
                      | _ :: rest -> go (j + 1) rest
                    in
                    match go 0 fields with
                    | Error _ as e -> e
                    | Ok v ->
                        grow_stack stack sp v;
                        Ok ())
                | Ok _ -> Error (Error.make Error.Bad_primitive loc))
            | Make_constr { tag; name; arity } -> (
                let rec take i acc =
                  if i <= 0 then Ok acc
                  else
                    match pop stack sp loc with
                    | Error _ as e -> e
                    | Ok v -> take (i - 1) (v :: acc)
                in
                match take arity [] with
                | Error _ as e -> e
                | Ok args ->
                    let arg =
                      match args with
                      | [] -> None
                      | [ v ] -> Some v
                      | vs -> Some (VTuple vs)
                    in
                    grow_stack stack sp (VConstr { name; tag; arg });
                    Ok ())
            | Constr_arg -> (
                match pop stack sp loc with
                | Error _ as e -> e
                | Ok (VConstr { arg = Some v; _ }) ->
                    grow_stack stack sp v;
                    Ok ()
                | Ok (VConstr { arg = None; _ }) ->
                    Error (Error.make Error.Bad_constructor_arity loc)
                | Ok _ -> Error (internal loc "Constr_arg on non-constr"))
            | Is_constr tag -> (
                match pop stack sp loc with
                | Error _ as e -> e
                | Ok (VConstr { tag = t; _ }) ->
                    grow_stack stack sp (VBool (t = tag));
                    Ok ()
                | Ok _ ->
                    grow_stack stack sp (VBool false);
                    Ok ())
            | Switch_constr { cases; default_off } -> (
                match peek stack sp loc with
                | Error _ as e -> e
                | Ok (VConstr { tag; _ }) ->
                    frame.ip <- frame.ip + find_case tag cases default_off;
                    Ok ()
                | Ok _ ->
                    frame.ip <- frame.ip + default_off;
                    Ok ())
            | Switch_int { cases; default_off } -> (
                match peek stack sp loc with
                | Error _ as e -> e
                | Ok (VInt n) ->
                    frame.ip <- frame.ip + find_case n cases default_off;
                    Ok ()
                | Ok _ ->
                    frame.ip <- frame.ip + default_off;
                    Ok ())
            | Switch_bool { true_off; false_off } -> (
                match peek stack sp loc with
                | Error _ as e -> e
                | Ok (VBool true) ->
                    frame.ip <- frame.ip + true_off;
                    Ok ()
                | Ok (VBool false) ->
                    frame.ip <- frame.ip + false_off;
                    Ok ()
                | Ok _ -> Error (Error.make Error.Bad_primitive loc))
            | Match_fail -> Error (Error.make Error.Match_failure loc)
            | Make_record fields -> (
                let n = Array.length fields in
                let rec take i acc =
                  if i <= 0 then Ok acc
                  else
                    match pop stack sp loc with
                    | Error _ as e -> e
                    | Ok v -> take (i - 1) (v :: acc)
                in
                match take n [] with
                | Error _ as e -> e
                | Ok values ->
                    let pairs = List.mapi (fun i v -> (fields.(i), v)) values in
                    grow_stack stack sp (VRecord pairs);
                    Ok ())
            | Ref -> (
                match pop stack sp loc with
                | Error _ as e -> e
                | Ok v ->
                    grow_stack stack sp (VRef (ref v));
                    Ok ())
            | Deref -> (
                match pop stack sp loc with
                | Error _ as e -> e
                | Ok (VRef cell) ->
                    grow_stack stack sp !cell;
                    Ok ()
                | Ok _ -> Error (Error.make Error.Bad_primitive loc))
            | Assign -> (
                match pop stack sp loc with
                | Error _ as e -> e
                | Ok v -> (
                    match pop stack sp loc with
                    | Error _ as e -> e
                    | Ok (VRef cell) ->
                        cell := v;
                        grow_stack stack sp VUnit;
                        Ok ()
                    | Ok _ -> Error (Error.make Error.Bad_primitive loc)))
            | String_len -> (
                match pop stack sp loc with
                | Error _ as e -> e
                | Ok (VString s) ->
                    grow_stack stack sp (VInt (String.length s));
                    Ok ()
                | Ok _ -> Error (Error.make Error.Bad_primitive loc))
            | String_get -> (
                match pop stack sp loc with
                | Error _ as e -> e
                | Ok (VInt i) -> (
                    match pop stack sp loc with
                    | Error _ as e -> e
                    | Ok (VString s) ->
                        if i < 0 || i >= String.length s then
                          Error (Error.make Error.Index_out_of_bounds loc)
                        else (
                          grow_stack stack sp (VChar s.[i]);
                          Ok ())
                    | Ok _ -> Error (Error.make Error.Bad_primitive loc))
                | Ok _ -> Error (Error.make Error.Bad_primitive loc))
            | Char_code -> (
                match pop stack sp loc with
                | Error _ as e -> e
                | Ok (VChar c) ->
                    grow_stack stack sp (VInt (Char.code c));
                    Ok ()
                | Ok _ -> Error (Error.make Error.Bad_primitive loc))
            | Char_chr -> (
                match pop stack sp loc with
                | Error _ as e -> e
                | Ok (VInt i) ->
                    if i < 0 || i > 255 then
                      Error (Error.make Error.Index_out_of_bounds loc)
                    else (
                      grow_stack stack sp (VChar (Char.chr i));
                      Ok ())
                | Ok _ -> Error (Error.make Error.Bad_primitive loc))
          in
          match step with Error _ as e -> e | Ok () -> (loop [@tailcall]) ())
  in
  try loop () with
  | Stack_overflow -> Error (Error.make Error.Stack_overflow (loc_at 0))
  | exn ->
      Error
        (Error.make
           (Error.Unexpected_failure (Printexc.to_string exn))
           (loc_at 0))
