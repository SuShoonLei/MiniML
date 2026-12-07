type raw_ctor = {
  type_name : string;
  params : string list;
  name : string;
  args : Syntax.type_expr list;
}

type head = Hint of int | Hbool of bool | Hunit | Htuple | Hctor of string
type pat = Wild | Con of head * pat list

type space = Int | Bool | Unit | Tuple of space list | Data of data | Any
and data = { id : int; mutable ctors : ctor list }
and ctor = { name : string; arg : space option }

let rec show_pat pat =
  match pat with
  | Wild -> "_"
  | Con (Hint n, _) -> string_of_int n
  | Con (Hbool true, _) -> "true"
  | Con (Hbool false, _) -> "false"
  | Con (Hunit, _) -> "()"
  | Con (Htuple, pats) ->
      "(" ^ String.concat ", " (List.map show_pat pats) ^ ")"
  | Con (Hctor name, []) -> name
  | Con (Hctor name, [ Con (Htuple, pats) ]) ->
      name ^ " (" ^ String.concat ", " (List.map show_pat pats) ^ ")"
  | Con (Hctor name, pats) ->
      name ^ " (" ^ String.concat ", " (List.map show_pat pats) ^ ")"

let is_wild = function Wild -> true | Con _ -> false
let rec wilds n = if n <= 0 then [] else Wild :: wilds (n - 1)

let rec take n xs =
  if n <= 0 then Some ([], xs)
  else
    match xs with
    | [] -> None
    | x :: rest -> (
        match take (n - 1) rest with
        | None -> None
        | Some (taken, rest) -> Some (x :: taken, rest))

let rec filter_map f xs =
  match xs with
  | [] -> []
  | x :: rest -> (
      match f x with
      | None -> filter_map f rest
      | Some y -> y :: filter_map f rest)

let same_head a b =
  match (a, b) with
  | Hint x, Hint y -> x = y
  | Hbool x, Hbool y -> x = y
  | Hunit, Hunit | Htuple, Htuple -> true
  | Hctor x, Hctor y -> x = y
  | Hint _, _ | Hbool _, _ | Hunit, _ | Htuple, _ | Hctor _, _ -> false

(** Fit [args] to [arity], padding with wildcards. *)
let fit arity args =
  let rec take n args =
    if n <= 0 then []
    else
      match args with [] -> wilds n | arg :: rest -> arg :: take (n - 1) rest
  in
  take arity args

(** Rows whose first pattern is [head], with that pattern replaced by its
    arguments. A wildcard splits into [arity] wildcards. *)
let specialize head arity matrix =
  filter_map
    (fun row ->
      match row with
      | [] -> None
      | Wild :: rest -> Some (wilds arity @ rest)
      | Con (found, args) :: rest ->
          if same_head found head then Some (fit arity args @ rest) else None)
    matrix

(** Rows that start with a wildcard, without that wildcard. *)
let default_matrix matrix =
  filter_map
    (fun row ->
      match row with
      | [] -> None
      | Wild :: rest -> Some rest
      | Con _ :: _ -> None)
    matrix

let rec column_heads matrix =
  match matrix with
  | [] -> []
  | (Con (head, _) :: _) :: rows -> head :: column_heads rows
  | _ :: rows -> column_heads rows

let rec mem_head head heads =
  match heads with
  | [] -> false
  | found :: rest -> same_head found head || mem_head head rest

type sig_ctor = { head : head; args : space list }

let ctor_args ctor = match ctor.arg with None -> [] | Some space -> [ space ]

let signature space =
  match space with
  | Bool ->
      Some
        [ { head = Hbool true; args = [] }; { head = Hbool false; args = [] } ]
  | Unit -> Some [ { head = Hunit; args = [] } ]
  | Tuple spaces -> Some [ { head = Htuple; args = spaces } ]
  | Data data ->
      let rec sigs ctors =
        match ctors with
        | [] -> []
        | ctor :: rest ->
            { head = Hctor ctor.name; args = ctor_args ctor } :: sigs rest
      in
      Some (sigs data.ctors)
  | Int | Any -> None

let complete sigs heads =
  let rec all_present sigs =
    match sigs with
    | [] -> false
    | [ ctor ] -> mem_head ctor.head heads
    | ctor :: rest -> mem_head ctor.head heads && all_present rest
  in
  all_present sigs

let hole args =
  match args with
  | [ Tuple spaces ] -> [ Con (Htuple, wilds (List.length spaces)) ]
  | spaces -> wilds (List.length spaces)

let rec mem_int n ns =
  match ns with [] -> false | found :: rest -> found = n || mem_int n rest

let rec first_free ns n =
  if n > 10000 then -1 else if mem_int n ns then first_free ns (n + 1) else n

let ints_of heads =
  let rec collect heads =
    match heads with
    | [] -> []
    | Hint n :: rest -> n :: collect rest
    | _ :: rest -> collect rest
  in
  collect heads

(** One constructor of [space] that [heads] does not already cover. *)
let missing space heads =
  match signature space with
  | Some sigs ->
      let rec find sigs =
        match sigs with
        | [] -> Wild
        | ctor :: rest ->
            if mem_head ctor.head heads then find rest
            else Con (ctor.head, hole ctor.args)
      in
      find sigs
  | None -> (
      match space with
      | Int -> Con (Hint (first_free (ints_of heads) 0), [])
      | Bool | Unit | Tuple _ | Data _ | Any -> Wild)

let rec ctor_columns ctors name =
  match ctors with
  | [] -> []
  | ctor :: rest ->
      if ctor.name = name then ctor_args ctor else ctor_columns rest name

let columns_of space head =
  match (space, head) with
  | Tuple spaces, Htuple -> spaces
  | Data data, Hctor name -> ctor_columns data.ctors name
  | Bool, Hbool _ | Int, Hint _ | Unit, Hunit -> []
  | Int, _ | Bool, _ | Unit, _ | Tuple _, _ | Data _, _ | Any, _ -> []

let rec useful matrix spaces q =
  match (q, spaces) with
  | [], [] -> if matrix = [] then Some [] else None
  | q1 :: qs, space :: spaces ->
      if is_wild q1 then useful_wild matrix space spaces qs
      else useful_con matrix space spaces q1 qs
  | [], _ :: _ | _ :: _, [] -> None

and useful_con matrix space spaces q1 qs =
  match q1 with
  | Wild -> None
  | Con (head, args) -> (
      let arg_spaces = columns_of space head in
      let width = List.length arg_spaces in
      let rows = specialize head width matrix in
      match useful rows (arg_spaces @ spaces) (fit width args @ qs) with
      | None -> None
      | Some found -> (
          match take width found with
          | Some (taken, rest) -> Some (Con (head, taken) :: rest)
          | None -> None))

and useful_wild matrix space spaces qs =
  let heads = column_heads matrix in
  match signature space with
  | Some sigs when complete sigs heads -> try_ctors matrix spaces qs sigs
  | Some _ | None -> (
      match useful (default_matrix matrix) spaces qs with
      | None -> None
      | Some rest -> Some (missing space heads :: rest))

and try_ctors matrix spaces qs sigs =
  match sigs with
  | [] -> None
  | ctor :: rest -> (
      let width = List.length ctor.args in
      let rows = specialize ctor.head width matrix in
      match useful rows (ctor.args @ spaces) (wilds width @ qs) with
      | Some found -> (
          match take width found with
          | Some (taken, tail) -> Some (Con (ctor.head, taken) :: tail)
          | None -> try_ctors matrix spaces qs rest)
      | None -> try_ctors matrix spaces qs rest)

let rec pattern_of (pat : Syntax.pattern) =
  match pat.value with
  | PWildcard | PVar _ -> Wild
  | PInt n -> Con (Hint n, [])
  | PBool b -> Con (Hbool b, [])
  | PTuple pats -> Con (Htuple, List.map pattern_of pats)
  | PConstr (name, None) -> Con (Hctor name.value, [])
  | PConstr (name, Some arg) -> Con (Hctor name.value, [ pattern_of arg ])

let rec zip params spaces =
  match (params, spaces) with
  | param :: params, space :: spaces -> (param, space) :: zip params spaces
  | [], _ | _, [] -> []

let rec lookup subst name =
  match subst with
  | [] -> None
  | (found, space) :: rest ->
      if found = name then Some space else lookup rest name

let rec named raw name =
  match raw with
  | [] -> []
  | ctor :: rest ->
      if ctor.type_name = name then ctor :: named rest name else named rest name

let space_of raw ty =
  let cache = Hashtbl.create 16 in
  let next_id = ref 0 in
  let rec go ty =
    match Types.repr ty with
    | Types.Int -> Int
    | Types.Bool -> Bool
    | Types.Unit -> Unit
    | Types.Arrow _ | Types.Var _ -> Any
    | Types.Tuple tys -> Tuple (List.map go tys)
    | Types.Constr (args, name) -> data name (List.map go args)
  and data name arg_spaces =
    let key =
      name ^ "[" ^ String.concat "," (List.map space_key arg_spaces) ^ "]"
    in
    match Hashtbl.find_opt cache key with
    | Some space -> space
    | None ->
        let id = !next_id in
        next_id := id + 1;
        let node = { id; ctors = [] } in
        let space = Data node in
        Hashtbl.add cache key space;
        let subst =
          match named raw name with
          | [] -> []
          | ctor :: _ -> zip ctor.params arg_spaces
        in
        node.ctors <- List.map (make_ctor subst) (named raw name);
        space
  and make_ctor subst ctor =
    let arg =
      match ctor.args with
      | [] -> None
      | [ ty ] -> Some (of_syntax subst ty)
      | tys -> Some (Tuple (List.map (of_syntax subst) tys))
    in
    { name = ctor.name; arg }
  and of_syntax subst ty =
    match ty.Syntax.value with
    | TInt -> Int
    | TBool -> Bool
    | TUnit -> Unit
    | TArrow _ -> Any
    | TVar name -> (
        match lookup subst name with Some space -> space | None -> Any)
    | TTuple tys -> Tuple (List.map (of_syntax subst) tys)
    | TConstr (args, name) -> data name.value (List.map (of_syntax subst) args)
  and space_key space =
    match space with
    | Int -> "i"
    | Bool -> "b"
    | Unit -> "u"
    | Any -> "a"
    | Tuple spaces -> "(" ^ String.concat "*" (List.map space_key spaces) ^ ")"
    | Data node -> "d" ^ string_of_int node.id
  in
  go ty

let witness_text found =
  match found with [ pat ] -> Some (show_pat pat) | _ -> None

let warnings raw ty loc arms =
  let space = space_of raw ty in
  let rec rows arms =
    match arms with
    | [] -> []
    | arm :: rest -> [ pattern_of arm.Syntax.pattern ] :: rows rest
  in
  let matrix = rows arms in
  let missing =
    match useful matrix [ space ] [ Wild ] with
    | None -> []
    | Some found -> (
        match witness_text found with
        | None -> []
        | Some text -> [ { Error.loc; issue = Error.Non_exhaustive text } ])
  in
  let rec redundant seen arms =
    match arms with
    | [] -> []
    | arm :: rest ->
        let pat = pattern_of arm.Syntax.pattern in
        let here =
          match useful seen [ space ] [ pat ] with
          | None ->
              [
                {
                  Error.loc = arm.Syntax.pattern.loc;
                  issue = Error.Redundant_arm;
                };
              ]
          | Some _ -> []
        in
        here @ redundant (seen @ [ [ pat ] ]) rest
  in
  missing @ redundant [] arms
