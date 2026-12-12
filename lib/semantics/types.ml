type t =
  | Int
  | Float
  | Named of string * t list
  | Function of t list * t
  | Variable of variable ref

and variable =
  | Unsolved of int
  | Solved of t
  | Rigid of string * int
  | Quantified of string option

let bool = Named ("Bool", [])
let fresh ~level = Variable (ref (Unsolved level))
let rigid ~level name = Variable (ref (Rigid (name, level)))
let quantified name = Variable (ref (Quantified (Some name)))

let rec resolve ty =
  match ty with Variable { contents = Solved ty } -> resolve ty | _ -> ty

type failure = Mismatch | Infinite of t * t

exception Failed of failure

let unify expected actual =
  (* Every change made so far, most recent first, with what it replaced. *)
  let trail = ref [] in
  let set variable state =
    trail := (variable, !variable) :: !trail;
    variable := state
  in
  (* Solve [variable], which lives at [level], as [ty]. Everything in [ty] is
     now reachable from wherever [variable] is, so its unsolved variables move
     up to [level]. A rigid variable from deeper down cannot follow them: it
     means something only inside its own [fun]. *)
  let solve variable level ty =
    let rec absorb part =
      match resolve part with
      | Int | Float -> ()
      | Named (_, arguments) -> List.iter absorb arguments
      | Function (params, result) ->
          List.iter absorb params;
          absorb result
      | Variable other when other == variable ->
          raise (Failed (Infinite (Variable variable, ty)))
      | Variable other -> (
          match !other with
          | Unsolved other_level ->
              if other_level > level then set other (Unsolved level)
          | Rigid (_, rigid_level) ->
              if rigid_level > level then raise (Failed Mismatch)
          | Solved _ | Quantified _ ->
              invalid_arg "Types.unify: a type that was not instantiated")
    in
    absorb ty;
    set variable (Solved ty)
  in
  let rec same expected actual =
    match (resolve expected, resolve actual) with
    | Variable one, Variable other when one == other -> ()
    | Variable ({ contents = Unsolved level } as variable), ty
    | ty, Variable ({ contents = Unsolved level } as variable) ->
        solve variable level ty
    | Int, Int | Float, Float -> ()
    | Named (name, arguments), Named (other_name, other_arguments)
      when name = other_name
           && List.compare_lengths arguments other_arguments = 0 ->
        List.iter2 same arguments other_arguments
    | Function (params, result), Function (other_params, other_result)
      when List.compare_lengths params other_params = 0 ->
        List.iter2 same params other_params;
        same result other_result
    | _ -> raise (Failed Mismatch)
  in
  try Ok (same expected actual)
  with Failed failure ->
    List.iter (fun (variable, state) -> variable := state) !trail;
    Error failure

let generalize ~level ty =
  let rec visit ty =
    match resolve ty with
    | Int | Float -> ()
    | Named (_, arguments) -> List.iter visit arguments
    | Function (params, result) ->
        List.iter visit params;
        visit result
    | Variable variable -> (
        match !variable with
        | Unsolved own when own > level -> variable := Quantified None
        | Rigid (name, own) when own > level ->
            variable := Quantified (Some name)
        | Unsolved _ | Rigid _ | Quantified _ | Solved _ -> ())
  in
  visit ty

let instantiate ~level ty =
  (* The fresh variable that stands in for each quantified one. *)
  let replacements = ref [] in
  let rec copy ty =
    match resolve ty with
    | (Int | Float) as ty -> ty
    | Named (name, arguments) -> Named (name, List.map copy arguments)
    | Function (params, result) -> Function (List.map copy params, copy result)
    | Variable ({ contents = Quantified _ } as variable) -> (
        match List.assq_opt variable !replacements with
        | Some replacement -> replacement
        | None ->
            let replacement = fresh ~level in
            replacements := (variable, replacement) :: !replacements;
            replacement)
    | Variable _ as ty -> ty
  in
  copy ty

(* The variables of [ty] that are not solved, added to [found], which holds the
   most recently found first. *)
let rec variables found ty =
  match resolve ty with
  | Int | Float -> found
  | Named (_, arguments) -> List.fold_left variables found arguments
  | Function (params, result) ->
      variables (List.fold_left variables found params) result
  | Variable variable ->
      if List.memq variable found then found else variable :: found

let unsolved ty =
  variables [] ty |> List.rev
  |> List.filter_map (fun variable ->
      match !variable with
      | Unsolved _ -> Some (Variable variable)
      | Solved _ | Rigid _ | Quantified _ -> None)

(* [a] to [z], then [a1] to [z1], and so on. *)
let letter index =
  let name = String.make 1 (Char.chr (Char.code 'a' + (index mod 26))) in
  if index < 26 then name else name ^ string_of_int (index / 26)

let printer types =
  let written variable =
    match !variable with
    | Rigid (name, _) | Quantified (Some name) -> Some name
    | Unsolved _ | Solved _ | Quantified None -> None
  in
  let all = List.rev (List.fold_left variables [] types) in
  let names = ref [] in
  let taken name = List.exists (fun (_, other) -> other = name) !names in
  let name_of variable =
    match List.assq_opt variable !names with
    | Some name -> name
    | None ->
        let rec first_free candidate index =
          let name = candidate index in
          if taken name then first_free candidate (index + 1) else name
        in
        let name =
          match written variable with
          | Some name when not (taken name) -> name
          | Some name ->
              (* Two variables with one name can only meet among functions that
                 call each other; a number keeps them apart. *)
              first_free (fun index -> name ^ string_of_int index) 2
          | None -> first_free letter 0
        in
        names := (variable, name) :: !names;
        name
  in
  (* Names that were written come first, so that no letter is handed out
     before a signature that uses it has been seen. *)
  let named, unnamed = List.partition (fun v -> written v <> None) all in
  List.iter (fun variable -> ignore (name_of variable)) (named @ unnamed);
  let rec print ty =
    match resolve ty with
    | Int -> "Int"
    | Float -> "Float"
    | Named (name, []) -> name
    | Named (name, arguments) ->
        (* Applied the way a call is written: [Option(Int)]. *)
        Printf.sprintf "%s(%s)" name
          (String.concat ", " (List.map print arguments))
    | Function (params, result) ->
        (* The result is a whole type, so a function that returns a function
           needs no parentheses: [(Int) -> (Int) -> Int]. *)
        Printf.sprintf "(%s) -> %s"
          (String.concat ", " (List.map print params))
          (print result)
    | Variable variable -> name_of variable
  in
  print
