type need = Eq | Comparable

type t =
  | Int
  | Float
  | String
  | Char
  | Named of string * t list
  | Function of t list * t
  | Variable of variable ref

and variable =
  | Unsolved of int * need option
  | Solved of t
  | Rigid of string * int * need option
  | Quantified of string option * need option

let bool = Named ("Bool", [])
let list element = Named ("List", [ element ])
let fresh ~level = Variable (ref (Unsolved (level, None)))
let rigid ~level name = Variable (ref (Rigid (name, level, None)))
let quantified name = Variable (ref (Quantified (Some name, None)))

let covers held need =
  match (held, need) with
  | Some Comparable, _ | Some Eq, Eq -> true
  | Some Eq, Comparable | None, _ -> false

let rec resolve ty =
  match ty with Variable { contents = Solved ty } -> resolve ty | _ -> ty

let rec rename name ty =
  match resolve ty with
  | (Int | Float | String | Char | Variable _) as same -> same
  | Named (type_name, arguments) ->
      Named (name type_name, List.map (rename name) arguments)
  | Function (params, result) ->
      Function (List.map (rename name) params, rename name result)

type failure =
  | Mismatch
  | Infinite of t * t
  | Unmet of { need : need; needed_by : t; lacking : t }

exception Failed of failure

let unify ~has_equality expected actual =
  (* Every change made so far, most recent first, with what it replaced. *)
  let trail = ref [] in
  let set variable state =
    trail := (variable, !variable) :: !trail;
    variable := state
  in
  (* Solve [variable], which lives at [level] and has [need], as [ty].
     Everything in [ty] is now reachable from wherever [variable] is, so its
     unsolved variables move up to [level]. A rigid variable from deeper down
     cannot follow them: it means something only inside its own [fun]. And
     [ty] has to meet the need, which is passed on to what is still unknown
     in it. *)
  let solve variable level need ty =
    let rec absorb part =
      match resolve part with
      | Int | Float | String | Char -> ()
      | Named (_, arguments) -> List.iter absorb arguments
      | Function (params, result) ->
          List.iter absorb params;
          absorb result
      | Variable other when other == variable ->
          raise (Failed (Infinite (Variable variable, ty)))
      | Variable other -> (
          match !other with
          | Unsolved (other_level, held) ->
              if other_level > level then set other (Unsolved (level, held))
          | Rigid (_, rigid_level, _) ->
              if rigid_level > level then raise (Failed Mismatch)
          | Solved _ | Quantified _ ->
              invalid_arg "Types.unify: a type that was not instantiated")
    in
    let rec require need part =
      let part = resolve part in
      let unmet () =
        raise
          (Failed
             (Unmet { need; needed_by = Variable variable; lacking = part }))
      in
      match part with
      | Int | Float | Char -> ()
      | String -> if need = Comparable then unmet ()
      | Function _ -> unmet ()
      | Named (name, arguments) ->
          (* A declared type has no order, and neither has a list. It has
             equality when it holds no function, and then what it is applied
             to has to have it too. *)
          if need = Comparable || not (has_equality name) then unmet ();
          List.iter (require need) arguments
      | Variable other -> (
          match !other with
          | Unsolved (other_level, held) ->
              if not (covers held need) then
                set other (Unsolved (other_level, Some need))
          | Rigid (_, _, stated) -> if not (covers stated need) then unmet ()
          | Solved _ | Quantified _ ->
              invalid_arg "Types.unify: a type that was not instantiated")
    in
    absorb ty;
    Option.iter (fun need -> require need ty) need;
    set variable (Solved ty)
  in
  let rec same expected actual =
    match (resolve expected, resolve actual) with
    | Variable one, Variable other when one == other -> ()
    | Variable ({ contents = Unsolved (level, need) } as variable), ty
    | ty, Variable ({ contents = Unsolved (level, need) } as variable) ->
        solve variable level need ty
    | Int, Int | Float, Float | String, String | Char, Char -> ()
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
    | Int | Float | String | Char -> ()
    | Named (_, arguments) -> List.iter visit arguments
    | Function (params, result) ->
        List.iter visit params;
        visit result
    | Variable variable -> (
        match !variable with
        | Unsolved (own, need) when own > level ->
            variable := Quantified (None, need)
        | Rigid (name, own, need) when own > level ->
            variable := Quantified (Some name, need)
        | Unsolved _ | Rigid _ | Quantified _ | Solved _ -> ())
  in
  visit ty

let hold ~level ty =
  let rec visit ty =
    match resolve ty with
    | Int | Float | String | Char -> ()
    | Named (_, arguments) -> List.iter visit arguments
    | Function (params, result) ->
        List.iter visit params;
        visit result
    | Variable variable -> (
        match !variable with
        | Unsolved (own, need) when own > level ->
            variable := Unsolved (level, need)
        | Unsolved _ | Rigid _ | Quantified _ | Solved _ -> ())
  in
  visit ty

let instantiate ~level ty =
  (* The fresh variable that stands in for each quantified one, most recent
     first, and the need that it takes over. *)
  let replacements = ref [] in
  let rec copy ty =
    match resolve ty with
    | (Int | Float | String | Char) as ty -> ty
    | Named (name, arguments) -> Named (name, List.map copy arguments)
    | Function (params, result) ->
        (* The parameters first, so that the needs come out in the order the
           type is read. *)
        let params = List.map copy params in
        Function (params, copy result)
    | Variable ({ contents = Quantified (_, need) } as variable) -> (
        match List.assq_opt variable !replacements with
        | Some (replacement, _) -> replacement
        | None ->
            let replacement = Variable (ref (Unsolved (level, need))) in
            replacements := (variable, (replacement, need)) :: !replacements;
            replacement)
    | Variable _ as ty -> ty
  in
  let copied = copy ty in
  let needing =
    List.filter_map
      (fun (_, (replacement, need)) ->
        Option.map (fun need -> (replacement, need)) need)
      (List.rev !replacements)
  in
  (copied, needing)

(* The variables of [ty] that are not solved, added to [found], which holds the
   most recently found first. *)
let rec variables found ty =
  match resolve ty with
  | Int | Float | String | Char -> found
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

let needs ty =
  variables [] ty |> List.rev
  |> List.filter_map (fun variable ->
      match !variable with
      | Unsolved (_, Some need)
      | Rigid (_, _, Some need)
      | Quantified (_, Some need) ->
          Some (Variable variable, need)
      | Unsolved (_, None)
      | Rigid (_, _, None)
      | Quantified (_, None)
      | Solved _ ->
          None)

let add_need ty need =
  match resolve ty with
  | Variable ({ contents = Unsolved (level, held) } as variable) ->
      if not (covers held need) then variable := Unsolved (level, Some need)
  | Variable ({ contents = Rigid (name, level, held) } as variable) ->
      if not (covers held need) then variable := Rigid (name, level, Some need)
  | _ -> invalid_arg "Types.add_need: neither an unsolved nor a rigid variable"

(* [a] to [z], then [a1] to [z1], and so on. *)
let letter index =
  let name = String.make 1 (Char.chr (Char.code 'a' + (index mod 26))) in
  if index < 26 then name else name ^ string_of_int (index / 26)

let printer types =
  let written variable =
    match !variable with
    | Rigid (name, _, _) | Quantified (Some name, _) -> Some name
    | Unsolved _ | Solved _ | Quantified (None, _) -> None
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
    | String -> "String"
    | Char -> "Char"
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
