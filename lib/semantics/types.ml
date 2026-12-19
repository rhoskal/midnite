type need = Eq | Comparable
type row = { id : Requirements.variable; level : int }

type invocation =
  | Uses of Requirements.group list * Common.Location.t option
  | Row of row

let pure = Uses ([], None)
let uses = function [] -> "" | names -> " uses " ^ String.concat ", " names

type binder = { spelling : string; declared_by : string option }

type t =
  | Int
  | Float
  | String
  | Char
  | Named of string * t list
  | Function of t list * invocation * t
  | Variable of variable ref

and variable =
  | Unsolved of int * need option
  | Solved of int * t
  | Separate of t
  | Rigid of binder * int * need option
  | Quantified of binder option * need option

let bool = Named ("Bool", [])
let list element = Named ("List", [ element ])
let fresh ~level = Variable (ref (Unsolved (level, None)))

(* Moving an ordinary unknown out to the level of a capture does not move
   this occurrence's future arrows. A local parameter joined with a capture
   still gets its own invocation requirements at every use. *)
let move ~level own need = Solved (own, Variable (ref (Unsolved (level, need))))

let rigid ~level ~owner spelling =
  let name = { spelling; declared_by = Some owner } in
  Variable (ref (Rigid (name, level, None)))

let quantified spelling =
  let name = { spelling; declared_by = None } in
  Variable (ref (Quantified (Some name, None)))

let covers held need =
  match (held, need) with
  | Some Comparable, _ | Some Eq, Eq -> true
  | Some Eq, Comparable | None, _ -> false

let rec resolve ty =
  match ty with
  | Variable { contents = Solved (_, ty) | Separate ty } -> resolve ty
  | _ -> ty

let distinct ~level ty = Variable (ref (Solved (level, ty)))

(* Unifying x and y in [if flag then x else y] says nothing about which
   calls need x, y or both. In particular x and y need not be functions
   yet. Keep their ordinary link until an arrow (or a type containing one)
   is needed. Its parts still link to the same ordinary variables. *)
let expose ~fresh ty =
  match ty with
  | Variable { contents = Separate part } -> part
  | Variable ({ contents = Solved (level, _) } as variable) -> (
      let separate part =
        variable := Separate part;
        part
      in
      let child = distinct ~level in
      match resolve ty with
      | Function (params, _, result) ->
          separate
            (Function (List.map child params, fresh ~level, child result))
      | Named (name, arguments) ->
          separate (Named (name, List.map child arguments))
      | Variable _ -> ty
      | (Int | Float | String | Char) as part -> part)
  | _ -> ty

let rec rename name ty =
  match resolve ty with
  | (Int | Float | String | Char | Variable _) as same -> same
  | Named (type_name, arguments) ->
      Named (name type_name, List.map (rename name) arguments)
  | Function (params, invocation, result) ->
      let invocation =
        match invocation with
        | Uses (groups, at) ->
            Uses (List.map (Requirements.rename name) groups, at)
        | Row _ -> invocation
      in
      Function (List.map (rename name) params, invocation, rename name result)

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
      | Function (params, _, result) ->
          List.iter absorb params;
          absorb result
      | Variable other when other == variable ->
          raise (Failed (Infinite (Variable variable, ty)))
      | Variable other -> (
          match !other with
          | Unsolved (other_level, held) ->
              if other_level > level then
                set other (move ~level other_level held)
          | Rigid (_, rigid_level, _) ->
              if rigid_level > level then raise (Failed Mismatch)
          | Solved _ | Separate _ | Quantified _ ->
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
      | Int | Float | Char | String -> ()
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
          | Solved _ | Separate _ | Quantified _ ->
              invalid_arg "Types.unify: a type that was not instantiated")
    in
    absorb ty;
    Option.iter (fun need -> require need ty) need;
    set variable (Solved (level, ty))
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
    | Function (params, _, result), Function (other_params, _, other_result)
      when List.compare_lengths params other_params = 0 ->
        List.iter2 same params other_params;
        same result other_result
    | _ -> raise (Failed Mismatch)
  in
  try Ok (same expected actual)
  with Failed failure ->
    List.iter (fun (variable, state) -> variable := state) !trail;
    Error failure

let rec visit_variables f ty =
  match resolve ty with
  | Int | Float | String | Char -> ()
  | Named (_, arguments) -> List.iter (visit_variables f) arguments
  | Function (params, _, result) ->
      List.iter (visit_variables f) params;
      visit_variables f result
  | Variable variable -> f variable

let generalize ~level =
  visit_variables (fun variable ->
      match !variable with
      | Unsolved (own, need) when own > level ->
          variable := Quantified (None, need)
      | Rigid (name, own, need) when own > level ->
          variable := Quantified (Some name, need)
      | _ -> ())

let hold ~level =
  visit_variables (fun variable ->
      match !variable with
      | Unsolved (own, need) when own > level ->
          variable := move ~level own need
      | _ -> ())

let instance ~level =
  (* The fresh variable that stands in for each quantified one, most recent
     first, and the need that it takes over. *)
  let replacements = ref [] in
  fun ~invocation ty ->
    let rec copy ty =
      match ty with
      | Int | Float | String | Char -> ty
      | Named (name, arguments) -> Named (name, List.map copy arguments)
      | Function (params, call, result) ->
          (* The parameters first, so that the needs come out in the order the
           type is read. *)
          let params = List.map copy params in
          Function (params, invocation call, copy result)
      | Variable _ -> (
          match resolve ty with
          | Variable ({ contents = Quantified (_, need) } as variable) -> (
              match List.assq_opt variable !replacements with
              | Some (replacement, _) -> replacement
              | None ->
                  let replacement = Variable (ref (Unsolved (level, need))) in
                  replacements :=
                    (variable, (replacement, need)) :: !replacements;
                  replacement)
          | _ -> ty)
    in
    let copied = copy ty in
    let needing =
      List.filter_map
        (fun (_, (replacement, need)) ->
          Option.map (fun need -> (replacement, need)) need)
        (List.rev !replacements)
    in
    (copied, needing)

let instantiate ~level ty = instance ~level ~invocation:Fun.id ty

(* The variables of [ty] that are not solved, added to [found], which holds the
   most recently found first. *)
let rec variables found ty =
  match resolve ty with
  | Int | Float | String | Char -> found
  | Named (_, arguments) -> List.fold_left variables found arguments
  | Function (params, _, result) ->
      variables (List.fold_left variables found params) result
  | Variable variable ->
      if List.memq variable found then found else variable :: found

let unsolved ty =
  variables [] ty |> List.rev
  |> List.filter_map (fun variable ->
      match !variable with
      | Unsolved _ -> Some (Variable variable)
      | Solved _ | Separate _ | Rigid _ | Quantified _ -> None)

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
      | Solved _ | Separate _ ->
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

let printer ?owner ?(avoid = fun _ -> false) types =
  let written variable =
    match !variable with
    | Rigid (name, _, _) | Quantified (Some name, _) -> (
        (* Mutually recursive functions can each have an [a]. A name written
           on the other function is inferred here. Give it a fresh spelling
           rather than changing what [a] means in the body. *)
        match (owner, name.declared_by) with
        | Some here, Some there when here <> there -> None
        | _ -> Some name.spelling)
    | Unsolved _ | Solved _ | Separate _ | Quantified (None, _) -> None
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
          if taken name || avoid name then first_free candidate (index + 1)
          else name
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
        (* Applied between angle brackets: [Option<Int>]. *)
        Printf.sprintf "%s<%s>" name
          (String.concat ", " (List.map print arguments))
    | Function (params, invocation, result) ->
        (* The result is a whole type, so a function that returns a function
           needs no parentheses: [(Int) -> (Int) -> Int]. *)
        Printf.sprintf "(%s)%s -> %s"
          (String.concat ", " (List.map print params))
          (match invocation with
          | Uses (names, _) -> uses (List.map Requirements.name names)
          | Row _ -> "")
          (print result)
    | Variable variable -> name_of variable
  in
  print
