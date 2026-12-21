open Common
open Types

type instance = {
  head : string;
  need : need;
  parameters : need list list;
  provider : string;
  from_module : string option;
}

let rename name instance =
  {
    instance with
    head = name instance.head;
    need = rename_need name instance.need;
    parameters = List.map (List.map (rename_need name)) instance.parameters;
  }

(* Automatic implementations can put an entry here for every declared type.
   Looking up the next link of a chain of types must not scan the chain. *)
module By_head = Map.Make (String)

type instances = { inspectable : need; by_head : instance list By_head.t }

let empty ~inspectable = { inspectable; by_head = By_head.empty }
let inspectable instances = instances.inspectable

let add instances instance =
  let prepend previous = Some (instance :: Option.value ~default:[] previous) in
  {
    instances with
    by_head = By_head.update instance.head prepend instances.by_head;
  }

let find instances need head =
  Option.bind
    (By_head.find_opt head instances.by_head)
    (List.find_opt (fun i -> i.need = need))

let head = function
  | Int -> ("Int", [])
  | Float -> ("Float", [])
  | Char -> ("Char", [])
  | String -> ("String", [])
  | Named (name, args) -> (name, args)
  | Function _ | Variable _ -> invalid_arg "Evidence: not a type constructor"

let children instance args =
  List.map2
    (fun arg needs -> List.map (fun need -> (arg, need)) needs)
    args instance.parameters
  |> List.concat

type literal = Integer | Real | Text | Character | Boolean | Closure

(* Both inference and evidence selection use this classification. In particular
   an arrow needs no printer for its arguments or result. *)
let builtin_inspection instances need ty =
  if need <> instances.inspectable then None
  else
    match ty with
    | Int -> Some (`Literal Integer)
    | Float -> Some (`Literal Real)
    | String -> Some (`Literal Text)
    | Char -> Some (`Literal Character)
    | Named ("Bool", []) -> Some (`Literal Boolean)
    | Function _ -> Some (`Literal Closure)
    | Named ("List", [ part ]) -> Some (`Elements part)
    | Named _ | Variable _ -> None

let requirements ~has_equality instances need ty =
  match builtin_inspection instances need ty with
  | Some (`Literal _) -> Some []
  | Some (`Elements part) -> Some [ (part, need) ]
  | None -> (
      match (need, ty) with
      | (Comparable | Eq), (Int | Float | Char | String) -> Some []
      | Eq, Named (name, args) when has_equality name ->
          Some (List.map (fun arg -> (arg, Eq)) args)
      | Eq, _ | _, Function _ -> None
      | _ ->
          let name, args = head ty in
          Option.map
            (fun instance -> children instance args)
            (find instances need name))

type argument =
  | Primitive
  | Inspect of literal
  | Elements of argument
  | Bound of int
  | Let of (int * argument) list * argument
  | Provided of {
      from_module : string option;
      provider : string;
      arguments : argument list;
    }

type t = {
  parameters : (Location.t * int list) list;
  arguments : (Location.t * argument list) list;
}

type request =
  | Use of (Types.t * need) list
  | Recursive of Location.t
  | Ordering of Types.t

type site = {
  at : Location.t;
  enclosing : Location.t list;
  owner : string;
  request : request;
}

type pending = {
  bindings : (Location.t, ((Types.t * need) * int) list) Hashtbl.t;
  mutable next : int;
  mutable sites : site list;
}

let create () = { bindings = Hashtbl.create 16; next = 0; sites = [] }
let runtime (_, need) = need <> Eq

let fresh pending =
  pending.next <- pending.next + 1;
  pending.next

let bind pending at needs =
  let allocate pair = (pair, fresh pending) in
  match List.map allocate (List.filter runtime needs) with
  | [] -> ()
  | bindings -> Hashtbl.add pending.bindings at bindings

let ask pending ~enclosing ~inside at request =
  match request with
  | Use needs when not (List.exists runtime needs) -> ()
  | _ ->
      let owner = List.hd (List.rev inside) in
      pending.sites <- { at; enclosing; owner; request } :: pending.sites

let resolve pending instances ~mention =
  let bindings at =
    Option.value ~default:[] (Hashtbl.find_opt pending.bindings at)
  in
  let parameters =
    Hashtbl.fold
      (fun at bound all -> (at, List.map snd bound) :: all)
      pending.bindings []
  in
  let supply { at; enclosing; owner; request } =
    let provide child (ty, need) =
      match ty with
      | Variable v -> (
          let bound = function
            | (Variable other, required), id when v == other && need = required
              ->
                Some id
            | _ -> None
          in
          match
            List.find_map
              (fun scope -> List.find_map bound (bindings scope))
              enclosing
          with
          | Some id -> Bound id
          | None ->
              (* In an inferred recursive group a variable may occur in a
                 sibling's signature but not in the signature of this caller. *)
              Diagnostics.fail at
                ~hint:
                  "annotate a parameter or the result so that the caller can \
                   supply the implementation"
                (Printf.sprintf
                   "nothing in `%s` says which implementation to use" owner))
      | (Int | Float | Char | String) when need = Comparable -> Primitive
      | known -> (
          match builtin_inspection instances need known with
          | Some (`Literal literal) -> Inspect literal
          | Some (`Elements part) -> Elements (child (part, need))
          | None ->
              let name, args = head known in
              let instance = Option.get (find instances need name) in
              let arguments =
                children instance args |> List.filter runtime |> List.map child
              in
              let { from_module; provider; _ } = instance in
              if from_module = None then mention owner provider;
              Provided { from_module; provider; arguments })
    in
    (* Share compound prerequisites in the generated program too, not just
       during type checking. A reference to a parameter or an implementation
       with no arguments is already a name. *)
    let argument (ty, need) =
      let locals = ref [] in
      let child =
        Types.memoize_needs (fun visit key ->
            match provide visit key with
            | (Provided { arguments = _ :: _; _ } | Elements _) as value ->
                let id = fresh pending in
                locals := (id, value) :: !locals;
                Bound id
            | value -> value)
      in
      let result = provide child (Types.resolve ty, need) in
      match !locals with [] -> result | locals -> Let (List.rev locals, result)
    in
    let needs =
      match request with
      | Use needs -> List.filter runtime needs
      | Recursive definition -> List.map fst (bindings definition)
      | Ordering ty -> (
          match Types.resolve ty with
          | Int | Float | Char | String -> []
          | _ -> [ (ty, Comparable) ])
    in
    match needs with [] -> None | _ -> Some (at, List.map argument needs)
  in
  { parameters; arguments = List.filter_map supply (List.rev pending.sites) }
