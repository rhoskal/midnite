open Common
open Types

type instance = {
  head : string;
  declared_at : Location.t;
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

(* A file can contribute a rule per type, even without an [implement]. *)
module Heads = Map.Make (String)

type instances = instance list Heads.t

let empty = Heads.empty

let add instances instance =
  Heads.update instance.head
    (fun old -> Some (instance :: Option.value old ~default:[]))
    instances

let find instances need head =
  Option.bind
    (Heads.find_opt head instances)
    (List.find_opt (fun i -> i.need = need))

let head = function
  | Int -> ("Int", [])
  | Rational -> ("Rational", [])
  | Float -> ("Float", [])
  | Char -> ("Char", [])
  | String -> ("String", [])
  | Bytes -> ("Bytes", [])
  | Named (name, args) -> (name, args)
  | Function _ | Variable _ -> invalid_arg "Evidence: not a type constructor"

let per_parameter instance args f =
  List.map2
    (fun arg needs -> f (List.map (fun need -> (arg, need)) needs))
    args instance.parameters
  |> List.concat

let inputs instance args = per_parameter instance args Fun.id

type primitive =
  | Integer
  | Fraction
  | Real
  | Character
  | Text
  | Boolean
  | Byte_sequence

type representation = Integers | Rationals | Floats

type argument =
  | Representation of representation
  | Primitive
  | Rational_order
  | Equal of primitive
  | Elements of argument
  | Bound of int
  | Let of (int * argument) list * argument
  | Provided of {
      from_module : string option;
      provider : string;
      arguments : argument list;
    }

(* Type checking and evidence selection must follow the same rule. The
   prerequisites here are promises; expand them only at a call boundary. *)
type selection =
  | Builtin of argument
  | List_equality of Types.t
  | Instance of instance * Types.t list

let select instances need ty =
  let equal p = Some (Builtin (Equal p)) in
  match (need, ty) with
  | (Numeric | Exact), Int -> Some (Builtin (Representation Integers))
  | (Numeric | Exact | Fractional), Rational ->
      Some (Builtin (Representation Rationals))
  | (Numeric | Fractional), Float -> Some (Builtin (Representation Floats))
  | (Numeric | Exact | Fractional), _ -> None
  | Comparable, (Int | Float | Char | String) -> Some (Builtin Primitive)
  | Comparable, Rational -> Some (Builtin Rational_order)
  | Eq, Int -> equal Integer
  | Eq, Rational -> equal Fraction
  | Eq, Float -> equal Real
  | Eq, Char -> equal Character
  | Eq, String -> equal Text
  | Eq, Bytes -> equal Byte_sequence
  | Eq, Named ("Bool", []) -> equal Boolean
  | Eq, Named ("List", [ item ]) -> Some (List_equality item)
  | _, Function _ -> None
  | _ ->
      let name, args = head ty in
      Option.map (fun i -> Instance (i, args)) (find instances need name)

let requirements instances need ty =
  match select instances need ty with
  | None -> None
  | Some (Builtin _) -> Some []
  | Some (List_equality _) -> Some [ [ Eq ] ]
  | Some (Instance (i, _)) -> Some i.parameters

(* Promises come in parameter order. Exact and Fractional on one parameter
   need just one representation. Compare the original variables, not their
   solutions: two parameters can both be instantiated at the same type. *)
let runtime needs =
  let represented = ref None in
  let already_supplied ty =
    match (!represented, ty) with
    | Some (Variable previous), Variable current -> previous == current
    | Some previous, _ -> previous == ty
    | None, _ -> false
  in
  List.concat_map
    (fun (ty, promise) ->
      match promise with
      | Numeric | Exact | Fractional ->
          if already_supplied ty then []
          else (
            represented := Some ty;
            [ (ty, Numeric) ])
      | Eq | Comparable | Custom _ ->
          List.map (fun op -> (ty, op)) (Types.operations promise))
    needs

(* A function can be called before we know which constraints it will
   generalize. Recursive uses and captures keep this same scope. *)
type scope = { mutable bindings : ((Types.t * need) * int) list }

let scope () = { bindings = [] }

type use = int
type t = argument list array

let none = 0
let arguments (resolved : t) use = resolved.(use)

type request =
  | Use of (Types.t * need) list
  | Recursive of scope
  | Comparison of Types.t * need

type site = {
  use : use;
  at : Location.t;
  enclosing : scope list;
  owner : string;
  request : request;
}

type pending = {
  mutable count : int;
  mutable next : int;
  mutable sites : site list;
}

let create () = { count = 0; next = 0; sites = [] }

let fresh pending =
  pending.next <- pending.next + 1;
  pending.next

let bind pending scope needs =
  let allocate pair = (pair, fresh pending) in
  scope.bindings <- List.map allocate (runtime needs);
  List.map snd scope.bindings

let ask pending ~enclosing ~inside at request =
  match request with
  | Use [] -> none
  | _ ->
      let owner = List.hd (List.rev inside) in
      let use = pending.count + 1 in
      pending.count <- use;
      pending.sites <- { use; at; enclosing; owner; request } :: pending.sites;
      use

let resolve pending instances ~mention =
  let resolved = Array.make (pending.count + 1) [] in
  let supply { use; at; enclosing; owner; request } =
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
              (fun scope -> List.find_map bound scope.bindings)
              enclosing
          with
          | Some id -> Bound id
          | None ->
              (* In an inferred recursive group a variable may occur in a
                 sibling's signature but not in the signature of this caller. *)
              Diagnostics.fail at
                ~hint:
                  "add a type annotation to the value that needs this \
                   implementation"
                (Printf.sprintf
                   "Midnite can't tell which implementation of `%s` to use in \
                    `%s`"
                   (constraint_name need) owner))
      | known -> (
          match select instances need known with
          | None -> invalid_arg "Evidence: missing rule after checking"
          | Some (Builtin arg) -> arg
          | Some (List_equality item) -> Elements (child (item, Eq))
          | Some (Instance (({ from_module; provider; _ } as rule), args)) ->
              (* Here we have the actual arguments, so keep parameter
                 boundaries even when two arguments are identical. *)
              let arguments =
                List.map child (per_parameter rule args runtime)
              in
              if from_module = None then mention owner provider;
              Provided { from_module; provider; arguments })
    in
    (* Share compound prerequisites in the generated program too, not just
       during type checking. A reference to a parameter or an implementation
       with no arguments is already a name. *)
    let argument (ty, need) =
      let locals = ref [] and shared = Hashtbl.create 4 in
      let child =
        Types.memoize_needs (fun visit key ->
            match provide visit key with
            | (Elements _ | Provided { arguments = _ :: _; _ }) as value -> (
                (* Children already have names, so a key never contains a
                   whole tree. Equal plans share even for distinct types. *)
                match Hashtbl.find_opt shared value with
                | Some id -> Bound id
                | None ->
                    let id = fresh pending in
                    Hashtbl.add shared value id;
                    locals := (id, value) :: !locals;
                    Bound id)
            | value -> value)
      in
      let result = provide child (Types.resolve ty, need) in
      match !locals with [] -> result | locals -> Let (List.rev locals, result)
    in
    resolved.(use) <-
      (match request with
      | Use needs -> List.map argument (runtime needs)
      | Recursive definition ->
          List.map (fun (key, _) -> argument key) definition.bindings
      | Comparison (ty, need) -> (
          (* The operator itself uses one operation, not a generic callee's
             entire promise. Core has direct instructions for known scalars. *)
          match argument (ty, need) with
          | Primitive | Equal (Integer | Real | Character | Text | Boolean) ->
              []
          | arg -> [ arg ]))
  in
  List.iter supply (List.rev pending.sites);
  resolved
