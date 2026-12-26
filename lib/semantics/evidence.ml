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
  | Float -> ("Float", [])
  | Char -> ("Char", [])
  | String -> ("String", [])
  | Bytes -> ("Bytes", [])
  | Named (name, args) -> (name, args)
  | Function _ | Variable _ -> invalid_arg "Evidence: not a type constructor"

let inputs instance args =
  List.map2
    (fun arg needs -> List.map (fun need -> (arg, need)) needs)
    args instance.parameters
  |> List.concat

let requirements instances need ty =
  match (need, ty) with
  | (Comparable | Eq), (Int | Float | Char | String)
  | Eq, (Bytes | Named ("Bool", [])) ->
      Some []
  | Eq, Named ("List", [ item ]) -> Some [ (item, Eq) ]
  | _, Function _ -> None
  | _ ->
      let name, args = head ty in
      Option.map (fun i -> inputs i args) (find instances need name)

type argument =
  | Primitive
  | Bound of int
  | Let of (int * argument) list * argument
  | Provided of {
      from_module : string option;
      provider : string;
      arguments : argument list;
    }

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
  | Ordering of Types.t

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
let runtime (_, need) = need <> Eq

let fresh pending =
  pending.next <- pending.next + 1;
  pending.next

let bind pending scope needs =
  let allocate pair = (pair, fresh pending) in
  scope.bindings <- List.map allocate (List.filter runtime needs);
  List.map snd scope.bindings

let ask pending ~enclosing ~inside at request =
  match request with
  | Use needs when not (List.exists runtime needs) -> none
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
      | (Int | Float | Char | String) when need = Comparable -> Primitive
      | known ->
          let name, args = head known in
          let instance = Option.get (find instances need name) in
          let arguments =
            inputs instance args |> List.filter runtime |> List.map child
          in
          let { from_module; provider; _ } = instance in
          if from_module = None then mention owner provider;
          Provided { from_module; provider; arguments }
    in
    (* Share compound prerequisites in the generated program too, not just
       during type checking. A reference to a parameter or an implementation
       with no arguments is already a name. *)
    let argument (ty, need) =
      let locals = ref [] in
      let child =
        Types.memoize_needs (fun visit key ->
            match provide visit key with
            | Provided { arguments = _ :: _; _ } as value ->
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
      | Recursive definition -> List.map fst definition.bindings
      | Ordering ty -> (
          match Types.resolve ty with
          | Int | Float | Char | String -> []
          | _ -> [ (ty, Comparable) ])
    in
    resolved.(use) <- List.map argument needs
  in
  List.iter supply (List.rev pending.sites);
  resolved
