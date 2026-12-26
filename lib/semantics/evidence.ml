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

(* Structural equality can add an instance for every type. Looking up the
   next link of a chain must not scan the whole chain. *)
module By_head = Map.Make (String)

type instances = instance list By_head.t

let empty = By_head.empty

let add instances instance =
  let prepend previous = Some (instance :: Option.value ~default:[] previous) in
  By_head.update instance.head prepend instances

let find instances need head =
  Option.bind
    (By_head.find_opt head instances)
    (List.find_opt (fun i -> i.need = need))

let head = function
  | Int -> ("Int", [])
  | Float -> ("Float", [])
  | Char -> ("Char", [])
  | String -> ("String", [])
  | Bytes -> ("Bytes", [])
  | Named (name, args) -> (name, args)
  | Function _ | Variable _ -> invalid_arg "Evidence: not a type constructor"

let children instance args =
  List.map2
    (fun arg needs -> List.map (fun need -> (arg, need)) needs)
    args instance.parameters
  |> List.concat

let requirements instances need ty =
  match (need, ty) with
  | (Comparable | Eq), (Int | Float | Char | String)
  | Eq, (Bytes | Named ("Bool", [])) ->
      Some []
  | Eq, Named ("List", [ part ]) -> Some [ (part, Eq) ]
  | _, Function _ -> None
  | _ ->
      let name, args = head ty in
      Option.map
        (fun instance -> children instance args)
        (find instances need name)

type primitive = Integer | Real | Character | Text | Boolean | Byte_sequence

type argument =
  | Primitive
  | Equal of primitive
  | Elements of argument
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
  | Recursive of {
      definition : scope;
      annotate : Types.t -> (Location.t * string) option;
    }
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

(* A single promise in a signature, two independent operations at runtime.
   In particular a tie in an order is not a test for equality. *)
let runtime needs =
  List.concat_map
    (function
      | (ty, Comparable) as order -> [ order; (ty, Eq) ] | need -> [ need ])
    needs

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
              let argument =
                match request with
                | Recursive { annotate; _ } -> annotate ty
                | Use _ | Comparison _ -> None
              in
              let at, hint =
                Option.value argument
                  ~default:
                    ( at,
                      "add a type annotation to the value that needs this \
                       implementation" )
              in
              Diagnostics.fail at ~hint
                (Printf.sprintf
                   "Midnite can't tell which implementation of `%s` to use in \
                    `%s`"
                   (constraint_name need) owner))
      | (Int | Float | Char | String) when need = Comparable -> Primitive
      | Int when need = Eq -> Equal Integer
      | Float when need = Eq -> Equal Real
      | Char when need = Eq -> Equal Character
      | String when need = Eq -> Equal Text
      | Named ("Bool", []) when need = Eq -> Equal Boolean
      | Bytes when need = Eq -> Equal Byte_sequence
      | Named ("List", [ part ]) when need = Eq -> Elements (child (part, Eq))
      | known ->
          let name, args = head known in
          let instance = Option.get (find instances need name) in
          let arguments = children instance args |> runtime |> List.map child in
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
            | (Elements _ | Provided { arguments = _ :: _; _ }) as value ->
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
      | Use needs -> runtime needs
      | Recursive { definition; _ } -> List.map fst definition.bindings
      | Comparison (ty, need) -> (
          (* An operator asks for just its operation. Known scalars have
             dedicated instructions, even in a generic function. *)
          match Types.resolve ty with
          | Int | Float | Char | String | Named ("Bool", []) -> []
          | _ -> [ (ty, need) ])
    in
    resolved.(use) <- List.map argument needs
  in
  List.iter supply (List.rev pending.sites);
  resolved
