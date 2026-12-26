open Common

type signature = {
  name : string;
  at : Location.t;
  scheme : Effects.scheme;
  labels : (int * string) list;
}

type declaration =
  | Value of signature
  | Data of {
      name : string;
      arity : int;
      equality : bool;
      constructors : signature list option;
    }
  | Effect of string * string list
  | Constraint of string * string
  | Implementation of Evidence.instance

let implementation (i : Evidence.instance) =
  Printf.sprintf "implement %s for %s" (Types.constraint_name i.need) i.head

let references ~module_name ~visit declarations =
  let require at subject kind name =
    match String.rindex_opt name '.' with
    | None -> () (* built-in *)
    | Some dot ->
        let owner = String.sub name 0 dot in
        let member = String.sub name (dot + 1) (String.length name - dot - 1) in
        visit at subject kind owner member
  in
  let need at subject = function
    | Types.Custom name -> require at subject "constraint" name
    | Eq | Comparable -> ()
  in
  let signature { at; name; scheme; _ } =
    let name = module_name ^ "." ^ name in
    let rec visit ty =
      match Types.resolve ty with
      | Named (head, args) ->
          require at name "type" head;
          List.iter visit args
      | Function (params, _, result) ->
          List.iter visit params;
          visit result
      | Int | Float | String | Char | Bytes | Variable _ -> ()
    in
    let ty = Effects.typ scheme in
    visit ty;
    List.iter (fun (_, n) -> need at name n) (Types.needs ty);
    (* A group can occur only in a bound or a mask on a path. *)
    List.iter (require at name "effect group") (Effects.groups scheme)
  in
  List.iter
    (function
      | Value value -> signature value
      | Data { constructors; _ } ->
          Option.iter (List.iter signature) constructors
      | Effect _ | Constraint _ -> () (* members have their own signatures *)
      | Implementation i ->
          let subject = implementation i in
          require i.declared_at subject "type" i.head;
          need i.declared_at subject i.need;
          List.iter (List.iter (need i.declared_at subject)) i.parameters)
    declarations

let check ~package ~module_name ~internal declarations =
  let visit at subject kind owner member =
    Option.iter
      (fun hidden ->
        Diagnostics.fail at
          ~hint:
            (Printf.sprintf
               "add `%s` to `exposes` in `midnite.toml` for `%s` or change the \
                public signature"
               hidden package)
          (Printf.sprintf
             "`%s` is public, but its signature mentions the %s `%s.%s` from \
              an internal module"
             subject kind hidden member))
      (internal owner)
  in
  references ~module_name ~visit declarations

module Names = Map.Make (String)
module Keys = Set.Make (String)

(* A client can receive a value, read its fields or use an implementation
   without importing the defining module. Follow only public references, not
   function bodies or opaque storage. Keep the rest of each shared module
   separately identifiable: changing a sibling function can affect other
   consumers of the dependency without breaking this signature. *)
let shared_modules ~dependency modules =
  let shared = ref Names.empty and observed = ref Keys.empty in
  let supplier owner =
    match Names.find_opt owner !shared with
    | Some ds -> ds
    | None -> (
        match dependency owner with
        | None -> []
        | Some ds ->
            shared := Names.add owner ds !shared;
            ds)
  in
  let rec scan (module_name, declarations) =
    references ~module_name ~visit:(fun _ _ _ -> follow) declarations
  and follow owner member =
    let key = owner ^ "." ^ member in
    if not (Keys.mem key !observed) then begin
      observed := Keys.add key !observed;
      let inspect decl =
        match decl with
        | Value s when s.name = member -> scan (owner, [ decl ])
        | Data d when d.name = member -> scan (owner, [ decl ])
        | Effect (name, ops) when name = member -> List.iter (follow owner) ops
        | Constraint (name, fn) when name = member -> follow owner fn
        | Implementation i when i.head = key || i.need = Types.Custom key ->
            observed := Keys.add (implementation i) !observed;
            scan (owner, [ decl ])
        | _ -> ()
      in
      List.iter inspect (supplier owner)
    end
  in
  List.iter scan modules;
  (!shared, !observed)

(* Quantified variables are numbered by first occurrence. The result of a
   constructor is included too: swapping the two parameters in the data of
   Pair<a, b> must not look like a renaming of a and b. *)
type 'name shape =
  | Named of 'name * 'name shape list
  | Variable of int
  | Arrow of 'name shape list * 'name shape

type call = {
  shape : string shape;
  labels : (int * string) list;
  needs : (int * Types.need) list;
  invocations : Requirements.bounds list;
}

type stored = Fixed of string | Nested of int

type layout =
  int * stored shape list list (* root index and its reachable classes *)

type equality = Unavailable | Structural of layout option

type item =
  | Term of call
  | Type of {
      arity : int;
      equality : equality;
      constructors : call Names.t option;
    }
  | Operations of string list
  | Member of string
  | Prerequisites of Types.need list list

type t = {
  id : Package_id.t;
  modules : item Names.t Names.t;
  shared : item Names.t Names.t;
  observed : Keys.t;
}

let id t = t.id
let name t = Package_id.to_string t.id
let modules t = List.map fst (Names.bindings t.modules)

let ordinary ty =
  let variables = ref [] in
  let index v =
    match List.assq_opt v !variables with
    | Some id -> id
    | None ->
        let id = List.length !variables in
        variables := (v, id) :: !variables;
        id
  in
  let rec shape ty =
    match Types.resolve ty with
    | Variable v -> Variable (index v)
    | Function (params, _, result) ->
        let params = List.map shape params in
        Arrow (params, shape result)
    | ty ->
        let name, args = Evidence.head ty in
        Named (name, List.map shape args)
  in
  let shape = shape ty in
  let needs =
    Types.needs ty
    |> List.map (function
      | Types.Variable v, need -> (index v, need)
      | _ -> assert false)
    |> List.sort compare
  in
  (shape, needs)

(* Structural equality can observe storage even when clients cannot name the
   constructors. Keep one description per reachable declaration, not per
   instantiation: recursive types terminate and unused helpers are irrelevant.
   Ignore private constructor names, labels and source order. *)
let storage representation root =
  let seen = ref Names.empty in
  let rec visit name =
    if not (Names.mem name !seen) then
      match representation name with
      | [] -> ()
      | schemes ->
          let shapes = List.map (fun ty -> fst (ordinary ty)) schemes in
          seen := Names.add name shapes !seen;
          List.iter children shapes
  and children = function
    | Named (name, args) ->
        visit name;
        List.iter children args
    | Arrow (args, result) ->
        List.iter children args;
        children result
    | Variable _ -> ()
  in
  visit root;
  (* Compare the graph by what each field stores, not by private type names.
     Start with all user declarations in one class. Each round can only split
     classes: distinguish constructors by the classes of their fields. Sorting
     within each old class makes the final numbering independent of traversal
     order, even for recursive types. Built-ins keep their meaning. *)
  let rec refine ids =
    let rec replace = function
      | Named (name, args) ->
          let key =
            match Names.find_opt name ids with
            | None -> Fixed name
            | Some id -> Nested id
          in
          Named (key, List.map replace args)
      | Arrow (args, result) -> Arrow (List.map replace args, replace result)
      | Variable i -> Variable i
    in
    let describe name shapes =
      (Names.find name ids, List.map replace shapes |> List.sort compare)
    in
    let descriptions = Names.mapi describe !seen in
    let classes =
      Names.bindings descriptions |> List.map snd |> List.sort_uniq compare
    in
    let numbers =
      List.to_seq classes |> Seq.mapi (fun i c -> (c, i)) |> Hashtbl.of_seq
    in
    let next = Names.map (Hashtbl.find numbers) descriptions in
    if Names.equal Int.equal ids next then
      Some (Names.find root ids, List.map snd classes)
    else refine next
  in
  if Names.is_empty !seen then None else refine (Names.map (fun _ -> 0) !seen)

let freeze ~covariant { scheme; labels; at; _ } =
  let shape, needs = ordinary (Effects.typ scheme) in
  {
    shape;
    labels;
    needs;
    invocations = Effects.client_bounds ~at ~covariant scheme;
  }

let package ~id ~covariant ~representation ~dependency modules =
  let collect entry xs = List.to_seq xs |> Seq.map entry |> Names.of_seq in
  let signature (s : signature) = (s.name, freeze ~covariant s) in
  let item owner = function
    | Value s -> (s.name, Term (freeze ~covariant s))
    | Data { name; arity; equality; constructors } ->
        let equality =
          if not equality then Unavailable
          else if Option.is_some constructors then Structural None
          else Structural (storage representation (owner ^ "." ^ name))
        in
        ( name,
          Type
            {
              arity;
              equality;
              constructors = Option.map (collect signature) constructors;
            } )
    | Effect (name, members) ->
        (name, Operations (List.sort String.compare members))
    | Constraint (name, member) -> (name, Member member)
    | Implementation i ->
        ( implementation i,
          Prerequisites (List.map (List.sort compare) i.parameters) )
  in
  let shared, observed = shared_modules ~dependency modules in
  let freeze owner exports = collect (item owner) exports in
  let local name = freeze (Module_id.key (Module_id.make ~package:id name)) in
  {
    id;
    modules = Names.mapi local (Names.of_list modules);
    shared = Names.mapi freeze shared;
    observed;
  }

type impact = Breaking | Review | Addition
type change = { impact : impact; message : string }

let report impact fmt =
  Printf.ksprintf (fun message -> [ { impact; message } ]) fmt

let compare_names compare_one before after =
  Names.merge (fun name old now -> Some (compare_one name old now)) before after
  |> Names.bindings |> List.concat_map snd

let compare_call ~constructor name old now =
  let labels labels =
    match labels with
    | [] -> "none"
    | _ ->
        List.map
          (fun (i, label) ->
            Printf.sprintf "%d: `%s%s`" (i + 1)
              (if constructor then "" else "~")
              label)
          labels
        |> String.concat ", "
  in
  let arguments =
    if old.labels = now.labels then []
    else
      report Breaking "`%s` changed %s (%s → %s)" name
        (if constructor then "fields" else "named arguments")
        (labels old.labels) (labels now.labels)
  in
  let types =
    match (old.shape, now.shape) with
    | Arrow (a, _), Arrow (b, _) when List.compare_lengths a b <> 0 ->
        report Breaking "`%s` changed its number of arguments" name
    | a, b when a <> b -> report Review "`%s` changed its type" name
    | _ -> []
  in
  let constraints =
    if old.needs = now.needs then []
    else report Review "`%s` changed its constraints" name
  in
  let effects =
    if old.shape <> now.shape || old.invocations = now.invocations then []
    else report Review "`%s` changed its invocation requirements or bounds" name
  in
  arguments @ types @ constraints @ effects

let compare_constructors name old now =
  match (old, now) with
  | None, None -> []
  | None, Some _ -> report Addition "`%s` now exposes its constructors" name
  | Some _, None -> report Breaking "`%s` now hides its constructors" name
  | Some old, Some now ->
      compare_names
        (fun constructor before after ->
          match (before, after) with
          | Some _, None ->
              report Breaking "`%s` removed constructor `%s`" name constructor
          | None, Some _ ->
              report Breaking
                "`%s` added constructor `%s`; existing matches may be \
                 incomplete"
                name constructor
          | Some a, Some b ->
              compare_call ~constructor:true
                (name ^ " (" ^ constructor ^ ")")
                a b
          | None, None -> [])
        old now

let compare_item name old now =
  match (old, now) with
  | Some _, None -> report Breaking "removed `%s`" name
  | None, Some _ -> report Addition "added `%s`" name
  | Some (Term a), Some (Term b) -> compare_call ~constructor:false name a b
  | Some (Type a), Some (Type b) ->
      let arity =
        if a.arity = b.arity then []
        else report Breaking "`%s` changed its number of type parameters" name
      in
      let equality =
        match (a.equality, b.equality) with
        | Structural _, Unavailable ->
            report Breaking "`%s` lost `Eq`; clients can no longer use `==`"
              name
        | Unavailable, Structural _ -> report Addition "`%s` gained `Eq`" name
        | Structural before, Structural after
          when Option.is_none a.constructors
               && Option.is_none b.constructors
               && before <> after ->
            report Review
              "`%s` still supports `==`, but its representation changed; \
               compare values built in different ways"
              name
        | _ -> []
      in
      arity @ equality @ compare_constructors name a.constructors b.constructors
  | Some (Operations a), Some (Operations b) ->
      if a = b then []
      else
        report Breaking
          "`%s` changed its operations; existing handlers must change" name
  | Some (Member a), Some (Member b) ->
      if a = b then []
      else report Breaking "`%s` changed its constraint function" name
  | Some (Prerequisites a), Some (Prerequisites b) ->
      if a = b then [] else report Review "`%s` changed its prerequisites" name
  | Some _, Some _ -> report Breaking "`%s` changed declaration kind" name
  | None, None -> []

let changes ~previous ~current =
  if previous.id <> current.id then
    Error
      (Printf.sprintf "cannot compare different packages: `%s` and `%s`"
         (name previous) (name current))
  else
    let compare_member ~shared name key before after =
      let subject =
        match (before, after) with
        | Some (Prerequisites _), _ | _, Some (Prerequisites _) -> key
        | _ -> name ^ "." ^ key
      in
      let findings = compare_item subject before after in
      (* For a removal, only the old release can tell us whether the client
         relied on that declaration. Dually for an addition. *)
      let observed release item =
        Option.is_none item || Keys.mem subject release.observed
      in
      if (not shared) || (observed previous before && observed current after)
      then findings
      else
        List.filter_map
          (function
            | { impact = Addition; _ } -> None
            | { message; _ } ->
                Some
                  { impact = Review; message = "shared dependency: " ^ message })
          findings
    in
    let compare_module ~shared name old now =
      match (old, now) with
      | (None, _ | _, None) when shared -> []
      | Some _, None -> report Breaking "removed module `%s`" name
      | None, Some _ -> report Addition "added module `%s`" name
      | Some old, Some now ->
          compare_names (compare_member ~shared name) old now
      | None, None -> []
    in
    Ok
      (compare_names
         (compare_module ~shared:false)
         previous.modules current.modules
      @ compare_names
          (compare_module ~shared:true)
          previous.shared current.shared)
