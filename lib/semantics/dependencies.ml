open Common
open Frontend
module Names = Map.Make (String)
module Name_set = Set.Make (String)

(* The top-level names an expression mentions, in any position. Shadowing is
   not allowed, so a name that exists at the top level always means that
   declaration. *)
let rec references top_level (expr : Ast.expr) found =
  match expr.node with
  | Var name when Hashtbl.mem top_level name.node ->
      Name_set.add name.node found
  | _ ->
      List.fold_left
        (fun found child -> references top_level child found)
        found (Ast.children expr)

(* Whether [expr] mentions [name] in the body of an [fn]. *)
let mentions_inside_fn name (expr : Ast.expr) =
  let rec inside_fn (expr : Ast.expr) =
    match expr.node with
    | Lambda (_, body) -> Ast.mentions name body
    | _ -> List.exists inside_fn (Ast.children expr)
  in
  inside_fn expr

(* The top-level declarations by name, each with its place in the source. *)
let places (declarations : Ast.decl list) =
  let table = Hashtbl.create 16 in
  List.iteri
    (fun index (decl : Ast.decl) ->
      Hashtbl.replace table (Ast.decl_name decl).node (index, decl))
    declarations;
  table

(* The declarations called [names], in the order they are written in. Going
   through the names that one declaration mentions, rather than through every
   declaration to see whether it is mentioned, keeps the work in proportion to
   the size of the program. *)
let in_source_order places names =
  Name_set.elements names
  |> List.map (Hashtbl.find places)
  |> List.sort (fun (first, _) (second, _) -> Int.compare first second)
  |> List.map snd

(* Order the top-level values so that each comes after the values it needs.

   A value needs every value its definition mentions, and every value mentioned
   by a function it can reach, because evaluating the definition may call that
   function. A value that needs itself can never be computed.

   Mentioning a function counts as reaching it, called or not, and the body of
   an [fn] counts as part of the definition it is written in. That is what
   keeps the order right now that functions are values: a function can only be
   called where it was passed to, and it can only be passed from somewhere
   that mentions it, or that mentions the value or the [fn] it came from. The
   price is that a function which is only passed along, and not called until
   later, still has to come after everything it mentions. *)
let initialization_order places mentions values =
  (* As well as the written functions, [mentions] can include the
     implementation bindings through which a value reaches a function. *)
  let value_names =
    Name_set.of_list (List.map (fun decl -> (Ast.decl_name decl).node) values)
  in
  (* A finished value has been placed. A finished function reaches only
     values that have been placed, so later initializers can skip its body. *)
  let finished = ref Name_set.empty in
  let needs name =
    let rec visit name ((values, seen_functions) as found) =
      if Name_set.mem name !finished || Name_set.mem name seen_functions then
        found
      else if Name_set.mem name value_names then
        (Name_set.add name values, seen_functions)
      else
        Name_set.fold visit (Names.find name mentions)
          (values, Name_set.add name seen_functions)
    in
    let direct, functions =
      Name_set.partition
        (fun n -> Name_set.mem n value_names)
        (Names.find name mentions)
    in
    let indirect, seen =
      Name_set.fold visit functions (Name_set.empty, Name_set.empty)
    in
    if Name_set.is_empty indirect then begin
      (* The functions are settled even if a direct dependency isn't. *)
      finished := Name_set.union seen !finished;
      (direct, Name_set.empty)
    end
    else (Name_set.union direct indirect, functions)
  in
  (* Keep only directly mentioned functions across recursive placements.
     Keeping [seen] would retain a copy of a shared chain for every pending
     initializer. Once all reached values are placed, mark each function once. *)
  let rec finish_function name =
    if not (Name_set.mem name !finished) then begin
      if Name_set.mem name value_names then
        invalid_arg "Dependencies: a function still needs an unplaced value";
      finished := Name_set.add name !finished;
      Name_set.iter finish_function (Names.find name mentions)
    end
  in
  let ordered = ref [] in
  let on_the_path = Hashtbl.create 16 in
  (* [path] holds the values currently being placed, innermost first. *)
  let rec place path (decl : Ast.decl) =
    let name = Ast.decl_name decl in
    if not (Name_set.mem name.node !finished) then begin
      if Hashtbl.mem on_the_path name.node then begin
        let rec cycle_from path members =
          match path with
          | [] -> members
          | member :: rest ->
              if member = name.node then member :: members
              else cycle_from rest (member :: members)
        in
        match cycle_from path [] with
        | [ _ ] | [] ->
            Diagnostics.fail name.location
              ~hint:
                (if mentions_inside_fn name.node (Ast.decl_body decl) then
                   Printf.sprintf
                     "`%s` is used inside an `fn`, and that counts as using it \
                      straight away; a function that calls itself is declared \
                      with `fun`"
                     name.node
                 else
                   Printf.sprintf
                     "computing `%s` would need `%s` itself, either directly \
                      or through a function it uses"
                     name.node name.node)
              (Printf.sprintf "the value `%s` is defined in terms of itself"
                 name.node)
        | members ->
            Diagnostics.fail name.location
              ~hint:"each of them needs another one to be computed first"
              (Printf.sprintf
                 "these values are defined in terms of each other: %s"
                 (String.concat ", " (List.map (Printf.sprintf "`%s`") members)))
      end;
      let path = name.node :: path in
      Hashtbl.replace on_the_path name.node ();
      (* Visit dependencies in source order to keep the result stable. *)
      let dependencies, functions = needs name.node in
      List.iter (place path) (in_source_order places dependencies);
      Hashtbl.remove on_the_path name.node;
      Name_set.iter finish_function functions;
      finished := Name_set.add name.node !finished;
      ordered := decl :: !ordered
    end
  in
  List.iter (place []) values;
  List.rev !ordered

(* The order in which to work out the types of the top-level declarations, as
   groups: each group comes after the groups it needs, and the declarations in
   one group need each other. [needs name] is the declarations whose types
   have to be known before the type of [name] can be.

   This is Tarjan's algorithm for strongly connected components, which hands
   out the components in exactly that order. Declarations are visited in
   source order, so the result does not depend on anything else. *)
let dependency_groups places ~needs (declarations : Ast.decl list) =
  let name (decl : Ast.decl) = (Ast.decl_name decl).node in
  (* When each declaration was first reached, and the earliest declaration
     still on the stack that it can get back to. *)
  let reached = Hashtbl.create 16 in
  let earliest = Hashtbl.create 16 in
  let stack = ref [] in
  let on_the_stack = Hashtbl.create 16 in
  let groups = ref [] in
  let rec visit (decl : Ast.decl) =
    let number = Hashtbl.length reached in
    Hashtbl.replace reached (name decl) number;
    Hashtbl.replace earliest (name decl) number;
    stack := decl :: !stack;
    Hashtbl.replace on_the_stack (name decl) ();
    let gets_back_to number =
      if number < Hashtbl.find earliest (name decl) then
        Hashtbl.replace earliest (name decl) number
    in
    List.iter
      (fun (other : Ast.decl) ->
        if not (Hashtbl.mem reached (name other)) then begin
          visit other;
          gets_back_to (Hashtbl.find earliest (name other))
        end
        else if Hashtbl.mem on_the_stack (name other) then
          gets_back_to (Hashtbl.find reached (name other)))
      (in_source_order places (needs (name decl)));
    if Hashtbl.find earliest (name decl) = number then begin
      (* Nothing above [decl] on the stack reaches further back than [decl],
         so together they are one group. *)
      let rec pop members =
        match !stack with
        | [] -> members
        | top :: rest ->
            stack := rest;
            Hashtbl.remove on_the_stack (name top);
            if top == decl then top :: members else pop (top :: members)
      in
      let members =
        Name_set.of_list (List.map name (pop [])) |> in_source_order places
      in
      groups := members :: !groups
    end
  in
  List.iter
    (fun decl -> if not (Hashtbl.mem reached (name decl)) then visit decl)
    declarations;
  List.rev !groups

type t = {
  places : (string, int * Ast.decl) Hashtbl.t;
  values : Ast.decl list;
  groups : Ast.decl list list;
  mutable mentions : Name_set.t Names.t;
  mutable order : Ast.decl list option;
}

let analyze ~unresolved declarations =
  let places = places declarations in
  let mentions =
    List.fold_left
      (fun map decl ->
        Names.add (Ast.decl_name decl).node
          (references places (Ast.decl_body decl) Name_set.empty)
          map)
      Names.empty declarations
  in
  (* Reject value cycles before grouping. A complete signature cuts an
     inference edge, but never an initialization edge. *)
  let values = List.filter Ast.is_value declarations in
  let order = initialization_order places mentions values in
  let needs name = Name_set.filter unresolved (Names.find name mentions) in
  let groups = dependency_groups places ~needs declarations in
  { places; values; groups; mentions; order = Some order }

let groups t = t.groups

let provider t binding ~uses =
  let needs =
    match uses with None -> Name_set.empty | Some f -> Name_set.singleton f
  in
  t.mentions <- Names.add binding needs t.mentions

(* Only a use of a provider can change the order. Most files need no second
   traversal. When one is needed, start from the original source order. *)
let mention t owner provider =
  let previous = Names.find owner t.mentions in
  t.mentions <- Names.add owner (Name_set.add provider previous) t.mentions;
  t.order <- None

let initializers t =
  match t.order with
  | Some order -> order
  | None -> initialization_order t.places t.mentions t.values
