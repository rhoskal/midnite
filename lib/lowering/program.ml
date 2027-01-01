open Frontend
open Semantics

type operation = { binding : Core.binding; params : string list }

type provider = {
  name : string;
  parameters : int list;
  target : Core.reference;
}

type export =
  | Constructor of string
  | Binding of Core.binding
  | Provider of string

type globals = {
  owner : string option;
  constructors : Checked.constructor_declaration list;
  foreign : Core.binding list;
  operations : operation list;
  members : operation list;
  providers : provider list;
  equalities : Equality.t list;
  exports : export list;
}

module Names = Set.Make (String)

let assemble (file : Checked.file) =
  let binding = Core.binding file.core in
  let operation (op : Ast.operation) =
    let params = List.map (fun (p : Ast.param) -> p.name.node) op.params in
    { binding = binding op.name; params }
  in
  let constructors =
    List.concat_map
      (fun (t : Checked.type_declaration) -> t.constructors)
      file.type_declarations
  in
  let foreign =
    List.map (fun (f : Ast.foreign_decl) -> binding f.name) file.foreign
  in
  let operations =
    List.concat_map
      (fun (g : Ast.effect_decl) -> List.map operation g.operations)
      file.effect_declarations
  in
  let members =
    List.map (fun (c : Ast.capability) -> operation c.member) file.capabilities
  in
  let supplied = Checked.providers file in
  let providers =
    List.map
      (fun ((impl : Checked.implementation), token) ->
        let parameters, target = Core.provider file.core token in
        { name = impl.binding; parameters; target })
      supplied
  in
  let declarations = file.functions @ file.values in
  let exposed =
    match file.exposed with
    | None -> Fun.const true
    | Some names ->
        let names = Names.of_list names in
        fun name -> Names.mem name names
  in
  let export (b : Core.binding) =
    if exposed b.name then Some (Binding b) else None
  in
  let export_operation op = export op.binding in
  (* A structural provider travels with its type. The type can be public
     even if its constructors aren't, so consult the header, not [exposed]. *)
  let listed =
    Option.value ~default:[] file.listed
    |> List.map (fun item -> (Ast.exposed_name item).node)
    |> Names.of_list
  in
  let exports =
    List.filter_map
      (fun (c : Checked.constructor_declaration) ->
        if exposed c.name then Some (Constructor c.name) else None)
      constructors
    @ List.filter_map export foreign
    @ List.filter_map export_operation operations
    @ List.filter_map export_operation members
    @ List.filter_map
        (fun decl -> export (binding (Ast.decl_name decl)))
        declarations
    @ List.filter_map
        (fun ((impl : Checked.implementation), _) ->
          Option.map (fun _ -> Provider impl.binding) impl.public_on)
        supplied
    @ List.filter_map
        (fun (eq : Equality.t) ->
          if Names.mem eq.instance.head listed then
            Some (Provider eq.instance.provider)
          else None)
        file.equalities
  in
  ( {
      owner = file.name;
      constructors;
      foreign;
      operations;
      members;
      providers;
      equalities = file.equalities;
      exports;
    },
    declarations )

type file = { globals : globals; definitions : Ordered.definition list }

let lower_file file =
  let globals, declarations = assemble file in
  { globals; definitions = List.map (Ordered.lower file.core) declarations }

type main =
  | Print of Core.binding * Checked.ty
  | Run of Core.binding * Checked.action

type t = {
  dependencies : file list;
  entry : file;
  main : main option;
  tests : (Checked.test * Core.binding) list;
  printed : Checked.printed_type list;
}

let lower (program : Checked.program) =
  let dependencies = List.map lower_file program.dependencies in
  let entry = lower_file program.entry in
  let bindings = Hashtbl.create 16 in
  List.iter
    (fun d ->
      let binding = Ordered.binding d in
      Hashtbl.add bindings binding.name binding)
    entry.definitions;
  let main =
    match program.action with
    | Some action -> Some (Run (Hashtbl.find bindings "main", action))
    | None ->
        Option.map
          (fun ty -> Print (Hashtbl.find bindings "main", ty))
          (Checked.main_type program.entry)
  in
  let tests =
    List.map
      (fun (test : Checked.test) -> (test, Hashtbl.find bindings test.runs))
      program.tests
  in
  { dependencies; entry; main; tests; printed = program.printed }

let files program = program.dependencies @ [ program.entry ]
