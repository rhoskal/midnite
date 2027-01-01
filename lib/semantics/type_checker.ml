open Common
open Frontend
open Types
module Names = Map.Make (String)
module Name_set = Set.Make (String)

(* The types that no declaration could describe. Every other type, [Bool]
   and [List] included, is a list of constructors. *)
let primitive_types : (string * Types.t) list =
  [
    ("Int", Int);
    ("Rational", Rational);
    ("Float", Float);
    ("String", String);
    ("Char", Char);
    ("Bytes", Bytes);
  ]

(* Keep an explanation when there is no equality rule for a type. A missing
   prerequisite at an application of an existing rule is diagnosed there. *)
type obstacle =
  | Opaque of string
  | Function_field of string * string option
  | Unavailable of Types.need * string option * Types.step list

let rename_obstacle name constructor = function
  | Opaque ty -> Opaque (name ty)
  | Function_field (tag, inside) ->
      Function_field (constructor tag, Option.map name inside)
  | Unavailable (need, head, via) ->
      let rename (step : Types.step) =
        {
          step with
          head = name step.head;
          operation = Types.rename_need name step.operation;
          requires = Types.rename_need name step.requires;
        }
      in
      Unavailable
        (Types.rename_need name need, Option.map name head, List.map rename via)

type constructor = {
  of_type : string;
  arity : int;  (** How many arguments it takes. *)
  fields : string list;
      (** The names of its data, in the order the type declares them: one for
          each argument, or none for a constructor that does not name its data.
      *)
  scheme : Types.t;
      (** [Function (arguments, pure, result)], also for a constructor that
          takes no arguments. The parameters of the type are quantified
          variables in it, so every use and every pattern gets its own copy. *)
  declared_at : Location.t option;
      (** [None] for [True] and [False], and for a constructor that the file has
          by default. For any other constructor of another module, where this
          file imports it. *)
  from_module : string option;
      (** The module that declares it, unless that is this file. *)
}

(* What a dot after a value of a declared type can read. *)
type readable =
  | One of string * constructor
      (** The type has one constructor, under the name that its own module has
          it by, and that constructor says what the fields are. A file can read
          them whether or not it can write the constructor. *)
  | Several  (** The type has more than one constructor. *)
  | Kept  (** The module of the type does not expose its constructors. *)

(* A type that a [type] declaration introduces. [Bool] and [List] are declared
   before the file starts, and the types of the modules that were checked
   before this file are declared in theirs. *)
type declared = {
  parameters : string list;
  constructors : string list;
      (** In the order the declaration lists them, and under the names this file
          has them by. *)
  defined_at : Location.t option;
      (** [None] for a built-in type, and for a type of the standard library
          that the file has by default. For any other type of another module,
          where this file imports it. *)
  invariant : int list;
      (** Positions whose invocation requirements must fit both ways. *)
  no_equality : obstacle option;
  from_module : string option;
      (** The module that declares it, unless that is this file. *)
  sealed : bool;
      (** Whether its constructors are out of this file's reach: the type is
          another module's, which does not expose them, or which this file does
          not import. {!field-constructors} is then empty. *)
  readable : readable;
}

let covariant (types : declared Names.t) name index =
  not (List.mem index (Names.find name types).invariant)

let builtin_constructor_names = [ "True"; "False" ]

(* A list is a value of a type with two constructors, as if a program could
   write [type List<a> = [] | a :: List<a>]. Neither has a name that a program
   can spell as a constructor, so everything that goes by the constructors of
   a type, the coverage check first of all, works for lists as it is. *)
let builtin_declarations =
  Names.empty
  |> Names.add "Bool"
       {
         parameters = [];
         constructors = builtin_constructor_names;
         defined_at = None;
         invariant = [];
         no_equality = None;
         from_module = None;
         sealed = false;
         readable = Several;
       }
  |> Names.add "List"
       {
         parameters = [ "a" ];
         constructors = [ Coverage.empty_list; Coverage.cons ];
         defined_at = None;
         invariant = [];
         no_equality = None;
         from_module = None;
         sealed = false;
         readable = Several;
       }

let builtin_type_names =
  List.map fst primitive_types
  @ List.map fst (Names.bindings builtin_declarations)

(* Unlike Comparable, these have no function declared in a module. *)
let intrinsic_constraints =
  List.map
    (fun need -> (Types.constraint_name need, need))
    [ Eq; Numeric; Exact; Fractional ]

let builtin_constraint_names = List.map fst intrinsic_constraints

let builtin_constructors =
  let element = Types.quantified (Types.supply ()) "a" in
  let list = Types.list element in
  List.fold_left
    (fun constructors name ->
      Names.add name
        {
          of_type = "Bool";
          arity = 0;
          fields = [];
          scheme = Function ([], pure, Types.bool);
          declared_at = None;
          from_module = None;
        }
        constructors)
    Names.empty builtin_constructor_names
  |> Names.add Coverage.empty_list
       {
         of_type = "List";
         arity = 0;
         fields = [];
         scheme = Function ([], pure, list);
         declared_at = None;
         from_module = None;
       }
  |> Names.add Coverage.cons
       {
         of_type = "List";
         arity = 2;
         fields = [];
         scheme = Function ([ element; list ], pure, list);
         declared_at = None;
         from_module = None;
       }

(* Whether [ty] is known to be a list, of whatever. *)
let is_a_list ty =
  match resolve ty with Named ("List", [ _ ]) -> true | _ -> false

let is_unknown ty =
  match resolve ty with
  | Variable { contents = Unsolved _ } -> true
  | _ -> false

(* A numeric variable doesn't have a representation yet, but we already
   know that it can't be a list, record or function. *)
let open_shape ty = is_unknown ty && Option.is_none (Types.numeric_default ty)

(* The parameters of a function as a call sees them, in order: the name of
   each, and whether its argument is given by that name. A name is a check on
   the call and nothing more, so it is no part of the type of the function. *)
type parameters = (string * bool) list

let parameters_of (params : Ast.param list) : parameters =
  List.map (fun (param : Ast.param) -> (param.name.node, param.named)) params

type binding =
  | Value of Effects.scheme
      (** Anything whose type is known. A function is a value like any other,
          and a generic one has quantified variables in its type. *)
  | Unresolved
      (** A top-level declaration whose type has not been worked out yet. *)

(* Whether the type of a name can have been settled by an earlier use of it,
   which is worth saying when a later use does not fit. *)
type origin =
  | Stated  (** Its declaration says what it is. *)
  | Decimal_value  (** A decimal literal defaulted at its own declaration. *)
  | Operation of { name : string; members : string list }
      (** An operation declared by an [effect], not just a function of the same
          type. Its name and the names of all operations of its group are bare
          where the import lists them, qualified otherwise. *)
  | Parameter  (** A parameter without an annotation. *)
  | Open_value
      (** A local value whose definition left part of its type unknown. *)
  | In_progress of bool list * Evidence.scope
      (** A [fun] with an incomplete signature, seen from its own definition or
          from a function that is checked with it: it has one type there. The
          list says which of its parameters are annotated. Its evidence is bound
          only after checking the entire group. *)

type entry = {
  binding : binding;
  defined_at : Location.t;
      (** For diagnostics: the whole binding pattern or where this file imports
          the name. *)
  origin : origin;
  source : Core.source;
      (** The exact declaration token or the definition in another file. *)
  parameters : parameters option;
      (** For a [fun] and a [foreign fun], what a call that names it goes by.
          Anything else that is a function is called by position. *)
}

let imported_from entry =
  match entry.source with Local _ -> None | Imported b -> b.id.owner

let value_target entry =
  match entry.source with
  | Local token -> Occurrences.Binding token.location
  | Imported b -> Member b.id.owner

(* What a module that has been checked offers to the files that are checked
   after it. A type of a module is known to the whole program as [Shape.Shape],
   its module and then its own name, which no two types share; that is how the
   types in here are named. A built-in type goes by its name alone. An
   effect group has the same rule as a declared type. *)
type interface = {
  module_name : string;
  standard : bool;
      (** Whether it is a module of the standard library. What such a module
          keeps to itself is not there for a program: nobody can expose it. *)
  values : (Effects.scheme * Core.binding) Names.t;
      (** The values and functions it exposes, by name. Its [main] is never one
          of them. *)
  constants : Arithmetic.constant list;
      (** Known signs of exposed exact values, for checking after inference. *)
  parameters : parameters Names.t;
      (** The parameters of each function among them. *)
  private_values : Name_set.t;
      (** The values and functions it declares and does not expose. *)
  exposed_groups : string list Names.t;
      (** Each public effect group with its operations, in declaration order.
          The operations themselves are in [values] and [parameters]. *)
  private_groups : string list Names.t;
      (** The other groups, for a message about a private group or operation. *)
  exposed_capabilities : string Names.t;
      (** Each public constraint with the name of its function. *)
  private_capabilities : string Names.t;
      (** The others, for a diagnostic about a private name. *)
  instances : Evidence.instance list;
      (** Implementations declared by this module, under program-wide names. *)
  types : declared Names.t;
      (** Every type it declares, exposed or not, by its own name. A type that
          the importing file cannot name can still reach it, inside a type that
          it can. *)
  exposed_types : bool Names.t;
      (** The types it exposes, by name, each with whether its constructors are
          exposed too. *)
  constructors : constructor Names.t;
      (** Every constructor it declares, by its own name. *)
}

(* Where the imports of a file list a name: in the file, or in an import
   that every file has by default and nobody wrote. *)
type listed = Listed_at of Location.t | By_default

(* A module that the file being checked imports. *)
type imported = {
  interface : interface;
  called : string;
      (** The name that the file writes for the module: the one that [as] gives
          it, and otherwise the module's own. *)
  imported_at : Location.t;
      (** Its name in the [import]. An import that the file has by default has
          no place of its own. *)
  bare_values : Location.t Names.t;
      (** The values and functions that the import lists, which the file writes
          without the module in front, each with where it is listed. *)
  bare_upper : listed Names.t;
      (** The types, constraints and effect groups that the import lists. They
          share a namespace and a translation between files. *)
  bare_constructors : listed Names.t;
      (** The constructors of the types that the import lists with [(..)], each
          with where its type is listed. *)
}

(* What a file knows of the modules of its program. *)
type modules = {
  occurrences : Occurrences.t;
  own : string option;
      (** The name of the file's own module, if it has a header. *)
  imports : imported Names.t;
      (** The modules it imports, by the names it calls them. *)
  bare_groups : string Names.t;
      (** The effect groups listed by the imports, each with its module. *)
  standard : Name_set.t;
      (** The modules that the standard library has, imported or not. *)
  example_of : string option;
      (** For an example in a doc comment, the module that it documents. An
          example has imports that nobody wrote and no place to write one, so a
          hint to it says nothing about an import. *)
}

(* A type variable in scope, and the [fun] whose signature introduced it. *)
type type_variable = {
  variable : Types.t;
  introduced_at : Location.t;
  owner : string;
  owner_has_where : bool;
      (** Whether that signature has a [where] clause, which decides how a hint
          says to add a constraint. *)
}

(* What asks something of a type that was not known when it was checked. *)
type asker =
  | Numeric_use of {
      at : Location.t;
      literal : bool;  (** A literal, rather than an arithmetic operand. *)
      ty : Types.t;
      need : Types.need;
    }
  | Comparison of {
      op : Ast.binary_op;
      left : Ast.expr;
      right : Ast.expr;
      compared : Types.t;  (** The type of both operands. *)
    }
  | Use of {
      name : string Ast.located;
          (** A [fun] whose type has constraints, where it is mentioned. *)
      used_as : Types.t;  (** The type it has for this mention. *)
      asked : (Types.t * Types.need) list;
          (** The type that stands in for each of its constrained type variables
              here, with the constraint. *)
    }
  | Read of {
      read : Ast.expr;  (** The read, [value.field]. *)
      effects : Effects.scope;  (** Where the read was written. *)
      modules : modules;
      value : Ast.expr;
      field : string Ast.located;
      called_with : Ast.argument list;
          (** Arguments to keep in a suggested module call, if any. *)
      value_type : Types.t;
          (** The type of [value], which nothing had said at the dot. *)
      result : Types.t;
          (** What stands for the type of the field until the type that it is a
              field of is known. *)
    }

(* An {!asker} that is waiting for the end of the declaration it is in. *)
type waiting = {
  asker : asker;
  written_in : string list;  (** The declarations around it, innermost first. *)
}

(* A [fun] whose body has not been checked yet. *)
type unfinished = {
  name : string Ast.located;
  params : Ast.param list;
  returns_as_declared : bool;  (** Whether the signature has a return type. *)
  body : Ast.expr;
  type_variables : type_variable Names.t;
  effect_variables : Requirements.group Ast.located Names.t;
      (** The variables in scope in the body. *)
  param_types : Types.t list;
  result : Types.t;
  invocation : Types.invocation;
  scope : Evidence.scope;
  own_scheme : Effects.scheme;
      (** How the function is seen from its own body and from the functions
          checked with it. *)
  own_origin : origin;
      (** [Stated] when the signature is complete, and [own_scheme] is then the
          type the function has for everyone. *)
}

(* Declarations whose types must be settled together. *)
type group = Top_value of string * Types.t | Functions of unfinished list

type env = {
  modules : modules;
  types : declared Names.t;
      (** The declared types that the file can come across, by the name it
          writes each one with: its own and the ones an import lists bare, and
          [Shape.Shape] for a type of another module. One type has one name
          here, and two types never share one. *)
  constructors : constructor Names.t;
      (** Every constructor that the file can write, by the name it writes it
          with, as for a type. A constructor belongs to one type. *)
  names : entry Names.t;
      (** Everything in scope, by name. Shadowing is not allowed, so one flat
          map is enough. A value of another module is here as [Shape.area], and
          under its bare name as well if the import lists it. *)
  type_variables : type_variable Names.t;
      (** The type variables of the [fun]s around this point. *)
  groups : string list Names.t;
      (** The effect groups declared here, each with the names of its
          operations. *)
  capabilities : string Names.t;
      (** Each constraint in scope with its function, as this file names it. *)
  instances : Evidence.instances;
      (** All implementations that types in this file can have. *)
  variables : Types.supply;
  core : Core.pending;
  evidence : Evidence.pending;
  enclosing : Evidence.scope list;
      (** Where to find implicit arguments, innermost function first. *)
  effect_variables : Requirements.group Ast.located Names.t;
      (** The effect variables of the [fun]s around this point. *)
  local_variables : Name_set.t Names.t ref;
      (** Variables introduced by local signatures, by top-level declaration.
          Copying an inferred signature must not bind any of them. *)
  level : int;
      (** How deep in declarations that can be generic; see {!Types}. *)
  effects : Effects.scope;
      (** Directional checks for the group of declarations being inferred. *)
  invocation : Types.invocation;
      (** Calling a function here contributes to this enclosing invocation. *)
  inside : string list;  (** The declarations around, innermost first. *)
  waiting : waiting list ref;
      (** What is waiting for a type to be known, most recent first. *)
  divisors : (Types.t * (unit -> unit)) list ref;
      (** Only an open divisor can still turn out to be a [NonZero] rather than
          a number. Its shape doesn't affect the operator's result. *)
  coverage : (unit -> unit) Queue.t;
      (** A later use in this group can still settle the type of a pattern. *)
  example_equalities : (Ast.expr * (Types.t * Evidence.use)) list ref;
      (** The operands of an example's outer [==] become separate functions.
          Keep their common type in the names of the example for reporting. *)
}

(* A generic caller can pass a variable with both promises. When explaining
   a mismatch with a concrete number, name the only possible representation. *)
let exact_fraction ty =
  match resolve ty with
  | Variable { contents = Unsolved (_, p) | Rigid (_, _, p) } ->
      Types.covers p.needs Exact && Types.covers p.needs Fractional
  | _ -> false

let concrete_for_hint ty =
  if exact_fraction ty then Types.for_diagnostic ty else resolve ty

(* What to call a type that is not known, except for what it has to be able
   to do. *)
let in_words ty =
  match resolve ty with
  | Variable { contents = Unsolved (_, { needs = [ Numeric ]; _ }) } ->
      Some "a number"
  | Variable { contents = Unsolved (_, { needs = [ Exact ]; _ }) } ->
      Some "an exact number"
  | Variable { contents = Unsolved (_, { needs = [ Fractional ]; _ }) } ->
      Some "a Rational or Float"
  | Variable { contents = Unsolved (_, { needs = [ Eq ]; _ }) } ->
      Some "a value that `==` can compare"
  | Variable _ when concrete_for_hint ty = Rational ->
      Some "a Rational (both `Exact` and `Fractional`)"
  | Variable { contents = Unsolved (_, { needs = _ :: _ as needs; _ }) } ->
      let names =
        List.map (fun need -> "`" ^ constraint_name need ^ "`") needs
      in
      Some ("a value whose type implements " ^ String.concat " and " names)
  | _ -> None

(* A printer for a message that mentions all of [types]: a type variable keeps
   one name throughout the message. A type that the message puts in words
   uses up no name. *)
let printer_for types =
  let types = List.filter (fun ty -> Option.is_none (in_words ty)) types in
  let show = Types.printer (List.map Types.for_diagnostic types) in
  fun ty -> show (Types.for_diagnostic ty)

(* A type with its article, for messages: "an Int", "a Float". [show] writes
   the type itself. *)
let with_article show ty =
  match (resolve ty, in_words ty) with
  | _, Some words -> words
  | Int, None -> "an Int"
  | Rational, None -> "a Rational"
  | Float, None -> "a Float"
  | String, None -> "a String"
  | Char, None -> "a Char"
  | Bytes, None -> "a Bytes value"
  | Named _, None ->
      let text = show ty in
      let is_vowel c = String.contains "AEIOUaeiou" c in
      (* "an Option", but "a Unit" and "a User": that U sounds like "you". *)
      let sounds_like_you =
        String.length text >= 3
        && text.[0] = 'U'
        && (not (is_vowel text.[1]))
        && is_vowel text.[2]
      in
      Printf.sprintf "%s %s"
        (if is_vowel text.[0] && not sounds_like_you then "an" else "a")
        text
  | Function _, None -> Printf.sprintf "a function of type `%s`" (show ty)
  | Variable _, None -> Printf.sprintf "a value of type `%s`" (show ty)

(* The same, for a message that mentions all of [types]. *)
let describing types = with_article (printer_for types)
let a ty = describing [ ty ] ty
let plural count noun = if count = 1 then noun else noun ^ "s"

(* Whether [ty] is the variable [variable], and not a type that it stands
   for. *)
let is_variable variable ty =
  match (variable, ty) with
  | Variable one, Variable other -> one == other
  | _ -> false

(* Names in a sentence: "`a`", "`a` and `b`", "`a`, `b` and `c`". With
   another [word], they are a choice: "`a`, `b` or `c`". *)
let listed ?(word = "and") names =
  let quoted = List.map (Printf.sprintf "`%s`") names in
  match List.rev quoted with
  | [] | [ _ ] -> String.concat "" quoted
  | last :: rest ->
      Printf.sprintf "%s %s %s" (String.concat ", " (List.rev rest)) word last

(* "the constructors of `Shape` are `Circle` and `Rectangle`", or that they
   are another module's business. *)
let constructors_of (types : declared Names.t) type_name =
  match Names.find type_name types with
  | { sealed = true; from_module = Some module_name; _ } ->
      Printf.sprintf "the constructors of `%s` are private to `%s`" type_name
        module_name
  | { constructors = names; _ } ->
      Printf.sprintf "the %s of `%s` %s %s"
        (plural (List.length names) "constructor")
        type_name
        (if List.length names = 1 then "is" else "are")
        (listed names)

let its_constructors env type_name = constructors_of env.types type_name

(* The first hint there is. More specific hints go first. *)
let first_hint hints = List.find_map Fun.id hints

(* The module that the first part of [name] means to a file that knows
   [modules]. [types] is the types the file can name and [owner_of] finds the
   type of a constructor, both to say what the first part is instead. *)
let module_of (modules : modules) ~(types : declared Names.t) ~owner_of
    (name : Ast.qualified) : imported =
  let qualifier = name.qualifier in
  (* Whether [module_name] ends with what is written, after a dot: the
     [Shape] of [Geometry.Shape]. *)
  let ends_it module_name =
    String.ends_with ~suffix:("." ^ qualifier.node) module_name
  in
  (* What to write instead, where what is written is the end of the name of
     the one module that the file imports with such a name. *)
  let by_its_last_name =
    match
      List.filter
        (fun (_, (imported : imported)) ->
          ends_it imported.interface.module_name)
        (Names.bindings modules.imports)
    with
    | [ (_, imported) ] ->
        let module_name = imported.interface.module_name in
        Some
          (if modules.example_of <> None then
             Printf.sprintf
               "an example writes the whole name of a module: write `%s.%s`"
               module_name name.name.node
           else if imported.called = module_name then
             (* Another name for a module has no dots. *)
             let short = List.hd (List.rev (Loader.parts qualifier.node)) in
             Printf.sprintf
               "this file imports `%s` under its whole name: write `%s.%s`, or \
                call the module `%s` with `import %s as %s`"
               module_name module_name name.name.node short module_name short
           else
             Printf.sprintf "`%s` is called `%s` in this file: write `%s.%s`"
               module_name imported.called imported.called name.name.node)
    | [] -> None
    | several ->
        let called =
          List.map (fun (_, (imported : imported)) -> imported.called) several
        in
        Some
          (Printf.sprintf "`%s` could be %s, which this file imports: write %s"
             qualifier.node
             (String.concat " or "
                (List.map
                   (fun (_, (imported : imported)) ->
                     Printf.sprintf "`%s`" imported.interface.module_name)
                   several))
             (String.concat " or "
                (List.map
                   (fun called ->
                     Printf.sprintf "`%s.%s`" called name.name.node)
                   called)))
  in
  let not_imported () =
    Diagnostics.fail qualifier.location
      ~hint:
        (match by_its_last_name with
        | Some hint -> hint
        | None when qualifier.node = "Tuple" && Names.mem "Pair" modules.imports
          ->
            (* [Tuple.first], as Elm calls it. *)
            Printf.sprintf
              "two values together are a pair, and its module is `Pair`: write \
               `Pair.%s`"
              name.name.node
        | None -> (
            match modules.example_of with
            | Some documented when Name_set.mem documented modules.standard ->
                "a standard library example can use only standard modules"
            | Some documented ->
                Printf.sprintf
                  "an example sees only the default imports and the module \
                   that it documents, `%s`"
                  documented
            | None ->
                Printf.sprintf
                  "a name of another module needs an import: write `import %s` \
                   above the first declaration of this file"
                  qualifier.node))
      (Printf.sprintf "the module `%s` is not imported" qualifier.node)
  in
  match Names.find_opt qualifier.node modules.imports with
  | Some imported ->
      Occurrences.record modules.occurrences qualifier
        (Module imported.interface.module_name);
      imported
  | None ->
      Names.iter
        (fun _ (imported : imported) ->
          if imported.interface.module_name = qualifier.node then
            Diagnostics.fail qualifier.location
              ~hint:
                (Printf.sprintf
                   "write `%s.%s`: the import gives the module that name, and \
                    it is its only name in this file"
                   imported.called name.name.node)
              (Printf.sprintf "`%s` is called `%s` in this file" qualifier.node
                 imported.called))
        modules.imports;
      if
        match modules.own with
        | Some own -> own = qualifier.node || ends_it own
        | None -> false
      then
        Diagnostics.fail qualifier.location
          ~hint:
            (Printf.sprintf
               "write `%s`: this file is the module `%s`, and its own names \
                stand without it"
               name.name.node (Option.get modules.own))
          "a module does not qualify its own names"
      else if Name_set.mem qualifier.node modules.standard then
        (* Only the default modules are imported without saying so, and a
           file of the library has to import even those itself. *)
        not_imported ()
      else if List.mem qualifier.node Loader.reserved then
        Diagnostics.fail qualifier.location
          ~hint:
            "the name is kept for the standard library, which has no such \
             module yet"
          (Printf.sprintf "the module `%s` does not exist yet" qualifier.node)
      else if
        List.mem_assoc qualifier.node primitive_types
        || Names.mem qualifier.node types
      then
        Diagnostics.fail qualifier.location
          ~hint:
            (match owner_of name.name.node with
            | Some owner when owner = qualifier.node ->
                Printf.sprintf
                  "`%s` is a constructor of `%s`, and a constructor is written \
                   on its own: `%s`"
                  name.name.node owner name.name.node
            | _ -> (
                match by_its_last_name with
                | Some hint -> hint
                | None ->
                    "only a module goes in front of a dot, as in `Shape.area` \
                     after `import Shape`"))
          (Printf.sprintf "`%s` is a type, not a module" qualifier.node)
      else not_imported ()

(* What a module exposes, for a hint: "`Shape` exposes the types `Shape` and
   `Size`". *)
let exposes (interface : interface) what names =
  match names with
  | [] ->
      Printf.sprintf "`%s` exposes no %s" interface.module_name
        (match what with
        | "value" -> "values or functions"
        | what -> what ^ "s")
  | [ only ] when what = "value" ->
      Printf.sprintf "`%s` exposes `%s`" interface.module_name only
  | names when what = "value" ->
      Printf.sprintf "`%s` exposes %s" interface.module_name (listed names)
  | names ->
      Printf.sprintf "`%s` exposes the %s %s" interface.module_name
        (plural (List.length names) what)
        (listed names)

(* The constructors that [interface] exposes. *)
let exposed_constructors (interface : interface) =
  Names.fold
    (fun name (constructor : constructor) found ->
      match Names.find_opt constructor.of_type interface.exposed_types with
      | Some true -> name :: found
      | Some false | None -> found)
    interface.constructors []
  |> List.rev

(* Fail because the module [interface] declares [name] and does not expose it.
   [what] says what the name is, where that is not plain. *)
let private_to (interface : interface) ?(what = "") (name : string Ast.located)
    =
  let module_name = interface.module_name in
  Diagnostics.fail name.location
    ~hint:
      (Printf.sprintf
         "%s`%s` is private to `%s`; to use it in another file, add it to the \
          list in `module %s exposing (…)`"
         what name.node module_name module_name)
    (Printf.sprintf "`%s` does not expose `%s`" module_name name.node)

(* What Elm, OCaml and Elixir call some functions of the standard library:
   the module and the name that a program may write, and the module and the
   name of the function here. A function that returns a [Bool] is also here
   by its name without the [?], which is how those languages write it. For
   [Option] and [Result], Rust and Gleam are here as well: Elixir has neither
   module, and those two have both under these names. *)
let other_names =
  [
    (("List", "min"), ("List", "minimum"));
    (("List", "max"), ("List", "maximum"));
    (("List", "head"), ("List", "first"));
    (("List", "hd"), ("List", "first"));
    (("List", "nth"), ("List", "at"));
    (("List", "contains"), ("List", "contains?"));
    (("List", "member"), ("List", "contains?"));
    (("List", "member?"), ("List", "contains?"));
    (("List", "mem"), ("List", "contains?"));
    (("List", "find_opt"), ("List", "find"));
    (("List", "any"), ("List", "any?"));
    (("List", "exists"), ("List", "any?"));
    (("List", "all"), ("List", "all?"));
    (("List", "for_all"), ("List", "all?"));
    (("List", "foldl"), ("List", "fold"));
    (("List", "fold_left"), ("List", "fold"));
    (("List", "reduce"), ("List", "fold"));
    (("List", "rev"), ("List", "reverse"));
    (("List", "concat"), ("List", "flatten"));
    (("List", "split_with"), ("List", "partition"));
    (("List", "combine"), ("List", "zip"));
    (("List", "is_empty"), ("List", "empty?"));
    (("List", "isEmpty"), ("List", "empty?"));
    (("Bytes", "size"), ("Bytes", "length"));
    (("Bytes", "get"), ("Bytes", "at"));
    (("String", "join"), ("List", "join"));
    (("String", "concat"), ("List", "join"));
    (("String", "contains"), ("String", "contains?"));
    (("String", "starts_with"), ("String", "starts_with?"));
    (("String", "startsWith"), ("String", "starts_with?"));
    (("String", "ends_with"), ("String", "ends_with?"));
    (("String", "endsWith"), ("String", "ends_with?"));
    (("String", "fromInt"), ("Int", "to_string"));
    (("String", "fromFloat"), ("Float", "to_string"));
    (("String", "fromChar"), ("Char", "to_string"));
    (("String", "from_char"), ("Char", "to_string"));
    (("String", "len"), ("String", "length"));
    (("String", "size"), ("String", "length"));
    (("String", "get"), ("String", "at"));
    (("String", "nth"), ("String", "at"));
    (("String", "char_at"), ("String", "at"));
    (("String", "charAt"), ("String", "at"));
    (("String", "left"), ("String", "take"));
    (("String", "drop_left"), ("String", "drop"));
    (("String", "dropLeft"), ("String", "drop"));
    (("String", "pad_left"), ("String", "pad_start"));
    (("String", "padLeft"), ("String", "pad_start"));
    (("String", "pad_leading"), ("String", "pad_start"));
    (("String", "padStart"), ("String", "pad_start"));
    (("String", "pad_right"), ("String", "pad_end"));
    (("String", "padRight"), ("String", "pad_end"));
    (("String", "pad_trailing"), ("String", "pad_end"));
    (("String", "padEnd"), ("String", "pad_end"));
    (("String", "toList"), ("String", "to_list"));
    (("String", "chars"), ("String", "to_list"));
    (("String", "to_chars"), ("String", "to_list"));
    (("String", "codepoints"), ("String", "to_list"));
    (("String", "to_charlist"), ("String", "to_list"));
    (("String", "fromList"), ("List", "to_string"));
    (("String", "from_list"), ("List", "to_string"));
    (("String", "of_list"), ("List", "to_string"));
    (("String", "from_chars"), ("List", "to_string"));
    (("String", "split_on_char"), ("String", "split"));
    (("String", "split_on"), ("String", "split"));
    (("String", "replace_all"), ("String", "replace"));
    (("String", "replaceAll"), ("String", "replace"));
    (("String", "strip"), ("String", "trim"));
    (("String", "trim_left"), ("String", "trim_start"));
    (("String", "trimLeft"), ("String", "trim_start"));
    (("String", "trim_leading"), ("String", "trim_start"));
    (("String", "trimStart"), ("String", "trim_start"));
    (("String", "lstrip"), ("String", "trim_start"));
    (("String", "trim_right"), ("String", "trim_end"));
    (("String", "trimRight"), ("String", "trim_end"));
    (("String", "trim_trailing"), ("String", "trim_end"));
    (("String", "trimEnd"), ("String", "trim_end"));
    (("String", "rstrip"), ("String", "trim_end"));
    (("String", "toUpper"), ("String", "to_upper"));
    (("String", "toUpperCase"), ("String", "to_upper"));
    (("String", "to_uppercase"), ("String", "to_upper"));
    (("String", "uppercase"), ("String", "to_upper"));
    (("String", "upcase"), ("String", "to_upper"));
    (("String", "toLower"), ("String", "to_lower"));
    (("String", "toLowerCase"), ("String", "to_lower"));
    (("String", "to_lowercase"), ("String", "to_lower"));
    (("String", "lowercase"), ("String", "to_lower"));
    (("String", "downcase"), ("String", "to_lower"));
    (("String", "toInt"), ("String", "to_int"));
    (("String", "to_integer"), ("String", "to_int"));
    (("Int", "parse"), ("String", "to_int"));
    (("Int", "from_string"), ("String", "to_int"));
    (("Int", "of_string"), ("String", "to_int"));
    (("Rational", "parse"), ("String", "to_rational"));
    (("Rational", "from_string"), ("String", "to_rational"));
    (("Rational", "from_int"), ("Int", "to_rational"));
    (("Int", "abs"), ("Numeric", "abs"));
    (("Rational", "abs"), ("Numeric", "abs"));
    (("Float", "abs"), ("Numeric", "abs"));
    (("String", "toFloat"), ("String", "to_float"));
    (("Float", "parse"), ("String", "to_float"));
    (("Float", "from_string"), ("String", "to_float"));
    (("Float", "of_string"), ("String", "to_float"));
    (("Char", "toCode"), ("Char", "to_int"));
    (("Char", "to_code"), ("Char", "to_int"));
    (("Char", "code"), ("Char", "to_int"));
    (("Char", "fromCode"), ("Int", "to_char"));
    (("Char", "from_code"), ("Int", "to_char"));
    (("Char", "from_int"), ("Int", "to_char"));
    (("Char", "chr"), ("Int", "to_char"));
    (("Char", "isDigit"), ("Char", "digit?"));
    (("Char", "is_digit"), ("Char", "digit?"));
    (("Char", "digit"), ("Char", "digit?"));
    (("Char", "isSpace"), ("Char", "whitespace?"));
    (("Char", "is_space"), ("Char", "whitespace?"));
    (("Char", "is_whitespace"), ("Char", "whitespace?"));
    (("Char", "whitespace"), ("Char", "whitespace?"));
    (("Option", "withDefault"), ("Option", "with_default"));
    (("Option", "value"), ("Option", "with_default"));
    (("Option", "unwrap_or"), ("Option", "with_default"));
    (("Option", "unwrap"), ("Option", "with_default"));
    (("Option", "andThen"), ("Option", "and_then"));
    (("Option", "flat_map"), ("Option", "and_then"));
    (("Option", "flatMap"), ("Option", "and_then"));
    (("Option", "bind"), ("Option", "and_then"));
    (("Option", "try"), ("Option", "and_then"));
    (("Option", "chain"), ("Option", "and_then"));
    (("Result", "withDefault"), ("Result", "with_default"));
    (("Result", "value"), ("Result", "with_default"));
    (("Result", "unwrap_or"), ("Result", "with_default"));
    (("Result", "unwrap"), ("Result", "with_default"));
    (("Result", "mapError"), ("Result", "map_error"));
    (("Result", "map_err"), ("Result", "map_error"));
    (("Result", "andThen"), ("Result", "and_then"));
    (("Result", "flat_map"), ("Result", "and_then"));
    (("Result", "flatMap"), ("Result", "and_then"));
    (("Result", "bind"), ("Result", "and_then"));
    (("Result", "try"), ("Result", "and_then"));
    (("Result", "chain"), ("Result", "and_then"));
    (("Pair", "fst"), ("Pair", "first"));
    (("Pair", "snd"), ("Pair", "second"));
  ]

(* What a program may look for in the standard library that is no one function
   there: the module and the name that it may write, and what to say. *)
let other_ways =
  let test_letters =
    "for ASCII letters, compare with a range, as in `'A' <= char and char <= \
     'Z'` or `'a' <= char and char <= 'z'`"
  in
  let round mode =
    Printf.sprintf
      "use `Float.round(x, ~mode = Rounding.%s)` for a Float or \
       `Float.round_to_int(x, ~mode = Rounding.%s)` for an Option<Int>"
      mode mode
  in
  let case_of_char name spellings =
    let hint =
      Printf.sprintf
        "changing case can give more than one character; write `char |> \
         Char.to_string() |> String.%s()`"
        name
    in
    List.map (fun spelling -> (("Char", spelling), hint)) spellings
  in
  let no_slice =
    "there is no slice: drop what comes before the part and take the part, as \
     in `text |> String.drop(~count = 2) |> String.take(~count = 3)` for the \
     three characters from position 2 on"
  in
  let no_reverse =
    "reverse the list of its characters: `text |> String.to_list() |> \
     List.reverse() |> List.to_string()`"
  in
  let no_empty = "compare it with the empty String: `text == \"\"`" in
  let no_lines =
    "split the text where a line ends: `String.split(text, ~separator = \
     \"\\n\")`"
  in
  let unicode_case name =
    Printf.sprintf "`String.%s` changes case for all of Unicode, not just ASCII"
      name
  in
  let no_capitalize =
    "`String.to_upper` changes the whole text, not just the first character"
  in
  [
    ( ("Bytes", "append"),
      "to join two byte sequences, write `Bytes.concat([left, right])`" );
    ( ("Bytes", "slice"),
      "to take three bytes starting at index 2, write `data |> \
       Bytes.drop(~count = 2) |> Bytes.take(~count = 3)`" );
    (("Rational", "add"), "write `left + right` to add fractions");
    (("Rational", "subtract"), "write `left - right` to subtract fractions");
    (("Rational", "multiply"), "write `left * right` to multiply fractions");
    (("Rational", "negate"), "write `-x` to negate a fraction");
    ( ("Rational", "from_ratio"),
      "use `Rational.divide(n, d)` for an `Option<Rational>`, or `n / d` when \
       `d` is known to be nonzero" );
    ( ("Rational", "power"),
      "use `x ^ n` or `Numeric.power(x, n)` for a checked power" );
    (("Float", "floor"), round "Floor");
    (("Float", "ceiling"), round "Ceiling");
    (("Float", "truncate"), round "Truncate");
    (("String", "slice"), no_slice);
    (("String", "sub"), no_slice);
    (("String", "substring"), no_slice);
    (("String", "reverse"), no_reverse);
    (("String", "is_empty"), no_empty);
    (("String", "isEmpty"), no_empty);
    (("String", "empty?"), no_empty);
    (("String", "lines"), no_lines);
    (("String", "uppercase_ascii"), unicode_case "to_upper");
    (("String", "lowercase_ascii"), unicode_case "to_lower");
    (("String", "capitalize"), no_capitalize);
    (("String", "capitalize_ascii"), no_capitalize);
  ]
  @ List.concat_map
      (fun owner ->
        List.map
          (fun name ->
            ( (owner, name),
              Printf.sprintf "write `import Order` and use `Order.%s`" name ))
          [ "min"; "max"; "clamp" ])
      [ "Int"; "Rational"; "Float"; "Numeric" ]
  @ List.map
      (fun name -> (("Char", name), test_letters))
      [
        "isUpper";
        "is_upper";
        "is_uppercase";
        "isLower";
        "is_lower";
        "is_lowercase";
        "isAlpha";
        "is_alpha";
        "is_alphabetic";
        "is_letter";
      ]
  @ case_of_char "to_upper"
      [ "toUpper"; "to_upper"; "to_uppercase"; "uppercase_ascii"; "upcase" ]
  @ case_of_char "to_lower"
      [ "toLower"; "to_lower"; "to_lowercase"; "lowercase_ascii"; "downcase" ]

let group_of_operation groups operation =
  List.find_map
    (fun (group, operations) ->
      if List.mem operation operations then Some group else None)
    (Names.bindings groups)

(* Both [now] and [C.now] can name the same operation. Give both entries
   the same name for coverage, and keep the other names in declaration
   order for a message about a missing answer. *)
let operation_origins groups ~write =
  Names.fold
    (fun _ operations origins ->
      let members = List.map write operations in
      List.fold_left2
        (fun origins op name ->
          Names.add op (Operation { name; members }) origins)
        origins operations members)
    groups Names.empty

let private_upper ~kind ~members (interface : interface)
    (name : string Ast.located) group =
  Diagnostics.fail name.location
    ~hint:
      (Printf.sprintf
         "the %s `%s` is private to `%s`; to expose it and its %s, add \
          `%s(..)` to the list in `module %s exposing (…)`"
         kind group interface.module_name members group interface.module_name)
    (Printf.sprintf "`%s` does not expose `%s`" interface.module_name name.node)

let private_group = private_upper ~kind:"effect group" ~members:"operations"
let private_capability = private_upper ~kind:"constraint" ~members:"function"

(* The operations of a group, or a message about the name after [uses]. *)
let offers_group (interface : interface) (name : string Ast.located) =
  match Names.find_opt name.node interface.exposed_groups with
  | Some operations -> operations
  | None
    when Names.mem name.node interface.private_groups && not interface.standard
    ->
      private_group interface name name.node
  | None ->
      Diagnostics.fail name.location
        ~hint:
          (if Names.mem name.node interface.exposed_types then
             Printf.sprintf "`%s` is a type of `%s`, not an effect group"
               name.node interface.module_name
           else
             exposes interface "effect group"
               (List.map fst (Names.bindings interface.exposed_groups)))
        (Printf.sprintf "the module `%s` has no effect group named `%s`"
           interface.module_name name.node)

let offers_capability (interface : interface) (name : string Ast.located) =
  match Names.find_opt name.node interface.exposed_capabilities with
  | Some member -> member
  | None
    when Names.mem name.node interface.private_capabilities
         && not interface.standard ->
      private_capability interface name name.node
  | None ->
      Diagnostics.fail name.location
        ~hint:
          (if Names.mem name.node interface.exposed_types then
             Printf.sprintf "`%s` is a type of `%s`, not a constraint" name.node
               interface.module_name
           else
             exposes interface "constraint"
               (List.map fst (Names.bindings interface.exposed_capabilities)))
        (Printf.sprintf "the module `%s` has no constraint named `%s`"
           interface.module_name name.node)

(* Fail unless [interface] exposes a value or a function called [name]. *)
let offers_value (interface : interface) (name : string Ast.located) =
  let module_name = interface.module_name in
  if name.node = "main" then
    Diagnostics.fail name.location
      ~hint:
        (Printf.sprintf
           "`main` is what a program runs, and it belongs to its own file; for \
            a value that other files use too, declare it in `%s` under another \
            name and expose that"
           module_name)
      "the `main` of a module cannot be used in another module";
  if not (Names.mem name.node interface.values) then
    if Name_set.mem name.node interface.private_values && not interface.standard
    then
      match group_of_operation interface.private_groups name.node with
      | Some group -> private_group interface name group
      | None -> (
          match
            List.find_opt
              (fun (_, member) -> member = name.node)
              (Names.bindings interface.private_capabilities)
          with
          | Some (group, _) -> private_capability interface name group
          | None -> private_to interface name)
    else
      Diagnostics.fail name.location
        ~hint:
          (match
             ( List.assoc_opt (module_name, name.node) other_names,
               List.assoc_opt (module_name, name.node) other_ways )
           with
          | Some (its_module, its_name), _ when interface.standard ->
              Printf.sprintf "the function is `%s.%s`" its_module its_name
          | None, Some what_to_write when interface.standard -> what_to_write
          | _ ->
              exposes interface "value"
                (List.map fst (Names.bindings interface.values)))
        (Printf.sprintf "the module `%s` has no value named `%s`" module_name
           name.node)

(* Fail unless [interface] exposes a type called [name]. *)
let offers_type (interface : interface) (name : string Ast.located) =
  let module_name = interface.module_name in
  if not (Names.mem name.node interface.exposed_types) then
    if Names.mem name.node interface.exposed_groups then
      Diagnostics.fail name.location
        ~hint:"an effect group goes after `uses`, not in place of a type"
        (Printf.sprintf "`%s` is an effect group of `%s`, not a type" name.node
           module_name)
    else if Names.mem name.node interface.exposed_capabilities then
      Diagnostics.fail name.location
        ~hint:"a constraint goes in a `where` clause, not in place of a type"
        (Printf.sprintf "`%s` is a constraint of `%s`, not a type" name.node
           module_name)
    else if Names.mem name.node interface.types && not interface.standard then
      private_to interface ~what:"the type " name
    else
      match Names.find_opt name.node interface.constructors with
      | Some constructor
        when Names.mem constructor.of_type interface.exposed_types ->
          Diagnostics.fail name.location
            ~hint:
              (Printf.sprintf
                 "`%s.%s` is a constructor, not a type; the type it belongs to \
                  is `%s.%s`"
                 module_name name.node module_name constructor.of_type)
            (Printf.sprintf "the module `%s` has no type named `%s`" module_name
               name.node)
      | Some _ | None ->
          Diagnostics.fail name.location
            ~hint:
              (exposes interface "type"
                 (List.map fst (Names.bindings interface.exposed_types)))
            (Printf.sprintf "the module `%s` has no type named `%s`" module_name
               name.node)

(* Fail unless [interface] exposes a constructor called [name]. *)
let offers_constructor (interface : interface) (name : string Ast.located) =
  let module_name = interface.module_name in
  let declared =
    match Names.find_opt name.node interface.constructors with
    | Some constructor
      when interface.standard
           && not (Names.mem constructor.of_type interface.exposed_types) ->
        None
    | declared -> declared
  in
  match declared with
  | Some constructor -> (
      match Names.find_opt constructor.of_type interface.exposed_types with
      | Some true -> ()
      | Some false ->
          Diagnostics.fail name.location
            ~hint:
              (Printf.sprintf
                 "`%s` exposes the type `%s` without its constructors, so only \
                  `%s` can build a value of it or take one apart; use the \
                  functions that `%s` exposes for that"
                 module_name constructor.of_type module_name module_name)
            (Printf.sprintf "the constructor `%s` is private to `%s`" name.node
               module_name)
      | None ->
          Diagnostics.fail name.location
            ~hint:
              (Printf.sprintf
                 "its type, `%s`, is private to `%s` too; to use it in another \
                  file, add `%s(..)` to the list in `module %s exposing (…)`"
                 constructor.of_type module_name constructor.of_type module_name)
            (Printf.sprintf "the constructor `%s` is private to `%s`" name.node
               module_name))
  | None ->
      Diagnostics.fail name.location
        ~hint:
          (if Names.mem name.node interface.exposed_types then
             Printf.sprintf "`%s` is a type of `%s`, not a constructor"
               name.node module_name
           else exposes interface "constructor" (exposed_constructors interface))
        (Printf.sprintf "the module `%s` has no constructor named `%s`"
           module_name name.node)

(* The first imported module, by the name the file calls it, of which
   [offers] holds. *)
let offering (modules : modules) offers =
  Names.fold
    (fun _ (imported : imported) found ->
      match found with
      | Some _ -> found
      | None -> if offers imported.interface then Some imported else None)
    modules.imports None

(* Host groups without operations can't be answered with a handler. The
   name in a conflict is the one this file uses, including for a listed group. *)
let initialization_hint modules group =
  let names owner name =
    match offering modules (fun i -> i.standard && i.module_name = owner) with
    | Some m when Names.mem name m.bare_upper -> (m.called, name)
    | Some m -> (m.called, m.called ^ "." ^ name)
    | None -> (owner, owner ^ "." ^ name)
  in
  let called, concurrent = names "Task" "Concurrent" in
  let _, listen = names "Http.Server" "Listen" in
  if group = Requirements.Group listen then
    "start the server inside the action of a `Cli.program`, not while defining \
     a value"
  else if group = Requirements.Group concurrent then
    Printf.sprintf
      "use `%s.simulate(fn () -> …)` for a pure simulation, or run the jobs \
       inside the action of a command-line program"
      called
  else
    "answer the operations with a `handle`, or store the function here and \
     call it inside a `fun` instead"

(* The import of a module as the file writes it, without what it lists:
   [import Geometry.Shape as Shape]. *)
let import_line (imported : imported) =
  let name = imported.interface.module_name in
  if imported.called = name then "import " ^ name
  else Printf.sprintf "import %s as %s" name imported.called

(* The functions that a program may call by a name without a module: the flat
   names that the standard library had once, and what other languages call
   the parts of a pair and the reading of a number. Each comes with the module
   of the function, and its name there. *)
let former_names =
  [
    ("int_to_string", ("Int", "to_string"));
    ("float_to_string", ("Float", "to_string"));
    ("fst", ("Pair", "first"));
    ("snd", ("Pair", "second"));
    ("int_of_string", ("String", "to_int"));
    ("parse_int", ("String", "to_int"));
    ("parseInt", ("String", "to_int"));
    ("float_of_string", ("String", "to_float"));
    ("parse_float", ("String", "to_float"));
    ("parseFloat", ("String", "to_float"));
  ]

(* What to say about a name that is not in scope and that an imported module
   exposes: it is written with the module, unless the import lists it. *)
let value_elsewhere (modules : modules) name =
  let exposing =
    Names.fold
      (fun _ (imported : imported) found ->
        if Names.mem name imported.interface.values then imported :: found
        else found)
      modules.imports []
    |> List.rev
  in
  match (exposing, List.assoc_opt name former_names) with
  | [ imported ], _ when modules.example_of <> None ->
      Some
        (Printf.sprintf "`%s` exposes `%s`: write `%s.%s`"
           imported.interface.module_name name imported.called name)
  | [ imported ], _ ->
      Some
        (Printf.sprintf
           "`%s` exposes `%s`: write `%s.%s`, or list it in the import, as in \
            `%s exposing (%s)`"
           imported.interface.module_name name imported.called name
           (import_line imported) name)
  | _ :: _ :: _, _ ->
      Some
        (Printf.sprintf "%s each expose a `%s`: write %s"
           (listed
              (List.map
                 (fun (imported : imported) -> imported.interface.module_name)
                 exposing))
           name
           (listed ~word:"or"
              (List.map
                 (fun (imported : imported) -> imported.called ^ "." ^ name)
                 exposing)))
  | [], Some (module_name, new_name)
    when match Names.find_opt module_name modules.imports with
         | Some imported -> Names.mem new_name imported.interface.values
         | None -> false ->
      Some (Printf.sprintf "the function is `%s.%s`" module_name new_name)
  | [], _ -> None

let upper_elsewhere modules name what offers =
  Option.map
    (fun (imported : imported) ->
      if modules.example_of <> None then
        Printf.sprintf "`%s` exposes the %s `%s`: write `%s.%s`"
          imported.interface.module_name what name imported.called name
      else
        Printf.sprintf
          "`%s` exposes the %s `%s`: write `%s.%s`, or list it in the import, \
           as in `%s exposing (%s)`"
          imported.interface.module_name what name imported.called name
          (import_line imported) name)
    (offering modules offers)

let type_elsewhere modules name =
  upper_elsewhere modules name "type" (fun interface ->
      Names.mem name interface.exposed_types)

let group_elsewhere modules name =
  upper_elsewhere modules name "effect group" (fun interface ->
      Names.mem name interface.exposed_groups)

let constructor_elsewhere modules name =
  Option.map
    (fun ((imported : imported), type_name) ->
      if modules.example_of <> None then
        Printf.sprintf "`%s` exposes the constructor `%s`: write `%s.%s`"
          imported.interface.module_name name imported.called name
      else
        Printf.sprintf
          "`%s` exposes the constructor `%s`: write `%s.%s`, or import its \
           type with its constructors, as in `%s exposing (%s(..))`"
          imported.interface.module_name name imported.called name
          (import_line imported) type_name)
    (Names.fold
       (fun _ (imported : imported) found ->
         match (found, Names.find_opt name imported.interface.constructors) with
         | Some _, _ | None, None -> found
         | None, Some constructor -> (
             match
               Names.find_opt constructor.of_type
                 imported.interface.exposed_types
             with
             | Some true -> Some (imported, constructor.of_type)
             | Some false | None -> None))
       modules.imports None)

(* The name that the tables of a file hold a type, a constructor or a value
   of another module under: the name alone where the import lists it, and
   otherwise the way [name] is written. Each fails if the module is not
   imported, or does not expose such a name. *)
let upper_key (imported : imported) (name : Ast.qualified) =
  if Names.mem name.name.node imported.bare_upper then name.name.node
  else Ast.qualified_source name

let type_key modules ~types ~owner_of (name : Ast.qualified) =
  let imported = module_of modules ~types ~owner_of name in
  offers_type imported.interface name.name;
  upper_key imported name

let constructor_key modules ~types ~owner_of (name : Ast.qualified) =
  let imported = module_of modules ~types ~owner_of name in
  offers_constructor imported.interface name.name;
  if Names.mem name.name.node imported.bare_constructors then name.name.node
  else Ast.qualified_source name

let value_key modules ~types ~owner_of (name : Ast.qualified) =
  let imported = module_of modules ~types ~owner_of name in
  offers_value imported.interface name.name;
  Ast.qualified_source name

let group_in_scope modules groups name =
  Names.mem name groups || Names.mem name modules.bare_groups

(* A written requirement is a bound on one invocation, not the start
   of the type to its right. Combining several variables in an output is
   unambiguous. Splitting a callback's needs between two unknown allowances
   would not have a least answer. *)
let resolve_requirements ~modules ~groups ~types ~owner_of ~effect_variable
    ~context uses =
  (* In a suggested fix keep the groups as written, including module aliases. *)
  let with_one_variable name =
    List.filter
      (function
        | Ast.EffectVariable variable -> variable.node = name
        | Group _ | QualifiedGroup _ -> true)
      uses
  in
  let check_pair (name : string Ast.located) (previous, _) =
    match (previous, context) with
    | Requirements.Group _, _ | _, `Output -> ()
    | Parameter (other, _), `Bound parameter ->
        Diagnostics.fail name.location
          ~hint:
            (Printf.sprintf
               "use at most one effect variable here, as in `%s fits (%s)`"
               parameter
               (Ast.requirements_source (with_one_variable other)))
          (Printf.sprintf
             "the right side of `fits` can't include both `%s` and `%s`" other
             name.node)
    | Parameter (other, _), `Input (enclosing, show) ->
        (* A local signature can name a union fixed entirely by the
           enclosing call. It makes no choice of its own. *)
        if not (Names.mem other enclosing && Names.mem name.node enclosing) then
          Diagnostics.fail name.location
            ~hint:
              (Printf.sprintf "use one effect variable here, as in `%s`"
                 (show (with_one_variable other)))
            (Printf.sprintf
               "Midnite can't tell whether this callback's requirements belong \
                to `%s` or `%s`"
               other name.node)
  in
  let add earlier item =
    let group, location =
      match item with
      | Ast.Group name ->
          if not (group_in_scope modules groups name.node) then
            Diagnostics.fail name.location
              ~hint:
                (if
                   Names.mem name.node types
                   || List.mem_assoc name.node primitive_types
                 then
                   Printf.sprintf "`%s` is a type, not an effect group"
                     name.node
                 else
                   Option.value
                     (group_elsewhere modules name.node)
                     ~default:
                       "a group is declared with `effect`, as in `effect Time \
                        = fun now() : Int end`")
              (Printf.sprintf "there is no effect group named `%s`" name.node);
          Occurrences.record modules.occurrences name
            (Member (Names.find_opt name.node modules.bare_groups));
          (Requirements.Group name.node, name.location)
      | Ast.QualifiedGroup name ->
          let imported = module_of modules ~types ~owner_of name in
          ignore (offers_group imported.interface name.name);
          Occurrences.record modules.occurrences name.name
            (Member (Some imported.interface.module_name));
          ( Requirements.Group (upper_key imported name),
            Location.merge name.qualifier.location name.name.location )
      | Ast.EffectVariable name ->
          let group = effect_variable name in
          if not (List.mem_assoc group earlier) then
            List.iter (check_pair name) earlier;
          (group, name.location)
    in
    (match List.assoc_opt group earlier with
    | Some first ->
        Diagnostics.fail location
          ~related:[ Diagnostics.related first "first listed here" ]
          ~hint:"remove one of the two"
          (Printf.sprintf "`%s` is listed twice in this `%s`"
             (Requirements.name group)
             (match context with `Bound _ -> "fits" | _ -> "uses"))
    | None -> ());
    (group, location) :: earlier
  in
  List.rev (List.fold_left add [] uses)

let resolve_uses ~modules ~groups ~types ~owner_of ~effect_variable ~context at
    uses =
  let labels =
    resolve_requirements ~modules ~groups ~types ~owner_of ~effect_variable
      ~context uses
  in
  let promise =
    match labels with
    | [] -> at
    | (_, first) :: rest ->
        List.fold_left
          (fun span (_, next) -> Location.merge span next)
          first rest
  in
  Uses (List.map fst labels, Some promise)

let unknown_effect_variable (name : string Ast.located) =
  Diagnostics.fail name.location
    ~hint:
      (Printf.sprintf
         "name an effect group here, or introduce `%s` in the signature of a \
          `fun`"
         name.node)
    (Printf.sprintf "there is no effect variable named `%s` in scope" name.node)

(* The type an annotation spells. [variable] says what a type variable means
   where the annotation is written, and [in_a_type] is whether that is in a
   [type] declaration, where a type variable is a parameter of the type. *)
let rec resolve_type ?(in_a_type = false) ?(positive = true)
    ?(invariant = false) ?(enclosing = Names.empty) ~modules
    ~(types : declared Names.t) ~owner_of ~groups ~effect_variable ~variable
    (annotation : Ast.type_expr) : Types.t =
  let resolve =
    resolve_type ~in_a_type ~modules ~types ~owner_of ~groups ~effect_variable
      ~enclosing ~variable
  in
  let resolve_type = resolve ~positive ~invariant in
  let is_a_type name =
    List.mem_assoc name primitive_types || Names.mem name types
  in
  match annotation.node with
  | TypeName (written, arguments) ->
      let name = written.node in
      let takes =
        match Names.find_opt name types with
        | Some declared ->
            Occurrences.record modules.occurrences written
              (Member declared.from_module);
            List.length declared.parameters
        | None when List.mem_assoc name primitive_types -> 0
        | None ->
            Diagnostics.fail annotation.location
              ~hint:
                (match (owner_of name, type_elsewhere modules name) with
                | Some owner, _ ->
                    Printf.sprintf
                      "`%s` is a constructor, not a type; the type it belongs \
                       to is `%s`"
                      name owner
                | None, Some elsewhere -> elsewhere
                | None, None when group_in_scope modules groups name ->
                    Printf.sprintf
                      "`%s` is an effect group, not a type: write it after \
                       `uses`"
                      name
                | None, None -> (
                    match name with
                    | _
                      when List.mem_assoc name intrinsic_constraints
                           || name = "Comparable" ->
                        Printf.sprintf
                          "`%s` is a constraint, not a type; use a type \
                           variable and write `where a : %s`"
                          name name
                    | "Character" | "Rune" ->
                        "the type of one character is `Char`"
                    | "Str" | "Text" -> "the type of a string is `String`"
                    | "Array" | "Vec" | "Vector" | "Seq" | "Sequence" ->
                        "the type of a list is `List`, as in `List<Int>`"
                    | ("Maybe" | "Optional") when Names.mem "Option" types ->
                        "the type of a value that may not be there is \
                         `Option`, as in `Option<Int>`"
                    | "Either" when Names.mem "Result" types ->
                        "the type of a value or the reason there is none is \
                         `Result`, as in `Result<Int, String>`"
                    | ("Tuple" | "Tuple2") when Names.mem "Pair" types ->
                        "the type of two values together is `Pair`, as in \
                         `Pair<Int, String>`"
                    | _ ->
                        "the built-in types are `Int`, `Rational`, `Float`, \
                         `Bool`, `String`, `Char`, `Bytes` and `List`; any \
                         other type is declared with `type`"))
              (Printf.sprintf "there is no type named `%s`" name)
      in
      let given = List.length arguments in
      if takes = 0 && given > 0 then
        Diagnostics.fail annotation.location
          ~hint:(Printf.sprintf "write `%s` on its own" name)
          (Printf.sprintf "`%s` takes no type arguments, but this gives it %d"
             name given);
      if given = 0 && takes > 0 then
        Diagnostics.fail annotation.location
          ~hint:
            (Printf.sprintf
               "say what it holds, as in `%s<%s>`; %s, as in `%s<%s>`" name
               (String.concat ", " (List.init takes (fun _ -> "Int")))
               (if in_a_type then "a parameter of the type will do as well"
                else "in the signature of a `fun` a type variable will do")
               name
               (String.concat ", "
                  (List.init takes (fun index ->
                       String.make 1 (Char.chr (Char.code 'a' + (index mod 26)))))))
          (Printf.sprintf "`%s` takes %d type %s, but none is given here" name
             takes (plural takes "argument"));
      if given <> takes then
        Diagnostics.fail annotation.location
          (Printf.sprintf "`%s` takes %d type %s, but this gives it %d" name
             takes (plural takes "argument") given);
      let arguments =
        List.mapi
          (fun i argument ->
            let invariant = invariant || not (covariant types name i) in
            resolve ~positive ~invariant argument)
          arguments
      in
      Option.value
        (List.assoc_opt name primitive_types)
        ~default:(Named (name, arguments))
  | TypeVariable name when is_a_type (String.capitalize_ascii name) ->
      (* A lowercase name is a type variable, so [int] would quietly make a
         function generic. *)
      Diagnostics.fail annotation.location
        ~hint:
          (Printf.sprintf "type names start with an uppercase letter, like `%s`"
             (String.capitalize_ascii name))
        (Printf.sprintf "expected a type, but found the name `%s`" name)
  | TypeVariable name -> variable (Ast.mk annotation.location name)
  | TypeFunction (params, uses, result) ->
      let show uses =
        Ast.type_expr_source
          { annotation with node = TypeFunction (params, uses, result) }
      in
      let params =
        List.map (resolve ~invariant ~positive:(not positive)) params
      in
      let invocation =
        resolve_uses ~modules ~types ~owner_of ~groups ~effect_variable
          ~context:
            (if positive && not invariant then `Output
             else `Input (enclosing, show))
          annotation.location uses
      in
      Function (params, invocation, resolve_type result)
  | TypeQualified (name, arguments) ->
      (* A type of another module, under the name the file has it by. *)
      let key = type_key modules ~types ~owner_of name in
      resolve_type
        {
          annotation with
          node = TypeName (Ast.mk name.name.location key, arguments);
        }

let use_effect_variable env name (group : Requirements.group Ast.located) =
  Occurrences.record env.modules.occurrences name (Binding group.location);
  group.node

let use_type_variable env name variable =
  Occurrences.record env.modules.occurrences name
    (Binding variable.introduced_at);
  variable.variable

(* The type that [annotation] spells where [env] is in scope. *)
let annotated_type ?(positive = true) ?effect_variable env ~variable annotation
    =
  let effect_variable =
    match effect_variable with
    | Some introduce -> introduce
    | None -> (
        fun (name : string Ast.located) ->
          match Names.find_opt name.node env.effect_variables with
          | Some group -> use_effect_variable env name group
          | None -> unknown_effect_variable name)
  in
  resolve_type ~modules:env.modules ~types:env.types ~groups:env.groups
    ~effect_variable ~positive ~enclosing:env.effect_variables
    ~owner_of:(fun name ->
      Option.map
        (fun (constructor : constructor) -> constructor.of_type)
        (Names.find_opt name env.constructors))
    ~variable annotation

(* The type that a constructor in scope belongs to. *)
let owner_in env name =
  Option.map
    (fun (constructor : constructor) -> constructor.of_type)
    (Names.find_opt name env.constructors)

(* [expr], with a name of another module written as the name that [env] holds
   it under: [Shape.area] is a value called ["Shape.area"], and [Shape.Circle]
   is the constructor ["Circle"] if the import lists the type with [(..)].
   From there on, such a name is checked like any other. *)
let unqualified env (expr : Ast.expr) : Ast.expr =
  let owner_of = owner_in env in
  match expr.node with
  | QualifiedVar name ->
      {
        expr with
        node =
          Var
            (Ast.mk name.name.location
               (value_key env.modules ~types:env.types ~owner_of name));
      }
  | QualifiedConstructor name ->
      {
        expr with
        node =
          Constructor
            (Ast.mk name.name.location
               (constructor_key env.modules ~types:env.types ~owner_of name));
      }
  | _ -> expr

(* The same for a pattern. *)
let unqualified_pattern env (pattern : Ast.pattern) : Ast.pattern =
  match pattern.node with
  | PatternQualified (name, arguments) ->
      let key =
        constructor_key env.modules ~types:env.types ~owner_of:(owner_in env)
          name
      in
      {
        pattern with
        node =
          PatternConstructor
            ( Ast.mk
                (Location.merge name.qualifier.location name.name.location)
                key,
              arguments );
      }
  | _ -> pattern

(* What a type variable means in the annotation of a value or of an [fn]
   parameter: the variable of that name in scope. Only the signature of a
   [fun] introduces one. *)
let type_variable_in_scope env ~hint (name : string Ast.located) =
  match Names.find_opt name.node env.type_variables with
  | Some variable -> use_type_variable env name variable
  | None ->
      Diagnostics.fail name.location ~hint
        (Printf.sprintf "there is no type variable named `%s` in scope"
           name.node)

(* How to state, in the signature that introduced the type variable [name],
   that it has [need]. *)
let where_advice env name need =
  let stated = Printf.sprintf "%s : %s" name (constraint_name need) in
  match Names.find_opt name env.type_variables with
  | Some { owner; owner_has_where = true; _ } ->
      Printf.sprintf "add `%s` to the `where` clause of `%s`" stated owner
  | Some { owner; _ } ->
      Printf.sprintf "add `where %s` to the signature of `%s`" stated owner
  | None ->
      Printf.sprintf "state `%s` in the `where` clause of its signature" stated

(* The constraint that [name] spells. *)
let resolve_constraint env (name : Ast.constraint_name) : Types.need =
  match name with
  | QualifiedConstraint qualified ->
      let imported =
        module_of env.modules ~types:env.types ~owner_of:(owner_in env)
          qualified
      in
      ignore (offers_capability imported.interface qualified.name);
      Occurrences.record env.modules.occurrences qualified.name
        (Member (Some imported.interface.module_name));
      if qualified.name.node = "Comparable" then Comparable
      else Custom (upper_key imported qualified)
  | Constraint { node; _ } when List.mem_assoc node intrinsic_constraints ->
      List.assoc node intrinsic_constraints
  | Constraint ({ node = "Comparable"; _ } as name) ->
      (* The built-in constraint has one declaration, even in a file
         that doesn't import its comparison function. *)
      Occurrences.record env.modules.occurrences name (Member (Some "Order"));
      Comparable
  | Constraint ({ node; _ } as name) when Names.mem node env.capabilities ->
      let member = Names.find node env.capabilities in
      let from = imported_from (Names.find member env.names) in
      Occurrences.record env.modules.occurrences name (Member from);
      Custom node
  | Constraint ({ node = other; _ } as name) ->
      Diagnostics.fail name.location
        ~hint:
          (match other with
          | "Ord" | "PartialOrd" | "Ordered" | "Orderable" ->
              "use `Comparable` to compare values with `<`, `<=`, `>` or `>=`"
          | "Equal" | "PartialEq" | "Equatable" | "Eql" ->
              "use `Eq` to test values for equality"
          | _
            when List.mem_assoc other primitive_types
                 || Names.mem other env.types ->
              Printf.sprintf
                "`%s` is a type, not a constraint; the built-in constraints \
                 are `Eq`, `Comparable`, `Numeric`, `Exact` and `Fractional`"
                other
          | _ ->
              Option.value
                (upper_elsewhere env.modules other "constraint"
                   (fun interface ->
                     Names.mem other interface.exposed_capabilities))
                ~default:
                  "the built-in constraints are `Eq`, `Comparable`, `Numeric`, \
                   `Exact` and `Fractional`; declare another with `constraint` \
                   or import it")
        (Printf.sprintf "there is no constraint named `%s`" other)

(* What to say where the function [name], whose name ends in [?], returns
   something other than a [Bool]. *)
let predicate_hint name =
  Printf.sprintf
    "a function whose name ends in `?` answers with `True` or `False`; leave \
     the `?` out of the name if `%s` is meant to return something else"
    name

(* What the signature of the [fun] called [name] states: the type of each
   parameter and of the result, where it is written, and the type variables in
   scope in the body. A type variable that is not in scope yet is introduced
   here, as a variable that stands for any type while the body is checked, or
   for any type that meets the constraint the [where] clause states for it.

   A name that ends in [?] states the result as well: it is a [Bool], as if
   the signature said so, and a return type that says something else is an
   error. *)
let signature ?(operation = false) ?parameter env ~level
    (name : string Ast.located) (params : Ast.param list) uses return_type
    (constraints : Ast.constraint_decl list) =
  let scope = ref env.type_variables in
  let effects = ref env.effect_variables in
  let introduce kind (written : string Ast.located) =
    if operation then begin
      let kind, hint =
        match kind with
        | `Type ->
            ( "type",
              Printf.sprintf "replace `%s` with a specific type, such as `Int`"
                written.node )
        | `Effect ->
            ( "effect",
              "list effect groups after `uses`, or leave out `uses` for a pure \
               function" )
      in
      Diagnostics.fail written.location ~hint
        (Printf.sprintf "the operation `%s` can't use the %s variable `%s`"
           name.node kind written.node)
    end;
    match List.rev env.inside with
    | [] -> ()
    | outer :: _ ->
        let reserve names =
          Some
            (Name_set.add written.node
               (Option.value names ~default:Name_set.empty))
        in
        env.local_variables := Names.update outer reserve !(env.local_variables)
  in
  let effect_variable (written : string Ast.located) =
    match Names.find_opt written.node !effects with
    | Some group -> use_effect_variable env written group
    | None ->
        introduce `Effect written;
        let group =
          Ast.mk written.location
            (Requirements.Parameter (written.node, name.node))
        in
        effects := Names.add written.node group !effects;
        use_effect_variable env written group
  in
  let variable (written : string Ast.located) =
    match Names.find_opt written.node !scope with
    | Some variable -> use_type_variable env written variable
    | None ->
        introduce `Type written;
        let variable =
          Types.rigid env.variables ~level ~owner:name.node written.node
        in
        let introduced_at = Option.value parameter ~default:written.location in
        let binding =
          {
            variable;
            introduced_at;
            owner = name.node;
            owner_has_where = constraints <> [];
          }
        in
        scope := Names.add written.node binding !scope;
        use_type_variable env written binding
  in
  let stated ~positive annotation =
    Option.map
      (annotated_type ~positive ~effect_variable env ~variable)
      annotation
  in
  let params =
    List.map
      (fun (param : Ast.param) -> stated ~positive:false param.annotation)
      params
  in
  let invocation =
    match (uses, return_type) with
    | [], None -> None
    | [], Some (ty : Ast.type_expr) -> Some (Uses ([], Some ty.location))
    | _ ->
        Some
          (resolve_uses ~modules:env.modules ~types:env.types
             ~owner_of:(owner_in env) ~groups:env.groups ~effect_variable
             ~context:`Output name.location uses)
  in
  let result =
    match (stated ~positive:true return_type, return_type) with
    | Some written, Some (annotation : Ast.type_expr)
      when Ast.is_predicate name.node ->
        (match resolve written with
        | Named ("Bool", []) -> ()
        | _ ->
            Diagnostics.fail annotation.location
              ~hint:(predicate_hint name.node)
              (Printf.sprintf
                 "`%s` ends in `?`, so it returns a Bool, but it is declared \
                  to return %s"
                 name.node (a written)));
        Some written
    | None, _ when Ast.is_predicate name.node -> Some Types.bool
    | result, _ -> result
  in
  (* A bound can only refer to variables already in scope. In particular a
     misspelling in [fits] never introduces an unconstrained allowance. *)
  let bound_variable (written : string Ast.located) =
    match Names.find_opt written.node !effects with
    | Some group -> use_effect_variable env written group
    | None ->
        Diagnostics.fail written.location
          ~hint:
            (if Names.mem written.node !scope then
               Printf.sprintf
                 "`%s` is a type variable; use `fits` with an effect variable \
                  from `uses`"
                 written.node
             else
               Printf.sprintf
                 "list `%s` in a `uses` clause before using it in `fits`"
                 written.node)
          (Printf.sprintf
             "there is no effect variable named `%s` in the signature of `%s`"
             written.node name.node)
  in
  let limits = ref [] in
  let check_bound (written : string Ast.located)
      (allowance : Ast.requirement list Ast.located) =
    let at = Location.merge written.location allowance.location in
    let parameter = bound_variable written in
    (match parameter with
    | Requirements.Parameter (_, owner) when owner <> name.node ->
        Diagnostics.fail written.location
          ~hint:
            (Printf.sprintf
               "move this `fits` bound to the `where` clause of `%s`" owner)
          (Printf.sprintf "the effect variable `%s` belongs to `%s`, not `%s`"
             written.node owner name.node)
    | _ -> ());
    let allowance =
      resolve_requirements ~modules:env.modules ~types:env.types
        ~owner_of:(owner_in env) ~groups:env.groups
        ~effect_variable:bound_variable ~context:(`Bound written.node)
        allowance.node
      |> List.map fst
    in
    match
      List.find_opt
        (fun (limit : Effects.limit) ->
          limit.parameter = parameter
          && List.sort compare limit.allowance = List.sort compare allowance)
        !limits
    with
    | Some first ->
        Diagnostics.fail at
          ~related:[ Diagnostics.related first.at "first stated here" ]
          ~hint:"remove one of the two"
          (Printf.sprintf "this bound on `%s` is stated twice" written.node)
    | None -> limits := { Effects.parameter; allowance; at } :: !limits
  in
  ignore
    (List.fold_left
       (fun earlier -> function
         | Ast.Fits { variable; allowance } ->
             check_bound variable allowance;
             earlier
         | Ast.TypeConstraint { variable = written; constraint_name = named } ->
             let variable =
               match Names.find_opt written.node !scope with
               | Some binding when binding.owner = name.node ->
                   use_type_variable env written binding
               | Some { owner; _ } ->
                   (* It is a promise that the enclosing function made to its own
                  callers, and nothing here can add to it. *)
                   Diagnostics.fail written.location
                     ~hint:
                       (where_advice env written.node
                          (resolve_constraint env named))
                     (Printf.sprintf
                        "the type variable `%s` belongs to `%s`, not `%s`"
                        written.node owner name.node)
               | None ->
                   Diagnostics.fail written.location
                     ~hint:
                       (Printf.sprintf
                          "use `%s` in a parameter type or the return type of \
                           `%s`, or remove this constraint"
                          written.node name.node)
                     (Printf.sprintf
                        "there is no type variable named `%s` in the signature \
                         of `%s`"
                        written.node name.node)
             in
             let need = resolve_constraint env named in
             let at =
               Location.merge written.location
                 (Ast.constraint_source named).location
             in
             (match
                List.find_opt
                  (fun (name, stated, _) ->
                    name = written.node
                    && (Types.covers [ stated ] need
                       || Types.covers [ need ] stated))
                  earlier
              with
             | Some (_, stated, first) ->
                 Diagnostics.fail at
                   ~related:[ Diagnostics.related first "earlier constraint" ]
                   ~hint:
                     (if stated = need then "remove one of the two"
                      else
                        let stronger, weaker =
                          if Types.covers [ stated ] need then (stated, need)
                          else (need, stated)
                        in
                        Printf.sprintf "`%s` includes `%s`; keep `%s : %s`"
                          (constraint_name stronger) (constraint_name weaker)
                          written.node (constraint_name stronger))
                   (Printf.sprintf "`%s` already has this constraint"
                      written.node)
             | None -> ());
             Types.add_need variable need;
             (written.node, need, at) :: earlier)
       [] constraints);
  (!scope, !effects, params, invocation, result, List.rev !limits)

(* The type of a [fun] whose signature leaves nothing out. That is its type
   for everyone, whatever its body turns out to be, so it is known before
   anything is checked and the function can be used at more than one type even
   inside its own definition. *)
let declared_type ?invocation env (name : string Ast.located) params uses
    return_type constraints =
  let _, _, params, stated, result, limits =
    signature env ~level:(env.level + 1) name params uses return_type
      constraints
  in
  match (result, match stated with Some _ -> stated | None -> invocation) with
  | Some result, Some invocation when List.for_all Option.is_some params ->
      let ty = Function (List.filter_map Fun.id params, invocation, result) in
      Types.generalize ~level:env.level ty;
      Some
        (match invocation with
        | Uses _ -> Effects.declared ~owner:name.node ~limits ty
        | Row _ -> Effects.plain ty)
  | _ -> None

(* What [name] refers to: a declaration in scope. *)
let lookup (env : env) name : binding option =
  Option.map
    (fun (entry : entry) -> entry.binding)
    (Names.find_opt name env.names)

let defined_here at = [ Diagnostics.related at "defined here" ]

let imported_here at name from =
  [ Diagnostics.related at (Printf.sprintf "imports `%s` from `%s`" name from) ]

let definition at name = function
  | None -> defined_here at
  | Some from -> imported_here at name from

(* Fail if [name] is already in scope. A name in a pattern gets a hint of its
   own: in some languages it would compare with the value in scope. So does
   one that a pattern takes from a field, [as_field]: the part can be called
   something else. *)
let ensure_new ?(in_pattern = false) ?(in_binding = false) ?(as_field = false)
    (env : env) (name : string Ast.located) =
  match Names.find_opt name.node env.names with
  | None -> ()
  | Some existing ->
      Diagnostics.fail name.location
        ~related:
          (definition existing.defined_at name.node (imported_from existing))
        ~hint:
          (if as_field then
             Printf.sprintf
               "give the field's value another name, as in `%s = other`"
               name.node
           else if in_binding then "give this part another name"
           else if in_pattern then
             Printf.sprintf
               "to test for equality with `%s`, match another name and compare \
                the two in the branch"
               name.node
           else "give this definition a different name")
        (Printf.sprintf "`%s` is already defined" name.node)

(* The exact binding token need not span the whole pattern used in messages. *)
let bind_name ?parameters ?defined_at (env : env) (name : string Ast.located)
    binding origin =
  {
    env with
    names =
      Names.add name.node
        {
          binding;
          defined_at = Option.value ~default:name.location defined_at;
          origin;
          source = Local name;
          parameters;
        }
        env.names;
  }

let declare_value env (name : string Ast.located) ty =
  if name.node <> Ast.unused then
    Core.define ~scope:Lexical env.core name Value ty;
  Occurrences.declare env.modules.occurrences name ~typ:ty

let bind ?parameters ?defined_at env (name : string Ast.located) ty origin =
  if Option.is_none parameters then declare_value env name ty;
  bind_name ?parameters ?defined_at env name (Value (Effects.plain ty)) origin

let bind_parameter env (name : string Ast.located) ty origin =
  if name.node = Ast.unused then env
  else begin
    ensure_new env name;
    bind env name ty origin
  end

let bind_params env params types =
  List.fold_left2
    (fun env (param : Ast.param) ty ->
      bind_parameter env param.name ty
        (if Option.is_none param.annotation then Parameter else Stated))
    env params types

let check_named_parameters (fn : unfinished) =
  List.iter
    (fun (param : Ast.param) ->
      let name = param.name in
      if param.named && not (Ast.mentions name.node fn.body) then
        Diagnostics.fail name.location
          ~hint:
            (Printf.sprintf
               "use `%s` in the body, or remove `~%s` from `%s` and its calls"
               name.node name.node fn.name.node)
          (Printf.sprintf
             "`%s` requires a named argument `~%s` but never uses it"
             fn.name.node name.node))
    fn.params

(* How an operator's operands and result are typed. *)
type rule =
  | Fixed of Types.t * Types.t
      (** Both operands have the first type; result is the second. *)
  | Preserving  (** Two operands and the result share one numeric type. *)
  | Power  (** A numeric base and an integer exponent. *)
  | Quotient of Types.need * Types.t
      (** The operands independently meet the need. The result type is fixed. *)
  | Equality  (** Operands of the same type, whatever it is. *)
  | Ordering  (** Two values of the same [Comparable] type. *)
  | In_front
      (** An element on the left and a list of such elements on the right; the
          result is a list of the same type. *)
  | Appended  (** Two lists of one type; the result is another. *)

let rule_of (op : Ast.binary_op) =
  match op with
  | Add | Sub | Mul -> Preserving
  | Pow -> Power
  | DivExact -> Quotient (Exact, Rational)
  | DivFloat -> Quotient (Numeric, Float)
  | Div | Mod -> Fixed (Int, Int)
  | And | Or -> Fixed (Types.bool, Types.bool)
  | Concat -> Fixed (String, String)
  | Eq | NotEq -> Equality
  | Lt | LtEq | Gt | GtEq -> Ordering
  | Cons -> In_front
  | Append -> Appended

let requirements env = Evidence.requirements env.instances

(* As for a field read, look up the nominal declaration, not just the
   spelling. A type declared by another module cannot confer this proof. *)
let nonzero_payload env ty =
  match resolve ty with
  | Named ((("NonZero" | "NonZero.NonZero") as name), [ inner ])
    when (Names.find name env.types).from_module = Some "NonZero" ->
      Some inner
  | _ -> None

let int_to_rational = "convert this Int with `Int.to_rational(…)`"

(* Only a scalar can be a number. Don't expand the parts of e.g. a nested
   pair just to decide whether to offer an arithmetic conversion. *)
let number_for_hint ty =
  match resolve ty with
  | Variable _ as ty -> Types.for_diagnostic ty
  | other -> other

let is_number = function Int | Rational | Float -> true | _ -> false

(* The result of [/] doesn't say what either operand was. Only suggest a
   different operator if it accepts those operands, including the wrapper. *)
let quotient_hint env (expr : Ast.expr) expected =
  match expr.node with
  | Binary (DivExact, left, right) -> (
      let open Option in
      let ( let* ) = bind in
      let* right = Core.inferred_type env.core right in
      let payload = nonzero_payload env right in
      match expected with
      | Int ->
          let* left = Core.inferred_type env.core left in
          let integer = Types.can_unify ~requirements:(requirements env) Int in
          if integer left && integer (value payload ~default:right) then
            Some
              "`/` gives a Rational; use `div` for an Int quotient rounded down"
          else None
      | Float when is_none payload ->
          Some "`/` gives a Rational; use `/.` for a Float"
      | _ -> None)
  | _ -> None

(* The characters of [text], which is UTF-8. *)
let characters_of text =
  let rec from index found =
    if index >= String.length text then List.rev found
    else
      let decoded = String.get_utf_8_uchar text index in
      from
        (index + Uchar.utf_decode_length decoded)
        (Uchar.utf_decode_uchar decoded :: found)
  in
  from 0 []

(* What to say of [character], written between the quotes of a [Char] where a
   [String] is needed. *)
let between_double_quotes character =
  let text = Buffer.create 4 in
  Buffer.add_utf_8_uchar text character;
  Printf.sprintf "a String is written between double quotes: `%s`"
    (Token.string_literal (Buffer.contents text))

(* What to say of [text], written between the quotes of a [String] where a
   [Char] is needed. *)
let between_single_quotes text =
  match characters_of text with
  | [ only ] ->
      Printf.sprintf "a Char is written between single quotes: `%s`"
        (Token.char_literal only)
  | characters ->
      Printf.sprintf "a Char is exactly one character, and this String holds %s"
        (match List.length characters with
        | 0 -> "none"
        | count -> string_of_int count)

(* What to write for [expr], a literal between the quotes of a [Char] where a
   [String] is needed, or the other way around. *)
let quotes_hint (expr : Ast.expr) ~expected ~actual =
  match (expr.node, resolve expected, resolve actual) with
  | Char character, String, Char -> Some (between_double_quotes character)
  | String text, Char, String -> Some (between_single_quotes text)
  | _ -> None

(* How to convert [expr] explicitly when a related type is needed. *)
let conversion_hint env (expr : Ast.expr) ~expected ~actual =
  match (concrete_for_hint expected, concrete_for_hint actual) with
  | String, Char when Option.is_some (quotes_hint expr ~expected ~actual) ->
      quotes_hint expr ~expected ~actual
  | String, Char -> Some "convert this Char with `Char.to_string(…)`"
  | Bytes, String ->
      Some "encode this String as UTF-8 with `Bytes.from_string(…)`"
  | String, Bytes ->
      Some
        "`Bytes.to_string(…)` gives `Some(text)` for UTF-8 and `None` for \
         invalid input"
  | Bytes, Named ("List", [ _ ]) when expr.node = List [] ->
      Some "the empty byte sequence is `Bytes.empty()`"
  | Bytes, Named ("List", [ element ]) when Types.for_diagnostic element = Int
    ->
      Some
        "use `Bytes.from_list(…)` and handle `None` for a value outside 0 \
         through 255"
  | Named ("List", [ element ]), Bytes
    when resolve element = Int || is_unknown element ->
      Some "`Bytes.to_list(…)` gives the bytes as a `List<Int>`"
  | Int, Char -> Some "convert this Char with `Char.to_int(…)`"
  | Rational, Int -> Some int_to_rational
  | Int, Rational ->
      first_hint
        [
          quotient_hint env expr Int;
          Some
            "use `Rational.round_to_int(…, ~mode = …)` to round, or check for \
             a whole number with `Rational.to_int(…)` and handle `None`";
        ]
  | Rational, String ->
      Some "use `String.to_rational(…)` and handle `None` for invalid input"
  | String, Rational ->
      Some "convert this Rational with `Rational.to_string(…)`"
  | Float, Int ->
      Some
        "use `Int.to_float(…)` and handle `None`, or allow rounding with \
         `Float.approximate(…)`"
  | Float, Rational -> (
      match expr.node with
      | Var name
        when match Names.find_opt name.node env.names with
             | Some { origin = Decimal_value; _ } -> true
             | _ -> false ->
          Some
            (Printf.sprintf
               "use `Float.approximate(%s)` to round here, or declare `%s : \
                Float` to round at its definition"
               name.node name.node)
      | _ ->
          first_hint
            [
              quotient_hint env expr Float;
              Some
                "use `Float.approximate(…)` to allow rounding; \
                 `Rational.to_float(…)` returns `None` if it would round";
            ])
  | Int, Float ->
      Some
        "use `Float.to_int(…)` for a whole number or `Float.round_to_int(…, \
         ~mode = …)` to round; both return an Option<Int>"
  | Rational, Float ->
      Some "use `Float.to_rational(…)` and handle `None` for infinity or NaN"
  | String, Int -> Some "convert this Int with `Int.to_string(…)`"
  | String, Float -> Some "convert this Float with `Float.to_string(…)`"
  | String, Variable _ -> (
      match Types.for_diagnostic actual with
      | Int -> Some "convert this Int with `Int.to_string(…)`"
      | Rational -> Some "convert this Rational with `Rational.to_string(…)`"
      | _ -> None)
  | ((Int | Float) as needed), String -> (
      let digits text =
        text <> ""
        && String.for_all (fun digit -> '0' <= digit && digit <= '9') text
      in
      let unsigned text =
        if String.starts_with ~prefix:"-" text then
          String.sub text 1 (String.length text - 1)
        else text
      in
      match (needed, expr.node) with
      | Int, String text when digits (unsigned text) ->
          Some (Printf.sprintf "an Int is written without quotes: `%s`" text)
      | Float, String text
        when match String.split_on_char '.' (unsigned text) with
             | [ whole; fraction ] -> digits whole && digits fraction
             | _ -> false ->
          Some (Printf.sprintf "a Float is written without quotes: `%s`" text)
      | _ -> None)
  | _ -> None

(* What `<>` is for, and what to write where it was meant the way SQL and
   OCaml mean it. *)
let differ_hint =
  "`<>` joins two Strings; to test that two values differ, write `/=`"

(* What to say about [operand] of [op], which is not of the type that [op]
   works on. [beside] is the type of the other operand when [operand] is the
   left one, the first to be checked, and the type can be found. *)
let operand_hint env (op : Ast.binary_op) (operand : Ast.expr) ~beside ~expected
    ~actual =
  match (resolve expected, resolve actual) with
  | Int, Float when op = Div -> Some "use `/.` for a floating-point quotient"
  | Int, (Rational | Variable _)
    when op = Div && Types.for_diagnostic actual = Rational ->
      Some "use `/` for an exact quotient or `/.` for a Float"
  | Int, (Char | String) -> conversion_hint env operand ~expected ~actual
  | String, Named ("List", _) ->
      Some "`<>` joins Strings; use `++` to append lists"
  | String, Bytes when Option.map resolve beside = Some Bytes ->
      Some "`<>` joins Strings; use `Bytes.concat([left, right])` to join bytes"
  | String, other -> (
      match Option.map resolve beside with
      | Some String | None ->
          conversion_hint env operand ~expected ~actual:other
      | Some _ ->
          (* [a <> b], as SQL and OCaml write "not equal": neither side is a
             String, so nothing was meant to be joined. *)
          Some differ_hint)
  | _ -> None

(* The name of the type variable that [ty] is, if it is one that a signature
   introduced and that is still being checked against. *)
let rigid_name ty =
  match resolve ty with
  | Variable { contents = Rigid (name, _, _) } -> Some name.spelling
  | _ -> None

(* " of `f`", for the [fun] whose signature introduced the type variable. *)
let of_owner env name =
  match Names.find_opt name env.type_variables with
  | Some { owner; _ } -> Printf.sprintf " of `%s`" owner
  | None -> ""

(* What to say when one side of a mismatch is a type variable from a
   signature: it is a promise to the callers, so the body cannot treat it as
   any type in particular. *)
let type_variable_hint env ~expected ~actual =
  let show = Types.printer [ expected; actual ] in
  let explain name ty other =
    match (rigid_name other, resolve other) with
    | Some other_name, _ when other_name = name ->
        (* Only functions that are checked together can bring two variables
           of one name face to face. *)
        Some
          (Printf.sprintf
             "each `fun` has its own `%s`, and the two can stand for different \
              types; functions that call each other can only use one another \
              at any type when the signature of the one used is complete"
             name)
    | Some _, _ ->
        Some
          (Printf.sprintf
             "`%s` and `%s` are type variables, and each can stand for a \
              different type"
             (show expected) (show actual))
    | None, Rational when exact_fraction ty ->
        Some
          (Printf.sprintf
             "`%s` in the signature%s stays abstract even with both `Exact` \
              and `Fractional`; use `Rational` to work with a concrete \
              fraction"
             name (of_owner env name))
    | None, (Int | Rational | Float | Named _) ->
        Some
          (Printf.sprintf
             "`%s` is a type variable%s, so it can stand for any type; write \
              `%s` instead of `%s` if it is always %s"
             (show ty) (of_owner env name) (show other) (show ty) (a other))
    | None, Variable { contents = Unsolved _ } ->
        Some
          (Printf.sprintf
             "`%s` is a type variable%s, so it can stand for any type, but \
              what it meets here has one type, decided outside that function"
             (show ty) (of_owner env name))
    | None, _ ->
        Some
          (Printf.sprintf
             "`%s` is a type variable%s, so it can stand for any type, and \
              nothing can be assumed about it"
             (show ty) (of_owner env name))
  in
  match (rigid_name expected, rigid_name actual) with
  | Some name, _ -> explain name expected actual
  | None, Some name -> explain name actual expected
  | None, None -> None

(* What to say when [expr] has a type that does not fit and it is a name whose
   type an earlier use settled, rather than its declaration. *)
let settled_hint env (expr : Ast.expr) =
  match expr.node with
  | Var { node = name; _ } -> (
      match Names.find_opt name env.names with
      | Some
          {
            binding = Value scheme;
            origin = (Parameter | Open_value) as origin;
            _;
          } -> (
          let ty = Effects.typ scheme in
          match resolve ty with
          | Variable { contents = Unsolved (_, { needs = []; _ }) } -> None
          | _ ->
              Some
                (match origin with
                | Parameter ->
                    Printf.sprintf
                      "`%s` has no annotation, so its type comes from how it \
                       is used, and an earlier use made it %s"
                      name (a ty)
                | Open_value | Stated | Decimal_value | Operation _
                | In_progress _ ->
                    Printf.sprintf
                      "`%s` is a value, so it has one type, and an earlier use \
                       made it %s; only a `fun` can work for more than one \
                       type"
                      name (a ty)))
      | _ -> None)
  | _ -> None

(* What to say when argument number [index] does not fit [callee] because
   [callee] is a [fun] that is still being checked. Until that is done it has
   one type, and a parameter without an annotation takes its type from the
   first use. Whether the function could be generic there is not known yet, so
   the hint says how to state that it is. *)
let in_progress_hint env (callee : Ast.expr) index param =
  let in_progress name =
    match Names.find_opt name env.names with
    | Some { origin = In_progress (annotated, _); _ } -> Some annotated
    | _ -> None
  in
  match callee.node with
  | Var { node = name; _ } -> (
      match in_progress name with
      | Some annotated when not (List.nth annotated index) ->
          let where, whose =
            if List.mem name env.inside then
              ( Printf.sprintf "inside its own definition `%s` has one type" name,
                "" )
            else
              ( (match
                   List.find_opt
                     (fun other -> in_progress other <> None)
                     env.inside
                 with
                | Some other ->
                    Printf.sprintf
                      "`%s` and `%s` depend on each other, so `%s` has one \
                       type inside `%s`"
                      name other name other
                | None -> Printf.sprintf "`%s` has one type here" name),
                Printf.sprintf " of `%s`" name )
          in
          Some
            (Printf.sprintf
               "%s, and an earlier use made this parameter %s; to use it at \
                more than one type there, annotate every parameter and the \
                result%s"
               where (a param) whose)
      | _ -> None)
  | _ -> None

(* What to say when [expr] does not fit because it is a constructor that was
   not given its arguments. Where a function is wanted, the constructor is
   meant as one, and it is its type that does not fit. *)
let unapplied_hint (expr : Ast.expr) ~expected ~actual =
  let constructor =
    match expr.node with
    | Constructor name -> Some name.node
    | QualifiedConstructor name -> Some (Ast.qualified_source name)
    | _ -> None
  in
  match (constructor, resolve actual, resolve expected) with
  | Some _, _, (Function _ | Variable { contents = Rigid _ }) -> None
  | Some name, Function (arguments, _, _), _ ->
      let count = List.length arguments in
      Some
        (Printf.sprintf
           "`%s` is a constructor that takes %d %s, so on its own it is a \
            function; write `%s(…)` to build a value"
           name count (plural count "argument") name)
  | _ -> None

(* What to say when [expr] does not fit because it joins two Strings where a
   Bool is wanted: [a <> b] as "not equal". *)
let joined_hint (expr : Ast.expr) ~expected ~actual =
  match (expr.node, resolve expected, resolve actual) with
  | Binary (Concat, _, _), Named ("Bool", []), String -> Some differ_hint
  | _ -> None

let unwrap_hint = "use `NonZero.value(…)` to get the number for this operation"

let checked_number_hint env ?expected ty =
  match resolve ty with
  | Named ("Option", [ inner ]) -> (
      match number_for_hint inner with
      | (Int | Rational | Float) as number
        when Option.fold ~none:true
               ~some:(fun ty ->
                 Types.can_unify ~requirements:(requirements env) ty number)
               expected ->
          Some
            "handle `None` with `match` or use `Some(x) <- …` in a `let` that \
             returns an `Option`"
      | _ -> None)
  | _ -> None

(* The hint for a mismatch at [expr] that nothing more specific explains.
   [unmet] is what {!unify_at} has to say when the two types differ only
   because of a constraint. *)
let mismatch_hint env (expr : Ast.expr) unmet ~expected ~actual =
  first_hint
    [
      quotes_hint expr ~expected ~actual;
      unapplied_hint expr ~expected ~actual;
      joined_hint expr ~expected ~actual;
      checked_number_hint env ~expected actual;
      (match nonzero_payload env actual with
      | Some inner
        when Types.can_unify ~requirements:(requirements env) expected inner ->
          Some unwrap_hint
      | _ -> None);
      unmet;
      type_variable_hint env ~expected ~actual;
      settled_hint env expr;
    ]

let different_operands env op (left : Ast.expr) left_type (right : Ast.expr)
    right_type unmet =
  let a = describing [ left_type; right_type ] in
  let arithmetic = rule_of op = Preserving in
  let action =
    if arithmetic then "needs two numbers" else "compares two values"
  in
  (* Mark the operand the hint would change, even when it's on the left.
     Prefer converting an integer to rounding a decimal. *)
  let l = number_for_hint left_type and r = number_for_hint right_type in
  let at, hint =
    match (l, r) with
    | Int, (Rational | Float) | Rational, Float ->
        (left, conversion_hint env left ~expected:r ~actual:l)
    | (Rational | Float), Int | Float, Rational ->
        (right, conversion_hint env right ~expected:l ~actual:r)
    | _ when arithmetic ->
        ( right,
          mismatch_hint env right unmet ~expected:left_type ~actual:right_type
        )
    | _ ->
        ( right,
          first_hint
            [
              unmet;
              quotes_hint right ~expected:left_type ~actual:right_type;
              quotes_hint left ~expected:right_type ~actual:left_type;
            ] )
  in
  Diagnostics.fail at.location ?hint
    (Printf.sprintf
       "`%s` %s of the same type, but the left side is %s and the right side \
        is %s"
       (Ast.binary_op_symbol op) action (a left_type) (a right_type))

(* Fail because the types at [at] could only be the same if [variable] stood
   for [ty], which contains it. *)
let infinite_type (at : Location.t) variable ty =
  let show = Types.printer [ variable; ty ] in
  let rec has_function ty =
    match resolve ty with
    | Function _ -> true
    | Named (_, arguments) -> List.exists has_function arguments
    | Int | Rational | Float | String | Char | Bytes | Variable _ -> false
  in
  Diagnostics.fail at
    ~hint:
      (if has_function ty then
         "no type contains itself; this usually comes from a function that is \
          passed to itself or returned from itself, so look for a call that is \
          missing its arguments"
       else
         "no type contains itself; this usually comes from using a whole value \
          where a part of it is meant, or a part where the whole is")
    (Printf.sprintf
       "this would need a type that contains itself: `%s` would have to be `%s`"
       (show variable) (show ty))

(* Only some constructors may hold a function. Don't claim this value does,
   or name a constructor the file can't see. *)
let holder_reason env name constructor inside =
  match (Names.find name env.types, inside) with
  | { sealed = true; _ }, _ ->
      Printf.sprintf
        "`%s` can hold a function, and functions don't support equality" name
  | _, Some other ->
      Printf.sprintf
        "the `%s` constructor can contain a value of type `%s`, which can hold \
         a function"
        constructor other
  | { readable = Several; _ }, None ->
      Printf.sprintf
        "the `%s` constructor can hold a function; use `match` to check which \
         constructor you have"
        constructor
  | _, None ->
      Printf.sprintf
        "the `%s` constructor can hold functions; compare their results instead"
        constructor

(* Keep the rule's parameter separate from the actual type that failed.
   Only quote the relevant clause, and avoid restating an ordinary unary
   equality requirement just before the fix. *)
let through env via reason =
  let parameters head = (Names.find head env.types).parameters in
  let explain ({ operation; head; index; requires } : Types.step) =
    let names = parameters head in
    Printf.sprintf "`%s` for `%s<%s>` needs `%s : %s`"
      (constraint_name operation)
      head (String.concat ", " names) (List.nth names index)
      (constraint_name requires)
  in
  match via with
  | [] -> reason
  | [ { operation = Eq; head; requires = Eq; _ } ]
    when List.length (parameters head) = 1 ->
      reason
  | first :: _ :: _ :: (_ :: _ as rest) ->
      String.concat "; "
        [ explain first; "…"; explain (List.hd (List.rev rest)); reason ]
  | _ -> String.concat "; " (List.map explain via @ [ reason ])

let equality_reason env name = function
  | Function_field (constructor, inside) ->
      holder_reason env name constructor inside
  | Opaque ty -> (
      let declared = Names.find ty env.types in
      match declared.from_module with
      | Some owner ->
          Printf.sprintf
            "`%s` is opaque and `%s` doesn't implement `Eq` for it; compare \
             what its public functions return instead"
            ty owner
      | None ->
          let target =
            match declared.parameters with
            | [] -> ty
            | ps -> ty ^ "<" ^ String.concat ", " ps ^ ">"
          in
          Printf.sprintf
            "`%s` is opaque; define equality with `implement Eq for %s = \
             equal?`, or compare the parts you need"
            ty target)
  | Unavailable (need, head, via) ->
      let part =
        match head with None -> "functions" | Some ty -> "`" ^ ty ^ "`"
      in
      through env via
        (Printf.sprintf "there is no implementation of `%s` for %s"
           (constraint_name need) part)

(* A stronger constraint replaces one it implies. *)
let missing_constraint env name held need =
  if need = Comparable && Types.covers held Eq then
    Printf.sprintf
      "replace `%s : Eq` with `%s : Comparable` to allow both equality and \
       ordering"
      name name
  else if (need = Exact || need = Fractional) && List.mem Numeric held then
    Printf.sprintf "replace `%s : Numeric` with `%s : %s`" name name
      (constraint_name need)
  else where_advice env name need

(* A missing prerequisite can be on a part of the type being checked, not
   necessarily on the type itself. *)
let unmet_reason env ?(on_variable = missing_constraint env)
    ?(on_function = "functions don't support equality")
    ({ missing = need; lacking; via } : Types.missing) =
  Option.map (through env via)
    (match (need, resolve lacking) with
    | ( _,
        Variable
          { contents = Rigid ({ spelling = name; _ }, _, { needs = held; _ }) }
      ) ->
        Some (on_variable name held need)
    | Eq, Named (name, _) ->
        Option.map (equality_reason env name)
          (Names.find name env.types).no_equality
    | Eq, _ -> Some on_function
    | Numeric, _ -> Some "only `Int`, `Rational` and `Float` are numeric"
    | Exact, _ -> Some "only `Int` and `Rational` are exact"
    | Fractional, _ -> Some "only `Rational` and `Float` satisfy `Fractional`"
    | (Comparable | Custom _), _ ->
        Some
          (Printf.sprintf "there is no implementation of `%s` for `%s`"
             (constraint_name need)
             (Types.printer [ lacking ] lacking)))

(* A number can impose a constraint several steps away from the use that
   finally fixes its type. Find the digits, not just the last use. *)
let requiring_literal env variable need =
  List.find_map
    (fun waiting ->
      match waiting.asker with
      | Numeric_use { at; literal = true; ty; need = required }
        when required = need && is_variable variable (resolve ty) ->
          Some at
      | _ -> None)
    !(env.waiting)

(* When a constraint is unmet, the message at hand already shows both types.
   It describes a variable which is all there is on its side by what it has
   to be, and otherwise shows it by name. *)
let unmet_hint env ~expected ~actual ({ need; needed_by; cause } : Types.unmet)
    =
  let reason = unmet_reason env cause in
  let whole =
    is_variable needed_by (resolve expected)
    || is_variable needed_by (resolve actual)
  in
  if Option.is_some (Types.numeric_default needed_by) && cause.via = [] then
    (* The message already describes the numeric type. Prefer a local fix,
       such as wrapping an element in a list or passing a Result on. *)
    match (need, resolve cause.lacking) with
    | ( Numeric,
        (Int | Rational | Float | Char | String | Bytes | Named _ | Function _)
      ) ->
        None
    | Fractional, Int when is_variable needed_by (resolve expected) ->
        Some int_to_rational
    | Fractional, Int
      when Option.is_some (requiring_literal env needed_by Fractional) ->
        Some
          "a decimal point requires `Rational` or `Float`, even for a whole \
           number"
    | _ -> reason
  else if whole then
    (* When it was the argument that had a constraint imposed earlier,
       leave room for the hint that points out that use. *)
    match (need, resolve cause.lacking) with
    | ( (Comparable | Custom _),
        (Int | Rational | Float | String | Char | Bytes | Named _ | Function _)
      )
      when cause.via = [] && is_variable needed_by (resolve actual) ->
        None
    | _ -> reason
  else
    let required =
      Printf.sprintf "`%s` needs `%s`"
        (printer_for [ expected; actual ] needed_by)
        (constraint_name need)
    in
    Some
      (match reason with
      | Some reason -> required ^ "; " ^ reason
      | None -> required)

let check_large_literal env ({ need; needed_by; cause } : Types.unmet) =
  if need = Exact && cause.via = [] then
    match (requiring_literal env needed_by Exact, resolve cause.lacking) with
    | Some at, Float ->
        Diagnostics.fail at
          ~hint:
            "use an Int or Rational, or allow rounding explicitly with \
             `Float.approximate(…)`"
          "this integer literal cannot be represented exactly as a Float"
    | Some at, Variable { contents = Rigid (name, _, p) } ->
        Diagnostics.fail at
          ~hint:(missing_constraint env name.spelling p.needs Exact)
          (Printf.sprintf
             "this integer literal needs `%s : Exact` because a Float can't \
              represent it exactly"
             name.spelling)
    | _ -> ()

(* Make [actual] the same type as [expected], solving what is still unknown in
   either. [otherwise] reports a mismatch, which every place words in its own
   way. It is given a hint when the types differ only because of a constraint,
   and nothing otherwise. [at] is the expression whose type is [actual]. *)
let unify_at env (at : Location.t) ~expected ~actual ~otherwise =
  match Types.unify ~requirements:(requirements env) expected actual with
  | Ok () -> Effects.fits env.effects at ~actual ~expected
  | Error Mismatch -> otherwise None
  | Error (Infinite (variable, ty)) -> infinite_type at variable ty
  | Error (Unmet unmet) ->
      check_large_literal env unmet;
      otherwise (unmet_hint env ~expected ~actual unmet)

(* The first branch or element decides the ordinary shape, but no branch
   has to allow what another needs. They flow into a fresh common result. *)
let joined env at actual =
  let expected = Types.distinct ~level:env.level actual in
  Effects.fits env.effects at ~actual ~expected;
  expected

(* Only point to a branch or list element whose type was known before it
   met the others. In [[], [1], ["a"]] it is [1], not the empty list. Keep
   its own type: the common type can have different invocation requirements. *)
type alternatives = {
  common : Types.t;
  prior : Ast.expr;
  known : Types.t option;
}

let known_result ty =
  if Types.fully_known ~numeric_defaults:true ty then Some ty else None

let first_result env (expr : Ast.expr) actual =
  {
    common = joined env expr.location actual;
    prior = expr;
    known = known_result actual;
  }

let check_result ?context env kind earlier (expr : Ast.expr) actual =
  let expected = earlier.common in
  let next =
    match earlier.known with
    (* In [1, n, r] it is the Int [n], not the flexible [1], that
       prevents a Rational [r] from fitting. *)
    | Some ty when (not (is_unknown ty)) || is_unknown actual -> earlier
    | _ -> { earlier with prior = expr; known = known_result actual }
  in
  unify_at env expr.location ~expected ~actual ~otherwise:(fun unmet ->
      let what, previous, current =
        match kind with
        | `If ->
            ( "both branches of an `if`",
              "the `then` branch",
              "the `else` branch" )
        | `Match -> ("the branches of a `match`", "this branch", "this one")
        | `List -> ("the elements of a list", "this element", "this one")
      in
      let a = describing [ expected; actual ] in
      let label subject ty = Printf.sprintf "%s is %s" subject (a ty) in
      let fail at ~related conflict hint =
        Diagnostics.fail at ~related ?hint
          (Printf.sprintf "%s must have the same type, but %s" what conflict)
      in
      (* Prefer the lossless conversion in either order unless a result type
         was requested. Use the types *before* defaulting in both labels. *)
      let first = number_for_hint expected and last = number_for_hint actual in
      let numbers = is_number first && is_number last in
      let change_first =
        numbers
        &&
        match Option.map resolve context with
        | Some target when target = first || target = last -> target = last
        | _ -> first = Int && last = Rational
      in
      let prior = earlier.prior in
      if change_first then
        let subject, other =
          if kind = `If then (previous, current) else (current, previous)
        in
        let related = Diagnostics.related expr.location (label other actual) in
        fail prior.location ~related:[ related ] (label subject expected)
          (conversion_hint env prior ~expected:last ~actual:first)
      else
        let current = label current actual in
        let related, conflict =
          match earlier.known with
          | Some ty ->
              ( [ Diagnostics.related prior.location (label previous ty) ],
                current )
          | None -> ([], Printf.sprintf "%s, not %s" current (a expected))
        in
        let convert =
          if numbers then conversion_hint env expr ~expected:first ~actual:last
          else if kind = `List then conversion_hint env expr ~expected ~actual
          else None
        in
        fail expr.location ~related conflict
          (first_hint
             [ convert; mismatch_hint env expr unmet ~expected ~actual ]));
  next

(* Fail if [ty], the type of [operand], is known and is one that the
   comparison [op] cannot work on. *)
let check_comparable env (op : Ast.binary_op) (operand : Ast.expr) ty =
  let symbol = Ast.binary_op_symbol op in
  let cannot_compare hint =
    Diagnostics.fail operand.location ?hint
      (Printf.sprintf "`%s` can't compare values of type `%s`" symbol
         (printer_for [ ty ] ty))
  in
  let needs_constraint name held need via =
    let message =
      match resolve ty with
      | Variable _ ->
          let promise =
            match held with
            | [] -> "can be any type"
            | _ -> "has " ^ listed (List.map constraint_name held)
          in
          Printf.sprintf "`%s` %s, but `%s` needs `%s`" name promise symbol
            (constraint_name need)
      | _ ->
          Printf.sprintf "`%s` needs `%s : %s` to compare `%s` values" symbol
            name (constraint_name need) (Types.printer [ ty ] ty)
    in
    Diagnostics.fail operand.location
      ~hint:(through env via (missing_constraint env name held need))
      message
  in
  match (rule_of op, resolve ty) with
  | Ordering, ((Bytes | Named _ | Function _) as known) -> (
      match
        Types.outstanding ~requirements:(requirements env) Comparable known
      with
      | Ok _ -> ()
      | Error cause ->
          Diagnostics.fail operand.location
            ?hint:
              (match known with
              | Named (name, _)
                when Evidence.find env.instances Comparable name <> None ->
                  unmet_reason env cause
              | Bytes ->
                  Some
                    "`Bytes` has no order; use `==` to compare contents or \
                     `Bytes.length(…)` to compare sizes"
              | Named ("List", _) ->
                  Some
                    "to order two lists, take them apart with `match` and \
                     compare what is inside"
              | Named (name, _) when (Names.find name env.types).sealed ->
                  Some
                    (Printf.sprintf
                       "the constructors of `%s` are not in scope here; use a \
                        comparison function or compare keys of type `Int`, \
                        `Rational`, `Float`, `Char` or `String`"
                       name)
              | Named (name, _) when name <> "Bool" ->
                  let declared = Names.find name env.types in
                  if
                    declared.from_module <> None
                    || declared.parameters <> []
                    || Evidence.find env.instances Eq name = None
                  then
                    Some
                      "compare keys with an order, or take the values apart \
                       with `match` and compare what is inside"
                  else
                    Some
                      (Printf.sprintf
                         "compare what is inside, or declare `implement \
                          Comparable for %s = compare` in the module that \
                          declares the type"
                         name)
              | _ -> None)
            (Printf.sprintf
               "`%s` needs a type that implements `Comparable`, but this is %s"
               symbol (a ty)))
  | Equality, Function _ ->
      (* Whether two functions are the same has no answer that every backend
         would agree on, so the question cannot be asked. *)
      Diagnostics.fail operand.location
        ~hint:"call the function first if you want to compare its result"
        (Printf.sprintf "this has type `%s`, and `%s` can't compare functions"
           (printer_for [ ty ] ty) symbol)
  | ((Equality | Ordering) as rule), _ -> (
      let need : Types.need = if rule = Ordering then Comparable else Eq in
      match Types.outstanding ~requirements:(requirements env) need ty with
      | Ok _ -> ()
      | Error
          { missing; lacking = Variable { contents = Rigid (name, _, p) }; via }
        ->
          needs_constraint name.spelling p.needs missing via
      | Error cause ->
          cannot_compare
            (unmet_reason env
               ~on_function:
                 "functions don't support equality; compare their results \
                  instead"
               cause))
  | _ -> ()

(* After numeric defaulting, a declared constraint need not hold for [Int].
   Do not invent an annotation for an unknown with such a constraint. *)
let custom_requirement needs =
  List.find_map
    (function ty, Types.Custom name -> Some (ty, name) | _ -> None)
    needs

(* Only for examples where the built-in constraints suffice. *)
let with_ints = Types.example ~default:Int

(* Show only the missing parts, using the names they have in the whole type.
   Several constraints can ask about the same variable. *)
let needs_types name show ty variables =
  let names =
    List.fold_left
      (fun names variable ->
        let name = show variable in
        if List.mem name names then names else name :: names)
      [] variables
    |> List.rev
  in
  Printf.sprintf "`%s` needs %s for %s in `%s`" name
    (if List.length names = 1 then "a type" else "types")
    (listed names) (show ty)

(* Keep short expressions in example annotations and calls. *)
let rec short_expression (expr : Ast.expr) =
  let short = expr.location.span.stop - expr.location.span.start <= 24 in
  match expr.node with
  | Number n when short -> Ast.number_source n.node
  | Char c when Uchar.to_int c <> Char.code '`' -> Token.char_literal c
  | String text when short && not (String.contains text '`') ->
      Token.string_literal text
  | Var name | Constructor name -> name.node
  | QualifiedVar name | QualifiedConstructor name -> Ast.qualified_source name
  | List [] -> "[]"
  | List elements when short ->
      let elements = List.map short_expression elements in
      if List.mem "…" elements then "…"
      else "[" ^ String.concat ", " elements ^ "]"
  | _ -> "…"

(* A function's type comes from its definition alone. Direct the reader there,
   not to a call site. *)
let unsettled (waiting : waiting) unknown ~owner ~is_function =
  let here = if is_function then Printf.sprintf " in `%s`" owner else "" in
  let variables = List.map fst unknown in
  let custom (variable, need) show =
    Printf.sprintf "add a type annotation%s; `%s` must implement `%s`" here
      (show variable) need
  in
  match waiting.asker with
  | Comparison { op; left; right; compared } ->
      let symbol = Ast.binary_op_symbol op in
      let operand_name =
        List.find_map
          (fun (operand : Ast.expr) ->
            match operand.node with Var name -> Some name.node | _ -> None)
          [ left; right ]
      in
      (* Part of the type can be known, as in [None == None], which compares
         two [Option<a>]s without saying what [a] is. *)
      let partly_known =
        match resolve compared with Variable _ -> false | _ -> true
      in
      let show = Types.printer [ compared ] in
      let message =
        if partly_known then needs_types symbol show compared variables
        else
          let what =
            match operand_name with
            | Some name -> Printf.sprintf "`%s`" name
            | None -> "these values"
          in
          Printf.sprintf "`%s` needs `%s`, but the type of %s is unknown" symbol
            (if rule_of op = Ordering then "Comparable" else "Eq")
            what
      in
      let hint =
        match custom_requirement unknown with
        | Some requirement -> custom requirement show
        | None ->
            let example = with_ints compared in
            let annotation =
              match operand_name with
              | Some name -> Printf.sprintf "%s : %s" name example
              | None ->
                  Printf.sprintf "x : %s = %s" example (short_expression left)
            in
            Printf.sprintf "give one side a type%s, for example `%s`%s" here
              annotation
              (if partly_known then ", or use `match` instead" else "")
      in
      Diagnostics.fail left.location ~hint message
  | Use { name; used_as; _ } ->
      let show = Types.printer [ used_as ] in
      let message = needs_types name.node show used_as variables in
      (* What an annotation could say: the type of the first parameter that
         mentions one of the variables, or else the type of the result. *)
      let mentions ty =
        List.exists
          (fun (variable, _) ->
            List.exists (is_variable variable) (Types.unsolved ty))
          unknown
      in
      let to_annotate =
        match resolve used_as with
        | Function (params, _, result) ->
            Option.value (List.find_opt mentions params) ~default:result
        | ty -> ty
      in
      let advice =
        match custom_requirement unknown with
        | Some requirement -> custom requirement show
        | None ->
            Printf.sprintf "add a type annotation%s, for example `x : %s`" here
              (with_ints to_annotate)
      in
      Diagnostics.fail name.location ~hint:advice message
  | Numeric_use _ -> invalid_arg "Type_checker: an unsettled number"
  | Read _ -> invalid_arg "Type_checker: a read that the reads did not settle"

(* How this file writes the function [name] of the module [module_name] of the
   standard library, if that module has one. *)
let library_function env module_name name =
  Names.fold
    (fun _ (imported : imported) found ->
      if
        imported.interface.standard
        && imported.interface.module_name = module_name
        && Names.mem name imported.interface.values
      then Some (imported.called ^ "." ^ name)
      else found)
    env.modules.imports None

(* [pad(…, ~width = …, ~fill = …)]. Keep simple arguments when the
   correction doesn't change their order. *)
let call_shape ?(values = []) name (parameters : parameters) =
  let written =
    List.mapi
      (fun i (parameter, by_name) ->
        let value = Option.value (List.nth_opt values i) ~default:"…" in
        if not by_name then value
        else if value = parameter then "~" ^ parameter
        else Printf.sprintf "~%s = %s" parameter value)
      parameters
  in
  Printf.sprintf "%s(%s)" name (String.concat ", " written)

(* These arguments haven't been checked yet. Keep names and simple literals
   that fit the parameter, without running inference inside a diagnostic. *)
let method_argument ((name, named), ty) (arg : Ast.argument) =
  match arg with
  | (Named (label, _) | Field (label, _)) when (not named) || label.node <> name
    ->
      "…"
  | _ -> (
      let value = Ast.argument_value arg in
      match (resolve ty, value.node) with
      | _, (Var _ | QualifiedVar _)
      | Int, Number { node = Integer _; _ }
      | (Rational | Float), Number _
      | Char, Char _
      | String, String _ ->
          short_expression value
      | Char, String text when String.length text <= 4 -> (
          match characters_of text with
          | [ c ] -> short_expression { value with node = Char c }
          | _ -> "…")
      | _ -> "…")

(* The type of the field that a dot reads in [value], whose type [ty] is known
   at least to its name. The place of the field goes to the backend. [level]
   is where the type variables of the field's type live, if it has any. *)
let read_field env ~level ~called_with (value : Ast.expr)
    (field : string Ast.located) ty : Types.t =
  let it =
    match value.node with
    | Var name -> Printf.sprintf "`%s`" name.node
    | _ -> "this"
  in
  (* [xs.length] might mean [List.length(xs)], but [List.range] doesn't
     take a list, and [List.to_string] only takes a list of characters. *)
  let as_a_function module_name =
    let name = Printf.sprintf "%s.%s" module_name field.node in
    match Names.find_opt name env.names with
    | Some
        {
          binding = Value scheme;
          parameters = Some ((_, false) :: after as parameters);
          _;
        } -> (
        match
          fst (Types.instantiate env.variables ~level (Effects.typ scheme))
        with
        | Function (first :: rest, _, _)
          when Types.can_unify ~requirements:(requirements env) first ty ->
            let written = short_expression value in
            let values =
              if List.compare_lengths rest called_with = 0 then
                List.map2 method_argument (List.combine after rest) called_with
              else []
            in
            Some
              (Printf.sprintf "write `%s` or `%s |> %s`"
                 (call_shape name parameters ~values:(written :: values))
                 written
                 (call_shape name after ~values))
        | _ -> None)
    | _ -> None
  in
  let not_a_record hints =
    Diagnostics.fail field.location ?hint:(first_hint hints)
      (Printf.sprintf "%s is %s, not a record" it (a ty))
  in
  match resolve ty with
  | Named (type_name, _) -> (
      let declared = Names.find type_name env.types in
      match declared.readable with
      | One (own_name, constructor) -> (
          match
            List.find_index (String.equal field.node) constructor.fields
          with
          | Some index ->
              let arguments, result =
                match
                  fst
                    (Types.instantiate env.variables ~level constructor.scheme)
                with
                | Function (arguments, _, result) -> (arguments, result)
                | _ ->
                    invalid_arg
                      "Type_checker: the type of a constructor is not a \
                       function"
              in
              (match Types.unify ~requirements:(requirements env) result ty with
              | Ok () ->
                  Effects.fits env.effects field.location ~actual:ty
                    ~expected:result
              | Error _ ->
                  invalid_arg
                    "Type_checker: a constructor that does not build its type");
              Core.field env.core field index;
              let typ = List.nth arguments index in
              Occurrences.record env.modules.occurrences field ~typ
                (Field (constructor.from_module, own_name));
              typ
          | None when constructor.fields = [] ->
              let hint =
                match
                  ( as_a_function type_name,
                    declared.from_module,
                    constructor.arity )
                with
                | Some hint, _, _ -> Some hint
                | None, _, 0 -> None
                | None, None, 1 ->
                    Some
                      (Printf.sprintf
                         "use `match` to unpack the value, or name the field \
                          in the declaration: `%s(%s : …)`"
                         own_name field.node)
                | _ -> Some "use `match` to unpack the value"
              in
              Diagnostics.fail field.location ?hint
                (Printf.sprintf "`%s` has no named fields" type_name)
          | None ->
              Diagnostics.fail field.location
                ~hint:
                  (match constructor.fields with
                  | [ only ] -> Printf.sprintf "its only field is `%s`" only
                  | fields -> Printf.sprintf "its fields are %s" (listed fields))
                (Printf.sprintf "`%s` has no field named `%s`" type_name
                   field.node))
      | Kept ->
          let owner = Option.value declared.from_module ~default:type_name in
          Diagnostics.fail field.location
            ~hint:
              (Printf.sprintf
                 "look for a public function in `%s` that returns the value \
                  you need"
                 owner)
            (Printf.sprintf "the fields of `%s` are private to `%s`" type_name
               owner)
      | Several ->
          not_a_record
            [
              as_a_function type_name;
              (match (type_name, declared.constructors) with
              | ("Bool" | "List"), _ | _, [] -> None
              | _, _ :: _ :: _ :: _ :: _ ->
                  Some "use `match` to handle each constructor separately"
              | _, names ->
                  Some
                    (Printf.sprintf "use `match` to handle %s separately"
                       (listed names)));
            ])
  | Int -> not_a_record [ as_a_function "Int" ]
  | Rational -> not_a_record [ as_a_function "Rational" ]
  | Float -> not_a_record [ as_a_function "Float" ]
  | String -> not_a_record [ as_a_function "String" ]
  | Char -> not_a_record [ as_a_function "Char" ]
  | Bytes -> not_a_record [ as_a_function "Bytes" ]
  | Function _ -> not_a_record []
  | Variable _ when Option.is_some (Types.numeric_default ty) -> not_a_record []
  | Variable _ ->
      let variable = Types.printer [ ty ] ty in
      Diagnostics.fail field.location
        ~hint:
          (Printf.sprintf "replace `%s` with a record type that has this field"
             variable)
        (Printf.sprintf "%s has type `%s`, which might not have a `%s` field" it
           variable field.node)

(* Only records declared here or imported with [(..)] participate in
   inference. Other imported records can still be named in an annotation. *)
let types_with_field ?(qualified = false) env field =
  List.rev
    (Names.fold
       (fun name (declared : declared) found ->
         match (declared.readable, declared.constructors) with
         | One (_, constructor), [ written ]
           when (qualified || not (String.contains written '.'))
                && List.mem field constructor.fields ->
             name :: found
         | _ -> found)
       env.types [])

(* The type called [name] with nothing said about its parameters. *)
let applied_to_unknowns env ~level name =
  Named
    ( name,
      List.map
        (fun _ -> Types.fresh env.variables ~level)
        (Names.find name env.types).parameters )

let belongs_here env ty =
  match resolve ty with
  | Variable { contents = Unsolved (own, _) } -> own > env.level
  | _ -> false

(* Look again at the fields that were read from a value whose type was not
   known at the dot, now that the declarations called [owners] have been
   checked.

   A type that has been found since says which field is meant. Where nothing
   in the declaration says the type, the name of the field does, if one type
   in scope has a field of that name, and each such read is settled on its
   own: the next one may find its type known by then. Otherwise the read is an
   error, since nothing will ever say. A read of a value that belongs to a
   declaration further out keeps waiting, and the type of its field is not
   something a declaration in here can be generic in. *)
let settle_reads env ~owners ~are_functions =
  let level = env.level + 1 in
  let belongs_here = belongs_here env in
  let value_type (waiting : waiting) =
    match waiting.asker with
    | Read { value_type; _ } -> value_type
    | Numeric_use _ | Comparison _ | Use _ ->
        invalid_arg "Type_checker: not a read"
  in
  (* The type of the value is known: look the field up in it. *)
  let look_up (waiting : waiting) =
    match waiting.asker with
    | Read
        {
          read;
          effects;
          modules;
          value;
          field;
          called_with;
          value_type;
          result;
        } ->
        let env = { env with effects; modules } in
        let field_type =
          read_field env ~level:(Effects.level effects) ~called_with value field
            value_type
        in
        unify_at env read.location ~expected:result ~actual:field_type
          ~otherwise:(fun unmet ->
            (* Report [item.count * item.price] just as if [item] had an
               annotation. The other operand already unified with [result]. *)
            (match Core.binary_parent env.core read with
            | Some (op, left, right)
              when List.mem (rule_of op) [ Preserving; Equality; Ordering ]
                   && is_number (number_for_hint field_type)
                   && is_number (number_for_hint result) ->
                let ty operand =
                  if operand == read then field_type else result
                in
                different_operands env op left (ty left) right (ty right) unmet
            | _ -> ());
            let a = describing [ field_type; result ] in
            Diagnostics.fail read.location
              ?hint:
                (first_hint
                   [
                     conversion_hint env read ~expected:result
                       ~actual:field_type;
                     unmet;
                   ])
              (Printf.sprintf
                 "the field `%s` of `%s` is %s, but it is used here as %s"
                 field.node
                 (match resolve value_type with
                 | Named (name, _) -> name
                 | _ -> "this value")
                 (a field_type) (a result)))
    | Numeric_use _ | Comparison _ | Use _ -> ()
  in
  let undecided (waiting : waiting) =
    match waiting.asker with
    | Read { read; value; field; _ } -> (
        let whole = read.location in
        let owner =
          match
            List.find_opt (fun name -> List.mem name owners) waiting.written_in
          with
          | Some owner -> owner
          | None -> List.hd owners
        in
        let it =
          match value.node with
          | Var name -> Printf.sprintf "`%s`" name.node
          | _ -> "this value"
        in
        let annotation record =
          let here =
            if are_functions then Printf.sprintf " in `%s`" owner else ""
          in
          let ty = with_ints (applied_to_unknowns env ~level record) in
          let example =
            match value.node with
            | Var name -> Printf.sprintf "%s : %s" name.node ty
            | _ -> Printf.sprintf "let item : %s = … in item.%s" ty field.node
          in
          Printf.sprintf "give %s a type%s, for example `%s`" it here example
        in
        match types_with_field env field.node with
        | first :: _ as candidates ->
            Diagnostics.fail whole ~hint:(annotation first)
              (Printf.sprintf "the `%s` field could belong to %s" field.node
                 (listed ~word:"or" candidates))
        | [] -> (
            match types_with_field ~qualified:true env field.node with
            | first :: _ ->
                Diagnostics.fail whole ~hint:(annotation first)
                  (Printf.sprintf
                     "Midnite can't tell the type of %s from the field `%s`" it
                     field.node)
            | [] ->
                Diagnostics.fail whole
                  ~hint:
                    (if env.modules.example_of <> None then
                       "check the spelling of the field name"
                     else
                       "check the spelling or import the record type with \
                        `(..)`")
                  (Printf.sprintf "no record in scope has a field named `%s`"
                     field.node)))
    | Numeric_use _ | Comparison _ | Use _ -> ()
  in
  let is_known waiting = not (open_shape (value_type waiting)) in
  let rec rounds pending =
    match List.partition is_known pending with
    | (_ :: _ as known), unknown ->
        List.iter look_up known;
        rounds unknown
    | [], _ -> (
        (* What a declaration further out has yet to say, no declaration in
           here is generic in. One read can be of what another one gives, so
           this goes on until nothing changes. *)
        let rec hold_back () =
          let held =
            List.filter
              (fun (waiting : waiting) ->
                match waiting.asker with
                | Read { value_type; result; _ }
                  when (not (belongs_here value_type))
                       && List.exists belongs_here (Types.unsolved result) ->
                    Types.hold ~level:env.level result;
                    true
                | _ -> false)
              pending
          in
          if held <> [] then hold_back ()
        in
        hold_back ();
        (* The first read that the name of its field settles. *)
        let decided =
          List.find_map
            (fun (waiting : waiting) ->
              match waiting.asker with
              | Read { field; value_type; _ } when belongs_here value_type -> (
                  match types_with_field env field.node with
                  | [ only ] -> Some (waiting, field, value_type, only)
                  | _ -> None)
              | _ -> None)
            pending
        in
        match decided with
        | Some (waiting, field, value_type, type_name) ->
            (* The only type with this field may lack a constraint already
               imposed on the value. That is not an ambiguous field. *)
            unify_at env field.location ~expected:value_type
              ~actual:(applied_to_unknowns env ~level type_name)
              ~otherwise:(fun hint ->
                Diagnostics.fail field.location ?hint
                  (Printf.sprintf
                     "only `%s` has a field named `%s`, but this must be %s"
                     type_name field.node (a value_type)));
            look_up waiting;
            rounds (List.filter (fun other -> other != waiting) pending)
        | None -> pending)
  in
  let is_read (waiting : waiting) =
    match waiting.asker with
    | Read _ -> true
    | Numeric_use _ | Comparison _ | Use _ -> false
  in
  let left = rounds (List.filter is_read (List.rev !(env.waiting))) in
  List.iter
    (fun waiting -> if belongs_here (value_type waiting) then undecided waiting)
    left;
  env.waiting :=
    List.filter
      (fun waiting -> (not (is_read waiting)) || List.memq waiting left)
      !(env.waiting)

(* A default is a proposal for an otherwise undetermined type, not a search
   for any implementation that happens to be in scope. *)
let default_number env at ty =
  match Types.numeric_default ty with
  | None -> ()
  | Some chosen -> (
      match Types.unify ~requirements:(requirements env) ty chosen with
      | Ok () -> ()
      | Error (Unmet { need; _ }) when exact_fraction ty ->
          Diagnostics.fail at
            ~hint:"only `Rational` satisfies both `Exact` and `Fractional`"
            (Printf.sprintf "`Rational` doesn't implement `%s`"
               (constraint_name need))
      | Error (Unmet { need; _ }) ->
          Diagnostics.fail at
            ~hint:"add a type annotation that satisfies all the constraints"
            (Printf.sprintf "the numeric default `%s` doesn't implement `%s`"
               (Types.printer [ chosen ] chosen)
               (constraint_name need))
      | Error _ -> invalid_arg "Type_checker: invalid numeric default")

(* A field or a later use can give the divisor a wrapper. Where the
   shape is still open at generalization, infer an ordinary number. *)
let settle_divisors env =
  let ready, later =
    List.partition
      (fun (ty, _) -> (not (open_shape ty)) || belongs_here env ty)
      !(env.divisors)
  in
  env.divisors := later;
  List.iter (fun (_, decide) -> decide ()) (List.rev ready)

(* Record every prerequisite before trying any defaults. A later comparison
   can itself require Fractional through an implementation. What belongs to
   a declaration further out keeps waiting. *)
let pending_needs env ~scopes =
  let collect (waiting : waiting) =
    let asked =
      match waiting.asker with
      | Numeric_use { ty; need; _ } -> [ (ty, need) ]
      | Comparison { op; left; compared; _ } ->
          (* What is known by now may already rule the comparison out. *)
          let type_variables =
            Option.value
              (List.find_map
                 (fun name -> List.assoc_opt name scopes)
                 waiting.written_in)
              ~default:env.type_variables
          in
          check_comparable { env with type_variables } op left compared;
          [
            ( compared,
              match rule_of op with
              | Ordering -> Types.Comparable
              | Equality -> Types.Eq
              | _ -> invalid_arg "Type_checker: expected a comparison" );
          ]
      | Use { asked; _ } -> asked
      | Read _ -> []
    in
    let unknown =
      List.concat_map
        (fun (ty, need) ->
          (* Unification (or [check_comparable]) ruled out an unmet need.
             Only the requirements on still unknown arguments remain. *)
          Result.get_ok
            (Types.outstanding ~requirements:(requirements env) need ty))
        asked
    in
    let here, further_out =
      List.partition (fun (variable, _) -> belongs_here env variable) unknown
    in
    List.iter (fun (variable, need) -> Types.add_need variable need) here;
    (waiting, here, further_out <> [])
  in
  List.map collect (List.rev !(env.waiting))

(* Settle one group after checking all its bodies, before binding evidence.
   A read can introduce new variables, as in the [a] of a [Box<a>], so wait
   until the fields and divisors are known to inspect the signatures. *)
let settle env group =
  let owners, scopes, are_functions =
    match group with
    | Top_value (name, _) -> ([ name ], [], false)
    | Functions functions ->
        let scopes =
          List.map (fun fn -> (fn.name.node, fn.type_variables)) functions
        in
        (List.map fst scopes, scopes, true)
  in
  settle_reads env ~owners ~are_functions;
  settle_divisors env;
  let pending = pending_needs env ~scopes in
  let signatures =
    match group with
    | Top_value (_, ty) -> [ Types.unsolved ty ]
    | Functions functions ->
        List.map
          (fun fn -> Types.unsolved (Effects.typ fn.own_scheme))
          functions
  in
  let mentions variable = List.exists (is_variable variable) in
  (* Every member of a recursive group must be able to pass the same
     representation around the cycle. A counter missing from even one
     signature needs a concrete type, unlike a shared numeric parameter. *)
  let shared variable =
    are_functions && List.for_all (mentions variable) signatures
  in
  let default (waiting, here, _) =
    let at =
      match waiting.asker with
      | Numeric_use { at; _ } -> at
      | Use { name; _ } -> name.location
      | Comparison { left; _ } -> left.location
      | Read { read; _ } -> read.location
    in
    List.iter
      (fun (ty, _) -> if not (shared ty) then default_number env at ty)
      here
  in
  List.iter default pending;
  (* Leave other variables in a signature alone. If a recursive caller can't
     supply an operation such as equality, Evidence reports it at that call. *)
  let in_any_signature variable = List.exists (mentions variable) signatures in
  let keep (waiting, here, further_out) =
    let undecided =
      List.filter
        (fun (ty, _) ->
          is_unknown ty && not (are_functions && in_any_signature ty))
        here
    in
    match (undecided, waiting.asker) with
    | _, Read _ ->
        (* The ones that are left wait for a declaration further out. *)
        Some waiting
    | [], _ -> if further_out then Some waiting else None
    | _, Use _
      when List.for_all
             (fun (variable, _) -> in_any_signature variable)
             undecided ->
        (* A value that leaves part of its own type open is reported as that,
           which says more than this use could. *)
        None
    | _ ->
        let owner =
          match
            List.find_opt (fun name -> List.mem name owners) waiting.written_in
          with
          | Some owner -> owner
          | None -> List.hd owners
        in
        unsettled waiting undecided ~owner ~is_function:are_functions
  in
  env.waiting := List.rev (List.filter_map keep pending)

(* Fail because no constructor is called [name]. [matched] is the type of the
   value that the constructor was meant to build or to take apart, where that
   is known: its constructors are the ones to choose from. *)
let unknown_constructor env (name : string Ast.located) ~matched =
  Diagnostics.fail name.location
    ~hint:
      (if name.node = "String" then
         "`String` is a type, not a constructor; `Int.to_string(…)`, \
          `Rational.to_string(…)` and `Float.to_string(…)` turn a number into \
          a String"
       else if name.node = "Rational" then
         "`Rational` is a type, not a constructor; use `Int.to_rational(…)` or \
          `Rational.divide(…)`"
       else if name.node = "Bytes" then
         "`Bytes` is a type, not a constructor; use `Bytes.from_list(…)` or \
          `Bytes.from_string(…)`"
       else if List.mem_assoc name.node primitive_types then
         Printf.sprintf "`%s` is a type, not a constructor" name.node
       else if name.node = "List" then
         "`List` is a type, not a constructor; a list is written in brackets, \
          as in `[1, 2, 3]`"
       else if Names.mem name.node env.types then
         Printf.sprintf "`%s` is a type, not a constructor; %s" name.node
           (its_constructors env name.node)
       else if Names.mem name.node env.modules.imports then
         Printf.sprintf
           "`%s` is a module, not a constructor; a name of a module is written \
            with a dot, as in `%s.name`"
           name.node name.node
       else
         (* [Nil] and [Cons], as other languages name what a list is built
            from. *)
         let empty = "the empty list is written `[]`" in
         let in_front =
           "a list with a first element is written `first :: rest`"
         in
         (* [Just], [Nothing] and [Error], as other languages name the
            constructors of the standard library, in a file that has them. *)
         let elsewhere =
           List.find_map
             (fun (theirs, ours, hint) ->
               if name.node = theirs && Names.mem ours env.constructors then
                 Some hint
               else None)
             [
               ( "Just",
                 "Some",
                 "a value that is there is written `Some(…)`, as in `Some(1)`"
               );
               ("Nothing", "None", "a value that is not there is written `None`");
               ( "Error",
                 "Err",
                 "a failure is written `Err(…)`, as in `Err(\"not found\")`" );
               ( "Tuple",
                 "Pair",
                 "two values together are written `Pair(…, …)`, as in `Pair(1, \
                  \"one\")`" );
             ]
         in
         match (name.node, Option.map resolve matched) with
         | _ when Option.is_some (constructor_elsewhere env.modules name.node)
           ->
             Option.get (constructor_elsewhere env.modules name.node)
         | _, (Some (Named (("Option" | "Result"), _)) | None)
           when Option.is_some elsewhere ->
             Option.get elsewhere
         | ("Nil" | "Empty"), (Some (Named ("List", _)) | None) -> empty
         | "Cons", (Some (Named ("List", _)) | None) -> in_front
         | _, Some (Named ("List", _)) ->
             "a list has no constructors with names: it is `[]`, or it is \
              `first :: rest`"
         | _, Some (Named (type_name, _)) -> its_constructors env type_name
         | "Nil", _ -> empty
         | "Cons", _ -> in_front
         | _ when Option.is_some elsewhere -> Option.get elsewhere
         | _ ->
             "a constructor is declared by a `type`, as in `type Shape = \
              Circle(Float)`; `True` and `False` are built in")
    (Printf.sprintf "there is no constructor named `%s`" name.node)

(* The type of a constructor for one use of it: the types of its arguments,
   and the type of the value it builds. Each use gets its own copy, as each
   use of a generic function does. *)
let instantiate_constructor env (constructor : constructor) =
  match
    fst (Types.instantiate env.variables ~level:env.level constructor.scheme)
  with
  | Function (arguments, _, result) -> (arguments, result)
  | _ -> invalid_arg "Type_checker: the type of a constructor is not a function"

let constructor_token (expr : Ast.expr) =
  match expr.node with
  | Constructor name | QualifiedConstructor { name; _ } -> name
  | _ -> invalid_arg "Type_checker: expected a constructor"

let use_constructor env token (constructor : constructor) =
  let arguments, result = instantiate_constructor env constructor in
  let typ =
    match arguments with [] -> result | _ -> Function (arguments, pure, result)
  in
  let owner =
    match constructor.from_module with
    | None when not (Names.mem constructor.of_type builtin_declarations) ->
        env.modules.own
    | from -> from
  in
  let only =
    match (Names.find constructor.of_type env.types).constructors with
    | [ _ ] -> true
    | _ -> false
  in
  Core.construct env.core token ~owner ~only typ;
  (arguments, result, typ)

(* Fail because a constructor that carries nothing was given something, in a
   call or in a pattern. *)
let takes_no_arguments (at : Location.t) name =
  Diagnostics.fail at
    ~hint:(Printf.sprintf "write `%s`" name)
    (Printf.sprintf
       "`%s` is a constructor without data, so it takes no arguments" name)

(* Fail because the data of a constructor is given with a [~]. The parser
   reports that where it sees a constructor; this is for anything it let by. *)
let no_tilde_in_data (name : string Ast.located) =
  Diagnostics.fail name.location
    ~hint:
      (Printf.sprintf
         "write `%s = …`, or `%s` on its own for a variable of that name"
         name.node name.node)
    "the data of a constructor is given by name without a `~`"

(* See that a call of a function gives by name the arguments that its
   declaration says, and no others. [parameters] is what the declaration says,
   for a [fun] that is called by its own name, [name]; anything else is called
   by position. The names are a check on what is written: once it passes, the
   arguments stand in the order of the parameters. [piped] is where the value
   before a [|>] is, when the call is on the right of one: that value is the
   first argument, and [arguments] are the ones after it. *)
let named_as_declared ?(piped : Location.t option) (call : Location.t) ~name
    ~described (parameters : parameters option) (arguments : Ast.argument list)
    =
  (* The value before a [|>] has no name to be passed by. *)
  (match (piped, parameters, name) with
  | Some value, Some ((first, true) :: _ as parameters), Some name ->
      Diagnostics.fail value
        ~hint:
          (Printf.sprintf "write the call out: `%s`"
             (call_shape name parameters))
        (Printf.sprintf
           "the argument `%s` of %s is passed by name, and the value before a \
            `|>` has no name"
           first described)
  | _ -> ());
  let named =
    List.filter_map
      (fun (parameter, by_name) -> if by_name then Some parameter else None)
      (Option.value parameters ~default:[])
  in
  let with_tilde names = listed (List.map (fun name -> "~" ^ name) names) in
  let no_such_parameter (given : string Ast.located) =
    Diagnostics.fail given.location
      ~hint:
        (match named with
        | [] ->
            Printf.sprintf
              "%s takes its arguments in order, without names; write the value \
               on its own"
              described
        | [ only ] ->
            Printf.sprintf "the argument that it takes by name is `~%s`" only
        | named ->
            Printf.sprintf "the arguments that it takes by name are %s"
              (with_tilde named))
      (Printf.sprintf "%s has no parameter named `%s`" described given.node)
  in
  let not_by_name (given : string Ast.located) =
    Diagnostics.fail given.location
      ~hint:
        (match (piped, parameters) with
        | Some _, Some ((first, _) :: _) when first = given.node ->
            "the value before the `|>` is the argument of that parameter"
        | _ -> "write the value on its own, in the place of that parameter")
      (Printf.sprintf
         "the parameter `%s` of %s has no `~`, so its argument is not given by \
          name"
         given.node described)
  in
  let given =
    List.fold_left
      (fun given (argument : Ast.argument) ->
        match (argument, parameters) with
        | Positional _, _ -> given
        | Named (written, _), None ->
            Diagnostics.fail written.location
              ~hint:
                (Printf.sprintf
                   "the names of its parameters belong to the declaration of a \
                    `fun`, not to the type of a function, and %s is not called \
                    by the name of one; write the value on its own"
                   described)
              "an argument is passed by name only where a `fun` is called by \
               its own name"
        | Field (written, _), None ->
            Diagnostics.fail written.location
              ~hint:
                "write the value on its own; a `fun` that takes an argument by \
                 name says so with a `~`, and the call then gives it as `~name \
                 = …`"
              (Printf.sprintf
                 "an argument of a function is not given as `%s = …`"
                 written.node)
        | Field (written, _), Some parameters ->
            if List.mem written.node named then
              Diagnostics.fail written.location
                ~hint:(Printf.sprintf "write `~%s = …`" written.node)
                (Printf.sprintf "the argument `%s` of %s is passed with a `~`"
                   written.node described)
            else if List.mem_assoc written.node parameters then
              not_by_name written
            else no_such_parameter written
        | Named (written, _), Some parameters -> (
            match List.assoc_opt written.node given with
            | Some first ->
                Diagnostics.fail written.location
                  ~related:[ Diagnostics.related first "first given here" ]
                  (Printf.sprintf "`~%s` is given twice" written.node)
            | None when List.mem written.node named ->
                (written.node, written.location) :: given
            | None when List.mem_assoc written.node parameters ->
                not_by_name written
            | None -> no_such_parameter written))
      [] arguments
    |> List.rev
  in
  match (parameters, name) with
  | None, _ | _, None -> ()
  | Some parameters, Some name -> (
      let positional =
        List.filter_map
          (fun (argument : Ast.argument) ->
            match argument with
            | Positional value -> Some value
            | Field _ | Named _ -> None)
          arguments
      in
      (* The values that are written without a name: the value before a
         [|>] is one that the function takes and that is not written here. A
         function without parameters takes none, and the call is reported
         for what it passes. *)
      let unnamed =
        max 0
          (List.length parameters - List.length named
          - if Option.is_some piped then 1 else 0)
      in
      let missing =
        List.filter
          (fun parameter -> not (List.mem_assoc parameter given))
          named
      in
      let shape () =
        let values =
          if given = [] && List.length positional = unnamed + List.length named
          then List.map short_expression positional
          else []
        in
        match (piped, parameters) with
        | Some _, _ :: after ->
            Printf.sprintf "write `… |> %s`" (call_shape ~values name after)
        | _ -> Printf.sprintf "write `%s`" (call_shape ~values name parameters)
      in
      match (List.nth_opt positional unnamed, missing) with
      | Some (extra : Ast.expr), parameter :: _ ->
          (* A value on its own where an argument with a name belongs. *)
          Diagnostics.fail extra.location
            ~hint:
              (match extra.node with
              (* Naming just this argument would leave a positional one after it. *)
              | _ when List.length positional > unnamed + 1 -> shape ()
              | Var variable when variable.node = parameter ->
                  Printf.sprintf "write `~%s`" parameter
              | _ -> Printf.sprintf "write `~%s = …`" parameter)
            (Printf.sprintf "the argument `%s` of %s is passed by name"
               parameter described)
      | None, _ :: _ when List.length positional = unnamed ->
          Diagnostics.fail call ~hint:(shape ())
            (Printf.sprintf "this call leaves out %s of %s" (with_tilde missing)
               described)
      | _ ->
          (* The names that are given are all there is to put in order. A
             call with too many arguments or too few is reported as that. *)
          let rec after parameter = function
            | [] -> None
            | next :: declared when next = parameter -> Some declared
            | _ :: declared -> after parameter declared
          in
          let rec in_order declared = function
            | [] -> ()
            | (next, at) :: rest -> (
                match after next declared with
                | Some declared -> in_order declared rest
                | None ->
                    (* It is declared before one that is written before it. *)
                    Diagnostics.fail at ~hint:(shape ())
                      (Printf.sprintf
                         "the arguments of %s that are passed by name are \
                          written in the order that it declares them"
                         described))
          in
          in_order named given)

(* What is written for one piece of the data of a constructor that names its
   data, in a call or in a pattern. *)
type given =
  | Names of string Ast.located * string
      (** A field: [name = …], or its name on its own. With it, the whole as it
          is written. *)
  | Blank  (** [_], in a pattern. *)
  | Unnamed of { at : Location.t; written : string; is_a_name : bool }
      (** Anything else: where it is, how it is written, and whether it is a
          name on its own, which is then the name of no field. *)

(* The constructor [name] with every one of [fields], as a hint writes it:
   [Point(x = …, y = …)]. *)
let by_name name fields =
  Printf.sprintf "%s(%s)" name
    (String.concat ", " (List.map (fun field -> field ^ " = …") fields))

(* Where the data of a constructor is written by name. *)
type naming =
  | In_call  (** Every field, each with its value. *)
  | In_pattern  (** Every field, each with a pattern or a [_]. *)
  | In_update
      (** Some of the fields, each with its new value: the others are copied. *)

(* Fail unless [given], what stands between the parentheses of the constructor
   [name], is each of [fields] once, in the order the type declares them, or
   some of them for an update. [whole] is the call, the pattern or the update,
   and [naming] says which of the three it is. *)
let line_up naming (whole : Location.t) name fields (given : given list) =
  let in_pattern = naming = In_pattern in
  let count = List.length fields in
  let too_many () =
    Diagnostics.fail whole
      (Printf.sprintf "`%s` has %d %s, but this %s %d" name count
         (plural count "field")
         (if in_pattern then "pattern has" else "gives")
         (List.length given))
  in
  List.iteri
    (fun index item ->
      match (item, List.nth_opt fields index) with
      | Unnamed { at; _ }, _ when naming = In_update ->
          Diagnostics.fail at
            ~hint:
              (Printf.sprintf
                 "write the name of the field in front, as in `%s = …`"
                 (List.hd fields))
            "an update names each field that it changes"
      | Unnamed { at; _ }, Some _ when not in_pattern ->
          Diagnostics.fail at
            ~hint:(Printf.sprintf "write `%s`" (by_name name fields))
            (Printf.sprintf "the data of `%s` is given by name" name)
      | Unnamed { at; written; is_a_name }, Some field ->
          Diagnostics.fail at
            ~hint:
              (if is_a_name then
                 Printf.sprintf "write `%s = %s`, or `%s` alone to call it that"
                   field written field
               else Printf.sprintf "write `%s = %s`" field written)
            (Printf.sprintf "the data of `%s` is matched by name" name)
      | Unnamed _, None -> too_many ()
      | (Names _ | Blank), _ -> ())
    given;
  (* [remaining] is the fields that nothing was written for yet, in order.
     Each item takes the next of them that it can, and what it passes over is
     left out. The result is the whole with a [_] for each of those. *)
  let rec place seen remaining given =
    match (given, remaining) with
    | [], _ -> (remaining, List.map (fun _ -> Ast.unused) remaining)
    | Blank :: _, [] -> too_many ()
    | Blank :: rest, _ :: remaining ->
        let left_out, written = place seen remaining rest in
        (left_out, Ast.unused :: written)
    | Unnamed _ :: _, _ ->
        invalid_arg "Type_checker: data without a name got past the check"
    | Names (field, as_written) :: rest, _ ->
        if not (List.mem field.node fields) then
          Diagnostics.fail field.location
            ~hint:
              (match fields with
              | [ only ] -> Printf.sprintf "its only field is `%s`" only
              | _ -> Printf.sprintf "its fields are %s" (listed fields))
            (Printf.sprintf "`%s` has no field named `%s`" name field.node);
        (match List.assoc_opt field.node seen with
        | Some first ->
            let action = if in_pattern then "matched" else "given" in
            Diagnostics.fail field.location
              ~related:
                [ Diagnostics.related first ("first " ^ action ^ " here") ]
              (Printf.sprintf "`%s` is %s twice" field.node action)
        | None -> ());
        let rec upto passed remaining =
          match remaining with
          | [] ->
              Diagnostics.fail field.location
                ~hint:(Printf.sprintf "write `%s`" (by_name name fields))
                (Printf.sprintf
                   "the fields of `%s` are written in the order that the type \
                    declares them"
                   name)
          | next :: remaining when next = field.node ->
              (List.rev passed, remaining)
          | next :: remaining -> upto (next :: passed) remaining
        in
        let passed, remaining = upto [] remaining in
        let left_out, written =
          place ((field.node, field.location) :: seen) remaining rest
        in
        ( passed @ left_out,
          List.map (fun _ -> Ast.unused) passed @ (as_written :: written) )
  in
  match (place [] fields given, naming) with
  | ([], _), In_update ->
      Diagnostics.fail whole
        ~hint:(Printf.sprintf "write `%s`" (by_name name fields))
        (Printf.sprintf
           "this gives every field of `%s` a new value, so it copies nothing"
           name)
  | ([], _), (In_call | In_pattern) | _, In_update -> ()
  | (left_out, written), (In_call | In_pattern) ->
      Diagnostics.fail whole
        ~hint:
          (if in_pattern then
             Printf.sprintf "write `_` for a field that is not used: `%s(%s)`"
               name
               (String.concat ", " written)
           else
             Printf.sprintf "a value is built with every field: write `%s`"
               (by_name name fields))
        (Printf.sprintf "this %sleaves out the %s %s of `%s`"
           (if in_pattern then "pattern " else "")
           (plural (List.length left_out) "field")
           (listed left_out) name)

(* What an argument gives to a constructor whose data is called [fields]. *)
let given_value fields (argument : Ast.argument) =
  match argument with
  | Field (field, _) -> Names (field, field.node ^ " = …")
  | Positional { node = Var field; location } when List.mem field.node fields ->
      Names (Ast.mk location field.node, field.node)
  | Positional value ->
      Unnamed { at = value.location; written = "…"; is_a_name = false }
  | Named (name, _) -> no_tilde_in_data name

(* A file of the library has no default imports, so a constructor there
   can have the spelling of a standard one and mean something else. *)
let declared_in env (constructor : constructor) module_name =
  match constructor.from_module with
  | Some from -> from = module_name
  | None -> env.modules.own = Some module_name

(* Where a binding asks for the wrong constructor, show the two ways to
   take apart the answer it actually gets. *)
let binding_hint matched =
  let either success failure =
    Some
      (Printf.sprintf
         "write `%s(value) <- …` to pass on `%s` from this `let`, or use a \
          `match` to handle both cases"
         success failure)
  in
  match resolve matched with
  | Named ("Option", _) -> either "Some" "None"
  | Named ("Result", _) -> either "Ok" "Err(…)"
  | _ -> None

(* An unsolved numeric type can be generalized or defaulted, but neither
   decision belongs to the literal or operator that introduced the need. *)
let numeric_use env ~literal at ty need =
  Types.add_need ty need;
  env.waiting :=
    { asker = Numeric_use { at; literal; ty; need }; written_in = env.inside }
    :: !(env.waiting)

let representation env at ty =
  Evidence.ask env.evidence ~enclosing:env.enclosing ~inside:env.inside at
    (Use [ (ty, Numeric) ])

let infer_number env ~pattern (token : Ast.number Ast.located) =
  let ty = Types.fresh env.variables ~level:env.level in
  numeric_use env ~literal:true token.location ty
    (Literal.requirement token.node);
  if pattern then Types.add_need ty Eq;
  let representation = representation env token.location ty in
  let equal =
    if pattern then
      Evidence.ask env.evidence ~enclosing:env.enclosing ~inside:env.inside
        token.location
        (Comparison (ty, Eq))
    else Evidence.none
  in
  Core.record_number env.core token ty ~representation ~equal;
  Occurrences.number env.modules.occurrences token ty;
  ty

(* Check [pattern] against [matched], the type of the value it takes apart,
   and bring the names it introduces into scope. A pattern says what type it
   matches, so this is also where an unknown [matched] is settled. [subject]
   is the expression that the value comes from, for the pattern of a whole
   branch. [in_binding] is whether the pattern is on the left of a binding of
   a [let] block, and not in a branch of a [match]. *)
let rec check_pattern ?subject ?(in_binding = false) env (pattern : Ast.pattern)
    matched : env =
  let original = pattern in
  let pattern = unqualified_pattern env pattern in
  (* Why the value is not what the pattern takes apart, where that can be
     said. *)
  let why () =
    first_hint
      [
        Option.map
          (fun name ->
            Printf.sprintf
              "`%s` is a type variable%s, so it can stand for any type, and \
               nothing can be assumed about it"
              name (of_owner env name))
          (rigid_name matched);
        Option.bind subject (settled_hint env);
      ]
  in
  (* The type of the elements, for a pattern that takes a list apart: the
     value has to be a list. *)
  let element_type () =
    let element = Types.fresh env.variables ~level:env.level in
    unify_at env pattern.location ~actual:matched ~expected:(Types.list element)
      ~otherwise:(fun unmet ->
        Diagnostics.fail pattern.location
          ?hint:
            (first_hint
               [
                 (match resolve matched with
                 | String ->
                     Some
                       "a String is not a list of characters: \
                        `String.to_list(…)` gives that list, and a pattern \
                        such as `\"http:\" <> rest` matches the start of a \
                        String"
                 | _ -> None);
                 unmet;
                 why ();
               ])
          (Printf.sprintf
             "this pattern is a list, but the value matched here is %s"
             (a matched)));
    element
  in
  match pattern.node with
  | PatternWildcard -> env
  | PatternQualified _ ->
      invalid_arg "Type_checker: a pattern that kept its module"
  | PatternName written ->
      let name = Ast.mk pattern.location written.node in
      ensure_new ~in_pattern:true ~in_binding env name;
      (* A type that the pattern states is as good as an annotation. One that
         it leaves open is settled by how the name is used. *)
      bind ~defined_at:pattern.location env written matched
        (match resolve matched with
        | Variable { contents = Unsolved _ } -> Parameter
        | _ -> Stated)
  | PatternNumber token ->
      let actual = infer_number env ~pattern:true token in
      unify_at env pattern.location ~expected:matched ~actual
        ~otherwise:(fun unmet ->
          let message, hint =
            match resolve matched with
            | Variable { contents = Rigid (name, _, p) } ->
                let missing =
                  Types.needs actual
                  |> List.filter_map (fun (_, need) ->
                      if Types.covers p.needs need then None
                      else Some (name.spelling ^ " : " ^ constraint_name need))
                in
                let hint =
                  match missing with
                  | _ :: _ :: _ ->
                      Some
                        (Printf.sprintf "use `%s` in the `where` clause%s"
                           (String.concat ", " missing)
                           (of_owner env name.spelling))
                  | _ -> unmet
                in
                ("this numeric pattern needs " ^ listed missing, hint)
            | Int -> ("a decimal pattern can't match an Int", unmet)
            | _ ->
                ( Printf.sprintf
                    "this is a numeric pattern, but the value matched here is \
                     %s"
                    (a matched),
                  first_hint [ unmet; why () ] )
          in
          Diagnostics.fail pattern.location ?hint message);
      env
  | PatternString text ->
      unify_at env pattern.location ~expected:matched ~actual:String
        ~otherwise:(fun unmet ->
          Diagnostics.fail pattern.location
            ?hint:
              (first_hint
                 [
                   (match resolve matched with
                   | Char -> Some (between_single_quotes text)
                   | _ -> None);
                   unmet;
                   why ();
                 ])
            (Printf.sprintf
               "this pattern is a String, but the value matched here is %s"
               (a matched)));
      env
  | PatternChar character ->
      unify_at env pattern.location ~expected:matched ~actual:Char
        ~otherwise:(fun unmet ->
          Diagnostics.fail pattern.location
            ?hint:
              (first_hint
                 [
                   (match resolve matched with
                   | String -> Some (between_double_quotes character)
                   | _ -> None);
                   unmet;
                   why ();
                 ])
            (Printf.sprintf
               "this pattern is a Char, but the value matched here is %s"
               (a matched)));
      env
  | PatternPrefix (_, rest) ->
      unify_at env pattern.location ~expected:matched ~actual:String
        ~otherwise:(fun unmet ->
          Diagnostics.fail pattern.location
            ?hint:
              (first_hint
                 [
                   (match resolve matched with
                   | Named ("List", [ element ]) when resolve element = Char ->
                       Some
                         "a list of characters is taken apart as a list, as in \
                          `first :: rest`; `List.to_string(…)` makes a String \
                          of one"
                   | _ -> None);
                   unmet;
                   why ();
                 ])
            (Printf.sprintf
               "this pattern is the start of a String, but the value matched \
                here is %s"
               (a matched)));
      (* What follows the start is a [String] as well. *)
      check_pattern ~in_binding env rest String
  | PatternList elements ->
      let element = element_type () in
      List.fold_left
        (fun env part -> check_pattern ~in_binding env part element)
        env elements
  | PatternCons (first, rest) ->
      let element = element_type () in
      let env = check_pattern ~in_binding env first element in
      check_pattern ~in_binding env rest (Types.list element)
  | PatternConstructor (name, arguments) ->
      let constructor =
        match Names.find_opt name.node env.constructors with
        | Some constructor -> constructor
        | None -> unknown_constructor env name ~matched:(Some matched)
      in
      (* Only [Unit = …] can have a constructor alone as the whole pattern
         of a binding. *)
      let whole_binding = in_binding && Option.is_some subject in
      let unit_binding = whole_binding && arguments = [] in
      if unit_binding && not (declared_in env constructor "Unit") then
        Diagnostics.fail name.location
          "only the `Unit` of the standard library can stand alone in a binding";
      let token =
        match original.node with PatternQualified (q, _) -> q.name | _ -> name
      in
      let argument_types, result, _ = use_constructor env token constructor in
      Occurrences.record env.modules.occurrences token ~typ:result
        (Constructor constructor.from_module);
      unify_at env pattern.location ~actual:matched ~expected:result
        ~otherwise:(fun unmet ->
          let hint =
            match resolve matched with
            | Named ((("Result" | "Option") as ty), _) when unit_binding ->
                Some
                  (Printf.sprintf
                     "`Unit = …` checks the whole answer; use a `match` to \
                      handle both cases of the `%s`"
                     ty)
            | _ when whole_binding ->
                first_hint [ unmet; binding_hint matched; why () ]
            | _ -> first_hint [ unmet; why () ]
          in
          Diagnostics.fail name.location ?hint
            (Printf.sprintf
               "`%s` is a constructor of `%s`, but the value matched here is %s"
               name.node constructor.of_type (a matched)));
      let takes = constructor.arity in
      let given = List.length arguments in
      if takes = 0 && given > 0 then
        takes_no_arguments pattern.location name.node;
      if given = 0 && takes > 0 then
        Diagnostics.fail pattern.location
          ~hint:
            (Printf.sprintf "write `%s(%s)` to match whatever it holds"
               name.node
               (String.concat ", " (List.init takes (fun _ -> Ast.unused))))
          (Printf.sprintf "`%s` takes %d %s, but this pattern has none"
             name.node takes (plural takes "argument"));
      (match constructor.fields with
      | [] ->
          List.iter
            (fun (argument : Ast.pattern_argument) ->
              match argument with
              | PatternPositional _ -> ()
              | PatternField (field, _) ->
                  Diagnostics.fail field.location
                    ~hint:"write the pattern on its own"
                    (Printf.sprintf "the data of `%s` has no names" name.node))
            arguments
      | fields ->
          line_up In_pattern pattern.location name.node fields
            (List.map
               (fun (argument : Ast.pattern_argument) ->
                 match argument with
                 | PatternField (field, _) ->
                     Names (field, Ast.pattern_argument_source argument)
                 | PatternPositional { node = PatternWildcard; _ } -> Blank
                 | PatternPositional { node = PatternName field; location }
                   when List.mem field.node fields ->
                     ensure_new ~as_field:true env (Ast.mk location field.node);
                     Names (Ast.mk location field.node, field.node)
                 | PatternPositional part ->
                     Unnamed
                       {
                         at = part.location;
                         written = Ast.pattern_source part;
                         is_a_name =
                           (match part.node with
                           | PatternName _ -> true
                           | _ -> false);
                       })
               arguments));
      if given <> takes then
        Diagnostics.fail pattern.location
          (Printf.sprintf "`%s` takes %d %s, but this pattern has %d" name.node
             takes (plural takes "argument") given);
      List.fold_left2
        (fun env argument ty ->
          (match argument with
          | Ast.PatternField (field, _) ->
              Occurrences.record env.modules.occurrences field ~typ:ty
                (Field (constructor.from_module, name.node))
          | PatternPositional { node = PatternName field; _ }
            when constructor.fields <> [] ->
              Occurrences.record env.modules.occurrences field ~shorthand:true
                (Field (constructor.from_module, name.node))
          | PatternPositional _ -> ());
          check_pattern ~in_binding env (Ast.pattern_argument_value argument) ty)
        env arguments argument_types

(* A pattern as {!Coverage} sees it. A constructor goes by the name that
   [env] holds it under, so that one written with its module and one written
   without are the same constructor. *)
let rec simplified env (pattern : Ast.pattern) : Coverage.pattern =
  let simplified = simplified env in
  match (unqualified_pattern env pattern).node with
  | PatternWildcard | PatternName _ -> Anything
  | PatternQualified _ ->
      invalid_arg "Type_checker: a pattern that kept its module"
  | PatternNumber number -> Number (Core.pattern_key env.core number)
  | PatternString text -> Text text
  | PatternChar character -> Character character
  | PatternPrefix (text, _) -> Prefix text
  | PatternConstructor (name, arguments) ->
      Constructed
        ( name.node,
          List.map
            (fun argument -> simplified (Ast.pattern_argument_value argument))
            arguments )
  | PatternList elements ->
      List.fold_right
        (fun element rest ->
          Coverage.Constructed (Coverage.cons, [ simplified element; rest ]))
        elements
        (Coverage.Constructed (Coverage.empty_list, []))
  | PatternCons (first, rest) ->
      Constructed (Coverage.cons, [ simplified first; simplified rest ])

(* Every constructor of the type that [name] belongs to, with its arity. *)
let siblings env name =
  let constructor = Names.find name env.constructors in
  List.map
    (fun sibling -> (sibling, (Names.find sibling env.constructors).arity))
    (Names.find constructor.of_type env.types).constructors

(* Fail if a branch of the [match] at [keyword] can never be chosen, or if
   some value gets past all of them. The patterns have been checked. *)
let check_coverage env (keyword : Location.t) (branches : Ast.branch list) =
  let siblings = siblings env in
  let patterns =
    List.fold_left
      (fun earlier (branch : Ast.branch) ->
        let pattern = simplified env branch.pattern in
        if
          Coverage.unreachable ~siblings ~earlier:(List.map snd earlier) pattern
        then begin
          (* One branch that is enough to hide this one, if there is one. *)
          let alone =
            List.find_opt
              (fun (_, other) ->
                Coverage.unreachable ~siblings ~earlier:[ other ] pattern)
              earlier
          in
          let related, hint =
            match alone with
            | Some ((first : Ast.pattern), other) ->
                if Coverage.unreachable ~siblings ~earlier:[ pattern ] other
                then
                  ( [
                      Diagnostics.related first.location
                        "matches exactly the same values";
                    ],
                    "remove one of these branches" )
                else
                  ( [
                      Diagnostics.related first.location
                        "already matches everything this pattern matches";
                    ],
                    "put the more specific pattern first" )
            | None ->
                ( [],
                  "remove this branch; the branches above already match \
                   everything it does" )
          in
          Diagnostics.fail branch.pattern.location ~related ~hint
            "this branch can never be chosen"
        end;
        earlier @ [ (branch.pattern, pattern) ])
      [] branches
  in
  match Coverage.missing ~siblings (List.map snd patterns) with
  | None -> ()
  | Some example ->
      let rec has (wanted : Coverage.pattern -> bool)
          (pattern : Coverage.pattern) =
        wanted pattern
        ||
        match pattern with
        | Number _ | Text _ | Character _ | Prefix _ | Anything -> false
        | Constructed (_, arguments) -> List.exists (has wanted) arguments
      in
      let has_number =
        has (fun pattern -> match pattern with Number _ -> true | _ -> false)
      in
      let has_text =
        has (fun pattern -> match pattern with Text _ -> true | _ -> false)
      in
      let has_character =
        has (fun pattern ->
            match pattern with Character _ -> true | _ -> false)
      in
      Diagnostics.fail keyword
        ~hint:
          (if has_number example then
             "no list of numeric patterns covers every number; match the rest \
              with a name or with `_`, as in `| _ -> …`"
           else if has_text example then
             "no list of strings covers every String; match the rest with a \
              name or with `_`, as in `| _ -> …`"
           else if has_character example then
             "no list of characters covers every Char; match the rest with a \
              name or with `_`, as in `| _ -> …`"
           else
             "add a branch for it, or finish with `| _ -> …` to match whatever \
              is left")
        (Printf.sprintf
           "this `match` does not cover every case: nothing matches `%s`"
           (Coverage.to_string example))

(* A pattern before [=] must match the whole value, whatever it is. *)
let matches_every_value env (pattern : Ast.pattern) matched =
  match
    Coverage.missing ~siblings:(siblings env) [ simplified env pattern ]
  with
  | None -> ()
  | Some example ->
      Diagnostics.fail pattern.location
        ~hint:
          (Option.value (binding_hint matched)
             ~default:
               "a binding takes a value apart only where one pattern matches \
                whatever the value is; use a `match`, which has a branch for \
                each case")
        (Printf.sprintf
           "this pattern does not match every value: it leaves out `%s`"
           (Coverage.to_string example))

(* The pattern before [<-] has been checked against the right side. Only
   the outer constructor can fail: check coverage of what it holds, then
   put the constructor back on any counterexample. *)
let matches_every_success env (pattern : Ast.pattern) matched =
  let not_standard () =
    Diagnostics.fail pattern.location
      ~hint:"use a `match` to give an answer for each case of another type"
      "`<-` takes only the `Some` of `Option` or the `Ok` of `Result` from the \
       standard library"
  in
  match (simplified env pattern, Effects.expose env.effects matched) with
  | Constructed (name, [ part ]), Named (family, _ :: errors) ->
      let constructor = Names.find name env.constructors in
      (match errors with
      | [] when declared_in env constructor "Option" -> ()
      | [ _ ] when declared_in env constructor "Result" -> ()
      | _ -> not_standard ());
      (match Coverage.missing ~siblings:(siblings env) [ part ] with
      | None -> ()
      | Some example ->
          Diagnostics.fail pattern.location
            ~hint:
              (Printf.sprintf
                 "write `%s(value) <- …` and use a `match` on `value` to \
                  handle each case"
                 name)
            (Printf.sprintf
               "this pattern does not match every success: it leaves out `%s`"
               (Coverage.to_string (Constructed (name, [ example ])))));
      (family, errors)
  | _ -> not_standard ()

(* A failed step gives this [let] its answer. That answer must also be the
   type of the rest of the block. Only the error travels from one to the
   other: in particular, [Err(e)] can stand for a fresh success type. *)
let pass_failure env arrow (family, errors) answer =
  let expected =
    Named (family, Types.fresh env.variables ~level:env.level :: errors)
  in
  let common = joined env arrow answer in
  unify_at env arrow ~actual:expected ~expected:common ~otherwise:(fun unmet ->
      match (errors, resolve answer) with
      | [ error ], Named (other, [ _; rest ]) when other = family ->
          let show = printer_for [ error; rest ] in
          Diagnostics.fail arrow
            ~hint:
              (Option.value unmet
                 ~default:
                   "`<-` passes the error on unchanged; use `Result.map_error` \
                    to change it, or handle it with a `match`")
            (Printf.sprintf
               "this step has error type `%s`, but the rest of this `let` has \
                error type `%s`"
               (show error) (show rest))
      | _, other ->
          let success, failure, required =
            match errors with
            | [] -> ("Some", "None", "an Option")
            | _ -> ("Ok", "Err(…)", "a Result")
          in
          let hint =
            match other with
            | Named (("Result" | "Option"), _) ->
                "`<-` never turns an `Option` into a `Result` or a `Result` \
                 into an `Option`; use a `match` to say what the failure means"
            | _ ->
                Printf.sprintf
                  "give the answer after `in` explicitly, as in `%s(…)`, or \
                   use a `match` to handle `%s` here"
                  success failure
          in
          Diagnostics.fail arrow
            ~hint:(Option.value unmet ~default:hint)
            (Printf.sprintf
               "this step can give `%s`, so this `let` must give %s, but the \
                rest of it gives %s"
               failure required (a answer)));
  common

(* A handler selects whole groups by naming their operations. Check the
   heads before the target so we know exactly which groups to stop. Each
   operation has a fixed signature, including any functions it takes or
   returns; there is nothing to instantiate and the head is not a call. *)
let handler_branches env keyword branches =
  let answered = Hashtbl.create 8 in
  let selected = ref [] in
  let branch (branch : Ast.handler_branch) =
    let head = unqualified env branch.operation in
    let token =
      match head.node with
      | Var name -> name
      | _ -> invalid_arg "Type_checker: an operation without a name"
    in
    let written = token.node in
    let name, members, ty =
      match Names.find_opt written env.names with
      | Some
          ({ origin = Operation { name; members }; binding = Value scheme; _ }
           as entry) ->
          let typ = Effects.typ scheme in
          Core.refer env.core branch.operation entry.source typ Evidence.none;
          Occurrences.record env.modules.occurrences token ~typ
            (value_target entry);
          (name, members, typ)
      | Some _ ->
          Diagnostics.fail head.location
            ~hint:
              "name the operation declared in an `effect`, not a function that \
               calls it or a value that holds it"
            (Printf.sprintf "`%s` is not an operation" written)
      | None ->
          Diagnostics.fail head.location
            ?hint:(value_elsewhere env.modules written)
            (Printf.sprintf "there is no operation named `%s` in scope" written)
    in
    let params, group, result =
      match ty with
      | Function (params, Uses ([ Requirements.Group group ], _), result) ->
          (params, group, result)
      | _ -> invalid_arg "Type_checker: an operation without its group"
    in
    (match Hashtbl.find_opt answered name with
    | Some first ->
        Diagnostics.fail head.location
          ~related:[ Diagnostics.related first "first answered here" ]
          ~hint:"keep just one answer for this operation"
          (Printf.sprintf "`%s` is answered twice in this `handle`" written)
    | None -> Hashtbl.add answered name head.location);
    if not (List.mem_assoc group !selected) then
      selected := (group, members) :: !selected;
    let needed = List.length params and given = List.length branch.params in
    if needed <> given then
      Diagnostics.fail head.location
        ~hint:
          (if needed = 0 then Printf.sprintf "write `| %s() -> …`" written
           else
             "give each argument a name in declaration order, or write `_` for \
              one the answer does not use")
        (Printf.sprintf "`%s` takes %d %s, but this branch has %d %s" written
           needed (plural needed "argument") given (plural given "parameter"));
    let env =
      List.fold_left2
        (fun env name ty -> bind_parameter env name ty Stated)
        env branch.params params
    in
    (env, written, branch.answer, result)
  in
  let answers = List.map branch branches in
  let groups =
    List.map
      (fun (group, members) ->
        let missing =
          List.filter (fun name -> not (Hashtbl.mem answered name)) members
        in
        if missing <> [] then
          Diagnostics.fail keyword
            ~hint:
              "answer every operation of the group once; to pass one on, call \
               it in its own branch"
            (Printf.sprintf "this `handle` does not answer %s of `%s`"
               (listed missing) group);
        group)
      (List.rev !selected)
  in
  (groups, answers)

(* User files have the standard [Pair] by default. As for [<-], a file of
   the library can have a constructor of the same name and mean another. *)
let require_pair env at =
  match Names.find_opt "Pair" env.constructors with
  | Some ({ of_type = "Pair"; arity = 2; _ } as pair)
    when declared_in env pair "Pair" ->
      ()
  | _ ->
      Diagnostics.fail at ~hint:"write `import Pair exposing (Pair(..))`"
        "a handler with state needs the `Pair` of the standard library"

(* A branch can compute its pair any way it likes. Where it builds one
   directly, point to the part at fault, not the whole answer. *)
let check_answer env name state (answer : Ast.expr) ~actual ~expected =
  let check (part : Ast.expr) ~actual ~expected what =
    unify_at env part.location ~expected ~actual ~otherwise:(fun unmet ->
        let a = describing [ expected; actual ] in
        Diagnostics.fail part.location
          ?hint:
            (first_hint
               [
                 conversion_hint env part ~expected ~actual;
                 mismatch_hint env part unmet ~expected ~actual;
               ])
          (Printf.sprintf "%s %s, but this is %s" what (a expected) (a actual)))
  in
  let operation = Printf.sprintf "`%s` must be answered with" name in
  match state with
  | None -> check answer ~actual ~expected operation
  | Some (binding, current) -> (
      match (Effects.expose env.effects actual, expected) with
      | Named ("Pair", [ returned; next ]), Named ("Pair", [ result; _ ]) ->
          let first, second =
            match answer.node with
            | Call
                ( { node = Constructor _ | QualifiedConstructor _; _ },
                  [ Positional first; Positional second ] ) ->
                (first, second)
            | _ -> (answer, answer)
          in
          check first ~actual:returned ~expected:result operation;
          check second ~actual:next ~expected:current
            (Printf.sprintf "the next state of `%s` must be" binding)
      | _ ->
          unify_at env answer.location ~actual ~expected
            ~otherwise:(fun unmet ->
              let a = describing [ expected; actual ] in
              Diagnostics.fail answer.location
                ~hint:
                  (Option.value unmet
                     ~default:
                       "a stateful branch gives `Pair(answer, next_state)`; \
                        the caller gets just the answer")
                (Printf.sprintf
                   "the branch for `%s` must give %s, but this is %s" name
                   (a expected) (a actual))))

(* Each use of a generic function gets its own copy of the type. Within an
   unfinished group the uses share the definition's type and requirements. *)
let use_value env (expr : Ast.expr) (name : string Ast.located) (entry : entry)
    scheme =
  let at = expr.location in
  let typ, asked = Effects.instantiate env.effects at scheme in
  let evidence =
    Evidence.ask env.evidence ~enclosing:env.enclosing ~inside:env.inside at
      (match entry.origin with
      | In_progress (_, scope) -> Recursive scope
      | _ -> Use asked)
  in
  Core.refer env.core expr entry.source typ evidence;
  if asked <> [] then
    env.waiting :=
      {
        asker = Use { name = Ast.mk at name.node; used_as = typ; asked };
        written_in = env.inside;
      }
      :: !(env.waiting);
  let occurrences = env.modules.occurrences in
  if Occurrences.enabled occurrences then begin
    let obligations =
      match entry.origin with
      | In_progress _ -> Occurrences.Recursive
      | _ -> At (at, asked)
    in
    Occurrences.record occurrences name ~typ ~obligations (value_target entry)
  end;
  typ

(* Unlike comparison, representation-preserving arithmetic must constrain
   an unknown immediately: the result can be that very same type. *)
let require_number env symbol need (operand : Ast.expr) ty =
  match resolve ty with
  | Variable { contents = Unsolved (_, p) } ->
      if not (Types.covers p.needs need) then
        numeric_use env ~literal:false operand.location ty need
  | known -> (
      match Types.outstanding ~requirements:(requirements env) need known with
      | Ok _ -> ()
      | Error cause -> (
          let fail ?hint message =
            Diagnostics.fail operand.location ?hint message
          in
          match known with
          | Variable { contents = Rigid (name, _, _) } ->
              fail ?hint:(unmet_reason env cause)
                (Printf.sprintf "`%s` needs `%s : %s`" symbol name.spelling
                   (constraint_name need))
          | _ ->
              let compatible ty =
                Result.is_ok
                  (Types.outstanding ~requirements:(requirements env) need ty)
              in
              let hint =
                match (symbol, known) with
                | _, Named _
                  when Option.fold ~none:false ~some:compatible
                         (nonzero_payload env known) ->
                    Some unwrap_hint
                | _, Named ("Option", [ inner ]) when compatible inner ->
                    checked_number_hint env known
                | "/", Float -> Some "use `/.` for division with a Float"
                | ("+" | "^"), String ->
                    Some
                      (Printf.sprintf
                         "`%s` works on numbers; use `<>` to join Strings"
                         symbol)
                | "+", Named ("List", _) ->
                    Some "`+` works on numbers; use `++` to append lists"
                | _, (Char | String) ->
                    conversion_hint env operand ~expected:Int ~actual:ty
                | _ -> None
              in
              let hint =
                first_hint
                  [
                    hint;
                    unapplied_hint operand ~expected:Int ~actual:ty;
                    settled_hint env operand;
                  ]
              in
              let what =
                if need = Exact then "an exact number" else "a number"
              in
              fail ?hint
                (Printf.sprintf "`%s` needs %s, but this is %s" symbol what
                   (a ty))))

(* The type of [expr]. Anything not known yet is a variable that later uses
   solve.

   [expected] is the type its context asks for, where the context has one. It
   never decides whether a program is accepted: whoever passes [expected] still
   unifies it with the result, and words the mismatch. It is here for the
   messages, so that an [fn] with the wrong number of parameters, or one
   written where no function belongs, is reported as that. [called_with]
   lets a field error show a corrected call before its arguments are checked. *)
let rec infer ?expected env expr =
  infer_resolved ?expected ~called_with:[] env expr (unqualified env expr)

and infer_resolved ?expected ~called_with (env : env) original expr =
  let typ = infer_node ?expected ~called_with env original expr in
  Core.record env.core original typ;
  typ

and infer_node ?expected ~called_with (env : env) original (expr : Ast.expr) :
    Types.t =
  match expr.node with
  | Number token -> infer_number env ~pattern:false token
  | String _ -> String
  | Char _ -> Char
  | List elements -> infer_list ?expected env elements
  | QualifiedVar _ | QualifiedConstructor _ ->
      invalid_arg "Type_checker: a name that kept its module"
  | Binary
      (Cons, { node = Constructor { node = module_name; _ }; location }, right)
    when Names.mem module_name env.modules.imports
         && not (Names.mem module_name env.constructors) ->
      (* [Shape::area], as Rust and C++ reach into a module. *)
      let wanted =
        match right.node with
        | Var name
        | Constructor name
        | Call ({ node = Var name | Constructor name; _ }, _) ->
            name.node
        | _ -> "name"
      in
      Diagnostics.fail location
        ~hint:
          (Printf.sprintf
             "write `%s.%s`; `::` puts an element in front of a list"
             module_name wanted)
        "a name of a module is written with a dot, not with `::`"
  | Constructor written -> (
      let name = written.node in
      match Names.find_opt name env.constructors with
      | Some constructor ->
          let token = constructor_token original in
          let _, _, typ = use_constructor env token constructor in
          Occurrences.record env.modules.occurrences token ~typ
            (Constructor constructor.from_module);
          typ
      | None ->
          unknown_constructor env (Ast.mk expr.location name) ~matched:expected)
  | Var written -> (
      let name = written.node in
      match Names.find_opt name env.names with
      | Some ({ binding = Value scheme; _ } as entry) ->
          use_value env original written entry scheme
      | Some { binding = Unresolved; _ } ->
          (* Declarations are checked after the ones they mention, so this is
             unreachable unless that ordering is wrong. *)
          Diagnostics.fail expr.location
            (Printf.sprintf "the type of `%s` is not known at this point" name)
      | None ->
          Diagnostics.fail expr.location
            ?hint:(value_elsewhere env.modules name)
            (Printf.sprintf "there is no value named `%s` in scope" name))
  | Unary (Negate, ({ node = Number _; _ } as operand)) ->
      infer ?expected env operand
  | Unary (Negate, operand) ->
      let ty = infer env operand in
      require_number env "-" Numeric operand ty;
      Core.operate env.core original
        (Preserve (representation env operand.location ty));
      ty
  | Unary (Not, operand) ->
      let expected = Types.bool in
      let actual = infer env operand in
      unify_at env operand.location ~expected ~actual ~otherwise:(fun unmet ->
          Diagnostics.fail operand.location
            ?hint:(mismatch_hint env operand unmet ~expected ~actual)
            (Printf.sprintf "`not` needs a Bool, but this is %s" (a actual)));
      expected
  | Binary (op, left, right) -> infer_binary env expr op left right
  | Call (callee, arguments) ->
      infer_call ?expected env expr.location callee arguments
  | Pipe { value; callee; arguments; call } ->
      infer_call ?expected ~piped:value env call callee arguments
  | Access (value, field) -> (
      let value_type = infer env value in
      match resolve value_type with
      | Variable { contents = Unsolved (own, _) } ->
          (* Nothing says what the value is yet. The rest of the declaration
             may, so the read waits for its end. The type of the field lives
             where the type of the value does: a declaration in between is
             not generic in it. *)
          let result = Types.fresh env.variables ~level:env.level in
          Types.hold ~level:own result;
          env.waiting :=
            {
              asker =
                Read
                  {
                    read = original;
                    effects = env.effects;
                    modules = env.modules;
                    value;
                    field;
                    called_with;
                    value_type;
                    result;
                  };
              written_in = env.inside;
            }
            :: !(env.waiting);
          result
      | _ -> read_field env ~level:env.level ~called_with value field value_type
      )
  | Update { constructor; from; changes } ->
      infer_update env expr constructor from changes
  | If (condition, then_branch, else_branch) ->
      check_condition env "if" condition;
      let first =
        first_result env then_branch (infer ?expected env then_branch)
      in
      let actual = infer ?expected env else_branch in
      (check_result ?context:expected env `If first else_branch actual).common
  | Let (locals, body) -> infer_let ?expected env locals body
  | Lambda (params, body) -> infer_lambda ?expected env expr params body
  | Match { keyword; subject; branches } ->
      infer_match ?expected env keyword subject branches
  | Handle { keyword; target; state; branches } ->
      infer_handle ?expected env keyword target state branches

and check_condition env keyword condition =
  let expected = Types.bool in
  let actual = infer env condition in
  unify_at env condition.location ~expected ~actual ~otherwise:(fun unmet ->
      Diagnostics.fail condition.location
        ?hint:(mismatch_hint env condition unmet ~expected ~actual)
        (Printf.sprintf
           "the condition of an `%s` must be a Bool, but this is %s" keyword
           (a actual)))

(* Every element is checked against the type of the first one, the way the
   branches of a [match] are. An empty list is a list of anything, for the
   code around it to settle. *)
and infer_list ?expected env (elements : Ast.expr list) : Types.t =
  match elements with
  | [] -> Types.list (Types.fresh env.variables ~level:env.level)
  | first :: rest ->
      let expected =
        match Option.map resolve expected with
        | Some (Named ("List", [ element ])) -> Some element
        | _ -> None
      in
      let first = first_result env first (infer ?expected env first) in
      let result =
        List.fold_left
          (fun earlier element ->
            let actual = infer ~expected:earlier.common env element in
            check_result ?context:expected env `List earlier element actual)
          first rest
      in
      Types.list result.common

(* Every branch is checked against the type of the first one, the way the
   [else] of an [if] is checked against its [then]. *)
and infer_match ?expected env keyword (subject : Ast.expr)
    (branches : Ast.branch list) : Types.t =
  let matched = infer env subject in
  let result =
    List.fold_left
      (fun earlier (branch : Ast.branch) ->
        let env = check_pattern ~subject env branch.pattern matched in
        let actual = infer ?expected env branch.body in
        match earlier with
        | None -> Some (first_result env branch.body actual)
        | Some earlier ->
            Some
              (check_result ?context:expected env `Match earlier branch.body
                 actual))
      None branches
  in
  Queue.add (fun () -> check_coverage env keyword branches) env.coverage;
  match result with
  | Some result -> result.common
  | None -> invalid_arg "Type_checker: a match without branches"

(* The target contributes only what the handler does not answer. Its type
   goes through unchanged: in particular, an arrow in the result still needs
   everything it did before. The answers run in the original invocation. *)
and infer_handle ?expected env keyword target state branches =
  let branch_env, state, expected =
    match state with
    | None -> (env, None, expected)
    | Some (name, initial) ->
        ensure_new env name;
        require_pair env name.location;
        let result, seed =
          match Option.map resolve expected with
          | Some (Named ("Pair", [ result; seed ])) -> (Some result, Some seed)
          | _ -> (None, None)
        in
        (* As in a fold, the initializer and every subsequent state flow
           into one common type. A function in that state can come from
           either, without making the initializer itself need more. *)
        let first = infer ?expected:seed env initial in
        let current = joined env initial.location first in
        let origin =
          if Types.unsolved current = [] then Stated else Open_value
        in
        (bind env name current origin, Some (name.node, current), result)
  in
  let with_state ty =
    match state with
    | None -> ty
    | Some (_, current) -> Named ("Pair", [ ty; current ])
  in
  let groups, answers = handler_branches branch_env keyword branches in
  let invocation =
    Effects.handling env.effects keyword ~groups ~inside:env.invocation
  in
  let result = infer ?expected { env with invocation } target in
  List.iter
    (fun (env, name, answer, result) ->
      let expected = with_state result in
      let actual = infer ~expected env answer in
      check_answer env name state answer ~actual ~expected)
    answers;
  with_state result

and infer_lambda ?expected env (lambda : Ast.expr) (params : Ast.param list)
    (body : Ast.expr) : Types.t =
  let expected = Option.map resolve expected in
  (* What the context says about each parameter and about the result. It says
     nothing unless it expects a function with this many parameters. *)
  let expected_params, expected_result =
    match expected with
    | Some (Function (expected_params, _, result))
      when List.compare_lengths expected_params params = 0 ->
        (List.map Option.some expected_params, Some result)
    | _ -> (List.map (fun _ -> None) params, None)
  in
  let env, param_types =
    List.fold_left2
      (fun (env, types) (param : Ast.param) expected_param ->
        let is_used = param.name.node <> Ast.unused in
        if is_used then ensure_new env param.name;
        let ty, origin =
          match (param.annotation, expected_param, expected) with
          | Some annotation, _, _ ->
              let variable =
                type_variable_in_scope env
                  ~hint:
                    "only the signature of a `fun` introduces a type variable; \
                     write a type such as `Int`, or leave the annotation out"
              in
              (annotated_type env ~variable annotation, Stated)
          | None, Some ty, _ -> (
              (* A type that the context states is as good as an annotation.
                 One that it leaves open is settled by how the parameter is
                 used. *)
              let ty = Types.distinct ~level:env.level ty in
              match resolve ty with
              | Variable { contents = Unsolved _ } -> (ty, Parameter)
              | _ -> (ty, Stated))
          | None, None, Some (Function _ as expected) ->
              let count = List.length params in
              Diagnostics.fail lambda.location
                (Printf.sprintf
                   "this function takes %d %s, but %s is expected here" count
                   (plural count "parameter") (a expected))
          | None, None, (None | Some (Variable { contents = Unsolved _ })) ->
              (Types.fresh env.variables ~level:env.level, Parameter)
          | None, None, Some expected ->
              Diagnostics.fail lambda.location
                (Printf.sprintf "this is a function, but %s is expected here"
                   (a expected))
        in
        ((if is_used then bind env param.name ty origin else env), ty :: types))
      (env, []) params expected_params
  in
  let invocation = Effects.fresh env.effects in
  let result = infer ?expected:expected_result { env with invocation } body in
  Function (List.rev param_types, invocation, result)

and infer_binary env (whole : Ast.expr) op (left : Ast.expr) (right : Ast.expr)
    : Types.t =
  let symbol = Ast.binary_op_symbol op in
  (* The left operand is checked before the right one is looked at. What the
     left one says about a name is then known on the right, and a mistake is
     reported where a reader first meets it. *)
  (* The type of the other operand, where finding it out fails nowhere. It is
     only for a hint, on the way to an error. *)
  let type_of (operand : Ast.expr) =
    Result.to_option (Diagnostics.catch (fun () -> infer env operand))
  in
  let number need operand =
    let ty = infer env operand in
    require_number env symbol need operand ty;
    ty
  in
  let divisor check =
    let ty = infer env right in
    let decide () = check (Option.value (nonzero_payload env ty) ~default:ty) in
    if open_shape ty then env.divisors := (ty, decide) :: !(env.divisors)
    else decide ()
  in
  match rule_of op with
  | (Preserving | Power) as rule ->
      let base = number Numeric left in
      (match rule with
      | Power ->
          let actual = infer env right in
          unify_at env right.location ~expected:Int ~actual
            ~otherwise:(fun unmet ->
              let hint =
                match Types.for_diagnostic actual with
                | Rational | Float ->
                    Some "use `Float.pow(…)` for a Float exponent"
                | _ -> mismatch_hint env right unmet ~expected:Int ~actual
              in
              Diagnostics.fail right.location ?hint
                (Printf.sprintf "`^` needs an Int exponent, but this is %s"
                   (a actual)))
      | _ ->
          let other = number Numeric right in
          unify_at env right.location ~expected:base ~actual:other
            ~otherwise:(different_operands env op left base right other));
      Core.operate env.core whole
        (Preserve (representation env left.location base));
      base
  | Quotient (need, result) ->
      let a = number need left in
      (* Even two uses of the same parameter are two independent inputs to
         division. Never unify them or group their requests as one promise. *)
      let first = representation env left.location a in
      let select b =
        require_number env symbol need right b;
        let second = representation env right.location b in
        Core.operate env.core whole (Divide (first, second))
      in
      if op = DivExact then divisor select else select (infer env right);
      result
  | Fixed (expected, result) ->
      let check_operand ~beside (operand : Ast.expr) actual =
        unify_at env operand.location ~expected ~actual ~otherwise:(fun unmet ->
            Diagnostics.fail operand.location
              ?hint:
                (first_hint
                   [
                     operand_hint env op operand ~beside:(beside ()) ~expected
                       ~actual;
                     mismatch_hint env operand unmet ~expected ~actual;
                   ])
              (Printf.sprintf "`%s` needs %s on each side, but this is %s"
                 symbol (a expected) (a actual)))
      in
      check_operand ~beside:(fun () -> type_of right) left (infer env left);
      let check = check_operand ~beside:(fun () -> None) right in
      if op = Div || op = Mod then divisor check else check (infer env right);
      result
  | In_front ->
      let element = joined env left.location (infer env left) in
      let expected = Types.list element in
      let actual = infer ~expected env right in
      (* What is known not to be a list is reported as that. A list of the
         wrong elements is a mismatch between the two sides. *)
      if not (is_a_list actual || open_shape actual) then
        Diagnostics.fail right.location
          ?hint:
            (first_hint
               [
                 (if is_a_list element then
                    Some
                      "the list goes after `::`; to add an element at the end \
                       of a list, write `list ++ [element]`"
                  else None);
                 mismatch_hint env right None ~expected ~actual;
                 Some
                   "a list goes after `::`, as in `first :: [second]` or \
                    `first :: []`";
               ])
          (Printf.sprintf
             "`::` puts an element in front of a list, but this is %s"
             (a actual));
      unify_at env right.location ~expected ~actual ~otherwise:(fun unmet ->
          let show = printer_for [ element; actual ] in
          let a = describing [ element; actual ] in
          let at, conversion =
            match resolve actual with
            | Named ("List", [ ty ])
              when number_for_hint ty = Rational && resolve element = Int ->
                (left.location, Some int_to_rational)
            | Named ("List", [ ty ])
              when resolve ty = Int && number_for_hint element = Rational ->
                ( right.location,
                  Some
                    "convert the integers with `List.map(…, Int.to_rational)`"
                )
            | _ -> (right.location, None)
          in
          Diagnostics.fail at
            ?hint:
              (first_hint
                 [
                   conversion;
                   (if show element = show actual then
                      Some "to append two lists, write `++`"
                    else None);
                   mismatch_hint env right unmet ~expected ~actual;
                 ])
            (Printf.sprintf
               "`::` puts an element in front of a list of its own type, but \
                the element is %s and the list is %s"
               (a element) (a actual)));
      expected
  | Appended ->
      let needs_a_list (operand : Ast.expr) ty ~hint =
        Diagnostics.fail operand.location
          ?hint:
            (first_hint
               [
                 (match resolve ty with
                 | String -> Some "`++` appends lists; use `<>` to join Strings"
                 | Bytes ->
                     Some
                       "`++` appends lists; use `Bytes.concat([left, right])` \
                        to join bytes"
                 | _ -> None);
                 hint ();
                 mismatch_hint env operand None
                   ~expected:
                     (Types.list (Types.fresh env.variables ~level:env.level))
                   ~actual:ty;
                 Some "a list of one element is written `[…]`";
               ])
          (Printf.sprintf "`++` needs a list on each side, but this is %s"
             (a ty))
      in
      let left_type = infer env left in
      if not (is_a_list left_type || open_shape left_type) then
        needs_a_list left left_type ~hint:(fun () ->
            match type_of right with
            | Some right_type when is_a_list right_type ->
                Some "to put an element in front of a list, write `::`"
            | _ -> None);
      (* An operand that nothing is known about yet is a list from here on. *)
      let as_a_list (operand : Ast.expr) ty =
        let list = Types.list (Types.fresh env.variables ~level:env.level) in
        unify_at env operand.location ~expected:list ~actual:ty
          ~otherwise:(fun _ -> needs_a_list operand ty ~hint:(fun () -> None))
      in
      as_a_list left left_type;
      let left_type = joined env left.location left_type in
      let right_type = infer ~expected:left_type env right in
      if not (is_a_list right_type || open_shape right_type) then
        needs_a_list right right_type ~hint:(fun () ->
            Some
              "to add one element at the end of a list, write a list of one: \
               `list ++ [element]`");
      as_a_list right right_type;
      unify_at env right.location ~expected:left_type ~actual:right_type
        ~otherwise:(fun unmet ->
          let a = describing [ left_type; right_type ] in
          Diagnostics.fail right.location
            ?hint:
              (mismatch_hint env right unmet ~expected:left_type
                 ~actual:right_type)
            (Printf.sprintf
               "`++` appends two lists of the same type, but the left side is \
                %s and the right side is %s"
               (a left_type) (a right_type)));
      left_type
  | (Equality | Ordering) as rule ->
      let left_type = infer env left in
      check_comparable env op left left_type;
      let right_type = infer env right in
      if rule = Equality then check_comparable env op right right_type;
      (* Both operands flow into the comparison, not one into the other.
         Even an unused type argument can contain a callback. Match the
         common type inferred at a call to [same?(x, y) = x == y]. *)
      let compared = joined env left.location left_type in
      unify_at env right.location ~expected:compared ~actual:right_type
        ~otherwise:(different_operands env op left left_type right right_type);
      (* If the left side was unknown until now, the right side is what says
         what is compared. *)
      check_comparable env op right compared;
      (* The type may not be known yet: the operands can be parameters whose
         types a later part of this declaration settles. The comparison waits
         for the end of the declaration. *)
      if Types.unsolved compared <> [] then
        env.waiting :=
          {
            asker = Comparison { op; left; right; compared };
            written_in = env.inside;
          }
          :: !(env.waiting);
      let need : Types.need = if rule = Ordering then Comparable else Eq in
      let evidence =
        Evidence.ask env.evidence ~enclosing:env.enclosing ~inside:env.inside
          whole.location
          (Comparison (compared, need))
      in
      Core.operate env.core whole (Compare evidence);
      if op = Eq && Option.is_some env.modules.example_of then
        env.example_equalities :=
          (whole, (compared, evidence)) :: !(env.example_equalities);
      Types.bool

(* A call: [at] is where it is written. [piped] is the value before the [|>]
   when the call is on the right of one. It is the first argument, in front
   of [arguments], and the messages tell it from the ones that are written
   between the parentheses. *)
and infer_call ?expected ?(piped : Ast.expr option) env (at : Location.t)
    (original : Ast.expr) (arguments : Ast.argument list) : Types.t =
  let callee = unqualified env original in
  let supplied = Ast.call_arguments ?piped arguments in
  (* Anything that is a function can be called. Messages name it when it has a
     name. *)
  let name =
    match callee.node with
    | Var name | Constructor name -> Some name.node
    | _ -> None
  in
  let described =
    match name with
    | Some name -> Printf.sprintf "`%s`" name
    | None -> "this function"
  in
  let callee_type =
    match callee.node with
    | Var { node = name; _ } when Option.is_none (lookup env name) ->
        Diagnostics.fail callee.location
          ?hint:(value_elsewhere env.modules name)
          (Printf.sprintf "there is no function named `%s` in scope" name)
    | Constructor { node = name; _ } when not (Names.mem name env.constructors)
      ->
        (* What the call is expected to build says which constructors there
           are to choose from. *)
        unknown_constructor env (Ast.mk callee.location name) ~matched:expected
    | _ -> infer_resolved ~called_with:supplied env original callee
  in
  let not_a_function () =
    Diagnostics.fail callee.location
      ?hint:
        (first_hint
           [
             Option.map
               (fun name ->
                 Printf.sprintf
                   "`%s` is a type variable%s, so it can stand for any type, \
                    and nothing can be assumed about it"
                   name (of_owner env name))
               (rigid_name callee_type);
             settled_hint env callee;
           ])
      (Printf.sprintf "%s is %s, not a function, so it cannot be called"
         (match name with
         | Some name -> Printf.sprintf "`%s`" name
         | None -> "this")
         (a callee_type))
  in
  let params, invocation, result =
    match Effects.expose env.effects callee_type with
    | Function (params, invocation, result) -> (params, invocation, result)
    | Variable _ when open_shape callee_type -> (
        (* Nothing is known about the callee yet, so this call is what says
           that it is a function, and of how many parameters. Something can be
           known about its type all the same: that its values are compared,
           which a function cannot be. *)
        let params =
          List.map
            (fun _ -> Types.fresh env.variables ~level:env.level)
            supplied
        in
        let result = Types.fresh env.variables ~level:env.level in
        match
          Types.unify ~requirements:(requirements env) callee_type
            (Function (params, pure, result))
        with
        | Ok () -> (
            match Effects.expose env.effects callee_type with
            | Function (params, invocation, result) ->
                (params, invocation, result)
            | _ ->
                invalid_arg "Type_checker: the callee was just made a function")
        | Error _ -> not_a_function ())
    | _ when match callee.node with Constructor _ -> true | _ -> false ->
        takes_no_arguments at (Option.get name)
    | _ -> not_a_function ()
  in
  (* The names of the data, where the callee is a constructor that names its
     data. Only such a call gives anything by name. *)
  let fields =
    match callee.node with
    | Constructor name -> (Names.find name.node env.constructors).fields
    | _ -> []
  in
  (* What a call gives by name, where the callee is a [fun] that is called by
     its own name. *)
  let parameters =
    match callee.node with
    | Var name ->
        Option.bind (Names.find_opt name.node env.names) (fun (entry : entry) ->
            entry.parameters)
    | _ -> None
  in
  (match (fields, callee.node, piped) with
  | [], Constructor { node = name; _ }, _ ->
      List.iter
        (fun (argument : Ast.argument) ->
          match argument with
          | Positional _ -> ()
          | Field (field, _) ->
              Diagnostics.fail field.location ~hint:"write the value on its own"
                (Printf.sprintf "the data of `%s` has no names" name)
          | Named (field, _) -> no_tilde_in_data field)
        arguments
  | [], _, _ ->
      named_as_declared
        ?piped:(Option.map (fun (value : Ast.expr) -> value.location) piped)
        at ~name ~described parameters arguments
  | fields, _, Some value ->
      (* The data is given by name, every piece of it. *)
      let name = Option.get name in
      Diagnostics.fail value.location
        ~hint:(Printf.sprintf "write the call out: `%s`" (by_name name fields))
        (Printf.sprintf
           "the data of `%s` is given by name, and the value before a `|>` has \
            no name"
           name)
  | fields, _, None ->
      line_up In_call at (Option.get name) fields
        (List.map (given_value fields) arguments));
  (* [~width] on its own passes the variable of that name. *)
  List.iter
    (fun (argument : Ast.argument) ->
      match argument with
      | Named (written, { node = Var { node = variable; _ }; location })
        when location = written.location && Option.is_none (lookup env variable)
        ->
          Diagnostics.fail written.location
            ~hint:
              (Printf.sprintf
                 "`~%s` on its own passes the value named `%s`; to pass \
                  another one, write `~%s = …`"
                 variable variable variable)
            (Printf.sprintf "there is no value named `%s` in scope" variable)
      | _ -> ())
    arguments;
  let written = List.length arguments in
  let is_piped = Option.is_some piped in
  let expected = List.length params in
  let actual = List.length supplied in
  if expected <> actual then
    Diagnostics.fail at
      ?hint:
        (first_hint
           [
             (* [10 |> adder(3)], where it is what [adder(3)] returns that
                takes the value. *)
             (match (is_piped, resolve result) with
             | true, Function _ when written = expected ->
                 Some
                   (Printf.sprintf
                      "a `|>` puts its value in front of the arguments that \
                       are written; to call the function that %s returns with \
                       it, add `()` after the call"
                      (match name with
                      | Some _ -> described
                      | None -> "this call"))
             | true, _ when expected = 0 ->
                 Some
                   (Printf.sprintf
                      "a `|>` passes its value as the first argument, and %s \
                       takes none"
                      described)
             | _ -> None);
             (* [Pair(1, 2, 3)], as a language with tuples of any size
                would have it. *)
             (match callee.node with
             | Constructor { node = "Pair"; _ }
               when actual > expected
                    && (Names.find "Pair" env.constructors).of_type = "Pair"
                    && (Names.find "Pair" env.types).from_module = Some "Pair"
               ->
                 Some
                   "a pair is two values; three or more belong in a type that \
                    names each one, as in `type Point = Point(x : Float, y : \
                    Float, z : Float)`"
             | _ -> None);
             settled_hint env callee;
           ])
      (Printf.sprintf "%s takes %d %s, but this call passes %d%s" described
         expected
         (plural expected "argument")
         actual
         (* The value before a [|>] is passed, and it is not written where
            the others are. *)
         (match (is_piped, written) with
         | false, _ -> ""
         | true, 0 -> ": the value before the `|>`"
         | true, _ ->
             Printf.sprintf
               ": the value before the `|>` and %d between the parentheses"
               written));
  (* In a shorthand like [~width] or [Box(value)] one token stands for
     two bindings. The variable itself is recorded when checking the value. *)
  if Occurrences.enabled env.modules.occurrences then begin
    let label (argument : Ast.argument) typ =
      match (callee.node, argument) with
      | Var fn, Named (name, value) ->
          Occurrences.record env.modules.occurrences name ~typ
            ~shorthand:(name.location = value.location)
            (Parameter fn.location)
      | Constructor name, Positional { node = Var field; _ } ->
          let c = Names.find name.node env.constructors in
          if c.fields <> [] then
            Occurrences.record env.modules.occurrences field ~shorthand:true
              (Field (c.from_module, name.node))
      | Constructor name, Field (field, _) ->
          let c = Names.find name.node env.constructors in
          Occurrences.record env.modules.occurrences field ~typ
            (Field (c.from_module, name.node))
      | _ -> ()
    in
    List.iter2 label supplied params
  end;
  (* The function of another module that is called, if it is one: the module,
     the name of the function there, and the name that this call writes. *)
  let imported_function =
    match callee.node with
    | Var { node = written; _ } -> (
        match Names.find_opt written env.names with
        | Some { source = Imported binding; _ } ->
            Some (Option.get binding.id.owner, binding.name, written)
        | _ -> None)
    | _ -> None
  in
  (* Only conversions can be redundant. Don't offer to remove an
     arithmetic operation that happens to return its input type. *)
  let conversion =
    match imported_function with
    | Some ((("Int" | "Float" | "Char" | "Rational") as from), name, _)
      when String.starts_with ~prefix:"to_" name ->
        Some (from, name)
    | _ -> None
  in
  let converts = Option.is_some conversion in
  List.iteri
    (fun index (param, argument) ->
      let argument = Ast.argument_value argument in
      let argument_type = infer ~expected:param env argument in
      unify_at env argument.location ~expected:param ~actual:argument_type
        ~otherwise:(fun unmet ->
          let already_converted =
            match
              ( Types.for_diagnostic argument_type,
                resolve result,
                imported_function )
            with
            | Int, Int, _
            | Rational, Rational, _
            | Float, Float, _
            | String, String, _
            | Char, Char, _ ->
                converts
            | ((Int | Rational | Float | Char) as given), Named (_, [ made ]), _
              when converts ->
                (* A checked conversion gives an Option of the target type. *)
                resolve made = given
            | ( ((Int | Rational | Float) as given),
                Named (_, [ made ]),
                Some ("String", ("to_int" | "to_rational" | "to_float"), _) ) ->
                resolve made = given
            | Bytes, _, Some ("Bytes", ("from_string" | "from_list"), _)
            | String, _, Some ("Bytes", "to_string", _) ->
                true
            | Named ("List", [ element ]), _, Some ("Bytes", "to_list", _) ->
                resolve element = Int
            | _ -> false
          in
          let a = describing [ param; argument_type ] in
          (* Describe a generic parameter by what it accepts, not its
             default. List.average takes rationals as well as integers. *)
          let wanted =
            match resolve param with
            | Named ("List", [ element ]) -> (
                match resolve element with
                | Variable { contents = Unsolved (_, { needs = [ Exact ]; _ }) }
                  ->
                    "a list of exact numbers"
                | Variable
                    { contents = Unsolved (_, { needs = [ Numeric ]; _ }) } ->
                    "a list of numbers"
                | _ -> a param)
            | _ -> a param
          in
          (* The function that does the same for what is given. *)
          let twin =
            match (conversion, Types.for_diagnostic argument_type) with
            | ( Some (from, "to_string"),
                ((Int | Rational | Float | Char) as given) ) ->
                let its_module = Types.printer [ given ] given in
                if its_module = from then None
                else
                  Some
                    (Printf.sprintf
                       "`%s.to_string` takes %s; for %s, use `%s.to_string(…)`"
                       from wanted (a given) its_module)
            | _ -> (
                (* [List.length(text)]: several sequences have functions of
                   the same names for what they work on. *)
                match (imported_function, resolve argument_type) with
                | Some (from, name, written), given when index = 0 ->
                    Option.map
                      (Printf.sprintf "`%s` takes %s; for %s, use `%s(…)`"
                         written wanted (a argument_type))
                      (match (from, given) with
                      | "List", Named ("List", [ element ])
                        when name = "average" && resolve element = Float ->
                          library_function env "Float" name
                      | ("List" | "Bytes"), String ->
                          library_function env "String" name
                      | ("List" | "String"), Bytes ->
                          library_function env "Bytes" name
                      | ("String" | "Bytes"), Named ("List", [ element ])
                        when name <> "to_string" || resolve element = Char ->
                          library_function env "List" name
                      | _ -> None)
                | _ -> None)
          in
          let divisor =
            match
              (index, imported_function, nonzero_payload env argument_type)
            with
            | 1, Some (from, name, _), Some ty
              when Types.can_unify ~requirements:(requirements env) param ty
              -> (
                let direct op result =
                  Some
                    (Printf.sprintf
                       "use `%s` with this divisor for %s, or pass \
                        `NonZero.value(…)` to keep the Option"
                       op result)
                in
                match (from, name) with
                | "Rational", "divide" -> direct "/" "a Rational"
                | "Int", "divide" -> direct "div" "an Int"
                | "Int", "modulo" -> direct "mod" "an Int"
                | _ -> None)
            | _ -> None
          in
          (* [List.map(text, f)]: a String is not the list of its characters. *)
          let as_a_list =
            match (imported_function, resolve argument_type) with
            | Some ("List", _, _), String when index = 0 ->
                Option.map
                  (Printf.sprintf
                     "a String is not a list; `%s(…)` gives the list of its \
                      characters")
                  (library_function env "String" "to_list")
            | _ -> None
          in
          Diagnostics.fail argument.location
            ?hint:
              (if already_converted then
                 Some
                   (Printf.sprintf
                      "this is already %s, so there is nothing to convert"
                      (a (Types.for_diagnostic argument_type)))
               else
                 first_hint
                   [
                     twin;
                     as_a_list;
                     divisor;
                     conversion_hint env argument ~expected:param
                       ~actual:argument_type;
                     mismatch_hint env argument unmet ~expected:param
                       ~actual:argument_type;
                     settled_hint env callee;
                     in_progress_hint env callee index param;
                     (* An argument is counted as the function declares it,
                        and in a piped call the first is not written where
                        the others are. *)
                     (match
                        Option.bind parameters (fun parameters ->
                            List.nth_opt parameters index)
                      with
                     | Some (_, true) -> None
                     | Some (_, false) | None ->
                         if is_piped && index > 0 then
                           Some
                             (Printf.sprintf
                                "the value before the `|>` is argument 1 of %s"
                                described)
                         else None);
                   ])
            (match
               ( List.nth_opt fields index,
                 Option.bind parameters (fun parameters ->
                     List.nth_opt parameters index) )
             with
            | _ when is_piped && index = 0 ->
                Printf.sprintf
                  "the value before a `|>` is the first argument of %s, which \
                   must be %s, but this is %s"
                  described wanted (a argument_type)
            | Some field, _ ->
                Printf.sprintf "the field `%s` of %s must be %s, but this is %s"
                  field described wanted (a argument_type)
            | None, Some (parameter, true) ->
                Printf.sprintf
                  "the argument `%s` of %s must be %s, but this is %s" parameter
                  described wanted (a argument_type)
            | None, (Some (_, false) | None) ->
                Printf.sprintf "argument %d of %s must be %s, but this is %s"
                  (index + 1) described wanted (a argument_type))))
    (List.combine params supplied);
  Effects.call env.effects at invocation ~inside:env.invocation;
  result

(* [Point(..from, x = 1.0)]: a value of the type of [from], with new values
   for some of its fields. The constructor says what [from] is. *)
and infer_update env (update : Ast.expr) (original : Ast.expr) (from : Ast.expr)
    (changes : Ast.argument list) : Types.t =
  let callee = unqualified env original in
  let token = constructor_token original in
  let name = (constructor_token callee).node in
  let constructor =
    match Names.find_opt name env.constructors with
    | Some constructor -> constructor
    | None ->
        unknown_constructor env (Ast.mk callee.location name) ~matched:None
  in
  if constructor.fields = [] then
    Diagnostics.fail callee.location
      ~hint:
        "an update copies the fields of a value, each by its name; build this \
         one with every part, or give the data names where the type is \
         declared"
      (Printf.sprintf "`%s` does not name its data, so it has no fields to copy"
         name);
  (match (Names.find constructor.of_type env.types).constructors with
  | [ _ ] -> ()
  | constructors ->
      Diagnostics.fail callee.location
        ~hint:
          (Printf.sprintf
             "`%s` has %d constructors, so the value could have been built by \
              another one; take it apart with `match` and build the new one in \
              the branch for `%s`"
             constructor.of_type (List.length constructors) name)
        "an update is for a type with one constructor");
  let field_types, result, _ = use_constructor env token constructor in
  Occurrences.record env.modules.occurrences token ~typ:result
    (Constructor constructor.from_module);
  (* The fields whose type is not the same for every value of the type, as
     that of the [value] of a [Box<a>]. *)
  let open_fields =
    List.map
      (fun ty -> Types.unsolved ty <> [])
      (fst (instantiate_constructor env constructor))
  in
  let from_type = infer ~expected:result env from in
  unify_at env from.location ~expected:result ~actual:from_type
    ~otherwise:(fun unmet ->
      let a = describing [ result; from_type ] in
      Diagnostics.fail from.location
        ?hint:(mismatch_hint env from unmet ~expected:result ~actual:from_type)
        (Printf.sprintf "`%s` copies the fields of %s, but this is %s" name
           (a result) (a from_type)));
  line_up In_update update.location name constructor.fields
    (List.map (given_value constructor.fields) changes);
  List.iter
    (fun (change : Ast.argument) ->
      let label, shorthand =
        match change with
        | Field (field, _) -> (field, false)
        | Positional { node = Var field; _ } -> (field, true)
        | Positional _ ->
            invalid_arg "Type_checker: data without a name got past the check"
        | Named (name, _) -> no_tilde_in_data name
      in
      let field = label.node in
      let index =
        Option.get (List.find_index (String.equal field) constructor.fields)
      in
      Core.field env.core label index;
      let expected = List.nth field_types index in
      Occurrences.record env.modules.occurrences label ~typ:expected ~shorthand
        (Field (constructor.from_module, name));
      let value = Ast.argument_value change in
      let actual = infer ~expected env value in
      let a = describing [ expected; actual; result ] in
      let mismatch hint =
        Diagnostics.fail value.location ?hint
          (Printf.sprintf "the field `%s` of `%s` must be %s, but this is %s"
             field name (a expected) (a actual))
      in
      if List.nth open_fields index then
        (* The type of this field is part of the type of the value, and that
           is the one thing an update cannot change. *)
        match Types.unify ~requirements:(requirements env) expected actual with
        | Ok () -> Effects.fits env.effects value.location ~actual ~expected
        | Error _ ->
            mismatch
              (Some
                 (Printf.sprintf
                    "an update keeps the type of the value it copies, and this \
                     one is %s; to give `%s` a value of another type, build \
                     the new value with every field: `%s`"
                    (a result) field
                    (by_name name constructor.fields)))
      else
        unify_at env value.location ~expected ~actual ~otherwise:(fun unmet ->
            mismatch
              (first_hint
                 [
                   conversion_hint env value ~expected ~actual;
                   mismatch_hint env value unmet ~expected ~actual;
                 ])))
    changes;
  result

(* Check the definition of a value and return its type. *)
and check_value env (name : string Ast.located) annotation (body : Ast.expr) :
    Types.t =
  match annotation with
  | None -> infer env body
  | Some annotation ->
      let variable =
        type_variable_in_scope env
          ~hint:
            "a value has one type, so its annotation cannot introduce a type \
             variable; only the signature of a `fun` can"
      in
      let expected = annotated_type env ~variable annotation in
      let actual = infer ~expected env body in
      unify_at env body.location ~expected ~actual ~otherwise:(fun unmet ->
          let a = describing [ expected; actual ] in
          Diagnostics.fail body.location
            ?hint:
              (first_hint
                 [
                   conversion_hint env body ~expected ~actual;
                   mismatch_hint env body unmet ~expected ~actual;
                 ])
            (Printf.sprintf "`%s` is annotated as %s, but its definition is %s"
               name.node (a expected) (a actual)));
      expected

(* Check [fun]s that can call each other, and bring them into [env] with the
   types they have for everyone else. A function is generic in whatever its
   definition leaves open, and it becomes so only here, once all the bodies
   have been checked: among themselves, functions that are not fully annotated
   have one type each. The names are already known to be new. *)
and check_functions env (declarations : Ast.decl list) : env =
  let level = env.level + 1 in
  let parent = env.effects in
  let env = { env with effects = Effects.enter parent } in
  let functions =
    List.filter_map
      (fun (decl : Ast.decl) ->
        match decl.node with
        | Function { name; params; uses; return_type; constraints; body; _ } ->
            let ( type_variables,
                  effect_variables,
                  stated_params,
                  stated_call,
                  stated_result,
                  limits ) =
              signature env ~level name params uses return_type constraints
            in
            Effects.assume env.effects limits;
            (* A variable stands for whatever the signature leaves out. *)
            let or_unknown stated =
              match stated with
              | Some ty -> ty
              | None -> Types.fresh env.variables ~level
            in
            let param_types = List.map or_unknown stated_params in
            let result = or_unknown stated_result in
            let invocation =
              match stated_call with
              | Some invocation -> invocation
              | None -> Effects.fresh env.effects
            in
            let scope = Evidence.scope () in
            let own_scheme, own_origin =
              match
                declared_type ~invocation env name params uses return_type
                  constraints
              with
              | Some declared -> (declared, Stated)
              | None ->
                  ( Effects.plain (Function (param_types, invocation, result)),
                    In_progress
                      ( List.map
                          (fun (param : Ast.param) ->
                            Option.is_some param.annotation)
                          params,
                        scope ) )
            in
            Some
              {
                name;
                params;
                returns_as_declared = Option.is_some return_type;
                body;
                type_variables;
                effect_variables;
                param_types;
                result;
                invocation;
                scope;
                own_scheme;
                own_origin;
              }
        | Value _ -> None)
      declarations
  in
  let with_functions =
    List.fold_left
      (fun env (fn : unfinished) ->
        if env.level > 0 then
          Occurrences.parameters env.modules.occurrences fn.name.location
            fn.params;
        bind_name env fn.name (Value fn.own_scheme) fn.own_origin
          ~parameters:(parameters_of fn.params))
      env functions
  in
  let body_type (fn : unfinished) =
    Types.Function (fn.param_types, fn.invocation, fn.result)
  in
  List.iter
    (fun (fn : unfinished) ->
      let modules =
        if not (Occurrences.enabled env.modules.occurrences) then env.modules
        else
          let occurrences =
            Occurrences.inside env.modules.occurrences fn.name.node
              (body_type fn)
          in
          { env.modules with occurrences }
      in
      let env =
        {
          with_functions with
          modules;
          type_variables = fn.type_variables;
          effect_variables = fn.effect_variables;
          invocation = fn.invocation;
          level;
          inside = fn.name.node :: env.inside;
          enclosing = fn.scope :: env.enclosing;
        }
      in
      let env = bind_params env fn.params fn.param_types in
      let expected = fn.result in
      let actual = infer ~expected env fn.body in
      unify_at env fn.body.location ~expected ~actual ~otherwise:(fun unmet ->
          let a = describing [ expected; actual ] in
          if fn.returns_as_declared then
            Diagnostics.fail fn.body.location
              ?hint:
                (first_hint
                   [
                     conversion_hint env fn.body ~expected ~actual;
                     mismatch_hint env fn.body unmet ~expected ~actual;
                   ])
              (Printf.sprintf
                 "`%s` is declared to return %s, but its body is %s"
                 fn.name.node (a expected) (a actual))
          else if Ast.is_predicate fn.name.node then
            (* The [?] is what says that the result is a Bool. *)
            Diagnostics.fail fn.body.location
              ~hint:(predicate_hint fn.name.node)
              (Printf.sprintf
                 "`%s` ends in `?`, so it returns a Bool, but its body is %s"
                 fn.name.node (a actual))
          else
            (* With no return type written, the only thing the body can
               disagree with is a use of the function inside its own
               definition, or in a function that it calls and that calls it
               back. *)
            Diagnostics.fail fn.body.location
              ~hint:
                (Printf.sprintf
                   "`%s` has no return type, so until its body is checked the \
                    type comes from how it is used; write `fun %s(…) : %s = \
                    …`, and the use that disagrees is reported instead"
                   fn.name.node fn.name.node
                   (Types.printer [ actual ] actual))
              (Printf.sprintf
                 "`%s` is used as if it returned %s, but its body is %s"
                 fn.name.node (a expected) (a actual))))
    functions;
  (* What a comparison asks of a type that a function leaves open goes into
     the type of that function, so this comes before the types are closed. *)
  settle env (Functions functions);
  (* A complete signature has a separate scheme for callers. Its body
     uses the rigid variables of the definition, not those of the scheme. *)
  List.iter
    (fun (fn : unfinished) ->
      let typ = body_type fn in
      let asked = Types.needs ~above:env.level typ in
      let parameters = Evidence.bind env.evidence fn.scope asked in
      let scope = if env.level = 0 then Core.Top_level else Core.Lexical in
      Core.define ~scope ~parameters env.core fn.name Function typ;
      if scope = Lexical && Occurrences.enabled env.modules.occurrences then
        Occurrences.record env.modules.occurrences fn.name ~typ
          ~obligations:(At (fn.name.location, asked))
          (Binding fn.name.location))
    functions;
  let schemes =
    Effects.close ~parent env.effects
      (List.map
         (fun (fn : unfinished) ->
           {
             Effects.name = fn.name;
             params = fn.params;
             typ = Effects.typ fn.own_scheme;
           })
         functions)
  in
  List.fold_left2
    (fun env (fn : unfinished) scheme ->
      check_named_parameters fn;
      Types.generalize ~level:env.level (Effects.typ scheme);
      bind_name env fn.name (Value scheme) Stated
        ~parameters:(parameters_of fn.params))
    { env with effects = parent }
    functions schemes

(* The names a pattern binds are in scope only after its right side. *)
and check_binding env pattern value =
  let matched = infer env value in
  let env = check_pattern ~subject:value ~in_binding:true env pattern matched in
  (env, matched)

(* Bring names into scope in order. At [<-] the rest of the block is the
   success branch, and it must agree with the failure at this step. *)
and infer_let ?expected env (locals : Ast.local list) body =
  match locals with
  | [] -> infer ?expected env body
  | Declared decl :: rest ->
      infer_let ?expected (check_declared env decl) rest body
  | Assert { condition; _ } :: rest ->
      check_condition env "assert" condition;
      infer_let ?expected env rest body
  | TakenApart { pattern; body = value } :: rest ->
      let env, matched = check_binding env pattern value in
      matches_every_value env pattern matched;
      infer_let ?expected env rest body
  | Fallible { pattern; arrow; body = value } :: rest ->
      let env, matched = check_binding env pattern value in
      let failure = matches_every_success env pattern matched in
      let answer = infer_let ?expected env rest body in
      pass_failure env arrow failure answer

and check_declared env (decl : Ast.decl) : env =
  match decl.node with
  | Value { name; annotation; body; _ } ->
      ensure_new env name;
      let ty =
        check_value
          { env with inside = name.node :: env.inside }
          name annotation body
      in
      (* A value is never generic: what its definition leaves open is settled
         by the rest of the declaration it is in. *)
      let origin =
        if Option.is_none annotation && Types.unsolved ty <> [] then Open_value
        else Stated
      in
      bind env name ty origin
  | Function { name; _ } ->
      ensure_new env name;
      check_functions env [ decl ]

(* The top-level names an expression mentions, in any position. Shadowing is
   not allowed, so a name that exists at the top level always means that
   declaration. *)
let rec references (top_level : entry Names.t) (expr : Ast.expr) found =
  match expr.node with
  | Var name when Names.mem name.node top_level -> Name_set.add name.node found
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

let is_value (decl : Ast.decl) =
  match decl.node with Value _ -> true | Function _ -> false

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
let initialization_order ~mentions (declarations : Ast.decl list) =
  (* As well as the written functions, [mentions] can include the
     implementation bindings through which a value reaches a function. *)
  let values = List.filter is_value declarations in
  let value_names =
    Name_set.of_list (List.map (fun decl -> (Ast.decl_name decl).node) values)
  in
  let needs name =
    let rec visit (values, seen_functions) name =
      if Name_set.mem name value_names then
        (Name_set.add name values, seen_functions)
      else if Name_set.mem name seen_functions then (values, seen_functions)
      else
        Name_set.fold
          (fun mentioned state -> visit state mentioned)
          (Names.find name mentions)
          (values, Name_set.add name seen_functions)
    in
    let values, _ =
      Name_set.fold
        (fun mentioned state -> visit state mentioned)
        (Names.find name mentions)
        (Name_set.empty, Name_set.empty)
    in
    values
  in
  let places = places declarations in
  let ordered = ref [] in
  let finished = ref Name_set.empty in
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
      List.iter (place path) (in_source_order places (needs name.node));
      Hashtbl.remove on_the_path name.node;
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
let dependency_groups ~needs (declarations : Ast.decl list) =
  let name (decl : Ast.decl) = (Ast.decl_name decl).node in
  (* When each declaration was first reached, and the earliest declaration
     still on the stack that it can get back to. *)
  let reached = Hashtbl.create 16 in
  let earliest = Hashtbl.create 16 in
  let stack = ref [] in
  let on_the_stack = Hashtbl.create 16 in
  let places = places declarations in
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

(* Fail if [ty], the type of [main], is a function type. *)
let main_is_a_value ~declared_with_fun (defined_at : Location.t) ty =
  match resolve ty with
  | Function _ ->
      Diagnostics.fail defined_at
        ~hint:
          (if declared_with_fun then
             "write `main : Int = …` instead of `fun main() …`"
           else
             Printf.sprintf
               "this `main` is %s; call the function, so that `main` is what \
                it returns"
               (a ty))
        "`main` must be a value, not a function"
  | _ -> ()

(* A top-level value needs one type. If the ordinary types are known, only
   the effects of a callback are still open. [ty] includes the requirements
   that even the smallest choice must keep. *)
let unsettled_value ~in_example (name : string Ast.located) (body : Ast.expr)
    variables ty =
  let show = Types.printer [ ty ] in
  let message =
    match (variables, body.node, resolve ty) with
    | [], _, _ ->
        Printf.sprintf
          "Midnite can't tell which effects to allow for the callback in `%s`"
          name.node
    | _, List [], _ when in_example -> "this empty list needs an element type"
    | _, List [], _ ->
        Printf.sprintf "the empty list `%s` needs an element type" name.node
    | _, _, Variable _ ->
        Printf.sprintf "Midnite can't tell what type `%s` should have" name.node
    | _ -> needs_types name.node show ty variables
  in
  let hint =
    match custom_requirement (Types.needs ty) with
    | Some (variable, need) when is_variable variable (resolve ty) ->
        Printf.sprintf "give `%s` a type that implements `%s`" name.node need
    | Some (variable, need) ->
        Printf.sprintf "add a type annotation to `%s`; `%s` must implement `%s`"
          name.node (show variable) need
    | None when in_example ->
        Printf.sprintf
          "give the value a type with `let x : %s = %s in …` and finish the \
           example with a Bool"
          (with_ints ty) (short_expression body)
    | None ->
        let alternative =
          match (variables, body.node, resolve ty) with
          | [], _, Function _ ->
              ", or use `fun` if the effects should vary from call to call"
          | _, _, Function _ ->
              ", or use `fun` to allow different types at each call"
          | _, List [], _ when name.node <> "main" ->
              ", or write `[]` where you need it"
          | _ -> ""
        in
        Printf.sprintf "try `%s : %s = %s`%s" name.node (with_ints ty)
          (short_expression body) alternative
  in
  Diagnostics.fail name.location ~hint message

(* Work out the types of one group of top-level declarations and bring them
   into scope. A group is one value, or [fun]s that call each other; a value
   that needs itself was rejected before this. *)
let check_group env (group : Ast.decl list) : env =
  match group with
  | [ { node = Value { name; annotation; body; _ }; _ } ] ->
      let parent = env.effects in
      let env = { env with effects = Effects.enter parent } in
      let ty =
        check_value
          {
            env with
            level = env.level + 1;
            inside = [ name.node ];
            invocation = Uses ([], Some name.location);
          }
          name annotation body
      in
      settle env (Top_value (name.node, ty));
      if name.node = "main" then
        main_is_a_value ~declared_with_fun:false name.location ty;
      let variables = Types.unsolved ty in
      let undecided =
        unsettled_value
          ~in_example:(env.modules.example_of <> None)
          name body variables
      in
      let scheme =
        match
          Effects.initialize ~parent
            ~hint:(initialization_hint env.modules)
            env.effects name ty
        with
        | Ok scheme when variables = [] -> scheme
        | Ok scheme -> undecided (Effects.typ scheme)
        | Error example -> undecided example
        | exception Diagnostics.Error _ when variables <> [] ->
            (* Keep the ordinary type error first. Without the requirements
               we can't show an annotation that would be safe to copy. *)
            Diagnostics.fail name.location
              ~hint:"add a type annotation to this definition"
              (Printf.sprintf "Midnite can't tell what type `%s` should have"
                 name.node)
      in
      if env.modules.example_of = None then
        Core.define ~scope:Top_level env.core name Value (Effects.typ scheme);
      let origin =
        match (annotation, body.node) with
        | ( None,
            ( Number { node = Decimal _; _ }
            | Unary (Negate, { node = Number { node = Decimal _; _ }; _ }) ) )
          ->
            Decimal_value
        | _ -> Stated
      in
      bind_name { env with effects = parent } name (Value scheme) origin
  | functions ->
      if List.exists is_value functions then
        invalid_arg "Type_checker: a value in a group of declarations";
      check_functions env functions

(* A parameter can widen if every occurrence in a field preserves the
   direction of [fits]. An arrow reverses it at its inputs. A named type
   either preserves it or demands both directions. Propagate the latter
   along parameter positions, including through mutually recursive types. *)
let variances ~own (types : declared Names.t)
    (constructors : constructor Names.t) =
  let users = Hashtbl.create 16 and pending = Queue.create () in
  let require position = Queue.add position pending in
  let constructor name =
    match (Names.find name constructors).scheme with
    | Function (fields, _, Named (owner, parameters)) ->
        let rec visit positive path = function
          | Int | Rational | Float | String | Char | Bytes -> ()
          | Function (args, _, result) ->
              List.iter (visit (not positive) path) args;
              visit positive path result
          | Named (name, args) ->
              List.iteri (fun i -> visit positive ((name, i) :: path)) args
          | Variable v ->
              let same = function Variable w -> v == w | _ -> false in
              let i = Option.get (List.find_index same parameters) in
              let position = (owner, i) in
              if not positive then require position
              else
                List.iter
                  (fun ((name, i) as through) ->
                    if Name_set.mem name own then
                      Hashtbl.add users through position
                    else if not (covariant types name i) then require position)
                  path
        in
        List.iter (visit true []) fields
    | _ -> invalid_arg "Type_checker: not a constructor"
  in
  Name_set.iter
    (fun name -> List.iter constructor (Names.find name types).constructors)
    own;
  let rec settle types =
    match Queue.take_opt pending with
    | None -> types
    | Some ((name, i) as position) ->
        if not (covariant types name i) then settle types
        else begin
          List.iter require (Hashtbl.find_all users position);
          let decl = Names.find name types in
          settle
            (Names.add name { decl with invariant = i :: decl.invariant } types)
        end
  in
  settle types

(* Groups and constraints, unlike types, have no declaration record in the
   environment. Only an explicit import has a location to show. *)
let upper_import modules name =
  Names.fold
    (fun _ (imported : imported) found ->
      match Names.find_opt name imported.bare_upper with
      | Some (Listed_at at) ->
          imported_here at name imported.interface.module_name
      | Some By_default | None -> found)
    modules.imports []

let type_definition (types : declared Names.t) name =
  match Names.find_opt name types with
  | Some { defined_at = Some at; from_module; _ } ->
      definition at name from_module
  | _ -> []

(* What the [type] declarations of a file say: its types and its constructors,
   by name, added to [types] and [constructors], which hold the built-in ones
   and what the imports of the file bring. A type can mention any type of the
   file, itself included, so the names are gathered before any constructor is
   looked at. *)
let declare_types ~variables:supply ~modules ~groups ~(types : declared Names.t)
    ~(constructors : constructor Names.t) (declarations : Ast.type_decl list) =
  let is_a_type types name =
    List.mem_assoc name primitive_types || Names.mem name types
  in
  let called from =
    match offering modules (fun i -> i.module_name = from) with
    | Some imported -> imported.called
    | None -> from
  in
  let known_constructors = constructors in
  let types =
    List.fold_left
      (fun types (decl : Ast.type_decl) ->
        let name = decl.name in
        let already_defined hint =
          Diagnostics.fail name.location
            ~related:(type_definition types name.node)
            ~hint
            (Printf.sprintf "the type `%s` is already defined" name.node)
        in
        (match Names.find_opt name.node modules.bare_groups with
        | Some from ->
            Diagnostics.fail name.location
              ~related:(upper_import modules name.node)
              ~hint:
                (Printf.sprintf
                   "leave `%s` out of the import of `%s` and qualify the group \
                    instead"
                   name.node from)
              (Printf.sprintf "`%s` is already the name of an effect group"
                 name.node)
        | None -> ());
        (match (Names.find_opt name.node types : declared option) with
        | Some { defined_at = Some _; from_module = Some from; _ } ->
            already_defined
              (Printf.sprintf
                 "leave `%s` out of the import and write `%s.%s` for the \
                  imported type"
                 name.node (called from) name.node)
        | Some { defined_at = Some _; _ } ->
            already_defined "give one of these types a different name"
        | Some { defined_at = None; from_module = Some _; _ } ->
            already_defined
              (match (name.node, decl.params, decl.constructors) with
              | "Unit", [], [ { name = { node = "Unit"; _ }; fields = []; _ } ]
                ->
                  "every file has `type Unit = Unit` without an import; leave \
                   this declaration out"
              | _ ->
                  Printf.sprintf
                    "`%s` is a type of the standard library, and every file \
                     has it without an import; give this one another name"
                    name.node)
        | Some { defined_at = None; _ } ->
            already_defined (Printf.sprintf "`%s` is a built-in type" name.node)
        | None when List.mem_assoc name.node primitive_types ->
            already_defined (Printf.sprintf "`%s` is a built-in type" name.node)
        | None -> ());
        Names.add name.node
          {
            parameters =
              List.map
                (fun (param : string Ast.located) -> param.node)
                decl.params;
            constructors =
              List.map
                (fun (constructor : Ast.constructor_decl) ->
                  constructor.name.node)
                decl.constructors;
            defined_at = Some name.location;
            invariant = [];
            no_equality = None;
            from_module = None;
            sealed = false;
            (* Until the constructors are declared, below. *)
            readable = Several;
          }
          types)
      types declarations
  in
  (* The type that lists each constructor, for a message about a constructor
     written where a type belongs. *)
  let owners =
    Names.fold
      (fun type_name (declared : declared) owners ->
        List.fold_left
          (fun owners constructor -> Names.add constructor type_name owners)
          owners declared.constructors)
      types Names.empty
  in
  let owner_of name = Names.find_opt name owners in
  let declare constructors (decl : Ast.type_decl) =
    let type_name = decl.name.node in
    let variables =
      List.fold_left
        (fun variables (param : string Ast.located) ->
          if is_a_type types (String.capitalize_ascii param.node) then
            Diagnostics.fail param.location
              ~hint:
                (Printf.sprintf
                   "a parameter of a type is a type variable, and `%s` is too \
                    easily taken for `%s`; give it another name, such as `a`"
                   param.node
                   (String.capitalize_ascii param.node))
              (Printf.sprintf "the parameter `%s` spells a type in lowercase"
                 param.node);
          (match List.assoc_opt param.node variables with
          | Some (first, _) ->
              Diagnostics.fail param.location ~related:(defined_here first)
                ~hint:"give this parameter a different name"
                (Printf.sprintf "`%s` already has a parameter named `%s`"
                   type_name param.node)
          | None -> ());
          Occurrences.declare modules.occurrences param;
          variables
          @ [
              (param.node, (param.location, Types.quantified supply param.node));
            ])
        [] decl.params
    in
    let used = ref [] in
    let variable (written : string Ast.located) =
      match List.assoc_opt written.node variables with
      | Some (at, variable) ->
          Occurrences.record modules.occurrences written (Binding at);
          used := written.node :: !used;
          variable
      | None ->
          Diagnostics.fail written.location
            ~hint:
              (Printf.sprintf
                 "the type variables of a `type` are its parameters; to add \
                  this one, write `type %s<%s> = …`"
                 type_name
                 (String.concat ", "
                    (List.map fst variables @ [ written.node ])))
            (Printf.sprintf "there is no type variable named `%s` in scope"
               written.node)
    in
    let result =
      Named (type_name, List.map (fun (_, (_, ty)) -> ty) variables)
    in
    let constructors =
      List.fold_left
        (fun constructors (constructor : Ast.constructor_decl) ->
          let name = constructor.name in
          (match Names.find_opt name.node constructors with
          | Some existing ->
              let related =
                match (existing.declared_at, existing.from_module) with
                | None, _ -> []
                | Some at, Some from -> imported_here at name.node from
                | Some at, None ->
                    [
                      Diagnostics.related at
                        (Printf.sprintf "already a constructor of `%s`"
                           existing.of_type);
                    ]
              in
              Diagnostics.fail name.location ~related
                ~hint:
                  (match existing.declared_at with
                  | None when Option.is_some existing.from_module ->
                      Printf.sprintf
                        "`%s` is a constructor of `%s`, a type of the standard \
                         library that every file has without an import; give \
                         this one another name"
                        name.node existing.of_type
                  | None ->
                      Printf.sprintf
                        "`%s` is a constructor of the built-in type `%s`"
                        name.node existing.of_type
                  | Some _ when Option.is_some existing.from_module ->
                      Printf.sprintf
                        "import `%s` without its `(..)` and write `%s.%s` for \
                         the imported constructor"
                        existing.of_type
                        (called (Option.get existing.from_module))
                        name.node
                  | Some _ when existing.of_type = type_name ->
                      "remove one of the two or give it a different name"
                  | Some _ -> "give one of these constructors a different name")
                (Printf.sprintf "the constructor `%s` is already defined"
                   name.node)
          | None -> ());
          (* [type Meters = Float] reads as an alias and declares a constructor
             called [Float]. *)
          if
            constructor.fields = [] && name.node <> type_name
            && is_a_type types name.node
          then
            Diagnostics.fail name.location
              ~hint:
                (Printf.sprintf
                   "there are no type aliases; to give `%s` a type of its own, \
                    wrap it in a constructor: `type %s = %s(%s)`"
                   name.node type_name type_name name.node)
              (Printf.sprintf
                 "`%s` is a type, so a constructor without data cannot have \
                  its name"
                 name.node);
          (* [type Names = List(String)] reads as an alias as well, to
             whoever applies a type the way Gleam does, and declares a
             constructor called [List] that carries a [String]. A constructor
             named after a type that takes something else, as in
             [type Thing = Shape(Shape)], cannot be read that way. *)
          (match Names.find_opt name.node types with
          | Some { parameters = _ :: _ as parameters; _ }
            when name.node <> type_name
                 && Ast.field_names constructor = []
                 && List.compare_lengths parameters constructor.fields = 0 ->
              let data =
                String.concat ", "
                  (List.map
                     (fun (field : Ast.field_decl) ->
                       Ast.type_expr_source field.field_type)
                     constructor.fields)
              in
              let the_type = Printf.sprintf "%s<%s>" name.node data in
              let declared =
                match decl.params with
                | [] -> type_name
                | params ->
                    Printf.sprintf "%s<%s>" type_name
                      (String.concat ", "
                         (List.map
                            (fun (param : string Ast.located) -> param.node)
                            params))
              in
              Diagnostics.fail name.location
                ~hint:
                  (Printf.sprintf
                     "it is too easily taken for the type `%s`, and there are \
                      no type aliases; to give `%s` a type of its own, wrap it \
                      in a constructor: `type %s = %s(%s)`"
                     the_type the_type declared type_name the_type)
                (Printf.sprintf
                   "`%s` is a type, so a constructor cannot be written `%s(%s)`"
                   name.node name.node data)
          | _ -> ());
          ignore
            (List.fold_left
               (fun seen (field : Ast.field_decl) ->
                 match field.name with
                 | Some field_name -> (
                     match List.assoc_opt field_name.node seen with
                     | Some first ->
                         Diagnostics.fail field_name.location
                           ~related:(defined_here first)
                           ~hint:"give this field a different name"
                           (Printf.sprintf "`%s` already has a field named `%s`"
                              name.node field_name.node)
                     | None -> (field_name.node, field_name.location) :: seen)
                 | None -> seen)
               [] constructor.fields);
          let arguments =
            List.map
              (fun (field : Ast.field_decl) ->
                resolve_type ~in_a_type:true ~modules ~types ~owner_of ~variable
                  ~groups ~effect_variable:unknown_effect_variable
                  field.field_type)
              constructor.fields
          in
          Names.add name.node
            {
              of_type = type_name;
              arity = List.length arguments;
              fields = Ast.field_names constructor;
              scheme = Function (arguments, pure, result);
              declared_at = Some name.location;
              from_module = None;
            }
            constructors)
        constructors decl.constructors
    in
    List.iter
      (fun (param : string Ast.located) ->
        if not (List.mem param.node !used) then
          Diagnostics.fail param.location
            ~hint:
              "every parameter of a type has to appear in the data of one of \
               its constructors; remove this one or use it"
            (Printf.sprintf
               "`%s` is a parameter of `%s`, but no constructor uses it"
               param.node type_name))
      decl.params;
    constructors
  in
  let constructors = List.fold_left declare known_constructors declarations in
  let own =
    List.fold_left
      (fun own (decl : Ast.type_decl) -> Name_set.add decl.name.node own)
      Name_set.empty declarations
  in
  (* A type with one constructor is one whose fields a dot can read. *)
  let types =
    List.fold_left
      (fun types (decl : Ast.type_decl) ->
        match decl.constructors with
        | [ only ] ->
            let declared = Names.find decl.name.node types in
            Names.add decl.name.node
              {
                declared with
                readable =
                  One (only.name.node, Names.find only.name.node constructors);
              }
              types
        | _ -> types)
      types declarations
  in
  (variances ~own types constructors, constructors)

(* The modules that a file imports, by their own names and not by the ones
   the file calls them. *)
let by_module (imports : imported Names.t) : imported Names.t =
  Names.fold
    (fun _ (imported : imported) modules ->
      Names.add imported.interface.module_name imported modules)
    imports Names.empty

(* The name a file gives a type, constraint or group known to the program as
   [known], given the modules it imports, {!by_module}: the name alone where
   an import lists the type, and otherwise the name with the module in front
   as the file calls it, [Shape.Shape]. A type of a module that the file does
   not import keeps the module's whole name. A built-in type has one name. *)
let view (modules : imported Names.t) known =
  match String.rindex_opt known '.' with
  | None -> known
  | Some dot -> (
      let module_name = String.sub known 0 dot in
      let name = String.sub known (dot + 1) (String.length known - dot - 1) in
      match Names.find_opt module_name modules with
      | Some imported when Names.mem name imported.bare_upper -> name
      | Some imported -> imported.called ^ "." ^ name
      | None -> known)

(* The other way: the program-wide name of a type, constraint or group from
   the name a file gives it. [own] is what this file declares.
   A script is no module, and its types keep their bare names: nothing else
   ever sees them. *)
let program_name (modules : modules) ~(own : Name_set.t) name =
  match String.rindex_opt name '.' with
  | Some dot -> (
      (* The module in front is one that the file imports, under the name it
         calls it, or one that it does not import, under its own. No module
         is called what another one is. *)
      match Names.find_opt (String.sub name 0 dot) modules.imports with
      | Some imported ->
          imported.interface.module_name
          ^ String.sub name dot (String.length name - dot)
      | None -> name)
  | None -> (
      if Name_set.mem name own then
        match modules.own with
        | Some module_name -> module_name ^ "." ^ name
        | None -> name
      else
        match
          Names.fold
            (fun _ (imported : imported) found ->
              if Names.mem name imported.bare_upper then
                Some imported.interface.module_name
              else found)
            modules.imports None
        with
        | Some module_name -> module_name ^ "." ^ name
        | None -> name)

(* Don't search the imports and build a new string for every occurrence of
   the same type in Core. *)
let known_as modules ~own =
  let names = Hashtbl.create 16 in
  fun name ->
    match Hashtbl.find_opt names name with
    | Some resolved -> resolved
    | None ->
        let resolved = program_name modules ~own name in
        Hashtbl.add names name resolved;
        resolved

(* What the imports of a file bring into it. *)
type opened = {
  modules : modules;
  types : declared Names.t;
      (** The built-in types and every type of every module checked so far,
          under the names of this file. *)
  constructors : constructor Names.t;
      (** The built-in constructors and the ones the imports expose. *)
  names : entry Names.t;  (** The values and functions the imports expose. *)
  capabilities : string Names.t;
  instances : Evidence.instances;
}

(* One name in the [exposing] list of an import or a module header. *)
let list_name seen (name : string Ast.located) =
  match List.assoc_opt name.node seen with
  | Some first ->
      Diagnostics.fail name.location
        ~related:[ Diagnostics.related first "first listed here" ]
        ~hint:"remove one of the two"
        (Printf.sprintf "`%s` is listed twice" name.node)
  | None -> (name.node, name.location) :: seen

(* Read the imports of [program], given the [interfaces] of the modules that
   were checked before it, by name. *)
let open_imports ?example_of ~occurrences ~standard
    ~(interfaces : interface Names.t) (program : Ast.program) : opened =
  (* Where each name that an import lists was listed, and for which module:
     two imports cannot bring the same name. *)
  let listed_values = Hashtbl.create 16 in
  let listed_upper = Hashtbl.create 16 in
  let listed_constructors = Hashtbl.create 16 in
  let import imports (import : Ast.import) =
    let module_name = import.module_name.node in
    (* What this file calls the module, which is what it writes in front of a
       name of it. *)
    let called =
      match import.alias with
      | Some (alias : string Ast.located) -> alias.node
      | None -> module_name
    in
    let interface =
      match Names.find_opt module_name interfaces with
      | Some interface -> interface
      | None ->
          Diagnostics.fail import.module_name.location
            (Printf.sprintf "there is no module named `%s`" module_name)
    in
    (* Where this import lists a name that is written at [at]. *)
    let listed (at : Location.t) =
      if import.by_default then By_default else Listed_at at
    in
    (* Note that this import lists [name], unless an earlier one did.
       [by_default] is given the module of one that nobody wrote. *)
    let list_once table (name : string) (at : Location.t) ~already ~advice
        ~by_default =
      match Hashtbl.find_opt table name with
      | Some (other, Listed_at first) ->
          Diagnostics.fail at
            ~related:(imported_here first name other)
            ~hint:(advice ()) already
      | Some (other, By_default) ->
          Diagnostics.fail at ~hint:(by_default other) already
      | None -> Hashtbl.replace table name (module_name, listed at)
    in
    let qualify ?group name () =
      let instead =
        match group with
        | Some group ->
            Printf.sprintf "write `%s` without the `(..)` here" group
        | None -> "leave it out of this list"
      in
      Printf.sprintf "%s and write `%s.%s` for this one" instead called name
    in
    (* An operation can be listed on its own or brought in by [Read(..)].
       Either way it is a value in the same scope as any other function. *)
    let import_value ?group (imported : imported) name at =
      (match Names.find_opt name imported.bare_values with
      | Some first ->
          Diagnostics.fail at
            ~related:(imported_here first name module_name)
            ~hint:(Printf.sprintf "leave out the separate listing of `%s`" name)
            (Printf.sprintf "`%s` is listed twice" name)
      | None -> ());
      list_once listed_values name at
        ~already:(Printf.sprintf "`%s` is already imported" name)
        ~advice:(qualify ?group name) ~by_default:(fun _ ->
          (* No value is imported by default. *)
          Printf.sprintf "write `%s.%s` for this one" called name);
      { imported with bare_values = Names.add name at imported.bare_values }
    in
    let import_upper (imported : imported) (name : string Ast.located) =
      let kind interface =
        if Names.mem name.node interface.exposed_groups then "effect group"
        else if Names.mem name.node interface.exposed_capabilities then
          "constraint"
        else "type"
      in
      let already =
        match Hashtbl.find_opt listed_upper name.node with
        | Some (other, _)
          when kind (Names.find other interfaces) <> kind interface ->
            Printf.sprintf "`%s` is already imported" name.node
        | _ ->
            Printf.sprintf "the %s `%s` is already imported" (kind interface)
              name.node
      in
      list_once listed_upper name.node name.location ~already
        ~advice:(qualify name.node) ~by_default:(fun _ ->
          Printf.sprintf
            "every file has the `%s` of the standard library without an \
             import; leave it out of this list, and write `%s.%s` for this one"
            name.node called name.node);
      {
        imported with
        bare_upper =
          Names.add name.node (listed name.location) imported.bare_upper;
      }
    in
    let imported, _ =
      List.fold_left
        (fun (imported, seen) (item : Ast.exposed) ->
          let name = Ast.exposed_name item in
          let seen = list_name seen name in
          let imported =
            match item with
            | ExposedValue name ->
                offers_value interface name;
                import_value imported name.node name.location
            | ExposedUpper { name; members; location }
              when Names.mem name.node interface.exposed_capabilities
                   || (not interface.standard)
                      && Names.mem name.node interface.private_capabilities ->
                let member = offers_capability interface name in
                let imported = import_upper imported name in
                if members then
                  import_value ~group:name.node imported member location
                else imported
            | ExposedUpper { name; members; location }
              when Names.mem name.node interface.exposed_groups
                   || (not interface.standard)
                      && Names.mem name.node interface.private_groups ->
                let operations = offers_group interface name in
                let imported = import_upper imported name in
                if not members then imported
                else
                  List.fold_left
                    (fun imported operation ->
                      import_value ~group:name.node imported operation location)
                    imported operations
            | ExposedUpper { name; members = with_constructors; location } -> (
                match Names.find_opt name.node interface.exposed_types with
                | None when Names.mem name.node interface.types ->
                    offers_type interface name;
                    imported
                | None ->
                    (match Names.find_opt name.node interface.constructors with
                    | Some constructor
                      when Names.find_opt constructor.of_type
                             interface.exposed_types
                           = Some true ->
                        Diagnostics.fail name.location
                          ~hint:
                            (Printf.sprintf
                               "a type is imported with all of its \
                                constructors or with none: write `%s(..)`"
                               constructor.of_type)
                          (Printf.sprintf
                             "`%s` is a constructor, and a constructor is not \
                              listed on its own"
                             name.node)
                    | Some _ -> offers_constructor interface name
                    | None -> offers_type interface name);
                    imported
                | Some exposes_constructors ->
                    if with_constructors && not exposes_constructors then
                      Diagnostics.fail location
                        ~hint:
                          (Printf.sprintf
                             "write `%s` without the `(..)`: this file can \
                              name the type and pass its values along, and \
                              only `%s` can build one or take one apart"
                             name.node module_name)
                        (Printf.sprintf
                           "`%s` exposes the type `%s` without its constructors"
                           module_name name.node);
                    let imported = import_upper imported name in
                    let constructors =
                      if with_constructors then
                        (Names.find name.node interface.types).constructors
                      else []
                    in
                    List.iter
                      (fun constructor ->
                        list_once listed_constructors constructor location
                          ~already:
                            (Printf.sprintf
                               "the constructor `%s` is already imported"
                               constructor)
                          ~advice:(qualify ~group:name.node constructor)
                          ~by_default:(fun other ->
                            Printf.sprintf
                              "`%s` is also a constructor of `%s`, a type of \
                               the standard library that every file has \
                               without an import; write `%s` without the \
                               `(..)` here, and `%s.%s` for this one"
                              constructor
                              (Names.find constructor
                                 (Names.find other interfaces).constructors)
                                .of_type name.node called constructor))
                      constructors;
                    {
                      imported with
                      bare_constructors =
                        List.fold_left
                          (fun bare constructor ->
                            Names.add constructor (listed location) bare)
                          imported.bare_constructors constructors;
                    })
          in
          (imported, seen))
        ( (* An import that the file writes of a module it has by default adds
             to what the default one lists. *)
          (match Names.find_opt called imports with
          | Some by_default ->
              { by_default with imported_at = import.module_name.location }
          | None ->
              {
                interface;
                called;
                imported_at = import.module_name.location;
                bare_values = Names.empty;
                bare_upper = Names.empty;
                bare_constructors = Names.empty;
              }),
          [] )
        import.exposing
    in
    Names.add called imported imports
  in
  let imports = List.fold_left import Names.empty program.imports in
  let bare_groups =
    Names.fold
      (fun _ (imported : imported) groups ->
        Names.fold
          (fun name _ groups ->
            if Names.mem name imported.bare_upper then
              Names.add name imported.interface.module_name groups
            else groups)
          imported.interface.exposed_groups groups)
      imports Names.empty
  in
  let by_module = by_module imports in
  let view = view by_module in
  let capabilities =
    Names.fold
      (fun called (imported : imported) visible ->
        Names.fold
          (fun name member visible ->
            let key = view (imported.interface.module_name ^ "." ^ name) in
            Names.add key (called ^ "." ^ member) visible)
          imported.interface.exposed_capabilities visible)
      imports Names.empty
  in
  (* An implementation belongs to its type and constraint, not an import
     list. Either may reach this file through another module's signature. *)
  let instances =
    Names.fold
      (fun _ (interface : interface) all ->
        List.fold_left
          (fun all i -> Evidence.add all (Evidence.rename view i))
          all interface.instances)
      interfaces Evidence.empty
  in
  (* The name this file writes a constructor of [interface] with. *)
  let constructor_name (interface : interface) name =
    match Names.find_opt interface.module_name by_module with
    | Some imported when Names.mem name imported.bare_constructors -> name
    | Some imported -> imported.called ^ "." ^ name
    | None -> interface.module_name ^ "." ^ name
  in
  let types =
    Names.fold
      (fun module_name (interface : interface) types ->
        let imported = Names.find_opt module_name by_module in
        Names.fold
          (fun name (declared : declared) types ->
            let in_reach =
              Option.is_some imported
              && Names.find_opt name interface.exposed_types = Some true
            in
            Names.add
              (view (module_name ^ "." ^ name))
              {
                parameters = declared.parameters;
                constructors =
                  (if in_reach then
                     List.map (constructor_name interface) declared.constructors
                   else []);
                defined_at =
                  (match imported with
                  | Some imported -> (
                      match Names.find_opt name imported.bare_upper with
                      | Some (Listed_at listed_at) -> Some listed_at
                      | Some By_default -> None
                      | None -> Some imported.imported_at)
                  | None -> declared.defined_at);
                invariant = declared.invariant;
                no_equality =
                  Option.map
                    (rename_obstacle view (constructor_name interface))
                    declared.no_equality;
                from_module = Some module_name;
                sealed = not in_reach;
                (* The fields of a type are read by whoever holds a value of
                   it, with an import of its module or without one, as long
                   as the module exposes its constructors. *)
                readable =
                  (match
                     ( declared.readable,
                       Names.find_opt name interface.exposed_types )
                   with
                  | One (own_name, _), Some true ->
                      let constructor =
                        Names.find own_name interface.constructors
                      in
                      One
                        ( own_name,
                          {
                            constructor with
                            of_type = view (module_name ^ "." ^ name);
                            scheme = Types.rename view constructor.scheme;
                            from_module = Some module_name;
                          } )
                  | One _, (Some false | None) -> Kept
                  | (Several | Kept), _ -> declared.readable);
              }
              types)
          interface.types types)
      interfaces builtin_declarations
  in
  let constructors =
    Names.fold
      (fun _ (imported : imported) constructors ->
        let interface = imported.interface in
        let module_name = interface.module_name in
        Names.fold
          (fun name (constructor : constructor) constructors ->
            match
              Names.find_opt constructor.of_type interface.exposed_types
            with
            | Some true ->
                Names.add
                  (constructor_name interface name)
                  {
                    of_type = view (module_name ^ "." ^ constructor.of_type);
                    arity = constructor.arity;
                    fields = constructor.fields;
                    scheme = Types.rename view constructor.scheme;
                    declared_at =
                      (match Names.find_opt name imported.bare_constructors with
                      | Some (Listed_at listed_at) -> Some listed_at
                      | Some By_default -> None
                      | None -> Some imported.imported_at);
                    from_module = Some module_name;
                  }
                  constructors
            | Some false | None -> constructors)
          interface.constructors constructors)
      imports builtin_constructors
  in
  let names =
    Names.fold
      (fun called (imported : imported) names ->
        let operations =
          operation_origins imported.interface.exposed_groups
            ~write:(fun name ->
              if Names.mem name imported.bare_values then name
              else called ^ "." ^ name)
        in
        Names.fold
          (fun name (scheme, binding) names ->
            let entry defined_at =
              {
                binding = Value (Effects.rename view scheme);
                defined_at;
                origin =
                  Option.value ~default:Stated (Names.find_opt name operations);
                source = Imported binding;
                parameters = Names.find_opt name imported.interface.parameters;
              }
            in
            let names =
              Names.add (called ^ "." ^ name) (entry imported.imported_at) names
            in
            match Names.find_opt name imported.bare_values with
            | Some listed_at -> Names.add name (entry listed_at) names
            | None -> names)
          imported.interface.values names)
      imports Names.empty
  in
  {
    modules =
      {
        own =
          Option.map
            (fun (header : Ast.header) -> header.module_name.node)
            program.header;
        imports;
        bare_groups;
        occurrences;
        standard;
        example_of;
      };
    types;
    constructors;
    names;
    capabilities;
    instances;
  }

(* Fail if the header lists a name twice, or something that the file does not
   declare. [env] has the top-level names of the file in scope. *)
let check_exposed_names (env : env) (program : Ast.program)
    (header : Ast.header) =
  let declares_value name =
    match Names.find_opt name env.names with
    | Some { source = Local _; _ } -> true
    | _ -> false
  in
  let declares_type name =
    List.exists
      (fun (decl : Ast.type_decl) -> decl.name.node = name)
      program.types
  in
  let only_what_it_declares from =
    Printf.sprintf
      "it is imported from `%s`, and a module exposes only what it declares; a \
       file that needs it imports `%s` too"
      from from
  in
  ignore
    (List.fold_left
       (fun seen (item : Ast.exposed) ->
         let name = Ast.exposed_name item in
         let seen = list_name seen name in
         (match item with
         | ExposedValue name ->
             Option.iter
               (fun (decl : Ast.capability) ->
                 Diagnostics.fail name.location
                   ~hint:
                     (Printf.sprintf
                        "list `%s(..)` to expose the constraint and its \
                         function"
                        decl.name.node)
                   (Printf.sprintf
                      "`%s` belongs to `%s` and is not exposed on its own"
                      name.node decl.name.node))
               (List.find_opt
                  (fun (decl : Ast.capability) ->
                    decl.member.name.node = name.node)
                  program.capabilities);
             (match group_of_operation env.groups name.node with
             | Some group ->
                 let exposes = function
                   | Ast.ExposedUpper { name; members = true; location }
                     when name.node = group ->
                       Some location
                   | _ -> None
                 in
                 Option.iter
                   (fun at ->
                     Diagnostics.fail name.location
                       ~related:
                         [
                           Diagnostics.related at
                             (Printf.sprintf "already exposes `%s`" name.node);
                         ]
                       ~hint:"leave out the separate listing"
                       (Printf.sprintf "`%s` is listed twice" name.node))
                   (List.find_map exposes header.exposing);
                 Diagnostics.fail name.location
                   ~hint:
                     (Printf.sprintf
                        "list `%s(..)` to expose the group and all its \
                         operations"
                        group)
                   (Printf.sprintf
                      "`%s` is an operation of `%s`, and an operation is not \
                       exposed on its own"
                      name.node group)
             | None -> ());
             if not (declares_value name.node) then
               Diagnostics.fail name.location
                 ~hint:
                   (match Names.find_opt name.node env.names with
                   | Some { source = Imported binding; _ } ->
                       only_what_it_declares (Option.get binding.id.owner)
                   | _ ->
                       Printf.sprintf
                         "a module exposes what it declares: declare `%s` in \
                          this file, or take it out of the list"
                         name.node)
                 (Printf.sprintf "`%s` is not declared in this file" name.node)
         | ExposedUpper { name; members; _ }
           when Names.mem name.node env.capabilities ->
             if
               not
                 (List.exists
                    (fun (decl : Ast.capability) -> decl.name.node = name.node)
                    program.capabilities)
             then
               Diagnostics.fail name.location
                 (Printf.sprintf
                    "the constraint `%s` is not declared in this file" name.node);
             if not members then
               Diagnostics.fail name.location
                 ~hint:
                   (Printf.sprintf
                      "write `%s(..)` to expose the constraint and its function"
                      name.node)
                 (Printf.sprintf
                    "the constraint `%s` cannot be exposed without its function"
                    name.node)
         | ExposedUpper { name; members; _ } when Names.mem name.node env.groups
           ->
             if not members then
               Diagnostics.fail name.location
                 ~hint:
                   (Printf.sprintf
                      "write `%s(..)` to expose the group and all its \
                       operations"
                      name.node)
                 (Printf.sprintf
                    "the effect group `%s` cannot be exposed without its \
                     operations"
                    name.node)
         | ExposedUpper { name; _ }
           when Names.mem name.node env.modules.bare_groups ->
             Diagnostics.fail name.location
               ~hint:
                 (only_what_it_declares
                    (Names.find name.node env.modules.bare_groups))
               (Printf.sprintf
                  "the effect group `%s` is not declared in this file" name.node)
         | ExposedUpper { name; _ } -> (
             if not (declares_type name.node) then
               match
                 ( Names.find_opt name.node env.constructors,
                   Names.find_opt name.node env.types )
               with
               | ( Some { from_module = None; declared_at = Some _; of_type; _ },
                   _ ) ->
                   Diagnostics.fail name.location
                     ~hint:
                       (Printf.sprintf
                          "a type is exposed with all of its constructors or \
                           with none: write `%s(..)`, or `%s` to keep them \
                           private"
                          of_type of_type)
                     (Printf.sprintf
                        "`%s` is a constructor, and a constructor is not \
                         listed on its own"
                        name.node)
               | Some { from_module = Some from; declared_at; of_type; _ }, None
                 ->
                   (* A constructor of another module, which this file has by
                      an import or by default. *)
                   Diagnostics.fail name.location
                     ~hint:
                       (match declared_at with
                       | None ->
                           Printf.sprintf
                             "`%s` is a constructor of `%s`, a type of the \
                              standard library, which every file has without \
                              an import"
                             name.node of_type
                       | Some _ -> only_what_it_declares from)
                     (Printf.sprintf
                        "`%s` is a constructor, and a constructor is not \
                         listed on its own"
                        name.node)
               | _, declared ->
                   Diagnostics.fail name.location
                     ~hint:
                       (match declared with
                       | Some { from_module = Some _; defined_at = None; _ } ->
                           Printf.sprintf
                             "`%s` is a type of the standard library, which \
                              every file has without an import"
                             name.node
                       | Some { from_module = Some from; _ } ->
                           only_what_it_declares from
                       | Some { from_module = None; _ } ->
                           Printf.sprintf
                             "`%s` is a built-in type, which every file has \
                              without an import"
                             name.node
                       | None when List.mem_assoc name.node primitive_types ->
                           Printf.sprintf
                             "`%s` is a built-in type, which every file has \
                              without an import"
                             name.node
                       | None ->
                           Printf.sprintf
                             "a module exposes what it declares: declare `type \
                              %s = …` in this file, or take it out of the list"
                             name.node)
                     (Printf.sprintf
                        "the type `%s` is not declared in this file" name.node)));
         seen)
       [] header.exposing)

(* An inferred [a] must not capture the [a] of a local helper, or spell a
   type [A] in lowercase. The same scope rule holds for an inferred [uses e]. *)
let avoid_local env name =
  let local =
    Option.value
      (Names.find_opt name !(env.local_variables))
      ~default:Name_set.empty
  in
  fun name -> Name_set.mem name local

let avoid_type (env : env) avoid name =
  avoid name || Names.mem (String.capitalize_ascii name) env.types

let describe_scheme env name scheme =
  let avoid = avoid_local env name in
  let show =
    Types.printer ~owner:name ~avoid:(avoid_type env avoid)
      [ Effects.typ scheme ]
  in
  let ty, limits = Effects.describe ~scope:env.effects ~avoid ~show scheme in
  (ty, limits, show)

(* Membership means the name is public. The flag records whether its
   constructors or members are public too. *)
let exposed_upper (header : Ast.header) =
  List.fold_left
    (fun names (item : Ast.exposed) ->
      match item with
      | ExposedValue _ -> names
      | ExposedUpper { name; members; _ } -> Names.add name.node members names)
    Names.empty header.exposing

(* An exposed signature cannot mention a private type, constraint or group,
   even in a requirement that is inferred rather than written. *)
let check_exposed_types ~upper (env : env) (program : Ast.program)
    (header : Ast.header) =
  let own_types =
    List.fold_left
      (fun own (decl : Ast.type_decl) -> Name_set.add decl.name.node own)
      Name_set.empty program.types
  in
  let check_groups location exposed scheme =
    List.iter
      (fun name ->
        if Names.mem name env.groups && not (Names.mem name upper) then
          Diagnostics.fail location
            ~hint:
              (Printf.sprintf
                 "add `%s(..)` to the list to expose the group and all its \
                  operations"
                 name)
            (Printf.sprintf
               "`%s` is exposed, but its type mentions the private effect \
                group `%s`"
               exposed name))
      (Effects.groups scheme)
  in
  (* The first private type of this file that [ty] mentions. *)
  let rec private_in ty =
    match resolve ty with
    | Int | Rational | Float | String | Char | Bytes | Variable _ -> None
    | Function (params, _, result) ->
        List.find_map private_in (params @ [ result ])
    | Named (name, arguments) ->
        if Name_set.mem name own_types && not (Names.mem name upper) then
          Some name
        else List.find_map private_in arguments
  in
  let add_it hidden =
    Printf.sprintf
      "add `%s` to the list, which exposes the type and keeps its constructors \
       private"
      hidden
  in
  let check_value location name =
    match Names.find_opt name env.names with
    | Some { binding = Value scheme; _ } ->
        check_groups location name scheme;
        List.iter
          (function
            | _, Custom hidden
              when (not (Names.mem hidden upper))
                   && List.exists
                        (fun (decl : Ast.capability) -> decl.name.node = hidden)
                        program.capabilities ->
                Diagnostics.fail location
                  ~hint:
                    (Printf.sprintf
                       "add `%s(..)` to the list to expose the constraint and \
                        its function"
                       hidden)
                  (Printf.sprintf
                     "`%s` is exposed, but its type mentions the private \
                      constraint `%s`"
                     name hidden)
            | _ -> ())
          (Types.needs (Effects.typ scheme));
        Option.iter
          (fun hidden ->
            let ty, _, show = describe_scheme env name scheme in
            Diagnostics.fail location
              ~hint:
                (Printf.sprintf "the type of `%s` is `%s`; %s" name (show ty)
                   (add_it hidden))
              (Printf.sprintf
                 "`%s` is exposed, but its type mentions `%s`, which is private"
                 name hidden))
          (private_in (Effects.typ scheme))
    | Some { binding = Unresolved; _ } | None -> ()
  in
  List.iter
    (fun (item : Ast.exposed) ->
      match item with
      | ExposedValue name -> check_value name.location name.node
      | ExposedUpper { members = false; _ } -> ()
      | ExposedUpper { name; location; _ }
        when Names.mem name.node env.capabilities ->
          check_value location (Names.find name.node env.capabilities)
      | ExposedUpper { name; location; _ } when Names.mem name.node env.groups
        ->
          List.iter (check_value location) (Names.find name.node env.groups)
      | ExposedUpper { name; location; _ } ->
          List.iter
            (fun constructor ->
              let ty = (Names.find constructor env.constructors).scheme in
              check_groups location constructor (Effects.plain ty);
              match ty with
              | Function (arguments, _, _) ->
                  Option.iter
                    (fun hidden ->
                      Diagnostics.fail location
                        ~hint:
                          (Printf.sprintf
                             "%s; or write `%s` without the `(..)`, which \
                              keeps `%s` private too"
                             (add_it hidden) name.node constructor)
                        (Printf.sprintf
                           "`%s(..)` exposes the constructor `%s`, and its \
                            data mentions `%s`, which is private"
                           name.node constructor hidden))
                    (List.find_map private_in arguments)
              | _ -> ())
            (Names.find name.node env.types).constructors)
    header.exposing

let group_definition (program : Ast.program) name =
  let first =
    List.find (fun (g : Ast.effect_decl) -> g.name.node = name) program.effects
  in
  defined_here first.name.location

(* A constraint's one member is an ordinary constrained function at every
   use. Its signature must determine the type that selects the implementation. *)
let declare_capability (program : Ast.program) (env : env)
    (decl : Ast.capability) =
  let name = decl.name and member = decl.member in
  if
    List.mem_assoc name.node intrinsic_constraints
    || (name.node = "Comparable" && env.modules.own <> Some "Order")
    || Names.mem name.node env.capabilities
    || Names.mem name.node env.types
    || List.mem_assoc name.node primitive_types
    || group_in_scope env.modules env.groups name.node
  then begin
    let related =
      if Names.mem name.node env.types then type_definition env.types name.node
      else if Names.mem name.node env.groups then
        group_definition program name.node
      else
        let first =
          List.find
            (fun (c : Ast.capability) -> c.name.node = name.node)
            program.capabilities
        in
        if first.name.location <> name.location then
          defined_here first.name.location
        else upper_import env.modules name.node
    in
    Diagnostics.fail name.location ~related
      ~hint:"give this constraint a different name"
      (Printf.sprintf "`%s` is already defined" name.node)
  end;
  if member.name.node = "main" then
    Diagnostics.fail member.name.location
      "`main` must be a value, not a constraint function";
  ensure_new env member.name;
  let variables, effects, params, _, result, _ =
    signature ~parameter:decl.parameter.location env ~level:1 member.name
      member.params [] (Some member.return_type) []
  in
  if
    (not (Names.is_empty effects))
    || Names.cardinal variables <> 1
    || not (Names.mem decl.parameter.node variables)
  then
    Diagnostics.fail member.location
      (Printf.sprintf
         "the signature of `%s` must use `%s` and no other variables"
         member.name.node decl.parameter.node);
  Occurrences.declare env.modules.occurrences decl.parameter;
  let variable = (Names.find decl.parameter.node variables).variable in
  (* The library gives [Comparable] its function. Its unqualified name,
     the operators and the implication of [Eq] need no import. *)
  Types.add_need variable
    (if name.node = "Comparable" then Comparable else Custom name.node);
  let ty =
    Types.Function (List.map Option.get params, pure, Option.get result)
  in
  Types.generalize ~level:0 ty;
  let parameters =
    Evidence.bind env.evidence (Evidence.scope ()) (Types.needs ty)
  in
  Core.define ~scope:Top_level ~parameters env.core member.name Function ty;
  let env =
    bind env member.name ty Stated ~parameters:(parameters_of member.params)
  in
  {
    env with
    capabilities = Names.add name.node member.name.node env.capabilities;
  }

(* Only an owner can declare an implementation. If the type and the
   constraint have different owners, at most one can import the other:
   imports are acyclic. Never select by the order of imports or by which
   specializations happen to be visible. *)
let declare_instance ~upper (program : Ast.program) (env : env)
    (index, (decl : Ast.implementation)) =
  let need = resolve_constraint env decl.capability in
  let capability = Ast.constraint_source decl.capability in
  if Types.covers [ need ] Numeric then
    Diagnostics.fail capability.location
      ~hint:"use a function to convert your value to an Int, Rational or Float"
      (Printf.sprintf "`%s` is built in and can't be implemented"
         capability.node);
  let bad_target at =
    Diagnostics.fail at
      ~hint:
        "give the type name with a distinct variable for each parameter, as in \
         `Box<a>`"
      "an implementation is for an entire named type"
  in
  let arguments =
    match decl.target.node with
    | TypeName (_, args) | TypeQualified (_, args) -> args
    | _ -> bad_target decl.target.location
  in
  let variables =
    List.fold_left
      (fun seen (arg : Ast.type_expr) ->
        match arg.node with
        | TypeVariable name when not (List.mem name seen) -> name :: seen
        | _ -> bad_target arg.location)
      [] arguments
  in
  List.iter
    (function
      | Ast.TypeConstraint { variable; _ } ->
          if not (List.mem variable.node variables) then
            Diagnostics.fail variable.location
              ~hint:
                "an implementation can constrain only the parameters of its \
                 type"
              (Printf.sprintf "`%s` is not a parameter of `%s`" variable.node
                 (Ast.type_expr_source decl.target))
      | Fits { variable; _ } ->
          Diagnostics.fail variable.location
            "an implementation has type constraints, not effect bounds")
    decl.constraints;
  let _, _, _, _, target, _ =
    signature env ~level:1 capability [] [] (Some decl.target) decl.constraints
  in
  let target = Option.get target in
  let head, args = Evidence.head target in
  let owns_type =
    List.exists (fun (ty : Ast.type_decl) -> ty.name.node = head) program.types
  in
  let owns_need =
    List.exists
      (fun (c : Ast.capability) -> Custom c.name.node = need)
      program.capabilities
  in
  if not (owns_type || owns_need) then
    Diagnostics.fail decl.target.location
      ~hint:
        (match need with
        | Eq -> "only the file that declares a type can give it equality"
        | Comparable ->
            "only the module that declares a type can give it an order"
        | Numeric | Exact | Fractional -> assert false
        | Custom _ ->
            "put this implementation in the module that declares the type or \
             the constraint")
      (Printf.sprintf "this file cannot implement `%s` for `%s`" capability.node
         head);
  if need = Eq && Names.find_opt head upper = Some true then
    Diagnostics.fail decl.target.location
      ~hint:
        (match decl.provider with
        | None ->
            "remove this declaration; Midnite already checks the fields for \
             equality"
        | Some _ ->
            Printf.sprintf
              "write `%s` instead of `%s(..)` in the module header to keep \
               this equality, or use a separate predicate for a different test"
              head head)
      (Printf.sprintf
         "`%s` exposes its constructors, so it can't implement `Eq`" head);
  (match Evidence.find env.instances need head with
  | Some first ->
      Diagnostics.fail decl.target.location
        ~related:
          [ Diagnostics.related first.declared_at "first implemented here" ]
        ~hint:"keep just one implementation"
        (Printf.sprintf "`%s` already implements `%s`" head capability.node)
  | None -> ());
  let parameters = List.map (fun arg -> List.map snd (Types.needs arg)) args in
  let instance =
    {
      Evidence.head;
      declared_at = decl.target.location;
      need;
      parameters;
      provider =
        (match decl.provider with
        | None -> "$eq$" ^ head
        | Some _ -> Printf.sprintf "$impl$%d" (index + 1));
      from_module = None;
    }
  in
  ( { env with instances = Evidence.add env.instances instance },
    (decl, instance, target) )

(* The owner's header, not a client's imports, determines opacity. Declare
   every explicit rule first. Even inside the owner there is only one Eq. *)
let derive_equality ~upper (env : env) declarations =
  let block types name why =
    let declared = Names.find name types in
    Names.add name { declared with no_equality = Some why } types
  in
  let types, automatic =
    List.fold_left
      (fun (types, automatic) (decl : Ast.type_decl) ->
        let name = decl.name.node in
        if Evidence.find env.instances Eq name <> None then (types, automatic)
        else if Names.find_opt name upper = Some false then
          (block types name (Opaque name), automatic)
        else (types, decl :: automatic))
      (env.types, []) declarations
  in
  let derived, failures =
    Equality.derive ~evidence:env.evidence env.instances (List.rev automatic)
      ~scheme:(fun name -> (Names.find name env.constructors).scheme)
  in
  (* A failed dependency precedes its users. Keep the cause, not the
     representation or a chain of increasingly large type applications. *)
  let explain types
      ({ head; constructor; cause = { missing; lacking; via }; _ } :
        Equality.blocked) =
    let why =
      match (missing, lacking) with
      | Eq, Function _ when via = [] -> Function_field (constructor, None)
      | Eq, Named (name, _) -> (
          match (Names.find name types).no_equality with
          | Some (Function_field _) ->
              if via = [] then Function_field (constructor, Some name)
              else Unavailable (Eq, Some name, via)
          | Some why -> why
          | None -> invalid_arg "Type_checker: missing equality without a cause"
          )
      | _, Function _ -> Unavailable (missing, None, via)
      | _ -> Unavailable (missing, Some (fst (Evidence.head lacking)), via)
    in
    block types head why
  in
  let instances =
    List.fold_left
      (fun all eq -> Evidence.add all eq.Equality.instance)
      env.instances derived
  in
  ( { env with types = List.fold_left explain types failures; instances },
    derived )

let prerequisite name held need =
  let change =
    match List.find_opt (Types.covers [ need ]) held with
    | Some weaker ->
        Printf.sprintf "replace `%s : %s` with `%s : %s` in" name
          (constraint_name weaker) name (constraint_name need)
    | None -> Printf.sprintf "add `%s : %s` to" name (constraint_name need)
  in
  change ^ " the implementation's `where` clause"

let check_structural (env : env) declarations (instance : Evidence.instance)
    target =
  let declaration =
    List.find
      (fun (decl : Ast.type_decl) -> decl.name.node = instance.head)
      declarations
  in
  let _, arguments = Evidence.head target in
  let scheme name = (Names.find name env.constructors).scheme in
  match
    Equality.check ~scheme ~evidence:env.evidence env.instances declaration
      instance ~arguments
  with
  | Ok comparison -> comparison
  | Error { constructor; field; cause; _ } ->
      let branch =
        List.find
          (fun (c : Ast.constructor_decl) -> c.name.node = constructor)
          declaration.constructors
      in
      let at = (List.nth branch.fields field).field_type.location in
      let related =
        [
          Diagnostics.related at
            (Printf.sprintf "this field of `%s` needs `Eq`" constructor);
        ]
      in
      let hint =
        unmet_reason env ~on_variable:prerequisite
          ~on_function:
            "functions don't support equality; write `= equal?` and define a \
             function that compares the data instead"
          cause
      in
      Diagnostics.fail instance.declared_at ~related ?hint
        (Printf.sprintf
           "this `Eq` implementation can't compare all the fields of `%s`"
           instance.head)

(* Check the promise on distinct rigid arguments with exactly the stated
   prerequisites. All rules, including structural ones, are now in scope. *)
let check_order env (_, (instance : Evidence.instance), target) =
  if instance.need = Comparable then
    match Types.outstanding ~requirements:(requirements env) Eq target with
    | Ok _ -> ()
    | Error cause ->
        Diagnostics.fail instance.declared_at
          ?hint:(unmet_reason env ~on_variable:prerequisite cause)
          (Printf.sprintf
             "`Comparable` includes `Eq`, but `%s` does not have it"
             instance.head)

(* [implement ... = f] defines a binding with the stated prerequisites. Its
   right side is a use of [f] at a particular type, just like a use in a
   function body. The implementation can supply evidence in another order,
   leave some unused, or use a private implementation at a concrete type. *)
let check_instance (env : env) (program : Ast.program)
    ( (decl : Ast.implementation),
      (instance : Evidence.instance),
      target,
      (provider : string Ast.located) ) =
  let at = provider.location in
  if
    not
      (List.exists
         (fun (fn : Ast.decl) ->
           (not (is_value fn)) && (Ast.decl_name fn).node = provider.node)
         program.declarations)
  then
    Diagnostics.fail at
      (Printf.sprintf "`%s` must be a `fun` declared in this file" provider.node);
  let scheme name =
    match Names.find name env.names with
    | { binding = Value scheme; source; _ } -> (scheme, source)
    | _ -> assert false
  in
  let expected =
    match instance.need with
    | Comparable ->
        let order = view (by_module env.modules.imports) "Order.Order" in
        Types.Function
          ([ target; target ], Uses ([], Some at), Named (order, []))
    | Custom name ->
        let member, _ = scheme (Names.find name env.capabilities) in
        Types.specialize (Effects.typ member) ~at:target
    | Eq -> Types.Function ([ target; target ], Uses ([], Some at), Types.bool)
    | Numeric | Exact | Fractional -> assert false
  in
  let parent = env.effects in
  let env = { env with effects = Effects.enter parent } in
  let scheme, source = scheme provider.node in
  let actual, asked = Effects.instantiate env.effects at scheme in
  (match Types.unify ~requirements:(requirements env) expected actual with
  | Ok () -> Effects.fits env.effects at ~actual ~expected
  | Error failure ->
      let hint =
        match failure with
        | Unmet ({ cause; _ } as unmet) -> (
            match cause.lacking with
            | Variable { contents = Rigid (var, _, _) } ->
                Diagnostics.fail at
                  ?hint:(unmet_reason env ~on_variable:prerequisite cause)
                  (Printf.sprintf "`%s` requires `%s` to have `%s`"
                     provider.node var.spelling
                     (constraint_name cause.missing))
            | _ -> unmet_hint env ~expected ~actual unmet)
        | Mismatch | Infinite _ -> None
      in
      let show = Types.printer [ expected; actual ] in
      Diagnostics.fail at ?hint
        (Printf.sprintf
           "to implement `%s` for `%s`, `%s` must have type `%s`, but it has \
            type `%s`"
           (Ast.constraint_source decl.capability).node (show target)
           provider.node (show expected) (show actual)));
  ignore
    (Effects.close ~parent env.effects
       [ { name = provider; params = []; typ = expected } ]);
  Occurrences.record env.modules.occurrences provider ~typ:actual
    ~obligations:(At (at, asked))
    (Member None);
  let scope = Evidence.scope () in
  let parameters = Evidence.bind env.evidence scope (Types.needs target) in
  let evidence =
    Evidence.ask env.evidence ~enclosing:[ scope ] ~inside:[ instance.provider ]
      at (Use asked)
  in
  Core.implement env.core provider ~parameters source actual evidence

(* Check every declaration of [program]. The result is the top-level scope,
   with the type of each declaration, and the top-level values in the order
   they are computed. [interfaces] is what the modules checked before this
   file offer. *)
let check_declarations ?example_of ?(progress = fun _ _ -> ()) ~variables
    ~occurrences ~standard ~interfaces (program : Ast.program) =
  let opened =
    open_imports ?example_of ~occurrences ~standard ~interfaces program
  in
  (* Bring every top-level name into scope first, so declarations can refer to
     each other in any order. Only a [fun] whose signature says everything has
     a type at this point. *)
  let check_upper (name : string Ast.located) =
    if Names.mem name.node opened.capabilities then
      Diagnostics.fail name.location
        ~related:(upper_import opened.modules name.node)
        ~hint:"give this declaration a different name"
        (Printf.sprintf "`%s` is already the name of a constraint" name.node)
  in
  List.iter (fun (decl : Ast.type_decl) -> check_upper decl.name) program.types;
  let groups =
    List.fold_left
      (fun groups (decl : Ast.effect_decl) ->
        check_upper decl.name;
        let name = decl.name in
        if group_in_scope opened.modules groups name.node then begin
          let related, hint =
            if Names.mem name.node groups then
              ( group_definition program name.node,
                "give one of these effect groups a different name" )
            else
              ( upper_import opened.modules name.node,
                "leave it out of the import and qualify the imported group \
                 instead" )
          in
          Diagnostics.fail name.location ~related ~hint
            (Printf.sprintf "the effect group `%s` is already defined" name.node)
        end;
        Names.add name.node
          (List.map (fun (op : Ast.operation) -> op.name.node) decl.operations)
          groups)
      Names.empty program.effects
  in
  let types, constructors =
    declare_types ~variables ~groups ~modules:opened.modules ~types:opened.types
      ~constructors:opened.constructors program.types
  in
  List.iter
    (fun (decl : Ast.effect_decl) ->
      let name = decl.name in
      if Names.mem name.node types || List.mem_assoc name.node primitive_types
      then
        Diagnostics.fail name.location
          ~related:(type_definition types name.node)
          ~hint:"give this effect group a different name"
          (Printf.sprintf "`%s` is already the name of a type" name.node))
    program.effects;
  let empty =
    {
      modules = opened.modules;
      types;
      constructors;
      capabilities = opened.capabilities;
      instances = opened.instances;
      variables;
      core = Core.create ();
      evidence = Evidence.create ();
      enclosing = [];
      effects = Effects.create ~variables ~covariant:(covariant types);
      invocation = pure;
      example_equalities = ref [];
      names = opened.names;
      type_variables = Names.empty;
      effect_variables = Names.empty;
      local_variables = ref Names.empty;
      groups;
      level = 0;
      inside = [];
      waiting = ref [];
      divisors = ref [];
      coverage = Queue.create ();
    }
  in
  progress empty [];
  let empty =
    List.fold_left (declare_capability program) empty program.capabilities
  in
  let upper =
    Option.fold ~none:Names.empty ~some:exposed_upper program.header
  in
  let empty, implementations =
    List.fold_left_map
      (declare_instance ~upper program)
      empty
      (List.mapi (fun i x -> (i, x)) program.implementations)
  in
  let empty, derived = derive_equality ~upper empty program.types in
  let named, requested =
    List.partition_map
      (fun ((decl : Ast.implementation), instance, target) ->
        match decl.provider with
        | Some provider -> Either.Left (decl, instance, target, provider)
        | None ->
            Either.Right (check_structural empty program.types instance target))
      implementations
  in
  let derived = derived @ requested in
  List.iter (check_order empty) implementations;
  (* A foreign function has no definition, and its signature says all of its
     type. *)
  let with_foreign =
    List.fold_left
      (fun env (foreign : Ast.foreign_decl) ->
        ensure_new env foreign.name;
        match
          declared_type env foreign.name foreign.params foreign.uses
            (Some foreign.return_type) foreign.constraints
        with
        | Some ty ->
            (match Effects.typ ty with
            | Function (params, _, _) ->
                List.iter2
                  (fun (p : Ast.param) typ -> declare_value env p.name typ)
                  foreign.params params
            | _ -> assert false);
            let parameters =
              Evidence.bind env.evidence (Evidence.scope ())
                (Types.needs (Effects.typ ty))
            in
            Core.define ~scope:Top_level ~parameters env.core foreign.name
              (Foreign (List.length foreign.params))
              (Effects.typ ty);
            bind_name env foreign.name (Value ty) Stated
              ~parameters:(parameters_of foreign.params)
        | None ->
            invalid_arg
              "Type_checker: a foreign function without its whole signature")
      empty program.foreign
  in
  (* An operation is an ordinary function at every use. Looking it up
     supplies a value; only its outer arrow needs the enclosing group. *)
  let operations =
    List.concat_map
      (fun (group : Ast.effect_decl) ->
        let invocation = Uses ([ Requirements.Group group.name.node ], None) in
        let full_name =
          match opened.modules.own with
          | None -> group.name.node
          | Some owner -> owner ^ "." ^ group.name.node
        in
        List.mapi
          (fun slot (op : Ast.operation) ->
            if op.name.node = "main" then
              Diagnostics.fail op.name.location
                "`main` must be a value, not an operation";
            let _, _, params, _, result, _ =
              signature ~operation:true with_foreign ~level:1 op.name op.params
                [] (Some op.return_type) []
            in
            let params = List.map Option.get params
            and result = Option.get result in
            Core.define ~scope:Top_level with_foreign.core op.name
              (Operation { group = full_name; slot })
              (Function (params, invocation, result));
            (op, params, invocation, result))
          group.operations)
      program.effects
  in
  let with_operations =
    let origins = operation_origins groups ~write:Fun.id in
    List.fold_left
      (fun env ((op : Ast.operation), params, invocation, result) ->
        ensure_new env op.name;
        bind env op.name
          (Function (params, invocation, result))
          (Names.find op.name.node origins)
          ~parameters:(parameters_of op.params))
      with_foreign operations
  in
  let top_level =
    List.fold_left
      (fun env (decl : Ast.decl) ->
        let name = Ast.decl_name decl in
        ensure_new env name;
        let binding, parameters =
          match decl.node with
          | Value _ -> (Unresolved, None)
          | Function { name; params; uses; return_type; constraints; _ } ->
              ( (match
                   declared_type env name params uses return_type constraints
                 with
                | Some ty -> Value ty
                | _ -> Unresolved),
                Some (parameters_of params) )
        in
        bind_name ?parameters env name binding Stated)
      with_operations program.declarations
  in
  List.iter
    (fun ((op : Ast.operation), params, _, _) ->
      ignore (bind_params top_level op.params params))
    operations;
  List.iter
    (fun (decl : Ast.capability) ->
      let member = decl.member in
      match lookup top_level member.name.node with
      | Some (Value scheme) -> (
          match Effects.typ scheme with
          | Function (params, _, _) ->
              ignore (bind_params top_level member.params params)
          | _ -> assert false)
      | _ -> assert false)
    program.capabilities;
  progress top_level [];
  Option.iter (check_exposed_names top_level program) program.header;
  (* The order of the declarations is decided among the ones of this file:
     what another module declares is finished. *)
  let declared_here =
    Names.filter
      (fun name _ -> not (Names.mem name with_operations.names))
      top_level.names
  in
  let mentions =
    List.fold_left
      (fun map (decl : Ast.decl) ->
        Names.add (Ast.decl_name decl).node
          (references declared_here (Ast.decl_body decl) Name_set.empty)
          map)
      Names.empty program.declarations
  in
  (* This also rejects a value that is defined in terms of itself, so from
     here on a declaration that needs itself is a [fun]. *)
  let values = initialization_order ~mentions program.declarations in
  (* The type of a declaration depends on the types of the declarations it
     mentions, except for the ones that are known already. *)
  let needs name =
    Name_set.filter
      (fun mentioned ->
        match (Names.find mentioned top_level.names).binding with
        | Unresolved -> true
        | Value _ -> false)
      (Names.find name mentions)
  in
  let groups = dependency_groups ~needs program.declarations in
  let check env group =
    progress env group;
    let env = check_group env group in
    Queue.iter (fun check -> check ()) env.coverage;
    Queue.clear env.coverage;
    env
  in
  let env = List.fold_left check top_level groups in
  progress env [];
  List.iter (check_instance env program) named;
  Option.iter (check_exposed_types ~upper env program) program.header;
  let mentions =
    List.fold_left
      (fun mentions
           ( _,
             (instance : Evidence.instance),
             _,
             (provider : string Ast.located) ) ->
        Names.add instance.provider (Name_set.singleton provider.node) mentions)
      mentions named
  in
  let mentions =
    List.fold_left
      (fun mentions eq ->
        Names.add eq.Equality.instance.provider Name_set.empty mentions)
      mentions derived
  in
  let dependencies = ref mentions in
  let mention owner provider =
    let previous = Names.find owner !dependencies in
    dependencies :=
      Names.add owner (Name_set.add provider previous) !dependencies
  in
  let evidence = Evidence.resolve env.evidence env.instances ~mention in
  let values =
    if !dependencies == mentions then values
    else initialization_order ~mentions:!dependencies program.declarations
  in
  let local =
    List.map (fun (decl, instance, _) -> (decl, instance)) implementations
  in
  (env, values, evidence, local, List.map (Equality.resolve evidence) derived)

(* What the rest of the compiler sees. *)

type ty =
  | Int
  | Rational
  | Float
  | String
  | Char
  | Bytes
  | Named of string * ty list
  | Function of ty list * string list * ty
  | Variable of string

type constructor_declaration = {
  name : string;
  fields : string list;
  arguments : ty list;
}

type equality =
  | Derived of (string * Types.need) list
  | Implemented of Ast.implementation

type type_declaration = {
  name : string;
  parameters : string list;
  invariant_parameters : string list;
  equality : equality option;
  constructors : constructor_declaration list;
  declared_at : Location.t;
}

type need = Types.need =
  | Eq
  | Comparable
  | Numeric
  | Exact
  | Fractional
  | Custom of string

type import = {
  module_name : string;
  called : string;
  values : string list;
  constructors : string list;
}

type implementation = {
  declaration : Ast.implementation;
  binding : string;
  public_on : string option;
}

type value_type = {
  typ : ty;
  params : Ast.param list option;
  constraints : (string * need) list;
  effect_bounds : (string * string list) list;
}

type occurrence = {
  name : string Ast.located;
  definition : Location.t;
  shorthand : Location.t option;
  value : value_type option;
}

type checked = {
  occurrences : occurrence list;
  number_types : (Ast.number Ast.located * value_type) list;
  syntax : Ast.program option;
  name : string option;
  standard : bool;
  imports : import list;
  exposed : string list option;
  listed : Ast.exposed list option;
  module_doc : Ast.doc option;
  docs : (string * Ast.doc) list;
  type_declarations : type_declaration list;
  effect_declarations : Ast.effect_decl list;
  capabilities : Ast.capability list;
  implementations : implementation list;
  equalities : Equality.t list;
  core : Core.t;
  foreign : Ast.foreign_decl list;
  functions : Ast.decl list;
  values : Ast.decl list;
  types : (string * ty) list;
  constraints : (string * (string * need) list) list;
  effect_bounds : (string * (string * string list) list) list;
  main_type : ty option;
}

let providers (checked : checked) =
  List.filter_map
    (fun impl ->
      Option.map (fun name -> (impl, name)) impl.declaration.provider)
    checked.implementations

type printed_constructor = {
  carried : string;
  written : string;
  fields : string list;
  arguments : ty list;
}

type test_display = By_name | As_a_whole | By_parts

type printed_type = {
  written : string;
  test_display : test_display;
  type_parameters : string list;
  built_by : printed_constructor list;
}

type interfaces = interface Names.t
type action = { main_at : Location.t; requires : (string * string) list }

type test = {
  suite : string;
  runs : string;
  written_at : Location.t;
  payload : ty;
  evidence : Evidence.argument list;
}

(* A check can mention a type declared by the suite itself. Its name belongs
   in the public interface, but only directly listed values are tests. *)
let test_names (header : Ast.header) =
  List.filter_map
    (function Ast.ExposedValue name -> Some name | ExposedUpper _ -> None)
    header.exposing

let test_id test = test.suite ^ "." ^ test.runs

type program = {
  modules : checked list;
  tests : test list;
  action : action option;
  printed : printed_type list;
  interfaces : interfaces;
}

let rec string_of_ty (ty : ty) =
  match ty with
  | Int -> "Int"
  | Rational -> "Rational"
  | Float -> "Float"
  | String -> "String"
  | Char -> "Char"
  | Bytes -> "Bytes"
  | Named (name, []) -> name
  | Named (name, arguments) ->
      Printf.sprintf "%s<%s>" name
        (String.concat ", " (List.map string_of_ty arguments))
  | Variable name -> name
  | Function (params, groups, result) ->
      Printf.sprintf "(%s)%s -> %s"
        (String.concat ", " (List.map string_of_ty params))
        (Types.uses groups) (string_of_ty result)

(* The same printer names the variables in a signature and its constraints. *)
let export_as ?(requirements = fun _ -> []) show (ty : Types.t) : ty =
  let rec convert (part : Types.t) : ty =
    match Types.resolve part with
    | Types.Int -> Int
    | Types.Rational -> Rational
    | Types.Float -> Float
    | Types.String -> String
    | Types.Char -> Char
    | Types.Bytes -> Bytes
    | Types.Named (name, arguments) -> Named (name, List.map convert arguments)
    | Types.Function (params, invocation, result) ->
        let groups =
          match invocation with
          | Types.Uses (groups, _) -> List.map Requirements.name groups
          | Row row -> List.map Requirements.name (requirements row.id)
        in
        Function (List.map convert params, groups, convert result)
    | Types.Variable _ as variable -> Variable (show variable)
  in
  convert ty

let export ty = export_as (Types.printer [ ty ]) ty

let export_occurrences ~value (env : env) =
  Occurrences.map
    (fun ~shorthand (item : Occurrences.item) ->
      {
        name = item.name;
        definition = item.definition;
        shorthand;
        value = value item;
      })
    env.modules.occurrences

(* Freeze uses only after naming the variables of the enclosing signatures.
   In [fun pair(x, y) = Pair(x, y)], [y] has type [b], not [a]. *)
let typed_occurrences (env : env) ~effect_bounds ~observed =
  let occurrences = env.modules.occurrences in
  if not (Occurrences.enabled occurrences) then ([], [])
  else
    let instance_needs =
      Types.instance_needs ~requirements:(requirements env)
    in
    let requirements, bounds = observed in
    let freeze ~enclosing params ty needs effect_bounds =
      let enclosing = List.rev enclosing in
      let avoid =
        match enclosing with
        | [] -> fun _ -> false
        | (name, _) :: _ -> avoid_local env name
      in
      let show =
        Types.printer ~avoid:(avoid_type env avoid)
          (List.map snd enclosing @ [ ty ])
      in
      {
        typ = export_as ~requirements show ty;
        params;
        constraints = List.map (fun (v, need) -> (show v, need)) needs;
        effect_bounds;
      }
    in
    let name (item : Occurrences.item) ty =
      let needs, effect_bounds =
        match item.obligations with
        | Plain -> ([], [])
        | At (site, asked) -> (instance_needs asked, bounds site)
        | Recursive -> (
            (* A local helper generalizes only the variables it doesn't capture. *)
            match Occurrences.find occurrences item.definition with
            | Some { obligations = At (site, asked); _ } -> (asked, bounds site)
            | _ ->
                ( Types.needs ty,
                  Option.value ~default:[]
                    (List.assoc_opt item.name.node effect_bounds) ))
      in
      freeze ~enclosing:item.enclosing item.params ty needs effect_bounds
    in
    let number ~enclosing ty = freeze ~enclosing None ty (Types.needs ty) [] in
    ( export_occurrences env ~value:(fun item -> Option.map (name item) item.typ),
      Occurrences.map_numbers number occurrences )

(* The types that the arguments of a constructor have, written out. *)
let exported_arguments (constructor : constructor) =
  match constructor.scheme with
  | Types.Function (arguments, _, _) -> List.map export arguments
  | _ -> invalid_arg "Type_checker: the type of a constructor is not a function"

(* What a file imports, [imports], as the backend needs it. A module that the
   file has by default and imports itself as well is one import. *)
let imported_by (env : env) (imports : Ast.import list) : import list =
  List.fold_left
    (fun imports (import : Ast.import) ->
      let module_name = import.module_name.node in
      if
        List.exists
          (fun (earlier : import) -> earlier.module_name = module_name)
          imports
      then imports
      else
        let called =
          match import.alias with
          | Some (alias : string Ast.located) -> alias.node
          | None -> module_name
        in
        let imported = Names.find called env.modules.imports in
        imports
        @ [
            {
              module_name;
              called;
              values = List.map fst (Names.bindings imported.bare_values);
              constructors =
                List.map fst (Names.bindings imported.bare_constructors);
            };
          ])
    [] imports

(* Every declared type of a program as a file would write it: the ones it
   declares itself, [type_declarations], and the ones of the modules checked
   before it, [interfaces]. [env] is what checking the file left. *)
let printed_types ~(interfaces : interface Names.t) (env : env)
    (type_declarations : type_declaration list) : printed_type list =
  let by_module = by_module env.modules.imports in
  let view = view by_module in
  let of_this_file =
    List.map
      (fun (declaration : type_declaration) ->
        {
          written = declaration.name;
          test_display =
            (match declaration.equality with
            | Some (Implemented { provider = Some _; _ }) -> As_a_whole
            | _ -> By_parts);
          type_parameters = declaration.parameters;
          built_by =
            List.map
              (fun ({ name; fields; arguments } : constructor_declaration) ->
                { carried = name; written = name; fields; arguments })
              declaration.constructors;
        })
      type_declarations
  in
  let of_the_modules =
    List.concat_map
      (fun (module_name, (interface : interface)) ->
        let imported = Names.find_opt module_name by_module in
        List.map
          (fun (name, (declared : declared)) ->
            {
              written = view (module_name ^ "." ^ name);
              test_display =
                (if Names.find_opt name interface.exposed_types = Some true then
                   By_parts
                 else By_name);
              type_parameters = declared.parameters;
              built_by =
                List.map
                  (fun constructor ->
                    let declared =
                      Names.find constructor interface.constructors
                    in
                    {
                      carried = constructor;
                      written =
                        (match imported with
                        | Some imported
                          when Names.mem constructor imported.bare_constructors
                          ->
                            constructor
                        | Some imported -> imported.called ^ "." ^ constructor
                        | None -> module_name ^ "." ^ constructor);
                      fields = declared.fields;
                      arguments =
                        (match declared.scheme with
                        | Types.Function (arguments, _, _) ->
                            List.map
                              (fun argument ->
                                export (Types.rename view argument))
                              arguments
                        | _ ->
                            invalid_arg
                              "Type_checker: the type of a constructor is not \
                               a function");
                    })
                  declared.constructors;
            })
          (Names.bindings interface.types))
      (Names.bindings interfaces)
  in
  of_this_file @ of_the_modules

(* A test is called without a caller to settle any of its variables. Keep
   the concrete type of a mismatch, in the spelling of the test, so a backend
   can render both values without evaluating either side again. *)
let suite_tests (env : env) ~known_as ~functions ~signatures
    (header : Ast.header) =
  let modules = env.modules in
  let signatures = Names.of_list signatures in
  let declared =
    List.fold_left
      (fun names decl -> Names.add (Ast.decl_name decl).node decl names)
      Names.empty functions
  in
  let rec concrete ty =
    match Types.resolve ty with
    | Int | Rational | Float | String | Char | Bytes -> true
    | Variable _ | Function (_, Row _, _) -> false
    | Named (_, args) -> List.for_all concrete args
    | Function (params, Uses (groups, _), result) ->
        List.for_all concrete params
        && concrete result
        && List.for_all
             (function Requirements.Group _ -> true | Parameter _ -> false)
             groups
  in
  let payload ty =
    match Types.resolve ty with
    | Named (name, [ arg ]) when known_as name = "Test.Check" -> Some arg
    | _ -> None
  in
  let suite = header.module_name.node in
  let rec returned (body : Ast.expr) =
    match body.node with
    | Let (_, result) -> returned result
    | _ -> body.location
  in
  let register (listed : string Ast.located) =
    let runs = listed.node in
    match Names.find_opt runs declared with
    | Some { node = Function { name; body; _ }; _ } -> (
        let ty, show = Names.find runs signatures in
        match Types.resolve ty with
        | Function (_ :: _, _, _) ->
            Diagnostics.fail name.location
              ~hint:
                "keep helpers with parameters out of the header and call them \
                 from a test"
              (Printf.sprintf "the test `%s` must take no arguments" runs)
        | Function ([], Uses ((first :: _ as groups), _), _) ->
            (* An alias can sort Listen after Concurrent. Simulating the
               scheduler can't make a live listener suitable for a test. *)
            let listen = function
              | Requirements.Group g -> known_as g = "Http.Server.Listen"
              | Parameter _ -> false
            in
            let group =
              Option.value ~default:first (List.find_opt listen groups)
            in
            let hint =
              match group with
              | Parameter _ ->
                  "leave `uses` out of the test signature and handle any \
                   effects inside the test"
              | group when listen group ->
                  "call the application with an `Http.request` in the test; \
                   only `midnite run` can start a listener"
              | Group group
                when List.mem (known_as group)
                       [ "Task.Concurrent"; "Task.Wait" ] ->
                  Printf.sprintf "run the job with `%s` inside the test"
                    (view (by_module modules.imports) "Task.simulate")
              | Group _ ->
                  "a test must be pure; supply a handler for this group inside \
                   the test"
            in
            Diagnostics.fail name.location ~hint
              (Printf.sprintf "the test `%s` needs `%s`" runs
                 (Requirements.name group))
        | Function ([], Uses ([], _), result) -> (
            match payload result with
            | None ->
                Diagnostics.fail body.location
                  ~hint:
                    "import `Test` and return a check such as \
                     `Test.equal(actual, ~expected = 42)`"
                  (Printf.sprintf
                     "a test must return a `Test.Check`, but `%s` returns `%s`"
                     runs (show result))
            | Some arg ->
                (* The runner is a caller too. Default its instance, not the
                   test's signature or uses in other tests. *)
                let arg, asked = Types.instantiate env.variables ~level:0 arg in
                List.iter
                  (default_number env name.location)
                  (Types.unsolved arg);
                if not (concrete arg) then
                  Diagnostics.fail name.location
                    ~hint:
                      "give the test a concrete result type, such as \
                       `Test.Check<Unit>` for a `Pass` or `Fail`"
                    (Printf.sprintf
                       "the result of the test `%s` is still generic: `%s`" runs
                       (show result));
                let pending = Evidence.create () in
                let use =
                  Evidence.ask pending ~enclosing:[] ~inside:[ runs ]
                    name.location (Use asked)
                in
                let resolved =
                  Evidence.resolve pending env.instances ~mention:(fun _ _ ->
                      ())
                in
                {
                  suite;
                  runs;
                  written_at = returned body;
                  payload = export arg;
                  evidence = Evidence.arguments resolved use;
                })
        | _ -> assert false)
    | _ ->
        Diagnostics.fail listed.location
          ~hint:
            "declare each test with `fun name() = …`; keep other values \
             private or put them in a helper module"
          (Printf.sprintf "`%s` is not a test function" runs)
  in
  let tests = List.map register (test_names header) in
  let listed = Name_set.of_list (List.map (fun test -> test.runs) tests) in
  List.iter
    (fun decl ->
      let name = Ast.decl_name decl in
      let ty, _ = Names.find name.node signatures in
      match Types.resolve ty with
      | Function ([], Uses ([], _), result)
        when Option.is_some (payload result)
             && not (Name_set.mem name.node listed) ->
          Diagnostics.fail name.location
            ~hint:
              (Printf.sprintf "add `%s` to the list in `module %s exposing (…)`"
                 name.node suite)
            (Printf.sprintf
               "this looks like a test, but `%s` is not listed in the header"
               name.node)
      | _ -> ())
    functions;
  if tests = [] then
    Diagnostics.fail header.module_name.location
      ~hint:
        "list a test function in the header; if this is a helper, remove the \
         `Test` suffix from the module and file names"
      (Printf.sprintf "the test suite `%s` does not list any tests" suite);
  tests

let imported_constants (env : env) =
  Names.fold
    (fun _ imported all -> List.rev_append imported.interface.constants all)
    env.modules.imports []

(* Check one file of a program. [interfaces] is what the modules checked
   before it offer, by name. The result comes with what this file offers in
   turn, if it is a module. Only for the entry do we ask how to run [main]
   or its tests and how to write every declared type of the program. *)
let check_file ?(runs = false) ?progress ~occurrences ~library
    ~(interfaces : interface Names.t) (file : Loader.file) :
    checked
    * interface option
    * (unit -> action option * printed_type list * test list) =
  let standard = file.origin = Standard and program = file.program in
  let env, values, evidence, local, equalities =
    check_declarations ?progress ~variables:(Types.supply ()) ~occurrences
      ~standard:library ~interfaces program
  in
  let functions =
    List.filter (fun decl -> not (is_value decl)) program.declarations
  in
  let type_of (name : string) =
    match Names.find_opt name env.names with
    | Some { binding = Value scheme; source = Local token; _ } ->
        Some (scheme, token)
    | Some _ | None -> None
  in
  let main_type =
    match (type_of "main", program.header) with
    | Some (scheme, token), _ ->
        let ty = Effects.typ scheme in
        main_is_a_value
          ~declared_with_fun:
            (List.exists
               (fun decl -> (Ast.decl_name decl).node = "main")
               functions)
          token.location ty;
        Some (export ty)
    | None, None ->
        Diagnostics.fail program.eof
          ~hint:"add an entry point, for example `main : Int = 42`"
          "this file has no `main`"
    | None, Some _ -> None
  in
  (* A file without a header exposes its [main] like everything else. One with
     a header has a [main] to run only if the header lists it. *)
  (match (runs, program.header, main_type) with
  | true, Some _, None ->
      Diagnostics.fail program.eof
        ~hint:
          "add an entry point, for example `main : Int = 42`, and list `main` \
           in the header: `midnite run` uses the `main` that a module exposes"
        "this file has no `main`"
  | true, Some header, Some _
    when not
           (List.exists
              (fun item -> (Ast.exposed_name item).node = "main")
              header.exposing) ->
      Diagnostics.fail header.module_name.location
        ~hint:
          (Printf.sprintf
             "`midnite run` uses the `main` that a module exposes: add `main` \
              to the list in `module %s exposing (…)`"
             header.module_name.node)
        (Printf.sprintf "`%s` does not expose its `main`"
           header.module_name.node)
  | _ -> ());
  (* The names that the file declares, in source order: the foreign functions
     are kept apart from the functions and the values until here. *)
  let declared =
    List.map
      (fun (foreign : Ast.foreign_decl) ->
        (foreign.location.span.start, foreign.name.node))
      program.foreign
    @ List.concat_map
        (fun (group : Ast.effect_decl) ->
          List.map
            (fun (op : Ast.operation) -> (op.location.span.start, op.name.node))
            group.operations)
        program.effects
    @ List.map
        (fun (decl : Ast.capability) ->
          (decl.member.location.span.start, decl.member.name.node))
        program.capabilities
    @ List.map
        (fun (decl : Ast.decl) ->
          (decl.location.span.start, (Ast.decl_name decl).node))
        program.declarations
    |> List.sort (fun (first, _) (second, _) -> compare first second)
    |> List.map snd
  in
  let signatures, constraints, effect_bounds, pure =
    let include_if_any name parts rest =
      match parts with [] -> rest | _ -> (name, parts) :: rest
    in
    List.fold_right
      (fun name (types, needs, bounds, pure) ->
        let scheme, token = Option.get (type_of name) in
        let ty, limits, show = describe_scheme env name scheme in
        let pure =
          match ty with
          | Types.Function (_, Uses ([], _), _) -> token :: pure
          | _ -> pure
        in
        let constraints =
          List.map
            (fun (variable, need) -> (show variable, need))
            (Types.needs ty)
        in
        ( (name, (ty, show)) :: types,
          include_if_any name constraints needs,
          include_if_any name limits bounds,
          pure ))
      declared
      ([], [], [], Effects.pure_locals env.effects)
  in
  let types =
    List.map (fun (name, (ty, show)) -> (name, export_as show ty)) signatures
  in
  let written =
    List.fold_left
      (fun all (decl, (i : Evidence.instance)) ->
        if i.need = Eq then Names.add i.head decl all else all)
      Names.empty local
  in
  let equality name parameters =
    match Names.find_opt name written with
    | Some decl -> Some (Implemented decl)
    | None ->
        let derived (rule : Evidence.instance) =
          Derived (Evidence.inputs rule parameters)
        in
        Option.map derived (Evidence.find env.instances Eq name)
  in
  let type_declarations =
    List.map
      (fun (decl : Ast.type_decl) ->
        let declared = Names.find decl.name.node env.types in
        {
          name = decl.name.node;
          parameters = declared.parameters;
          equality = equality decl.name.node declared.parameters;
          invariant_parameters =
            List.filteri
              (fun i _ -> List.mem i declared.invariant)
              declared.parameters;
          constructors =
            List.map
              (fun (constructor : Ast.constructor_decl) ->
                {
                  name = constructor.name.node;
                  fields = Ast.field_names constructor;
                  arguments =
                    exported_arguments
                      (Names.find constructor.name.node env.constructors);
                })
              decl.constructors;
          declared_at = decl.location;
        })
      program.types
  in
  let own_types =
    List.fold_left
      (fun own (decl : Ast.type_decl) -> Name_set.add decl.name.node own)
      Name_set.empty program.types
  in
  let own = Names.fold (fun name _ -> Name_set.add name) env.groups own_types in
  let own_capabilities =
    List.fold_left
      (fun names (decl : Ast.capability) ->
        Names.add decl.name.node decl.member.name.node names)
      Names.empty program.capabilities
  in
  let own = Names.fold (fun name _ -> Name_set.add name) own_capabilities own in
  let known_as = known_as env.modules ~own in
  let observed = Effects.observed env.effects in
  let core =
    Core.finish ~owner:env.modules.own ~known_as ~pure
      [ (env.core, evidence, fst observed) ]
  in
  let facts =
    Arithmetic.check core ~imports:(imported_constants env) ~values ~functions
  in
  (* An implementation travels with its public type and constraint. Its
     prerequisites are then part of the public contract, but the function
     that supplies it need not be named by clients. *)
  let public name =
    (not (Name_set.mem name own))
    || Option.fold ~none:false
         ~some:(fun (header : Ast.header) ->
           List.exists
             (fun item -> (Ast.exposed_name item).node = name)
             header.exposing)
         program.header
  in
  let implementations =
    List.map
      (fun ((declaration : Ast.implementation), (i : Evidence.instance)) ->
        let public_constraint =
          match i.need with
          | Eq | Comparable | Numeric | Exact | Fractional -> true
          | Custom name -> public name
        in
        let public_on =
          if not (public i.head && public_constraint) then None
          else begin
            List.iter
              (function
                | Custom name when not (public name) ->
                    Diagnostics.fail declaration.location
                      ~hint:
                        (Printf.sprintf
                           "add `%s(..)` to the list to expose the constraint \
                            and its function"
                           name)
                      (Printf.sprintf
                         "this public implementation requires the private \
                          constraint `%s`"
                         name)
                | _ -> ())
              (List.concat i.parameters);
            Some
              (if Name_set.mem i.head own_types then i.head
               else constraint_name i.need)
          end
        in
        { declaration; binding = i.provider; public_on })
      local
  in
  let constructors_of_type name = (Names.find name env.types).constructors in
  let imports = imported_by env program.imports in
  (* What this file offers, with types, constraints and groups under the
     names the whole program knows them by. Expand each [(..)]. *)
  let exposed, interface =
    match program.header with
    | None -> (None, None)
    | Some header ->
        let exposed =
          List.concat_map
            (fun (item : Ast.exposed) ->
              match item with
              | ExposedValue name -> [ name.node ]
              | ExposedUpper { name; _ }
                when Names.mem name.node own_capabilities ->
                  [ Names.find name.node own_capabilities ]
              | ExposedUpper { name; members = true; _ } -> (
                  match Names.find_opt name.node env.groups with
                  | Some operations -> operations
                  | None -> constructors_of_type name.node)
              | ExposedUpper { members = false; _ } -> [])
            header.exposing
        in
        let upper = exposed_upper header in
        let exposed_groups, private_groups =
          Names.partition (fun name _ -> Names.mem name upper) env.groups
        in
        let exposed_capabilities, private_capabilities =
          Names.partition (fun name _ -> Names.mem name upper) own_capabilities
        in
        let exposed_types =
          Names.filter (fun name _ -> Name_set.mem name own_types) upper
        in
        let exposed_names = Name_set.of_list exposed in
        let declared_values = Name_set.of_list declared in
        let exposed_values = Name_set.inter declared_values exposed_names in
        let values =
          Name_set.fold
            (fun name values ->
              match type_of name with
              | Some (ty, token) when name <> "main" ->
                  Names.add name
                    (Effects.rename known_as ty, Core.binding core token)
                    values
              | Some _ | None -> values)
            exposed_values Names.empty
        in
        ( Some exposed,
          Some
            {
              module_name = header.module_name.node;
              standard;
              values;
              constants =
                Names.fold
                  (fun _ (_, binding) constants ->
                    match Arithmetic.constant facts binding with
                    | None -> constants
                    | Some c -> c :: constants)
                  values [];
              parameters =
                Name_set.fold
                  (fun name parameters ->
                    match (Names.find name env.names).parameters with
                    | Some params -> Names.add name params parameters
                    | None -> parameters)
                  exposed_values Names.empty;
              private_values = Name_set.diff declared_values exposed_values;
              exposed_groups;
              private_groups;
              exposed_capabilities;
              private_capabilities;
              instances =
                (let exported (i : Evidence.instance) =
                   Evidence.rename known_as
                     { i with from_module = Some header.module_name.node }
                 in
                 List.filter_map
                   (fun ((_, i), impl) ->
                     Option.map (fun _ -> exported i) impl.public_on)
                   (List.combine local implementations)
                 @ List.filter_map
                     (fun eq ->
                       let i = eq.Equality.instance in
                       (* Opaque opt-ins are already among the written rules. *)
                       if Names.find_opt i.head exposed_types = Some true then
                         Some (exported i)
                       else None)
                     equalities);
              types =
                Name_set.fold
                  (fun name types ->
                    let declared = Names.find name env.types in
                    Names.add name
                      {
                        declared with
                        no_equality =
                          Option.map
                            (rename_obstacle known_as Fun.id)
                            declared.no_equality;
                      }
                      types)
                  own_types Names.empty;
              exposed_types;
              constructors =
                Name_set.fold
                  (fun type_name constructors ->
                    List.fold_left
                      (fun constructors name ->
                        let constructor = Names.find name env.constructors in
                        Names.add name
                          {
                            constructor with
                            scheme = Types.rename known_as constructor.scheme;
                          }
                          constructors)
                      constructors
                      (constructors_of_type type_name))
                  own_types Names.empty;
            } )
  in
  (* Only the standard [Cli.Program] at the outside of the type of [main]
     asks to run an action. The entry need not import [Cli] itself, and may
     have other names for the type and the groups that the action needs. *)
  let entry () =
    let action =
      match (main_type, Names.find_opt "Cli" interfaces) with
      | Some (Named (name, arguments)), Some { standard = true; _ }
        when known_as name = "Cli.Program" -> (
          let _, main = Option.get (type_of "main") in
          let main_at = main.location in
          match arguments with
          | [ Function ([], groups, Named (exit, [])) ]
            when known_as exit = "Cli.Exit" ->
              let requires =
                List.map (fun group -> (known_as group, group)) groups
              in
              Some { main_at; requires }
          | _ when runs ->
              Diagnostics.fail main_at
                ~hint:
                  "use `Cli.program(start)` where `start` takes no arguments \
                   and returns a `Cli.Exit`"
                "the action in `main` must take no arguments and return a \
                 `Cli.Exit`"
          | _ -> None)
      | _ -> None
    in
    let tests =
      if Loader.is_suite file then
        suite_tests env ~known_as ~functions ~signatures
          (Option.get program.header)
      else []
    in
    (action, printed_types ~interfaces env type_declarations, tests)
  in
  let occurrences, number_types =
    typed_occurrences env ~effect_bounds ~observed
  in
  ( {
      syntax = Some program;
      occurrences;
      number_types;
      name =
        Option.map
          (fun (header : Ast.header) -> header.module_name.node)
          program.header;
      standard;
      imports;
      exposed;
      listed =
        Option.map (fun (header : Ast.header) -> header.exposing) program.header;
      module_doc =
        Option.bind program.header (fun (header : Ast.header) -> header.doc);
      docs =
        (* Each with where its declaration starts, to put them in source
           order. *)
        List.map
          (fun (decl : Ast.type_decl) ->
            (decl.location.span.start, decl.name.node, decl.doc))
          program.types
        @ List.concat_map
            (fun (group : Ast.effect_decl) ->
              (group.location.span.start, group.name.node, group.doc)
              :: List.map
                   (fun (op : Ast.operation) ->
                     (op.location.span.start, op.name.node, op.doc))
                   group.operations)
            program.effects
        @ List.concat_map
            (fun (decl : Ast.capability) ->
              [
                (decl.location.span.start, decl.name.node, decl.doc);
                ( decl.member.location.span.start,
                  decl.member.name.node,
                  decl.member.doc );
              ])
            program.capabilities
        @ List.map
            (fun (foreign : Ast.foreign_decl) ->
              (foreign.location.span.start, foreign.name.node, foreign.doc))
            program.foreign
        @ List.map
            (fun (decl : Ast.decl) ->
              ( decl.location.span.start,
                (Ast.decl_name decl).node,
                Ast.decl_doc decl ))
            program.declarations
        |> List.sort (fun (first, _, _) (second, _, _) -> compare first second)
        |> List.filter_map (fun (_, name, doc) ->
            Option.map (fun doc -> (name, doc)) doc);
      type_declarations;
      effect_declarations = program.effects;
      capabilities = program.capabilities;
      implementations;
      equalities;
      core;
      foreign = program.foreign;
      functions;
      values;
      types;
      constraints;
      effect_bounds;
      main_type;
    },
    interface,
    entry )

let check_files ~occurrences ~library (files : Loader.file list) finish =
  let library = Name_set.of_list (List.map fst library) in
  let sources =
    lazy
      (Occurrences.sources
         (List.map (fun (f : Loader.file) -> (f.name, f.program)) files))
  in
  let collect ~entry (file : Loader.file) =
    if occurrences ~entry file then
      Occurrences.create (Lazy.force sources) file.name file.program
    else Occurrences.disabled
  in
  let rec check interfaces checked = function
    | [] -> invalid_arg "Type_checker: a program has at least one file"
    | [ entry ] ->
        finish ~library ~interfaces
          ~occurrences:(collect ~entry:true entry)
          checked entry
    | file :: rest ->
        let file, interface, _ =
          check_file
            ~occurrences:(collect ~entry:false file)
            ~library ~interfaces file
        in
        check
          (match interface with
          | Some interface ->
              Names.add interface.module_name interface interfaces
          | None -> interfaces)
          (file :: checked) rest
  in
  (* No test-only interface, including its constraint implementations, may
     enter the environment used to check production code. The loader forbids
     imports in that direction, so this is still dependency order. *)
  let other, clients =
    List.partition (fun (file : Loader.file) -> file.origin <> Test) files
  in
  check Names.empty [] (other @ clients)

let check_program ?(runs = false) ?(occurrences = fun _ -> false) ~library files
    =
  Diagnostics.catch @@ fun () ->
  check_files ~occurrences:(fun ~entry:_ -> occurrences) ~library files
  @@ fun ~library ~interfaces ~occurrences checked entry ->
  let entry, interface, as_entry =
    check_file ~runs ~occurrences ~library ~interfaces entry
  in
  let action, printed, tests = as_entry () in
  {
    modules = List.rev (entry :: checked);
    tests;
    action;
    printed;
    interfaces =
      (match interface with
      | Some interface -> Names.add interface.module_name interface interfaces
      | None -> interfaces);
  }

type scope = {
  syntax : Ast.program;
  imported : (import * checked) list;
  bindings : (string * value_type) list;
  constructor_arguments : (Location.t * ty list) list;
  uses : occurrence list;
}

(* A broken expression doesn't invalidate the modules imported by this file,
   or earlier, finished groups. Never read a scheme inside [check_group]: a
   recursive function there can still lack constraints or requirements. *)
let scope ?incomplete ~library files =
  Diagnostics.catch @@ fun () ->
  check_files ~occurrences:(fun ~entry _ -> entry) ~library files
  @@ fun ~library ~interfaces ~occurrences checked file ->
  let exception Incomplete of env in
  let latest = ref None in
  let progress env next =
    latest := Some env;
    match incomplete with
    | Some name when List.exists (fun d -> (Ast.decl_name d).node = name) next
      ->
        raise_notrace (Incomplete env)
    | _ -> ()
  in
  let env, uses =
    match check_file ~occurrences ~progress ~library ~interfaces file with
    | entry, _, _ -> (Option.get !latest, entry.occurrences)
    | exception Incomplete env -> (env, [])
    | exception (Diagnostics.Error _ as error) -> (
        match !latest with Some env -> (env, []) | None -> raise error)
  in
  let imported =
    List.map
      (fun (i : import) ->
        (i, List.find (fun (c : checked) -> c.name = Some i.module_name) checked))
      (imported_by env file.program.imports)
  in
  let binding (name, (entry : entry)) =
    match entry.binding with
    | Unresolved -> None
    | Value scheme ->
        let ty, effect_bounds, show = describe_scheme env name scheme in
        let constraints =
          List.map (fun (v, n) -> (show v, n)) (Types.needs ty)
        in
        let params =
          Occurrences.declared_parameters occurrences
            ~from:(imported_from entry) name
        in
        Some
          (name, { typ = export_as show ty; params; constraints; effect_bounds })
  in
  let arguments (name, (c : constructor)) =
    Option.map
      (fun at -> (at, exported_arguments c))
      (Occurrences.constructor_at occurrences ~from:c.from_module name)
  in
  {
    syntax = file.program;
    imported;
    bindings = List.filter_map binding (Names.bindings env.names);
    constructor_arguments =
      List.filter_map arguments (Names.bindings env.constructors);
    uses;
  }

type example_check =
  | Is_true of string
  | Are_equal of {
      left : string;
      right : string;
      equal : string;
      compared : ty;
    }

type example = { written_at : Location.t; check : example_check }

type examples = {
  of_module : string;
  file : checked;
  each : example list;
  printed : printed_type list;
}

(* An example is checked as the one declaration of a client. For a program
   it imports just the module being documented. For --library the client is
   the one that imports the whole library, so an example can use two of its
   modules together, both under their full names. *)
let check_examples ?(occurrences = false) ~library (program : program)
    ~module_name (examples : Ast.expr list) =
  let sources =
    lazy
      (Occurrences.sources
         (List.filter_map
            (fun (file : checked) ->
              Option.map (fun syntax -> (file.name, syntax)) file.syntax)
            program.modules))
  in
  let client =
    if List.mem_assoc module_name library then List.map fst library
    else [ module_name ]
  in
  let name = "this example" in
  let in_words text =
    let quoted = "`" ^ name ^ "`" in
    let length = String.length quoted in
    let buffer = Buffer.create (String.length text) in
    let rec from index =
      if index > String.length text - length then
        Buffer.add_string buffer
          (String.sub text index (String.length text - index))
      else if String.sub text index length = quoted then begin
        Buffer.add_string buffer name;
        from (index + length)
      end
      else begin
        Buffer.add_char buffer text.[index];
        from (index + 1)
      end
    in
    from 0;
    Buffer.contents buffer
  in
  let variables = Types.supply () in
  let check (example : Ast.expr) =
    let nowhere = { example.location with span = { start = 0; stop = 0 } } in
    let by_default =
      Loader.default_imports ~library example.location.filename
    in
    let plain module_name =
      if List.mem_assoc module_name Loader.defaults then None
      else
        Some
          {
            Ast.module_name = Ast.mk nowhere module_name;
            alias = None;
            exposing = [];
            by_default = true;
            location = nowhere;
          }
    in
    let imports = by_default @ List.filter_map plain client in
    let syntax =
      {
        Ast.header = None;
        imports;
        types = [];
        effects = [];
        capabilities = [];
        implementations = [];
        foreign = [];
        declarations =
          [
            Ast.mk example.location
              (Ast.Value
                 {
                   doc = None;
                   name = Ast.mk example.location name;
                   annotation = None;
                   body = example;
                 });
          ];
        eof = example.location;
      }
    in
    let occurrences =
      if occurrences then Occurrences.create (Lazy.force sources) None syntax
      else Occurrences.disabled
    in
    let env, _, evidence, _, _ =
      check_declarations ~variables ~example_of:module_name ~occurrences
        ~standard:(Name_set.of_list (List.map fst library))
        ~interfaces:program.interfaces syntax
    in
    (match Names.find_opt name env.names with
    | Some { binding = Value scheme; _ } -> (
        let ty = Effects.typ scheme in
        match resolve ty with
        | Named ("Bool", []) -> ()
        | _ ->
            Diagnostics.fail example.location
              ~hint:
                "write what the expression gives after `==`, as in \
                 `List.length([1, 2]) == 2`; a block of code that is not a \
                 list of examples names what it holds, as in ```` ```midnite \
                 ````"
              (Printf.sprintf
                 "an example in a doc comment is `True`, but this is %s"
                 ((describing [ ty ]) ty)))
    | Some _ | None ->
        invalid_arg "Type_checker: an example that was not given a type");
    (example, imports, env, evidence)
  in
  (* The function that the file of the examples has for an expression. It is
     never checked: its body has been, as an example or as a part of one. *)
  let function_ (env : env) params result name (body : Ast.expr) =
    let name = Ast.mk body.location name in
    let typ = Types.Function (List.map snd params, pure, result) in
    Core.define ~scope:Top_level env.core name Function typ;
    let decl =
      Ast.mk body.location
        (Ast.Function
           {
             doc = None;
             name;
             params = List.map fst params;
             uses = [];
             return_type = None;
             constraints = [];
             body;
           })
    in
    (decl, export typ)
  in
  let file checked =
    let each =
      List.mapi
        (fun index ((example : Ast.expr), _, (env : env), _) ->
          let numbered word = Printf.sprintf "%s$%d" word (index + 1) in
          let written_at = example.location in
          match example.node with
          | Binary (Eq, first, second) ->
              (* Test the same two values the runner can display, with the
                 operation chosen when checking the whole expression. *)
              let left = numbered "left"
              and right = numbered "right"
              and equal = numbered "equal" in
              let ty, use = List.assq example !(env.example_equalities) in
              let parameter text =
                let name = Ast.mk written_at text in
                let read = Ast.mk written_at (Ast.Var name) in
                Core.define ~scope:Lexical env.core name Value ty;
                Core.refer env.core read (Local name) ty Evidence.none;
                (({ Ast.name; annotation = None; named = false }, ty), read)
              in
              let a, x = parameter "a" and b, y = parameter "b" in
              let compare = Ast.mk written_at (Ast.Binary (Eq, x, y)) in
              Core.operate env.core compare (Compare use);
              Core.record env.core compare Types.bool;
              ( {
                  written_at;
                  check = Are_equal { left; right; equal; compared = export ty };
                },
                [
                  function_ env [] ty left first;
                  function_ env [] ty right second;
                  function_ env [ a; b ] Types.bool equal compare;
                ] )
          | _ ->
              let name = numbered "example" in
              ( { written_at; check = Is_true name },
                [ function_ env [] Types.bool name example ] ))
        checked
    in
    let functions = List.concat_map snd each in
    let envs = List.map (fun (_, _, env, _) -> env) checked in
    let pure_locals =
      List.concat_map (fun (env : env) -> Effects.pure_locals env.effects) envs
    in
    let pure = List.map (fun (decl, _) -> Ast.decl_name decl) functions in
    let known_as, constants =
      match envs with
      | [] -> (Fun.id, [])
      | env :: _ ->
          (known_as env.modules ~own:Name_set.empty, imported_constants env)
    in
    let core =
      Core.finish ~owner:None ~known_as ~pure:(pure @ pure_locals)
        (List.map
           (fun (_, _, (env : env), evidence) ->
             (env.core, evidence, fst (Effects.observed env.effects)))
           checked)
    in
    ignore
      (Arithmetic.check core ~imports:constants ~values:[]
         ~functions:(List.map fst functions));
    let imports, printed =
      (* Every example of a module has the same imports. *)
      match checked with
      | [] -> ([], [])
      | (_, imports, env, _) :: _ ->
          ( imported_by env imports,
            printed_types ~interfaces:program.interfaces env [] )
    in
    {
      of_module = module_name;
      file =
        {
          syntax = None;
          occurrences =
            List.concat_map (export_occurrences ~value:(fun _ -> None)) envs;
          number_types = [];
          name = None;
          standard = false;
          imports;
          exposed = None;
          listed = None;
          module_doc = None;
          docs = [];
          type_declarations = [];
          effect_declarations = [];
          capabilities = [];
          implementations = [];
          equalities = [];
          core;
          foreign = [];
          functions = List.map fst functions;
          values = [];
          types =
            List.map
              (fun (decl, typ) -> ((Ast.decl_name decl).node, typ))
              functions;
          constraints = [];
          effect_bounds = [];
          main_type = None;
        };
      each = List.map fst each;
      printed;
    }
  in
  Result.map_error
    (Diagnostics.map_messages in_words)
    (Diagnostics.catch (fun () -> file (List.map check examples)))

(* A name applied to what it takes, the way a call is written. *)
let applied name arguments =
  match arguments with
  | [] -> name
  | _ -> Printf.sprintf "%s(%s)" name (String.concat ", " arguments)

(* A type declaration, whole or without what follows its name. One with a
   single constructor is a line. One with more has a line for each below its
   own, with the [|] that starts it, which is how a file is laid out. *)
let type_signature ~constructors (declaration : type_declaration) =
  let name =
    match declaration.parameters with
    | [] -> declaration.name
    | parameters ->
        Printf.sprintf "%s<%s>" declaration.name (String.concat ", " parameters)
  in
  let written ({ name; fields; arguments } : constructor_declaration) =
    let types = List.map string_of_ty arguments in
    applied name
      (match fields with
      | [] -> types
      | _ ->
          List.map2
            (fun field ty -> Printf.sprintf "%s : %s" field ty)
            fields types)
  in
  let signature =
    match declaration.constructors with
    | _ when not constructors -> Printf.sprintf "type %s" name
    | [ only ] -> Printf.sprintf "type %s = %s" name (written only)
    | several ->
        String.concat "\n"
          (Printf.sprintf "type %s =" name
          :: List.map (fun each -> "  | " ^ written each) several)
  in
  match declaration.invariant_parameters with
  | [] -> signature
  | parameters -> signature ^ "\n# invariant: " ^ String.concat ", " parameters

let where constraints bounds =
  let need (variable, need) =
    Printf.sprintf "%s : %s" variable (constraint_name need)
  in
  let fits (variable, groups) =
    Printf.sprintf "%s fits (%s)" variable (String.concat ", " groups)
  in
  match List.map need constraints @ List.map fits bounds with
  | [] -> ""
  | clauses -> " where " ^ String.concat ", " clauses

let written_type ~constructors (declaration : type_declaration) =
  let signature = type_signature ~constructors declaration in
  match declaration.equality with
  | Some (Derived needs) -> signature ^ "\n# derives Eq" ^ where needs []
  | Some (Implemented _) | None -> signature

let parameter_signature (param : Ast.param) ty =
  Printf.sprintf "%s%s : %s"
    (if param.named then "~" else "")
    param.name.node (string_of_ty ty)

let write_value name params (ty : ty) =
  match (params, ty) with
  | Some params, Function (param_types, groups, result) ->
      Printf.sprintf "fun %s(%s)%s : %s" name
        (String.concat ", " (List.map2 parameter_signature params param_types))
        (Types.uses groups) (string_of_ty result)
  | _, ty -> Printf.sprintf "%s : %s" name (string_of_ty ty)

let value_signature name (value : value_type) =
  write_value name value.params value.typ
  ^ where value.constraints value.effect_bounds

type written = {
  name : string;
  starts : int; (* where its declaration starts in the file *)
  standalone : bool; (* a declaration of its own in [check] *)
  line : string;
}

(* All but the type declarations. Write an operation from its checked type
   in both places, so that the same names appear in its group and in its
   own entry in the reference. Only the latter needs the outer [uses]. *)
let written_declarations (checked : checked) =
  let types = Hashtbl.of_seq (List.to_seq checked.types) in
  let constraints = Hashtbl.of_seq (List.to_seq checked.constraints) in
  let bounds = Hashtbl.of_seq (List.to_seq checked.effect_bounds) in
  let line ?(in_group = false) name params =
    let for_name table =
      Option.value ~default:[] (Hashtbl.find_opt table name)
    in
    match Hashtbl.find types name with
    | Function (args, _, result) when in_group ->
        write_value name params (Function (args, [], result))
    | ty ->
        write_value name params ty
        ^ where (for_name constraints) (for_name bounds)
  in
  let write ~standalone (location : Location.t) name params =
    { name; starts = location.span.start; standalone; line = line name params }
  in
  let declaration (decl : Ast.decl) =
    let params =
      match decl.node with
      | Function { params; _ } -> Some params
      | Value _ -> None
    in
    write ~standalone:true decl.location (Ast.decl_name decl).node params
  in
  let foreign (fn : Ast.foreign_decl) =
    write ~standalone:false fn.location fn.name.node (Some fn.params)
  in
  let effect_group (group : Ast.effect_decl) =
    let name = group.name.node in
    let signatures, operations =
      List.split
        (List.map
           (fun (op : Ast.operation) ->
             let params = Some op.params in
             ( "  " ^ line ~in_group:true op.name.node params,
               write ~standalone:false op.location op.name.node params ))
           group.operations)
    in
    let line =
      match signatures with
      | [] -> "foreign effect " ^ name
      | _ ->
          String.concat "\n"
            ((("effect " ^ name ^ " =") :: signatures) @ [ "end" ])
    in
    { name; starts = group.location.span.start; standalone = true; line }
    :: operations
  in
  let capability (decl : Ast.capability) =
    let name = decl.name.node and member = decl.member in
    let params = Some member.params in
    let line =
      Printf.sprintf "constraint %s<%s> =\n  %s\nend" name decl.parameter.node
        (line ~in_group:true member.name.node params)
    in
    [
      { name; starts = decl.location.span.start; standalone = true; line };
      write ~standalone:false member.location member.name.node params;
    ]
  in
  List.map declaration (checked.functions @ checked.values)
  @ List.map foreign checked.foreign
  @ List.concat_map effect_group checked.effect_declarations
  @ List.concat_map capability checked.capabilities

let written_implementation (impl : Ast.implementation) =
  let where =
    match impl.constraints with
    | [] -> ""
    | constraints ->
        let clause = function
          | Ast.TypeConstraint { variable; constraint_name } ->
              variable.node ^ " : "
              ^ (Ast.constraint_source constraint_name).node
          | Fits _ -> assert false
        in
        " where " ^ String.concat ", " (List.map clause constraints)
  in
  Printf.sprintf "implement %s for %s%s"
    (Ast.constraint_source impl.capability).node
    (Ast.type_expr_source impl.target)
    where

let signatures (checked : checked) =
  (* Each line with where its declaration starts, to put them in source
     order: types are kept apart from functions and values until here. *)
  let of_types =
    List.map
      (fun (declaration : type_declaration) ->
        ( declaration.declared_at.span.start,
          written_type ~constructors:true declaration ))
      checked.type_declarations
  in
  let of_declarations =
    List.filter_map
      (fun written ->
        if written.standalone then Some (written.starts, written.line) else None)
      (written_declarations checked)
  in
  let implementations =
    List.map
      (fun { declaration = impl; _ } ->
        ( impl.location.span.start,
          written_implementation impl
          ^
          match impl.provider with
          | None -> ""
          | Some provider -> " = " ^ provider.node ))
      checked.implementations
  in
  List.map snd
    (List.sort
       (fun (first, _) (second, _) -> compare first second)
       (of_types @ of_declarations @ implementations))

type documented = { name : string; declaration : string; doc : Ast.doc option }

let documented (checked : checked) name declaration =
  { name; declaration; doc = List.assoc_opt name checked.docs }

let declarations (checked : checked) =
  List.map
    (fun (written : written) -> documented checked written.name written.line)
    (written_declarations checked)
  @ List.map
      (fun (decl : type_declaration) ->
        let signature = written_type ~constructors:true decl in
        let local =
          match decl.equality with
          | Some (Implemented impl) ->
              signature ^ "\n" ^ written_implementation impl
          | _ -> signature
        in
        documented checked decl.name local)
      checked.type_declarations

let reference (checked : checked) =
  Option.map
    (fun listed ->
      let declarations = Hashtbl.create 16 in
      List.iter
        (fun (written : written) ->
          Hashtbl.replace declarations written.name written.line)
        (written_declarations checked);
      let document name declaration =
        let implementations =
          List.filter_map
            (fun impl ->
              if impl.public_on = Some name then
                Some (written_implementation impl.declaration)
              else None)
            checked.implementations
        in
        documented checked name
          (String.concat "\n" (declaration :: implementations))
      in
      let entry name = document name (Hashtbl.find declarations name) in
      List.concat_map
        (fun (item : Ast.exposed) ->
          let name = (Ast.exposed_name item).node in
          match item with
          | ExposedValue _ -> [ entry name ]
          | ExposedUpper _
            when List.exists
                   (fun (decl : Ast.capability) -> decl.name.node = name)
                   checked.capabilities ->
              let decl =
                List.find
                  (fun (decl : Ast.capability) -> decl.name.node = name)
                  checked.capabilities
              in
              [ entry name; entry decl.member.name.node ]
          | ExposedUpper { members; _ } -> (
              match
                List.find_opt
                  (fun (group : Ast.effect_decl) -> group.name.node = name)
                  checked.effect_declarations
              with
              | Some group ->
                  entry name
                  :: List.map
                       (fun (op : Ast.operation) -> entry op.name.node)
                       group.operations
              | None ->
                  let declaration =
                    List.find
                      (fun (decl : type_declaration) -> decl.name = name)
                      checked.type_declarations
                  in
                  [
                    document name
                      (written_type ~constructors:members declaration);
                  ]))
        listed)
    checked.listed
