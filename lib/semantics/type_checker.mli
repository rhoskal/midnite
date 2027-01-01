(** Type checker.

    Checks a parsed program, works out the type of everything in it and reports
    the first problem it finds. Type annotations are optional: what a program
    leaves out is inferred, with the unification in {!Types}.

    A program is one file or several:

    - The files are checked one at a time, each after the modules it imports. A
      module that has been checked offers the types of what its header exposes.
      No type is ever inferred across two files.
    - [import Shape] makes what [Shape] exposes available as [Shape.area],
      [Shape.Circle] and [Shape.Shape]. A name that the import lists after
      [exposing] is in scope on its own as well, and counts as a top-level name
      of the file: nothing in the file can define it again.
    - A module is written under one name in a file. That is the name the import
      gives it with [as], and otherwise its own, with every dot: after
      [import Geometry.Shape as Shape] the file writes [Shape.area], and neither
      [Geometry.Shape.area] there nor [Shape.area] without the [as].
    - A type that a header lists without [(..)] keeps its constructors to its
      own file. Another file can name the type, pass its values along and
      compare them with [==], and can match one only with a name or [_].
    - A header exposes a group with all its operations, [Read(..)]. An import
      may list the group alone, the group with its operations, or individual
      operations. A group has one identity across modules, as a type does. The
      same rules apply to a constraint and its one function. An implementation
      is declared in the file of its type or its constraint. Where both are
      public the implementation is available even through indirect imports,
      whether or not the implementing function is exposed.
    - Everything that a header exposes has to be usable without the rest of the
      file: no public signature, including an operation or the data of an
      exposed constructor, mentions a private type, constraint or effect group.
    - A module does not write its own name in front of its names, and a file
      does not use a module it has not imported.
    - Types, constructors, constraints and effect groups are shown the way the
      file being checked would write them: [Shape] if the file declares it or
      lists it in an import, and otherwise [Shape.Shape], with the name that the
      file calls the module. A name of a module that the file does not import
      has the module's own name in front. So what a message shows can be written
      in that file once the module is imported, and two types never look alike:
      {!Frontend.Loader} makes sure that no file calls a module what another
      module of the program is named.
    - The [main] of a module belongs to its file: no other module can use it.
    - An import that a file has by default, which {!Frontend.Loader} puts in
      front of the ones it writes, is an import like any other, except that a
      message about a name it brings says that every file has it. A file that
      imports such a module itself as well adds to what the default one lists.
    - A foreign function has the type and invocation requirements its signature
      states. Only a file of the standard library declares one or a
      [foreign effect], a requirement without operations. Nothing is in scope
      that no file declares: there are no built-in functions.

    How inference is arranged:

    - A [fun] is generic in whatever its definition leaves open, wherever it is
      declared: [fun identity(x) = x] works for every type. Its type comes from
      its own definition and never from its callers.
    - Nothing else is generic. A value has one type, and so does a parameter
      inside the function it belongs to.
    - A [fun] whose name ends in [?] returns a [Bool]. The name states the
      result the way a return type would, so a body of another type is an error,
      and so is a return type that says something else. The same holds for a
      foreign function or an operation. The [?] alone does not promise purity.
    - Each arrow has its own invocation requirements. Looking up an operation is
      pure; calling it needs its group. A written [uses] is an upper bound, and
      a written result without one promises purity. A callback can need less
      than its caller allows. A [where e fits (Time, rest)] bounds a set of
      requirements: what [Time] does not cover must fit [rest]. {!Effects}
      checks the body for every choice satisfying the bounds once the ordinary
      types have settled, and gives each generic use its own choice.
    - A [handle] answers each operation of every selected group exactly once.
      Its target keeps its type, including the requirements of any function it
      returns. The handled groups are removed only from what evaluating that
      target needs. Each answer is checked against the operation's declared
      result, with its parameters bound by position, in the enclosing
      invocation. An initial state is checked in the same enclosing invocation.
      The state name is in scope only in the answers. Each returns a [Pair] with
      the next state, and the whole expression pairs the target's result with
      the final state. The initial and subsequent states flow into one type,
      including the requirements of any functions they hold.
    - A type variable in a signature, such as the [a] in [fun f(x : a) : a], is
      a promise that the function works for every type. The body is checked
      against it and cannot treat it as any type in particular. A [fun]
      introduces type variables in its signature, not in its body. They stay in
      scope throughout the body.
    - Top-level declarations can refer to each other in any order. They are
      checked after the declarations they mention, and [fun]s that call each
      other are checked together and become generic together. A [fun] whose
      signature leaves nothing out has its type before anything is checked.
    - The definition of a top-level value must be pure and settle its whole
      type, including the requirements of any functions it holds. A local value
      can leave part of its type to the rest of the declaration it is in.
    - Integer literals require [Numeric], or [Exact] when they would round as a
      [Float]. Literals with a point require [Fractional]. For functions
      inferred together, keep a numeric variable generic only if it occurs in
      every signature. Remaining numeric unknowns default to [Int], or
      [Rational] for [Fractional], subject to every other constraint. Numeric
      patterns also require [Eq]. Check their coverage after resolution.
    - Negation, addition, subtraction and multiplication preserve one [Numeric]
      type, as does a power with an [Int] exponent. [/] takes two independently
      [Exact] operands and gives a [Rational]; [/.] takes two independently
      [Numeric] operands and gives a [Float]. Only [div] and [mod] require two
      [Int]s. On the right of [/], [div] or [mod], [NonZero] can wrap the
      corresponding divisor type. It isn't itself numeric.
    - After inference, require a nonzero divisor for [/] and integer division,
      and a nonnegative exponent if the base could be [Int] or rational zero.
      Check guards, assertions and numeric patterns by binding identity. A
      client can rely on known signs of exposed constants. Facts don't change a
      type, escape a function or excuse a missing pattern.
    - A comparison works on two values of one type: a [Comparable] type for [<]
      and its relatives, and an [Eq] type for [==] and [/=]. {!Equality} derives
      the prerequisites of structural equality from the fields of the
      constructors, including mutually recursive types.
    - Reduce a comparison or a constraint on a known type to the prerequisites
      of its implementation. These can ask for different operations on its
      arguments, or none at all. A [fun] can pass the remaining needs on to its
      callers. A written variable has only the constraints that its signature
      states.
    - Every needed operation must be determined at the use or supplied by an
      enclosing function. Unused type arguments needn't be determined just to
      choose an implementation. {!Evidence} resolves each use after inference.
      These implicit uses also count in ordering top-level initializers.

    Types and matching:

    - A [type] declaration introduces a type and its constructors. The types of
      a file can mention each other in any order, and a constructor belongs to
      one type. [Bool] is such a type, declared before the file starts.
    - [List] is another, with two constructors that have no names: the empty
      list, and an element in front of a list. A list literal, [::] and the
      patterns for lists are those constructors under their own syntax, so a
      list is checked, compared and covered the way a declared type is.
    - [String] is not: like [Int], [Rational] and [Float] it is a type that no
      declaration could describe. A [String] can be tested for being equal, and
      two of them have an order: that of the first characters in which they
      differ. A pattern for the start of one, ["http:" <> rest], matches a
      [String] and names a [String].
    - [Char] is one more of those. It has the order of the numbers of its
      characters, and a [Char] literal is a pattern, as an [Int] literal is.
    - [Bytes] is built in too. Two sequences of bytes can be tested for
      equality, but have no order. There is no literal or constructor for one.
    - A constructor is generic in the parameters of its type, like a [fun]: each
      use of [None] or of [Some] gets its own copy of the type.
    - A pattern says what type it matches, so it settles the type of the value
      it takes apart. The names in it are new names, each with one type, and the
      branches of a [match] must all have the type of the first.
    - A [match] has to cover every value, and each branch has to be reachable;
      {!Coverage} decides both.
    - An [assert] in a [let] checks its condition just like an [if]. It binds no
      name and doesn't change the type of the rest of the block.
    - A pattern before [=] in a [let] block has to match every value on its own,
      which {!Coverage} decides as well. Its names have one type each, like the
      name of any value. [Unit = expression] checks that the answer is the
      [Unit] of the standard library and binds no name.
    - Before [<-] the pattern is the standard [Some] or [Ok] and has to match
      every success. The rest of this [let] must give an [Option] or a [Result]
      respectively, with the same error type for a [Result]. Its success type is
      independent of the one in the binding.
    - A parameter with a [~] takes its argument by name. The body of a [fun]
      must use each such parameter. The name is a check on a call that names the
      function, a [fun], an operation or a [foreign fun] of this file or another
      module: every such argument is there, under its name, in the order of the
      declaration. It is no part of the type of the function, so one that is
      passed along or held in a value is called by position.
    - A pipe, [value |> f(a)], is checked as the call [f(value, a)]. The value
      is the first argument, so it is checked before the ones between the
      parentheses, and it takes the place of a parameter without a [~]: nothing
      is piped into a first parameter that has one, into a function without
      parameters or into a constructor that names its data. A message tells the
      value before the [|>] from the arguments between the parentheses.
    - A dot reads a field of a value whose type has one constructor that names
      its data, and the type says which field is meant. Where nothing has said
      the type at the dot, the read waits for the end of the declaration it is
      in, the way a comparison does. If nothing in the declaration says it, the
      name of the field does, when one type that the file declares or that an
      import lists with [(..)] has a field of that name; otherwise the read is
      an error. No function is generic in "a type with this field".
    - An update, [Point(..point, x = 1.0)], names the constructor, so it never
      waits: the value it copies has the type that the constructor builds, and
      so has the new one. It gives a new value to some of the fields and not to
      all of them.
    - Two values of a declared type can be tested for being equal unless the
      type carries a function, directly or through another type. Two lists can
      be when their elements can, and no list has an order.

    Rules that do not depend on inference:

    - Inside a [let] block, each declaration can use the ones above it, and a
      [fun] can call itself.
    - A name cannot be redefined while an earlier definition of it is still in
      scope (no shadowing). That includes the parameters of an [fn] and the
      names in a pattern. A parameter written [_] names nothing.
    - A function is a value: a [fun], an [fn], an operation or a foreign
      function can be passed, returned and bound, and anything of a function
      type can be called.
    - A top-level value cannot be defined in terms of itself, and a mention
      inside an [fn] counts.
    - A file without a header must define a value named [main]. A [main] cannot
      be a function, in whatever file it is. *)

open Common
open Frontend

(** A type, as it is written in source. *)
type ty =
  | Int
  | Rational
  | Float
  | String
  | Char
  | Bytes
  | Named of string * ty list
      (** A declared type with the types it is applied to: [Bool], [Shape],
          [Option<Int>]. A list is one of these: [List<Int>]. *)
  | Function of ty list * string list * ty
      (** The parameter types, invocation requirements and result type, as in
          [(Int, Float) uses e -> Bool]. An empty list means pure. *)
  | Variable of string
      (** A type variable of a generic function, such as the [a] in [(a) -> a].
          It has the name it was given in the signature, or else a letter. *)

val string_of_ty : ty -> string
(** [string_of_ty ty] is the type as written in source, e.g. ["Int"] or
    ["(a) -> Int"]. *)

(** A constraint: what a function asks of a type that it leaves open. *)
type need = Types.need =
  | Eq  (** Two values of the type can be tested for being equal. *)
  | Comparable  (** The values of the type have an order. *)
  | Numeric  (** [Int], [Rational] or [Float]. *)
  | Exact  (** [Int] or [Rational]. *)
  | Fractional  (** [Rational] or [Float]. *)
  | Custom of string  (** A constraint declared in Midnite. *)

type constructor_declaration = {
  name : string;
  fields : string list;
      (** The names of its data, in the order they are declared, and none for a
          constructor that does not name its data. *)
  arguments : ty list;
      (** The types of its data, in the order they are declared. A parameter of
          the type is a [Variable]. *)
}
(** A constructor of a [type] declaration. *)

type equality =
  | Derived of (string * need) list
      (** Inferred prerequisites, possibly none. *)
  | Implemented of Ast.implementation
      (** A written promise, with or without a function. *)

type type_declaration = {
  name : string;
  parameters : string list;  (** The type variables it takes. *)
  invariant_parameters : string list;
      (** For these arguments, callback requirements must fit both ways, even
          when the constructors are hidden. *)
  equality : equality option;  (** The type's equality rule, if any. *)
  constructors : constructor_declaration list;
      (** In the order they are declared. *)
  declared_at : Location.t;
}
(** A [type] declaration of the program. *)

type import = {
  module_name : string;
      (** The module that the file imports, by default or because it says so:
          its own name, with its dots if it has any. *)
  called : string;
      (** What the file calls the module, and writes in front of a name of it:
          the name that [as] gives it, and otherwise the module's own. *)
  values : string list;
      (** The values, functions and operations that the file writes without the
          module's name in front. These include the operations of each group its
          import lists with [(..)]. *)
  constructors : string list;
      (** The constructors of the module that the file writes that way: those of
          the types its import lists with [(..)]. *)
}
(** An import of a file. *)

type implementation = {
  declaration : Ast.implementation;
  binding : string;  (** Internal name for the specialized function. *)
  public_on : string option;
}
(** A checked implementation. A public one accompanies the type or constraint
    named by [public_on]; the implementing function can itself be private. *)

type value_type = {
  typ : ty;
  params : Ast.param list option;
      (** The declared parameters of a directly named function or operation. *)
  constraints : (string * need) list;
      (** Constraints on variables left open at this use. *)
  effect_bounds : (string * string list) list;
      (** Bounds on the effect variables of this use. *)
}
(** A binding or a use at the type inferred for it, in the names of this file.
*)

type occurrence = {
  name : string Ast.located;  (** Just the name, without the qualifier. *)
  definition : Location.t;
      (** The declaration token in the defining file, never the import. *)
  shorthand : Location.t option;
      (** In [~x] or a named field written as [Box(x)], the declaration of the
          label in addition to the binding of [x] itself. *)
  value : value_type option;
      (** The type at this use after inference, for a term or a binding. *)
}
(** A resolved name. The definition location identifies the same binding across
    uses, including when an import gives the module another name. *)

type checked = {
  occurrences : occurrence list;
      (** Resolved names when requested by {!check_program}, empty otherwise. *)
  number_types : (Ast.number Ast.located * value_type) list;
      (** Literal types in the same naming context as [occurrences], collected
          only with them. Literals have no binding or definition. *)
  syntax : Ast.program option;
      (** The input with its original declaration and import sites. Only the
          synthetic file made from doc examples has no syntax of its own. *)
  name : string option;
      (** The name of the module, or [None] for a file without a header. *)
  standard : bool;  (** Whether it is a file of the standard library. *)
  imports : import list;
      (** One for each module, the ones the file has by default first and then
          in the order the file writes them. *)
  exposed : string list option;
      (** The values and functions a header exposes, including the constructors
          and functions of the types, groups and constraints it lists with
          [(..)]. [None] for a file without a header, of which nothing is
          hidden. *)
  listed : Ast.exposed list option;
      (** What the header lists, types, constraints and groups included, as it
          writes it and in its order. [None] for a file without a header. *)
  module_doc : Ast.doc option;
      (** The doc comment of the module, which stands above its header. A file
          without a header has none. *)
  docs : (string * Ast.doc) list;
      (** The doc comment of every top-level declaration that has one, by the
          name it declares and in source order: types, effect groups,
          operations, constraints, foreign functions, functions and values,
          exposed or not. No type depends on a doc comment; it is here so that
          whoever has the program has the doc of every name in it, a name of the
          standard library included. *)
  type_declarations : type_declaration list;
      (** The types the file declares, in source order. The built-in [Bool] and
          [List] are not among them. *)
  effect_declarations : Ast.effect_decl list;
      (** The effect groups of this file. Each operation in a group is a
          function with a complete signature, but no implementation. *)
  capabilities : Ast.capability list;
      (** The constraints declared by this file. Each member is a function with
          a constraint on its one type variable. *)
  implementations : implementation list;
      (** The implementations declared by this file, in source order. *)
  equalities : Equality.t list;
      (** Field comparisons for each type with structural equality. *)
  core : Core.t;
      (** Resolved bindings, types, evidence, field positions and invocation
          contracts, independent of the editor's optional [occurrences]. *)
  foreign : Ast.foreign_decl list;
      (** The foreign functions the file declares, in source order. A backend
          supplies every one of them. *)
  functions : Ast.decl list;  (** Top-level functions, in source order. *)
  values : Ast.decl list;
      (** Top-level values, ordered so that each one comes after every value its
          definition needs, directly or through the functions it calls. *)
  types : (string * ty) list;
      (** The type of every function, operation, foreign function and value that
          the file declares, in source order. Only the type of a function can
          have variables in it. *)
  constraints : (string * (string * need) list) list;
      (** The functions and foreign functions that ask something of their type
          variables, in source order. Each comes with those variables, by the
          names they have in its type and in the order they first appear there,
          and with what is asked of each. *)
  effect_bounds : (string * (string * string list) list) list;
      (** The [fits] constraints of each function that has them, under the same
          names as the requirements in [types]. *)
  main_type : ty option;
      (** The type of [main], which is never a function type and has no
          variables. A file with a header can do without a [main]; a file
          without one cannot. *)
}
(** A file that passed type checking. The signatures use the names as written in
    this file. [core] uses the program-wide names. *)

val providers : checked -> (implementation * string Ast.located) list
(** The implementations supplied by named functions. All field-based
    implementations, requested or automatic, are in [checked.equalities]. *)

type printed_constructor = {
  carried : string;
      (** The name it has in its own module, which is what a value built by it
          carries when the program runs. *)
  written : string;
      (** The way the entry writes it. A constructor that the entry cannot
          write, because its module keeps it private or is not imported there,
          is written with its module in front, under the name that the entry
          calls the module if it imports it. *)
  fields : string list;
      (** The names of its data, and none for a constructor that does not name
          its data. *)
  arguments : ty list;  (** The types of its data. *)
}
(** A constructor of a declared type, as [midnite run] needs it to print a
    value. *)

type test_display =
  | By_name  (** The representation is private to another module. *)
  | As_a_whole
      (** Visible here, but a field difference needn't imply inequality. *)
  | By_parts  (** Test diagnostics may identify a differing part. *)

type printed_type = {
  written : string;  (** The type, as the entry writes it. *)
  test_display : test_display;  (** How to report a failing equality test. *)
  type_parameters : string list;  (** The type variables it takes. *)
  built_by : printed_constructor list;  (** Each of its constructors. *)
}
(** A declared type of a program, as [midnite run] needs it to print a value. *)

type interfaces
(** What each module of a program offers the files that import it. *)

type action = {
  main_at : Location.t;  (** Where the entry defines [main]. *)
  requires : (string * string) list;
      (** Each effect group the action needs, by its full name for the host and
          as the entry writes it for diagnostics. *)
}
(** What the host has to supply to run a command-line program. *)

type test = {
  suite : string;  (** The module that declares the test. *)
  runs : string;  (** The function to call, without arguments. *)
  written_at : Location.t;  (** Where the test returns its check. *)
  payload : ty;  (** The concrete type of the values in a [Test.Different]. *)
  evidence : Evidence.argument list;
      (** The runner's implicit arguments after numeric defaulting. *)
}
(** A checked test function. Like a documentation example it is pure; unlike an
    example it belongs to an ordinary module with its own imports. *)

val test_names : Ast.header -> string Ast.located list
(** The test names to check in a suite, in header order. Only values listed
    directly count, not types, effect groups, constraints or their members.
    Discovery uses the same names to narrow a search before checking. *)

val test_id : test -> string
(** The fully qualified Midnite name, for selection and diagnostics. *)

type program = {
  modules : checked list;
      (** The files of the program, each after the modules it imports. The entry
          is the last. *)
  tests : test list;
      (** The tests of a suite entry, in header order. Empty for other entries.
          Importing a module never registers its tests. *)
  action : action option;
      (** [Some] only for a [main] of the entry whose type is the standard
          [Cli.Program] of an action returning [Cli.Exit]. A pure action has an
          empty list of requirements, not [None]. *)
  printed : printed_type list;
      (** Every declared type of every file, under the name that the entry has
          for it. No two have the same name. *)
  interfaces : interfaces;
      (** What every module of the program offers, the entry included if it has
          a header. It is kept so that more can be checked against the program
          once it has passed: see {!check_examples}. *)
}
(** A program that passed type checking. *)

val check_program :
  ?runs:bool ->
  ?occurrences:(Loader.file -> bool) ->
  library:(string * string) list ->
  Loader.file list ->
  (program, Diagnostics.t) result
(** [check_program ~library files] type checks a program. [files] are its files,
    the ones of the standard library that it reaches included, each after the
    modules it imports and the entry last, which is what {!Frontend.Loader.load}
    returns for the same [library]. Of [library] only the names of its modules
    are read: a module that it has and a file does not import is reported as not
    imported, and one that it does not have yet as not existing.

    [occurrences] selects the files for which to build the editor's index of
    names, numeric literals and their types. By default no file builds it.

    [runs] says that the program is going to be run, and defaults to [false]. An
    entry with a header then has to define a [main] and list it. An entry
    without a header has to define one either way. For a [main] of type
    [Cli.Program], check the shape of the action. Whether its groups are
    available is for the host to decide.

    For a test suite entry, require at least one name from {!test_names}. Each
    must name a pure [fun] taking no arguments and returning the standard
    [Test.Check] of a concrete type after numeric defaulting at the call. This
    follows ordinary inference and does not change what any import exposes. *)

val builtin_type_names : string list
(** Types available without a declaration or import, even in the library. *)

val builtin_constraint_names : string list
(** Constraints with no source declaration. [Comparable] is also available
    everywhere but has a declaration in [Order]. *)

val builtin_constructor_names : string list
(** Built-in constructors that have names. List syntax is not a name. *)

type scope = {
  syntax : Ast.program;  (** The entry, after adding its default imports. *)
  imported : (import * checked) list;
      (** Each direct import and the checked module it came from. *)
  bindings : (string * value_type) list;
      (** The top-level signatures available in the entry, including imported
          values under their qualified names and any bare names. *)
  constructor_arguments : (Location.t * ty list) list;
      (** Visible constructors by declaration token, with argument types as
          written in the entry. *)
  uses : occurrence list;
      (** Resolved names inside the entry only when its declarations checked. *)
}

val scope :
  ?incomplete:string ->
  library:(string * string) list ->
  Loader.file list ->
  (scope, Diagnostics.t) result
(** Check the imports of the last file as for {!check_program}. If one of its
    declarations fails, retain only declared signatures and results from
    completed groups. If [incomplete] names a declaration with an unfinished
    body, stop before inferring its group. This is not a successful check of the
    entry. *)

type example_check =
  | Is_true of string  (** Call the named function and check its [Bool]. *)
  | Are_equal of {
      left : string;
      right : string;
      equal : string;
      compared : ty;
    }
      (** For a top-level [==], call [left] and [right] once, in order. Use
          [equal] to compare the results at their common type [compared]. *)

type example = {
  written_at : Location.t;  (** Where it is written, in its doc comment. *)
  check : example_check;  (** What to evaluate in the file of examples. *)
}
(** An example of a doc comment that passed type checking. *)

type examples = {
  of_module : string;  (** The module whose doc comments they are in. *)
  file : checked;
      (** The examples as a file of the program, for the backend to compile like
          any other: a script that nobody wrote, with the imports of an example
          and with the functions that each {!example} names. Such a name has a
          [$] in it, which no name of a program has. A module with no examples
          gives a file with nothing in it. *)
  each : example list;  (** The examples, in the order they were given. *)
  printed : printed_type list;
      (** Every declared type of the program, under the name that an example of
          this module has for it. *)
}
(** The examples of the doc comments of a module, once they passed type
    checking. *)

val check_examples :
  ?occurrences:bool ->
  library:(string * string) list ->
  program ->
  module_name:string ->
  Ast.expr list ->
  (examples, Diagnostics.t) result
(** [check_examples ~library program ~module_name examples] type checks the
    examples of the doc comments of a module of [program], each an expression,
    in order, and gives them back as a file that can be compiled. [library] is
    the one that the program was checked with. With [~occurrences:true] the file
    includes resolved names in the original doc comments, without types.

    An example is checked the way a file that uses the module would have it:
    with what every file has without an import, and with the module itself as a
    plain [import] of it gives it, under its whole name. It sees no other module
    of the program. For the examples of the standard library the client has a
    plain import of every standard module. Neither client sees private names.
    Each example has to be a [Bool]. The first one that is not, or that has a
    mistake of its own, is the error, at its place in the doc comment.

    A mistake in an example gets the message that it gets in such a file, but
    for two things that an example does not have. It has no import that its
    author could change, so a hint says how to write a name and nothing about an
    import. And it is no declaration, so a message that would name the
    declaration it is in says "this example". *)

val parameter_signature : Ast.param -> ty -> string
(** One parameter as written in {!value_signature}, including a leading [~]. *)

val value_signature : string -> value_type -> string
(** Write a name at the type of a particular use or binding. *)

val signatures : checked -> string list
(** [signatures checked] is every top-level declaration as it would be written
    with all of its annotations, without its definition and in source order:
    ["fun twice(f : (a) uses e -> a, x : a) uses e : a"] for a function,
    ["main : Int"] for a value, and a type declaration whole, with the names of
    the data of a constructor that has them:
    ["type Point = Point(x : Float, y : Float)\n# derives Eq"]. A type with more
    than one constructor takes one line per constructor. Comments show invariant
    parameters and the prerequisites of automatically derived equality. An
    effect group gives the signature of each operation on its own line. A
    constraint shows its one member, and an implementation names its provider if
    given. A function that has constraints ends with them:
    ["fun max(a : t, b : t) : t where t : Comparable"]. Bounds on effect
    variables come after any constraints on types, as in
    ["where a : Eq, e fits (Time)"]. A foreign function is not among them. *)

type documented = {
  name : string;  (** The declared name. *)
  declaration : string;
      (** Its declaration as {!signatures} writes one, or the signature of an
          operation with its [uses] as a caller sees it. *)
  doc : Ast.doc option;  (** Its doc comment, if it has one. *)
}
(** A named declaration with its checked signature. *)

val declarations : checked -> documented list
(** Named declarations as seen inside the file, including private names, foreign
    functions, operations and constraint members. Types include all
    constructors. For the public view, use {!reference} instead. *)

val reference : checked -> documented list option
(** [reference checked] is what the header of a module exposes, in the order of
    the header: what someone who uses the module can name. Every type in a
    declaration is written the way the module's own file writes it. A type that
    is exposed without its constructors is ["type UserId"], with nothing after
    its name. An effect group is followed by its operations in declaration
    order, each with its own doc comment. A constraint is followed by its
    function. Public implementations accompany a type or constraint, without
    revealing the implementing function. A foreign function is the [fun] that it
    is to whoever calls it, ["fun to_float(n : Int) : Option<Float>"]: where the
    code of a function comes from is not what a module exposes. [None] for a
    file without a header, which exposes nothing to another file. *)
