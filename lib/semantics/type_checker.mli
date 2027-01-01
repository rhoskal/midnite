(** Type checker.

    Checks a parsed program, works out the type of everything in it and reports
    the first problem it finds. Type annotations are optional: what a program
    leaves out is inferred, with the unification in {!Types}.

    A program is one file or several:

    - The files are checked one at a time, each after the modules it imports. A
      module that has been checked offers the types of what its header exposes
      and nothing else, so no type is ever inferred across two files.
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
    - Whole literals and arithmetic share a numeric choice with their context,
      defaulting to [Int], or [Dec] for division. A decimal point fixes [Dec]
      and an [f64] suffix fixes [Float]. A definition settles its own choices
      before generalization, leaving those shared with an outer parameter for
      that parameter's definition.
    - [String] is not: like [Int], [Dec] and [Float] it is a type that no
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

val check_program :
  ?runs:bool ->
  ?occurrences:(Loader.file -> bool) ->
  library:(string * string) list ->
  Loader.file list ->
  (Checked.program, Diagnostics.t) result
(** [check_program ~library files] type checks a program. [files] are its files,
    the ones of the standard library that it reaches included, each after the
    modules it imports and the entry last, which is what {!Frontend.Loader.load}
    returns for the same [library]. Of [library] only the names of its modules
    are read: a module that it has and a file does not import is reported as not
    imported, and one that it does not have yet as not existing.

    [occurrences] selects the files for which to build the editor's index of
    source names and their types. By default no file builds it.

    [runs] says that the program is going to be run, and defaults to [false]. An
    entry with a header then has to define a [main] and list it. An entry
    without a header has to define one either way. For a [main] of type
    [Cli.Program], check the shape of the action. Whether its groups are
    available is for the host to decide.

    For a test suite entry, require at least one name from
    {!Checked.test_names}. Each must name a pure [fun] taking no arguments and
    returning the standard [Test.Check] of a concrete type. This follows
    ordinary inference and does not change what any import exposes. *)

val builtin_type_names : string list
(** Types available without a declaration or import, even in the library. *)

val builtin_constructor_names : string list
(** Built-in constructors that have names. List syntax is not a name. *)

type scope = {
  syntax : Ast.program;  (** The entry, after adding its default imports. *)
  imported : (Checked.import * Checked.file) list;
      (** Each direct import and the checked module it came from. *)
  bindings : (string * Checked.value_type) list;
      (** The top-level signatures available in the entry, including imported
          values under their qualified names and any bare names. *)
  constructor_arguments : (Location.t * Checked.ty list) list;
      (** Visible constructors by declaration token, with argument types as
          written in the entry. *)
  uses : Checked.occurrence list;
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

type interfaces
(** What each module offers the files that import it. *)

type context = private {
  program : Checked.program;
  interfaces : interfaces;
  library : (string * string) list;
}
(** The program with the environment needed to check further clients. *)

val check_with_interfaces :
  ?runs:bool ->
  ?occurrences:(Loader.file -> bool) ->
  library:(string * string) list ->
  Loader.file list ->
  (context, Diagnostics.t) result
(** Like {!check_program}, retaining the interfaces, including the entry's if it
    has a header, for {!check_examples}. *)

val check_examples :
  ?occurrences:bool ->
  context ->
  module_name:string ->
  Ast.expr list ->
  (Checked.examples, Diagnostics.t) result
(** [check_examples context ~module_name examples] type checks the examples of a
    module of [context.program], each an expression, in order, and gives them
    back as a file that can be compiled. With [~occurrences:true] the file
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
