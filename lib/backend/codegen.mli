(** JavaScript code generation.

    Turns a type-checked program into the source of ES modules, one for each
    file. Every top-level function and operation becomes a JavaScript function,
    every top-level value a [const] and every constructor one or the other. A
    file with no header exports all of them, and a module exports what its
    header exposes: its values, its functions, and the constructors, operations
    and functions of the types, groups and constraints it lists with [(..)].
    Public implementations have internal exports, even if the functions used to
    define them are private.

    A declaration keeps its Midnite name, with two exceptions. A name that
    JavaScript reserves gets a [$] after it inside its module, [class$], and is
    still exported as [class]. A name that ends in [?] cannot be a JavaScript
    name at all, so [empty?] is [empty$q], inside its module and as an export.

    A file imports each module it names as a namespace, [$Shape] for [Shape],
    from the file of that name. A module with dots in its name is
    [$Geometry$Shape], from ["Geometry/Shape.mjs"] in the directory of the
    output, and the path in an import goes back up to that directory from
    wherever the importing module is written. A name of another module is a
    member of its namespace, whether the source writes it with the module, under
    the name the file calls it, or the import lists it. The [$] keeps a module
    apart from a constructor of the same name, and the names of two modules
    apart from each other.

    Midnite is expression-based and JavaScript is not, so a function body is
    compiled as statements wherever possible: a [let] block becomes a sequence
    of steps followed by a [return]. An [assert] tests its condition once and
    throws an [Error] on failure. A [let] in the middle of a larger expression
    becomes an immediately-invoked arrow function.

    A function is a value in JavaScript too. An [fn] becomes an arrow function,
    and a [fun] that is passed along is referred to by name. A foreign function
    of the standard library has no JavaScript function behind it: a call to one
    is compiled in place, and one that is used as a value becomes an arrow
    function around the same code. {!implemented} lists the ones this backend
    has code for, which has to be all of them.

    Constraints add leading arguments, one per promised operation. A function
    passed as a value binds those arguments first. [Comparable] promises both
    comparison and equality. A numeric constraint supplies the representation
    for generic literals; a numeric pattern uses equality separately. Concrete
    literals are already resolved, including any rounding to binary64. An
    implementation can use other implementations, even in a module reached only
    through an imported signature. A constrained function has only an internal
    export, prefixed with [$generic$]. A JavaScript caller can use a Midnite
    wrapper that fixes the constrained types instead. Values alone do not
    identify an implementation.

    A call can pass the caller's handlers after its ordinary arguments. A known
    pure call needs no such argument, and a function that does not read it needs
    no parameter for it. Each [fun] and [fn] gets its own handlers at
    invocation, not the ones in place when it was made. A tail call that goes
    round a loop keeps them. An operation calls [$perform] with those handlers,
    the full name of its group, its place in that group and its arguments.
    Merely referring to the operation does no lookup.

    A general call can return an immediate value or a private request to wait.
    Where there is more to do after it, a generator saves the caller's place,
    including already evaluated operands. [$step] runs through immediate answers
    without a scheduler. In a tail position the request itself can be returned,
    without a suspended caller. {!Semantics.Core} gives the same invocation
    contract at a local [fun] and at every call that names it. A known pure
    helper needs no such continuation, even when its caller might wait. Neither
    a pure enclosing function nor a single pure use establishes this.

    A [handle] calls an arrow function for the target with a fresh frame. The
    frame has the enclosing handlers as its parent, and one array of answers for
    each group, in the group's declaration order. [$perform] calls the selected
    answer with that frame's parent. An answer can therefore forward an
    operation by calling it again. Neither the target nor an answer can jump to
    the next turn of an enclosing loop: the handler must stay in place until the
    target returns.

    A handler with state evaluates the initializer as an argument to an
    enclosing arrow function. Its parameter holds the current state. Every
    answer gets its own [const] copy so a function returned from it keeps a
    snapshot. After evaluating the answer, update the parameter and give only
    the first part of the pair to the operation's caller. After the target
    returns, pair its result with the final state. All groups in the same
    stateful frame take turns, including when an answer suspends.

    A module of the standard library becomes an ES module like any other, in a
    directory of its own, and it is part of the output only when a file of the
    program reaches into it: none of its values can stop a program, so leaving
    it out cannot be observed. A program that uses nothing but the foreign
    functions of the library is the ES modules of its own files.

    A value of a declared type is an object that holds the name of its
    constructor under [$] and the arguments of that constructor under [$0], [$1]
    and so on. A constructor that takes arguments is a function that builds the
    object, and one that takes none is the object, built once. [Bool] is the
    exception: [True] and [False] are JavaScript's [true] and [false], so that
    conditions and the logical operators need no conversion. None of this can be
    observed from Midnite.

    A [String] is a JavaScript string, and [<>] is [+]. JavaScript holds a
    string as UTF-16, which nothing in Midnite can observe: what counts the
    characters of a [String], or cuts it between two of them, is a helper that
    walks the characters and never JavaScript's [length] or [slice] on their
    own. A [Char] is a JavaScript number, the number of its character, so that
    two of them are compared and ordered the way two [Int]s are, and a [Char]
    pattern tests a number.

    A [Bytes] value keeps its [Uint8Array] private. The [Bytes] module alone
    constructs these values, so slices can share storage and other modules can
    read the length or compare contents without access to writable memory.

    A list is built the way a value of a declared type is, from two constructors
    that have no names in Midnite: [[]] is the object [{ $: "[]" }], built once,
    and [first :: rest] is [{ $: "::", $0: first, $1: rest }]. A list literal
    and [++] call helpers that build the cells in a loop. A list is not a
    JavaScript array: putting an element in front of one and matching on
    [first :: rest] would each copy the array.

    A [match] becomes a chain of [if] statements that test the [$] of the value
    and of its parts, branch by branch, and name the parts with [const]. A
    [String] pattern is tested with [===], and a list pattern tests and names
    the cells of the list. A pattern for the start of a [String] is tested with
    [startsWith], and its name is a [slice] from the number of UTF-16 units that
    the literal takes, which is counted here. The type checker has made sure
    that some branch matches, so the last one is not tested. Like a [let], a
    [match] in the middle of a larger expression becomes an immediately-invoked
    arrow function. A pattern before [=] in a [let] matches every value, so it
    tests nothing and only names the parts. [Unit = expression] names no part
    and becomes the expression on its own as a statement. A pattern before [<-]
    tests only the outer constructor: a failure is returned as it is, and a
    success gives the parts their names and goes on in the same block.

    [==] and [/=] are [===] and [!==] on integers, floats, characters, booleans
    and strings. All other equality tests call the selected implementation. A
    list loops with the equality of its elements. A structural provider compares
    the tag then the fields in order, delegating the last field to a loop even
    across different providers.

    [<], [<=], [>] and [>=] are JavaScript's own on two [Int]s, two [Float]s or
    two [Char]s. Two [String]s go through a helper that orders by characters,
    not JavaScript's UTF-16 units. Other comparisons use the supplied three-way
    comparison once, keeping the left operand first even at [>]. As for known
    [Float]s, the operators all give [False] when either operand is a [NaN].

    A pipe is the call it stands for: [value |> f(a)] compiles to what
    [f(value, a)] does, and it is a call wherever the rest of this says one.

    A function that calls itself as the last thing it does becomes a loop: the
    call gives the parameters their next values and goes round again, so it
    takes no stack however long it goes on. The last thing a function does is
    its body, the branches of an [if] or a [match] in such a place, what follows
    the [in] of a [let] there, and the right side of an [and] or an [or] there.
    A parameter that a function made in the loop reads is copied at the start of
    every turn, so that the function finds the value it was made with. The same
    holds for implicit arguments: a recursive call can use its function at
    another type and so need a different implementation.

    Other calls use the JavaScript stack between waits. On a wait the unfinished
    callers are saved and the scheduler resumes them in a loop, so resuming them
    needs no stack proportional to their number.

    An [Int] is a JavaScript [bigint], including in the arguments and results of
    exported functions. A [Rational] holds two [bigint]s in lowest terms;
    equality compares both and ordering compares the cross products. Arithmetic
    at [Rational] calls the standard library's reduced operations. An operator
    taking a validated divisor reads the sole field of [NonZero]. Dispatch on a
    generic representation must not duplicate an operand, even when a checked
    operation returns [None]. A [Float] is a JavaScript [number]. [/.] rounds
    the quotient once, without first rounding its operands, and [^] always keeps
    the exponent a [bigint]. [div] rounds down, unlike JavaScript's division,
    and [mod] gives the corresponding remainder. The primitives of [Bitwise] use
    the operators on [bigint]s without imposing a word size. Shifts check the
    count before moving the bits. Exact conversions check the integer round trip
    or decompose the stored binary64 value. Rounding policy is in the standard
    library. Each module starts with the helpers in {!Runtime} it uses. Nothing
    compares a value by identity, so two modules with a copy of a helper each
    agree on every value they exchange. *)

open Common
open Semantics

val implemented : string list
(** The foreign functions that this backend has code for, each by its module and
    its name: ["Float.pow"]. *)

val provided : (string * string list) list
(** The effect groups [midnite run] can answer, each under its full name with
    its operations in slot order. A [foreign effect] has no operations. *)

type compiled = {
  entry : string;  (** The ES module of the entry. *)
  entry_down : int;
      (** How many directories the ES module of the entry is written below the
          directory of the output, which is what its imports go back up by. It
          is 0 unless {!generate_program} was asked to put the entry in its own
          place. *)
  modules : (string * string) list;
      (** Every other module of the output: where its file goes from the
          directory of the output, and its source. A module of the program goes
          where the dots in its name put it, as in ["Shape.mjs"] and
          ["Geometry/Shape.mjs"]. A module of the standard library goes one
          directory down, as in ["midnite/Option.mjs"]. *)
}
(** A program as ES modules, for JavaScript with [BigInt] support. *)

val generate_program :
  ?entry_in_place:bool ->
  Type_checker.program ->
  (compiled, Diagnostics.t) result
(** [generate_program program] is an ES module for each file of [program], and
    for each module of the standard library that one of them reaches into.

    The ES module of the entry is written for the directory of the output, where
    it can have any name. With [~entry_in_place:true] it is written for where
    the name of the entry puts it instead, as any other module is: the entry
    [Geometry.Demo] for ["Geometry/Demo.mjs"]. [entry_in_place] defaults to
    [false]. *)

val generate_run :
  entry:string ->
  Type_checker.program ->
  (compiled * string, Diagnostics.t) result
(** [generate_run ~entry program] compiles [program] as {!generate_program} does
    and gives it a runner for Node.js, including any extra modules of the
    library that the runner needs. It imports the ES module of the entry from
    the file called [entry] in its own directory, and that module has to export
    [main], as {!Semantics.Type_checker.check_program} makes sure of when it is
    asked to. {!launcher} is what runs it.

    For an action identified by the type checker, the runner calls [Cli.run]
    once with an outermost handler for the required groups. A group that the
    host cannot supply is an error before execution. The answers live only in
    this runner, never in an ES module from {!generate_program}. File and
    environment operations use the channel from {!launcher}, or report denial in
    the operation's error type without one. For an action with requirements,
    drive the root job and its children on the host event loop and join them
    before reporting the exit.

    A [main] that is a [String] is printed as the text it is. Any other value is
    printed the way the entry would write it, such as [Some(Shape.Circle(1.0))]
    or [["a", "b"]]: a [String] inside it has its quotes and escapes, a [Char]
    has them wherever it is, a [Rational] or [Float] is written the way its
    [to_string] writes it, and a function is printed as [<function>]. A [Bytes]
    value shows its length and a short hexadecimal preview. A value of a type
    whose constructors the entry cannot name is printed all the same, with the
    module of each constructor in front of it.

    The runner is a module of its own. It shares no scope with the program, so a
    program is free to define [console] or [process]. *)

val stack_megabytes : int
(** How much stack {!launcher} gives a program, in megabytes. Node.js gives its
    main thread about one. *)

val application_failure : int
(** The launcher's status for a [Cli.Failure], internal to [midnite run]. Its
    message has already gone to standard error; the command exits with 1. *)

val launcher : string
(** The source of the Node.js script that runs what {!generate_run} makes, as
    [node launcher runner channel args...]. The channel is a descriptor for host
    requests, or [-1] without a host. Only the remaining arguments reach
    [Cli.arguments]. It runs the program on a thread that has {!stack_megabytes}
    of stack, and reports a failure as a one-line message with a non-zero exit
    code: an operation with no answer, a stack that is full all the same, or
    memory that has run out. *)

val server_launcher : string
(** Like {!launcher}, but latch termination during startup and ask the runner to
    drain its listeners. Only for commands requiring [Http.Server.Listen]. *)

type runnable = {
  launcher : string;  (** The source of the module Node.js starts. *)
  worker : string;  (** The source of the module it runs on a worker thread. *)
  files : (string * string) list;
      (** Relative paths and sources of all its imports. *)
}
(** A complete set of ES modules to run as
    [node launcher worker channel args...]. *)

type checks = {
  runner : string;
      (** The source of an ES module for Node.js, for the directory of the
          output. {!launcher} is what runs it. *)
  modules : (string * string) list;
      (** Every other module of the output: where its file goes from the
          directory of the output, and its source. *)
}
(** A runnable batch of tests or documentation examples. The runner writes one
    newline-terminated record per case, in order, with tab-separated fields: its
    number from zero, then [pass], [stopped] and a runtime error, or a failure
    as described below. A missing record is a runner error, not a pass. A
    [different] record includes two values and optionally the path to the
    differing parts shown. Values use the client's spelling, with opaque types
    shown by name only. *)

val sequence : checks list -> runnable
(** [sequence batches] runs independent batches from {!generate_tests} and
    {!generate_examples}. The launcher runs them in one Node.js process, freeing
    the worker's module cache between batches as needed. Each runner imports its
    own copies of its modules.

    Each report starts with [batch], a tab and the batch number from zero, then
    the case records with their own numbering from zero. An empty line ends each
    report. A failure loading a batch stops the sequence before that line or any
    subsequent batch. *)

val generate_tests :
  Type_checker.program ->
  Type_checker.test list ->
  (checks, Diagnostics.t) result
(** [generate_tests program tests] compiles the ordinary modules of [program]
    and a runner that calls the selected [tests] of its entry once each, in
    order. A failed check reports [fail] and a quoted message (shortened if
    necessary) or [different] and the actual and expected values. *)

val generate_examples :
  Type_checker.program ->
  Type_checker.examples list ->
  (checks, Diagnostics.t) result
(** [generate_examples program examples] is the ES modules that run [examples],
    which are examples of the doc comments of [program], as
    {!Semantics.Type_checker.check_examples} gives them for each module. Each
    module with examples gets a file beside the modules of the program, as in
    ["Geometry.Shape.examples.mjs"]. A script is not among them: no example sees
    one.

    A failed example reports [false] or, for a top-level [==], [different] and
    the left and right values. The runner evaluates the operands once, in order,
    and compares them with the same equality as the program. *)
