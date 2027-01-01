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
    compiled as statements wherever possible: a [let] block becomes [const]
    declarations followed by a [return]. A [let] in the middle of a larger
    expression becomes an immediately-invoked arrow function.

    A function is a value in JavaScript too. An [fn] becomes an arrow function,
    and a [fun] that is passed along is referred to by name. A foreign function
    of the standard library has no JavaScript function behind it: a call to one
    is compiled in place, and one that is used as a value becomes an arrow
    function around the same code. {!Foreign.implemented} lists the ones this
    backend has code for, which has to be all of them.

    Constraints add leading arguments, one per promised operation. A function
    passed as a value binds those arguments first. [Comparable] promises both
    comparison and equality. An implementation can use other implementations,
    even in a module reached only through an imported signature. A constrained
    function has only an internal export, prefixed with [$generic$]. A
    JavaScript caller can use a Midnite wrapper that fixes the constrained types
    instead. Values alone do not identify an implementation.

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

    [==] and [/=] are [===] and [!==] on numbers, booleans and strings. All
    other equality tests call the selected implementation. A list loops with the
    equality of its elements. A structural provider compares the tag then the
    fields in order, delegating the last field to a loop even across different
    providers.

    [<], [<=], [>] and [>=] are JavaScript's own on two [Int]s, two [Dec]s, two
    [Float]s or two [Char]s. Two [String]s go through a helper that orders by
    characters, not JavaScript's UTF-16 units. Other comparisons use the
    supplied three-way comparison once, keeping the left operand first even at
    [>]. As for known [Float]s, the operators all give [False] when either
    operand is a [NaN].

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
    exported functions. A [Dec] is a [bigint] scaled by 10⁻¹⁸, with a signed
    128-bit range checked after rounding each operation. A [Float] is a
    JavaScript [number]. Every arithmetic operation on [Int]s whose answer might
    not fit in 64 signed bits checks it before returning. [div] rounds down,
    unlike JavaScript's division, and [mod] gives the corresponding remainder.
    The functions of [Bitwise] use the operators on [bigint]s. Shifts check the
    count before moving the bits, and only a shift can discard bits to leave a
    signed 64-bit result. These checks and the conversions from [Float] to [Int]
    call the helpers in {!Runtime}, and each module starts with the ones it
    uses. Nothing compares a value by identity, so two modules with a copy of a
    helper each agree on every value they exchange. *)

open Semantics

type compiled = private {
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
  ?locations:bool ->
  ?roots:string list ->
  Checked.program ->
  compiled
(** [generate_program program] is an ES module for each file of [program], and
    for each module of the standard library that one of them reaches into.

    The ES module of the entry is written for the directory of the output, where
    it can have any name. With [~entry_in_place:true] it is written for where
    the name of the entry puts it instead, as any other module is: the entry
    [Geometry.Demo] for ["Geometry/Demo.mjs"]. [entry_in_place] defaults to
    [false].

    [roots] are additional standard modules used by a caller of the entry.
    [locations] includes source positions in arithmetic failures. By default
    there are no extra modules and no embedded source paths. *)

val generate_examples :
  Checked.program -> Checked.examples list -> (string * string) list
(** Compile the checked example clients and the modules they can use. No example
    sees a script. Each client gets its own module in the output directory, as
    in ["Geometry.Shape.examples.mjs"]. *)
