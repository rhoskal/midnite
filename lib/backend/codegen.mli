(** JavaScript code generation.

    Turns a type-checked program into the source of an ES module. Every
    top-level function becomes a JavaScript function, every top-level value a
    [const] and every constructor one or the other, and all of them are
    exported.

    Midnite is expression-based and JavaScript is not, so a function body is
    compiled as statements wherever possible: a [let] block becomes [const]
    declarations followed by a [return]. A [let] in the middle of a larger
    expression becomes an immediately-invoked arrow function.

    A function is a value in JavaScript too. An [fn] becomes an arrow function,
    and a [fun] that is passed along is referred to by name. A built-in function
    has no JavaScript function behind it: a call to one is compiled in place,
    and one that is used as a value becomes an arrow function around the same
    code.

    A value of a declared type is an object that holds the name of its
    constructor under [$] and the arguments of that constructor under [$0], [$1]
    and so on. A constructor that takes arguments is a function that builds the
    object, and one that takes none is the object, built once. [Bool] is the
    exception: [True] and [False] are JavaScript's [true] and [false], so that
    conditions and the logical operators need no conversion. None of this can be
    observed from Midnite.

    A [match] becomes a chain of [if] statements that test the [$] of the value
    and of its parts, branch by branch, and name the parts with [const]. The
    type checker has made sure that some branch matches, so the last one is not
    tested. Like a [let], a [match] in the middle of a larger expression becomes
    an immediately-invoked arrow function.

    [==] and [/=] are [===] and [!==] on numbers and booleans. On values of any
    other declared type they call a helper that compares what the values are
    built from; the type checker says which comparisons those are.

    Both [Int] and [Float] are JavaScript numbers for now, so an [Int] is only
    exact up to 2^53 - 1. Integer literals beyond that are rejected here.

    [div], [mod], [^] and the conversions from [Float] to [Int] have no
    JavaScript operator with the same meaning. They call the helpers in
    {!Runtime}, and a module starts with the ones it uses. *)

open Common
open Semantics

val generate : Type_checker.checked -> (string, Diagnostics.t) result
(** [generate program] is the source of an ES module for [program]. It runs
    anywhere JavaScript modules do. *)

val generate_runnable : Type_checker.checked -> (string, Diagnostics.t) result
(** [generate_runnable program] is [generate program] wrapped as a script for
    Node.js: it prints the value of [main] the way it is written in Midnite,
    such as [Some(Circle(1.0))], and reports a runtime failure as a one-line
    message with a non-zero exit code. A function inside the value is printed as
    [<function>]. The script shares a scope with the program, so it refers to
    Node.js only through names that start with [$]; a program is free to define
    [console] or [process]. *)
