(** Parser for the language.

    Declarations, types, patterns, [if], [let], [fn] and [match] are parsed by
    plain recursive descent. Expressions are parsed with a Pratt parser: every
    operator has a binding power, and one loop decides how far each operand
    extends.

    Operator precedence, loosest first:

    + [or]
    + [xor]
    + [and]
    + [not] (prefix)
    + [==] [/=] [<] [<=] [>] [>=] (cannot be chained)
    + [+] [-] [+.] [-.]
    + [*] [div] [mod] [*.] [/.]
    + [-] [-.] (prefix)
    + [^] [^.] (right-associative)
    + function call

    All other binary operators are left-associative. [if], [let] and [fn] extend
    as far to the right as they can. A [match] is a list of branches, each
    starting with [|], and [end] closes it: what follows [end] can be an
    operator or the arguments of a call, as after a parenthesis.

    In a type, parentheses hold the parameters of a function type and are always
    followed by [->], which groups to the right, or they hold the arguments of
    the named type in front of them, as in [Option(Int)]. A lowercase name in a
    type is a type variable.

    A type declaration can only stand at the top level of a file. Its
    constructors are separated by [|], and the first one follows the [=].

    A pattern is a constructor with a pattern for each argument, a name, [_] or
    an [Int] literal, which may have a [-] in front. A [_] on its own is never a
    name: it stands for a parameter or a part of a pattern that is not used, and
    it is rejected as an expression and as the name of a declaration.

    Type annotations are optional everywhere they can be written: on the
    parameters of a [fun] or an [fn], after the parameters of a [fun], and on a
    value.

    A value whose whole definition is an [fn] is rejected here: a function with
    a name is declared with [fun].

    A prefix [-] written in front of a [Float] literal negates a [Float], so
    [-1.5] means the same as [-.1.5].

    The parser pulls tokens from the lexer on demand, with a single token of
    lookahead, and stops at the first error. It reads further ahead, on a copy
    of the lexer, in two places only: to tell a lowercase name that starts the
    next declaration from one that follows a constructor the way an argument
    does in other languages, and to word an error about [case … of] or [switch].
*)

open Common

val parse_program :
  filename:string -> string -> (Ast.program, Diagnostics.t) result
(** [parse_program ~filename source] parses a whole source file: a list of
    declarations followed by the end of the input. *)

val parse_expression :
  filename:string -> string -> (Ast.expr, Diagnostics.t) result
(** [parse_expression ~filename source] parses [source] as one complete
    expression followed by the end of the input. *)
