(** Parser for the language.

    Declarations, types, [if], [let] and [fn] are parsed by plain recursive
    descent. Expressions are parsed with a Pratt parser: every operator has a
    binding power, and one loop decides how far each operand extends.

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
    as far to the right as they can.

    In a type, parentheses hold the parameters of a function type and are always
    followed by [->], which groups to the right. A lowercase name in a type is a
    type variable.

    Type annotations are optional everywhere they can be written: on the
    parameters of a [fun] or an [fn], after the parameters of a [fun], and on a
    value.

    A value whose whole definition is an [fn] is rejected here: a function with
    a name is declared with [fun].

    A prefix [-] written in front of a [Float] literal negates a [Float], so
    [-1.5] means the same as [-.1.5].

    The parser pulls tokens from the lexer on demand, with a single token of
    lookahead, and stops at the first error. *)

open Common

val parse_program :
  filename:string -> string -> (Ast.program, Diagnostics.t) result
(** [parse_program ~filename source] parses a whole source file: a list of
    declarations followed by the end of the input. *)

val parse_expression :
  filename:string -> string -> (Ast.expr, Diagnostics.t) result
(** [parse_expression ~filename source] parses [source] as one complete
    expression followed by the end of the input. *)
