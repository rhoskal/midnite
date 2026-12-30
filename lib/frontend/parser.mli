(** Parser for the language.

    Declarations, types, patterns, [if], [let], [fn], [match] and [handle] are
    parsed by plain recursive descent. Expressions are parsed with a Pratt
    parser: every operator has a binding power, and one loop decides how far
    each operand extends.

    Operator precedence, loosest first:

    + [or]
    + [and]
    + [not] (prefix)
    + [==] [/=] [<] [<=] [>] [>=] (cannot be chained)
    + [|>] (what stands on its right is a call)
    + [::] [++] (right-associative)
    + [<>] (right-associative)
    + [+] [-] [+.] [-.]
    + [*] [div] [mod] [*.] [/.]
    + [-] [-.] (prefix)
    + [^] [^.] (right-associative)
    + function call

    All other binary operators are left-associative. [if], [let] and [fn] extend
    as far to the right as they can. A binding of a [let] that starts with a
    capitalised name has a pattern on its left, which takes its value apart; no
    expression goes on with such a name, so the binding before it has ended. A
    pattern before [=] names at least one part unless it is [Unit] on its own.
    Before [<-] it is [Some(…)] or [Ok(…)], and can name nothing. The [<] and
    [-] must touch and are read together only here: in an expression [n<-1]
    still means [n < -1]. A [match] or [handle] has a list of branches, each
    starting with [|], and [end] closes it: what follows [end] can be an
    operator or the arguments of a call, as after a parenthesis. A branch of a
    [handle] starts with the name of an operation and a parenthesized list of
    names or [_]. It binds the arguments by position, even the named ones.
    Between [with] and the first [|] there can be one state binding, as in
    [with count = 0]. It takes a name, not a pattern.

    A pipe, [value |> f(a)], is a node of its own, with the value, the callee
    and the arguments that are written. What stands on its right is a call, with
    its parentheses, and anything that can be called can be the callee. A bare
    name and an [fn] there are rejected, and so is an operator that binds more
    tightly than [|>] and took the call for its left operand, as the [+] of
    [x |> f() + 1] does. So is a [_] that is a whole argument of that call,
    which marks the place of the value in other languages.

    A [|] that follows an expression is reported as an operator that does not
    exist, unless something that is open reads it: a [match] or [handle], whose
    next branch it starts, or a list, which says what to write for
    [[first | rest]]. Between parentheses and among the arguments of a call
    nothing reads one, whatever is open around them. Two [>] or two [<] with
    nothing between them are reported as an operator that does not exist as
    well. The lexer leaves them apart, because a type written [List<List<Int>>]
    ends with two.

    A list literal is written in brackets, with commas between its elements and
    none after the last. Nothing that follows an expression starts with a
    bracket, so [list[0]] and [f [1, 2]] are reported as what they were meant to
    be.

    In a type, parentheses hold the parameters of a function type, followed by
    an optional [uses] and then [->], which groups to the right. Angle brackets
    hold the arguments of the named type in front of them, as in [Option<Int>],
    and its parameters where it is declared. Nothing that follows a type is a
    [<], so one after a type always opens such a list, and the [>] that closes
    it can be the first character of a [>=]: [x : List<Int>= []]. A lowercase
    name in a type is a type variable, except in [uses], where it is an effect
    variable.

    A type declaration can only stand at the top level of a file. Its
    constructors are separated by [|]. A type with more than one can have a [|]
    in front of the first as well, which changes nothing in what is parsed, and
    one in front of the only constructor of a type is an error.

    A pattern is a constructor with a pattern for each argument, a name, [_], an
    [Int] literal, which may have a [-] in front, a [String] literal, a [Char]
    literal, a list of patterns in brackets, or two patterns with [::] between
    them, for the first element of a list and the rest. [::] groups to the
    right, as it does in an expression, and parentheses group a pattern without
    leaving a node behind. A [String] literal with [<>] and a name or [_] after
    it, as in ["http:" <> rest], is a pattern for the start of a [String], and
    [<>] binds more tightly than [::]. Any other [<>] in a pattern is an error
    that says what to write, and so is that pattern at the start of a binding of
    a [let]. A range of two literals, as in ['a'..'z'], is not a pattern, and
    the error says to compare in the branch. A [_] on its own is never a name:
    it stands for a parameter or a part of a pattern that is not used, and it is
    rejected as an expression and as the name of a declaration.

    Type annotations on definitions are optional: on the parameters of a [fun]
    or an [fn], after the parameters of a [fun], and on a value.

    A value whose whole definition is an [fn] is rejected here: a function with
    a name is declared with [fun].

    A name that ends in [?] is the name of a function. It can stand where a
    [fun] or a [foreign fun] is declared, where a name is used, and in a list of
    exposed names. A value, a parameter, a name in a pattern and a type variable
    with such a name are rejected here.

    A file can start with a header, [module Shape exposing (…)], and then its
    imports, each of them [import Shape], with [as Name], [exposing (…)] or both
    after it. Nothing but a comment comes before the header, and no import
    follows a declaration. Whether the module that an import names exists, and
    whether it has what the list asks for, is not decided here.

    An [effect] declaration gives the signatures of a nonempty group of
    operations, each with types for the parameters and result and no body. A
    [uses] clause follows the parameters of a function declaration or a function
    type, not an operation. A [where] clause can list both type constraints
    ([a : Eq], [a : Codec.Encodable]) and bounds on effect variables
    ([e fits (Time, rest)]). A [constraint] declares the signature of one pure
    function. An [implement] names the constraint, the type, any constraints on
    its parameters and the function that supplies the implementation. Only
    [implement Eq] can omit the function, asking to compare fields. [effect],
    [uses], [fits], [constraint], [implement] and [for] are names elsewhere.

    A [foreign fun] is a function that the compiler supplies: a [fun] with no
    body, in which every parameter and the result have their types. It can have
    a [uses] like any [fun]. A [foreign effect] declares only the name of a
    group the runtime supplies. A [foreign type] has no Midnite constructors.
    [foreign] is a name except where a declaration starts and [fun], [type] or
    [effect] follows it. Whether a file may declare these is for {!Loader}.

    A capitalised name directly in front of a [.] is a module, and the name
    after the dot belongs to it: [Shape.area], [Shape.Circle] in an expression
    or a pattern, [Shape.Shape] in a type, [File.Read] in a [uses]. There is no
    whitespace around the dot, and the module can have dots of its own, as in
    [Geometry.Shape.area]. In an expression, a module can also qualify a
    parenthesised arithmetic formula: [Int.Wide.(x * y)]. The lexer makes a
    token of every [.] and [..]; the parser reads them where a module's name can
    stand and in the [(..)] after a type, constraint or group in a list of
    names, and reports them everywhere else.

    A [-] directly before a [Decimal] or [Float64] belongs to the literal, as in
    [-0.0f64], unless [^] or [^.] follows it: [-2.0f64 ^. x] negates the power,
    not the base. Prefix [-.] always negates an expression.

    The digits of 2^63 are only allowed as the whole operand of a prefix [-], or
    after [-] in a pattern. The two tokens together give the smallest [Int]. A
    power still binds more tightly than [-], so [-9223372036854775808 ^ 0] is an
    error.

    A doc comment is lines that start with [##], and it is not a token: the
    lexer hands its lines over beside the token that follows them. The header of
    a module, a [type], a [fun], a [foreign fun] and a top-level value each take
    the doc comment that stands directly above them, which is then on their
    node. The parser checks its text as far as {!Doc_comment} reads it: the
    first line and the last have text, no line outside a code block starts with
    a tag, and every code block is closed. A doc comment that nothing took is an
    error where the token after it is read. So is one above an [import], above a
    declaration of a [let] block, above a constructor or a part of its data, at
    the end of the file, after code on its own line, and with an empty line or a
    [#] comment between it and what it would document.

    The parser pulls tokens from the lexer on demand, with a single token of
    lookahead, and stops at the first error. It reads further ahead, on a copy
    of the lexer, to tell a foreign declaration from a value named [foreign],
    and otherwise only to tell a mistake from a program or to word an error: to
    tell a lowercase name that starts the next declaration from one that follows
    a constructor the way an argument does in other languages, to tell the [:]
    of [first : rest] from one that an annotation follows, to find a [_] among
    the arguments of the call on the right of a [|>], and to word an error about
    [case … of], [switch], [>>] or a list type written [[Int]]. *)

open Common

val parse_header :
  filename:string -> string -> (Ast.header option, Diagnostics.t) result
(** The same optional header as {!parse_program}, without parsing the imports or
    declarations. [None] means the file does not start with [module]. *)

val parse_prelude :
  filename:string ->
  string ->
  (Ast.header option * Ast.import list, Diagnostics.t) result
(** The header and all imports, without parsing any declarations. *)

val parse_program :
  filename:string -> string -> (Ast.program, Diagnostics.t) result
(** [parse_program ~filename source] parses a whole source file: a header if
    there is one, the imports, and a list of declarations followed by the end of
    the input. Its types, its foreign functions, and its functions and values
    are each in source order. *)

type written = {
  token : Token.token;
  comments : Lexer.comment list;
  docs : Lexer.doc_line list;
}
(** One token as consumed, with the plain comments and documentation before it,
    in source order. *)

val parse_written :
  filename:string ->
  string ->
  (Ast.program * written list, Diagnostics.t) result
(** Like {!parse_program}, retaining the source tokens for formatting, through
    [EOF]. A closing angle followed by an equals sign is two tokens even when
    written [>=]; a comparison is one. *)

val parse_expression :
  ?padding:Location.span list ->
  filename:string ->
  string ->
  (Ast.expr, Diagnostics.t) result
(** [parse_expression ~filename source] parses [source] as one complete
    expression followed by the end of the input. For an example, [padding]
    preserves the positions in the original file as in {!Lexer.create}. *)
