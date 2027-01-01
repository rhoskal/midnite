(** Abstract syntax tree (AST) definitions.

    The AST separates structural information (the shape of the program) from
    source location metadata. Every node is annotated with a precise
    [Location.t], enabling accurate error reporting and diagnostics. *)

open Common

type 'a located = { location : Location.t; node : 'a }
(** A value paired with its source location.

    This is used to annotate AST nodes with their origin in the source code. *)

(** The author's judgement about a declaration, independent of its version
    history. An omitted tag leaves that judgement unspecified. *)
type stability =
  | Stable
      (** The author considers the API settled and will make a best effort to
          maintain it. This is not a guarantee of compatibility. *)
  | Experimental  (** The API is still being tried and may change or go away. *)

type deprecation = {
  version : string;  (** First version that discourages this name. *)
  message : string;  (** What to use instead, or why there is no replacement. *)
}

type doc_code =
  | Examples  (** An unlabelled block of executable examples. *)
  | Display of string  (** A display-only block, with its label as written. *)

(** A stretch of Markdown. Lines retain the location of their text, without [##]
    and one space or any trailing blanks. An empty line has the location of its
    [##]. *)
type doc_part =
  | Prose of string located list  (** One or more lines outside a code block. *)
  | Code of {
      fence : string located;  (** Opening line, including any indentation. *)
      indentation : int;  (** Spaces before the opening mark. *)
      kind : doc_code;
      lines : string located list;
      closing : string located;  (** Can be longer than the opening fence. *)
    }

type doc = {
  parts : doc_part list;  (** The body, without the tags at its end. *)
  stability : stability located option;
  since : string located option;  (** First version with this name. *)
  deprecated : deprecation located option;  (** Independent of stability. *)
  location : Location.t;  (** From the first [#] through the last line. *)
}
(** A doc comment stands directly above what it documents. Its tags describe
    that API; they are not part of the prose or its summary. *)

type unary_op =
  | Negate  (** [-x] on any numeric type *)
  | Not  (** [not x] on a [Bool] *)

type binary_op =
  | Add  (** [+] *)
  | Sub  (** [-] *)
  | Mul  (** [*] *)
  | Div  (** [/] on [Dec] or [Float] *)
  | IntDiv  (** [div]: [Int] division, rounded down *)
  | Mod  (** [mod]: the remainder that goes with [div] *)
  | Pow  (** [^] with an [Int] exponent *)
  | Eq  (** [==] *)
  | NotEq  (** [/=] *)
  | Lt  (** [<] *)
  | LtEq  (** [<=] *)
  | Gt  (** [>] *)
  | GtEq  (** [>=] *)
  | And  (** [and] *)
  | Or  (** [or] *)
  | Concat  (** [<>]: joins two [String]s *)
  | Cons  (** [::]: puts an element in front of a list *)
  | Append  (** [++]: appends two lists *)

type qualified = { qualifier : string located; name : string located }
(** A name with a module in front of it, as in [Shape.area]: the module as it is
    written, which is [Geometry.Shape] for a dotted one, and the name after the
    last dot. There is no whitespace in one. *)

(** A name in a [where] clause or an [implement] declaration. *)
type constraint_name =
  | Constraint of string located  (** [Comparable] *)
  | QualifiedConstraint of qualified  (** [Codec.Encodable] *)

(** A name in the [uses] of one invocation or the allowance of a [fits]. *)
type requirement =
  | Group of string located  (** [Read] *)
  | QualifiedGroup of qualified  (** [File.Read] *)
  | EffectVariable of string located  (** [e] *)

(** A type as written in an annotation. *)
type type_expr_node =
  | TypeName of string located * type_expr list
      (** A named type with the types it is applied to: [Int] has none,
          [Option<a>] has one. *)
  | TypeQualified of qualified * type_expr list
      (** A type of another module, by the module's name: [Shape.Shape],
          [Option.Option<Int>]. *)
  | TypeVariable of string
      (** A type variable such as [a]: a lowercase name that stands for any
          type. *)
  | TypeFunction of type_expr list * requirement list * type_expr
      (** Parameters, invocation requirements and result, as in
          [(Int, Float) uses e -> Bool]. An empty list promises purity. *)

and type_expr = type_expr_node located

(** What a branch of a [match] takes apart, or a binding of a [let] block that
    has a pattern on its left. *)
type pattern_node =
  | PatternWildcard  (** [_]: matches anything and names nothing. *)
  | PatternName of string located  (** A name: matches anything and names it. *)
  | PatternInt of int64  (** An [Int] literal, such as [0] or [-1]. *)
  | PatternString of string
      (** A [String] literal, given as the text it stands for. *)
  | PatternChar of Uchar.t
      (** A [Char] literal, given as the character it stands for. *)
  | PatternPrefix of string * pattern
      (** ["http:" <> rest]: a [String] that starts with that text, which is
          never empty, with a pattern for what follows it. That pattern is a
          name or [_]. *)
  | PatternList of pattern list
      (** A list of exactly as many elements as there are patterns, with a
          pattern for each: [[]], [[only]], [[first, second]]. *)
  | PatternCons of pattern * pattern
      (** [first :: rest]: a list that has a first element, with a pattern for
          it and one for the list of the others. *)
  | PatternConstructor of string located * pattern_argument list
      (** A constructor with a pattern for each of its arguments: [None],
          [Node(left, _, Leaf)], [Rectangle(width = w, height)]. *)
  | PatternQualified of qualified * pattern_argument list
      (** The same for a constructor of another module, by the module's name:
          [Shape.Circle(radius)]. *)

and pattern = pattern_node located
(** A pattern. Parentheses around one leave no node behind, but its location
    covers them. *)

(** What stands between the parentheses of a constructor in a pattern. *)
and pattern_argument =
  | PatternPositional of pattern
      (** A pattern on its own. Where the constructor names its data, a name on
          its own is the field of that name: [Circle(radius)]. *)
  | PatternField of string located * pattern
      (** [name = pattern]: a pattern for the data of that name. *)

(** Represents the structure of expressions before location annotation. *)
type expr_node =
  | Int of int64
      (** A whole literal. It can supply an [Int], [Dec] or [Float] in context.
          Only the smallest [Int] includes its minus sign. *)
  | Dec of Decimal.t
      (** An exact decimal literal, including its sign at the minimum. *)
  | Float of float  (** A binary64 literal with an explicit [f64] suffix. *)
  | String of string
      (** A string literal, given as the text it stands for, in UTF-8. *)
  | Char of Uchar.t
      (** A character literal, given as the character it stands for. *)
  | List of expr list  (** A list literal: [[]], [[1, 2, 3]]. *)
  | Var of string located  (** A reference to a value, parameter or function. *)
  | Constructor of string located
      (** A constructor such as [True] or [Some]. One that carries data is
          applied with a [Call]. *)
  | QualifiedVar of qualified
      (** A value or a function of another module, by the module's name:
          [Shape.area]. It is a node of its own, so a [Var] is always a name of
          the file it is written in. *)
  | QualifiedConstructor of qualified
      (** A constructor of another module, by the module's name: [Shape.Circle].
      *)
  | Unary of unary_op * expr
  | Binary of binary_op * expr * expr
  | Call of expr * argument list  (** [callee(arguments)] *)
  | Pipe of {
      value : expr;
      callee : expr;
      arguments : argument list;
      call : Location.t;
    }
      (** [value |> callee(arguments)]: the call [callee(value, arguments)], as
          it is written. [call] is where [callee(arguments)] is, which is what a
          diagnostic about the call points at. It is a node of its own so that a
          message can tell the value before the [|>] from the arguments between
          the parentheses. *)
  | Access of expr * string located
      (** [value.field]: the data of that name in a value whose type has one
          constructor. *)
  | Update of { constructor : expr; from : expr; changes : argument list }
      (** [Point(..from, x = 1.0)]: a value built by [constructor], a
          [Constructor] or a [QualifiedConstructor], with the data of [from]
          except for [changes], of which there is at least one. *)
  | If of expr * expr * expr  (** [if condition then a else b] *)
  | Let of local list * expr  (** [let locals in body] *)
  | Lambda of param list * expr
      (** An anonymous function: [fn (params) -> body] *)
  | Match of { keyword : Location.t; subject : expr; branches : branch list }
      (** [match subject with | pattern -> body … end]. [keyword] is where the
          word [match] is: diagnostics about the match as a whole point there,
          because the location of the expression can be that of the parentheses
          around it. *)
  | Handle of {
      keyword : Location.t;
      target : expr;
      state : (string located * expr) option;
          (** [with name = initial] gives each answer the current state as
              [name]. The initial value is evaluated before [target]. *)
      branches : handler_branch list;
    }
      (** [handle target with | operation(params) -> answer … end]. The branches
          answer operations while [target] is evaluated. *)

and expr = expr_node located
(** An expression annotated with its source [location]. As in patterns, the
    location of a name itself excludes parentheses around the expression. *)

(** What stands between the parentheses of a call. *)
and argument =
  | Positional of expr
      (** A value on its own. Where the callee is a constructor that names its
          data, a name on its own is the field of that name: [Point(x, y)]. *)
  | Field of string located * expr
      (** [name = value]: a value for the data of a constructor, by its name. *)
  | Named of string located * expr
      (** [~name = value]: a value for a parameter of a function, by its name.
          [~name] on its own gives the variable of that name, and is the same
          node with a [Var] where the name is. *)

and branch = { pattern : pattern; body : expr }
(** One branch of a [match]: [| pattern -> body]. *)

and handler_branch = {
  operation : expr;
      (** The declared name of the operation, a [Var] or [QualifiedVar]. *)
  params : string located list;
      (** Names or [_], one per argument in declaration order, without [~]. *)
  answer : expr;
}
(** One branch of a [handle]. Its head names an operation; it is not a call. *)

(** What a [let] block holds, one after another. *)
and local =
  | Declared of decl
      (** A value or a function, as at the top level of a file. *)
  | TakenApart of { pattern : pattern; body : expr }
      (** [Pair(evens, odds) = body]: the parts of a value, each under the name
          that the pattern gives it. The pattern starts with a constructor, and
          the type checker sees to it that it matches every value. Only a [let]
          block has these: a definition at the top level gives one name.
          [Unit = expression] checks the whole answer and names no part. *)
  | Fallible of { pattern : pattern; arrow : Location.t; body : expr }
      (** [Some(value) <- body] or [Ok(value) <- body]. The pattern has to match
          every success. On failure this [let] already has its answer. [arrow]
          is where the [<-] is, for a diagnostic about that answer. *)

(** A declaration. The same forms appear at the top level of a file and inside a
    [let] block. *)
and decl_node =
  | Value of {
      doc : doc option;
          (** Its doc comment. Only a value at the top level of a file has one.
          *)
      name : string located;
      annotation : type_expr option;
      body : expr;
    }  (** [name = body] or [name : Type = body] *)
  | Function of {
      doc : doc option;
          (** Its doc comment. Only a function at the top level of a file has
              one. *)
      name : string located;
      params : param list;
      uses : requirement list;  (** Empty if there is no [uses]. *)
      return_type : type_expr option;
      constraints : constraint_decl list;
      body : expr;
    }
      (** [fun name(params) = body], with a return type and a [where] clause
          where they are written: [fun name(params) : Type where a : Eq = body]
      *)

and decl = decl_node located

(** One constraint in the [where] clause of a [fun] or [implement]. *)
and constraint_decl =
  | TypeConstraint of {
      variable : string located;
      constraint_name : constraint_name;
    }
      (** [a : Eq] or [a : Codec.Encodable]. The type checker knows which
          constraints there are. *)
  | Fits of { variable : string located; allowance : requirement list located }
      (** [e fits (Time, rest)]. The allowance includes its parentheses. *)

and param = {
  name : string located;
  annotation : type_expr option;
  named : bool;
      (** Whether a [~] is in front of it, so that a call gives its argument by
          name. Only a [fun] and a [foreign fun] have such parameters, and they
          come after the others. *)
}
(** A parameter of a [fun] or of an [fn]: [name] or [name : Type]. Without an
    annotation, the type is inferred. A parameter named [_] is not used: it
    names nothing, and several parameters can be written that way. *)

type field_decl = {
  name : string located option;
      (** The name of the data, where the constructor names its data. *)
  field_type : type_expr;
}
(** One piece of the data of a constructor: [Float], or [radius : Float]. *)

type constructor_decl = {
  name : string located;
  fields : field_decl list;
  location : Location.t;  (** From the name through any parenthesized data. *)
}
(** A constructor in a type declaration, with the data it carries:
    [Circle(Float)], [Circle(radius : Float)], or [None] with no data. A
    constructor names all of its data or none of it, which the parser sees to.
*)

type type_decl = {
  doc : doc option;  (** Its doc comment. *)
  name : string located;
  params : string located list;
      (** The type variables the type takes, as in [Option<a>]. *)
  constructors : constructor_decl list;
  location : Location.t;
}
(** [type Name(params) = Constructor(fields) | …]. A type is declared at the top
    level of a file. *)

(** A name in the list that follows [exposing], in a header or in an import. *)
type exposed =
  | ExposedValue of string located
      (** A lowercase name: a value, function or operation. *)
  | ExposedUpper of {
      name : string located;
      members : bool;
          (** Whether [(..)] follows the name, bringing every constructor of a
              type, every operation of an effect group or the function of a
              constraint. *)
      location : Location.t;  (** The name with its [(..)]. *)
    }
      (** A capitalised name. The checker tells types, constraints and effect
          groups apart. *)

type header = {
  doc : doc option;
      (** The doc comment above it, which is the doc of the module. *)
  module_name : string located;
      (** The name of the module, with its dots if it has any. *)
  exposing : exposed list;  (** What the module exposes; never empty. *)
  location : Location.t;
}
(** The header of a file that can be imported: [module Shape exposing (…)]. *)

type import = {
  module_name : string located;
      (** The name of the module, with its dots if it has any. *)
  alias : string located option;
      (** The name that [as] gives the module in this file. *)
  exposing : exposed list;
      (** The names to use without the module's name; empty when the import has
          no [exposing]. *)
  by_default : bool;
      (** Whether the file did not write it: every file of a program imports
          some modules of the standard library without saying so. The parser
          never makes one of these; {!Loader} adds them, and their locations
          point at nothing. *)
  location : Location.t;
}
(** [import Shape], [import Geometry.Angle as Angle] or
    [import Shape exposing (Shape(..), area)]. *)

type foreign_decl = {
  doc : doc option;  (** Its doc comment. *)
  keyword : Location.t;  (** The word [foreign]. *)
  name : string located;
  params : param list;  (** Every one of them has its annotation. *)
  uses : requirement list;  (** What the backend needs on this invocation. *)
  return_type : type_expr;
  constraints : constraint_decl list;
  location : Location.t;
}
(** [foreign fun name(params) uses … : Type], with a [where] clause where one is
    written: a function that has no definition in Midnite, because each backend
    supplies it. Its signature is all there is to it, so nothing in it is left
    out. Only a file of the standard library can declare one, which {!Loader}
    sees to. *)

type operation = {
  doc : doc option;
  name : string located;
  params : param list;
  return_type : type_expr;
  location : Location.t;
}
(** A complete signature without a definition. In an effect group, the group is
    the requirement of the operation itself. In a constraint, the function is
    pure. *)

type effect_decl = {
  doc : doc option;
  name : string located;
  operations : operation list;
      (** Empty only for a [foreign effect], a requirement supplied by the
          runtime rather than a set of operations a [handle] can answer. *)
  location : Location.t;
}
(** [effect Read = fun read(path : String) : String end]. *)

type capability = {
  doc : doc option;
  name : string located;
  parameter : string located;
  member : operation;
  location : Location.t;
}
(** A constraint with one type parameter and one pure function, as in
    [constraint Show<a> = fun show(value : a) : String end]. *)

type implementation = {
  capability : constraint_name;
  target : type_expr;
  constraints : constraint_decl list;
  provider : string located option;
  location : Location.t;
}
(** [implement Show for Box<a> where a : Show = show_box]. The provider is the
    name of a function declared in this file.
    [implement Eq for Box<a> where a : Eq] asks for field comparisons instead.
*)

type program = {
  header : header option;
      (** The header, for a file that has one. A file without one is a script:
          nothing can import it. *)
  effects : effect_decl list;  (** Effect groups, in source order. *)
  capabilities : capability list;  (** Constraints, in source order. *)
  implementations : implementation list;  (** In source order. *)
  imports : import list;  (** The imports, in source order. *)
  types : type_decl list;  (** The type declarations, in source order. *)
  foreign : foreign_decl list;  (** The foreign functions, in source order. *)
  declarations : decl list;  (** The functions and values, in source order. *)
  eof : Location.t;  (** Where the file ends; used to report a missing [main]. *)
}
(** A whole source file. *)

type definition =
  | Type of type_decl
  | Effect of effect_decl
  | Capability of capability
  | Implementation of implementation
  | Foreign of foreign_decl
  | Term of decl  (** A function or value. *)

val definitions : program -> definition list
(** All top-level definitions after the imports in source order, not the order
    of checking or initialization. Each carries the original node. *)

val mk : Location.t -> 'a -> 'a located
(** [mk location node] constructs a located value. *)

val unary_op_symbol : unary_op -> string
(** [unary_op_symbol op] is the operator as written in source, e.g. ["not"]. *)

val binary_op_symbol : binary_op -> string
(** [binary_op_symbol op] is the operator as written in source, e.g. ["+"]. *)

val is_value : decl -> bool
(** Whether the declaration binds a value rather than defining a [fun]. *)

val decl_name : decl -> string located
(** [decl_name decl] is the name a declaration introduces. *)

val decl_doc : decl -> doc option
(** [decl_doc decl] is the doc comment of a declaration, if it has one. *)

val decl_body : decl -> expr
(** [decl_body decl] is the definition of a value or of a function. *)

val local_body : local -> expr
(** [local_body local] is the definition of a value or of a function of a [let]
    block, or the value that a pattern there takes apart. *)

val argument_value : argument -> expr
(** [argument_value argument] is the value that an argument gives, with or
    without a name. *)

val call_arguments : ?piped:expr -> argument list -> argument list
(** [call_arguments ?piped written] puts the optional pipe input in front of the
    written arguments as a positional argument. Labels are kept for checking the
    call. *)

val call_inputs : expr -> (expr * expr list) option
(** [call_inputs expr] gives the callee and then the argument values in
    evaluation order, or [None] if [expr] isn't a call. Both
    [read() |> choose()(extra())] and [choose()(read(), extra())] give
    [choose()] first, then [read()] and [extra()]. Unlike {!children}, this
    order need not be source order. The expressions keep their locations. *)

val pattern_argument_value : pattern_argument -> pattern
(** [pattern_argument_value argument] is the pattern that an argument of a
    constructor pattern gives, with or without a name. *)

val field_names : constructor_decl -> string list
(** [field_names constructor] is the names of the data of a constructor, in
    order, and empty for a constructor that does not name its data. *)

val children : expr -> expr list
(** [children expr] is the expressions directly inside [expr], in source order:
    the operands of an operator, the callee and the arguments of a call, the
    value whose field is read, the value that an update starts from and the ones
    it changes, the definitions and the body of a [let], the body of an [fn],
    the subject and the branch bodies of a [match], and the target, optional
    initial state and answers of a [handle]. *)

val mentions : string -> expr -> bool
(** [mentions name expr] looks for an unqualified use of [name] as a value,
    including in nested functions. After checking for shadowing, every such use
    in the scope of a parameter refers to that parameter. *)

val unused : string
(** The name that marks a parameter as not used: ["_"]. *)

val is_predicate : string -> bool
(** [is_predicate name] is whether [name] ends in [?], as in ["empty?"]. Only a
    function can have such a name, and it returns a [Bool]. *)

val constraint_source : constraint_name -> string located
(** The spelling and location of a constraint name, including its module if
    qualified. *)

val qualified_source : qualified -> string
(** [qualified_source name] is the name as it is written in source, such as
    ["Shape.area"]. *)

val exposed_name : exposed -> string located
(** [exposed_name item] is the name that an item of an exposing list gives,
    without its [(..)]. *)

val exposed_source : exposed -> string
(** [exposed_source item] is the item as it is written in source, such as
    ["area"] or ["Shape(..)"]. *)

val requirements_source : requirement list -> string
(** The comma-separated names in a [uses] or a [fits]. *)

val uses_source : requirement list -> string
(** [uses_source names] writes a [ uses …] clause or nothing. *)

val type_expr_source : type_expr -> string
(** [type_expr_source ty] is the type as it is written in source, such as
    ["(Option<a>) -> Int"]. *)

val pattern_source : pattern -> string
(** [pattern_source pattern] is the pattern as it is written in source, such as
    ["Node(left, _, Leaf)"], ["Circle(radius = r)"] or ["first :: rest"]. *)

val pattern_argument_source : pattern_argument -> string
(** [pattern_argument_source argument] is an argument of a constructor pattern
    as it is written in source, such as ["radius = r"]. *)
