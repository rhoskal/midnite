(** Which values the branches of a [match] cover.

    Two questions are answered here, both about patterns alone: whether some
    value gets past every branch, and whether a branch can ever be reached. This
    is the usefulness check from Luc Maranget's "Warnings for pattern matching":
    a pattern is useful after some others when there is a value it matches and
    they do not.

    Nothing here knows about types or about source text. {!Type_checker} has
    checked the patterns by the time it asks, so a constructor always has the
    right number of arguments, and the patterns of one match all describe values
    of one type.

    A list needs nothing of its own. It is a value of a type with two
    constructors, {!empty_list} and {!cons}, and a pattern for a list of a fixed
    number of elements is that many of the second around the first. *)

(** A pattern, reduced to what decides which values it matches. *)
type pattern =
  | Anything  (** A name or [_]. *)
  | Number of int64  (** An [Int] literal. *)
  | Text of string  (** A [String] literal, as the text it stands for. *)
  | Character of Uchar.t  (** A [Char] literal. *)
  | Prefix of string
      (** Every [String] that starts with this text, which is not empty: the
          pattern ["http:" <> rest]. What follows the start is a name or [_], so
          nothing more decides what the pattern matches. *)
  | Constructed of string * pattern list
      (** A constructor and a pattern for each of its arguments. *)

val empty_list : string
(** The name that stands for the constructor of the empty list, which takes no
    arguments: ["[]"]. No constructor that a program declares can have it. *)

val cons : string
(** The name that stands for the constructor of a list with a first element. It
    takes two arguments, that element and the list of the others: ["::"]. *)

type siblings = string -> (string * int) list
(** [siblings constructor] is every constructor of the type that [constructor]
    belongs to, itself included, with the number of arguments each takes, in the
    order the type declares them. *)

val missing : siblings:siblings -> pattern list -> pattern option
(** [missing ~siblings patterns] is an example of a value that none of
    [patterns] matches, written as a pattern, or [None] when they cover every
    value. Where any value would do, the example says [Anything]. No list of
    numbers, of strings or of characters covers every one, so the example is
    then a number, a string or a character that no pattern names. Nor does a
    list of starts of a [String], and the example is then a string that starts
    with none of them. *)

val unreachable : siblings:siblings -> earlier:pattern list -> pattern -> bool
(** [unreachable ~siblings ~earlier pattern] is whether every value that
    [pattern] matches is already matched by one of [earlier], so that a branch
    with [pattern] after them is never chosen. A string is matched by a
    {!Prefix} that it starts with, and a {!Prefix} by a shorter one that it
    starts with. *)

type 'a shadow =
  | Duplicate of 'a  (** An earlier branch matches exactly the same values. *)
  | Covered_by of 'a  (** An earlier branch also matches other values. *)
  | Together  (** No earlier branch suffices on its own. *)

type 'a problem =
  | Unreachable of 'a * 'a shadow
      (** The first unreachable branch and what hides it. *)
  | Missing of pattern  (** An uncovered example. *)

val check_match : siblings:siblings -> ('a * pattern) list -> 'a problem option
(** Check a whole match in source order, using the supplied labels to identify
    branches. Report the first unreachable branch, naming the first earlier
    branch that hides it on its own if there is one. Only if every branch is
    reachable look for a missing case. *)

val to_string : pattern -> string
(** [to_string pattern] writes a pattern as source, with [_] for [Anything]:
    ["Node(Leaf, _, _)"], and ["http:" <> _] for a {!Prefix}. A list is written
    the way a pattern for one is: ["[]"], ["[_, _]"], ["_ :: _"]. *)
