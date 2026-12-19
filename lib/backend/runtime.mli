(** JavaScript helpers that compiled programs rely on.

    A helper exists where JavaScript has no operator with the meaning Midnite
    needs: [Int] operations that must stay whole numbers and must fail rather
    than produce [NaN] or [Infinity], conversions from [Float] to [Int], the
    text of a [Float], the test for two values of a declared type or two lists
    being equal, what builds a list, and what counts the characters of a
    [String], which JavaScript holds in units of UTF-16, splits one, trims it or
    says whether it writes a number. Another helper dispatches an operation to
    the nearest handler of its group. A module only includes the helpers it
    uses.

    Helper names start with [$], which cannot appear in a Midnite name. *)

type helper =
  | Div  (** [$div(a, b)]: [Int] division rounded down; fails on zero. *)
  | Mod  (** [$mod(a, b)]: the remainder that goes with [Div]. *)
  | Pow  (** [$pow(base, exponent)]: fails on a negative exponent. *)
  | To_int
      (** [$int(value)]: a whole [Float] as an [Int]; fails when it is not one,
          as for [NaN], an infinity, or a value too large to be exact. *)
  | Round  (** [$round(value)]: the nearest [Int], halves away from zero. *)
  | Float_to_string
      (** [$float_to_string(value)]: a [Float] as text, always with a decimal
          point or an exponent. *)
  | Equal
      (** [$equal(a, b)]: whether two values of one type are built the same way,
          all the way down. The type checker only allows it where nothing inside
          is a function. It loops along the last part of a value, so the length
          of a list costs it no stack. *)
  | Empty  (** [$empty]: the empty list. *)
  | Cons
      (** [$cons(first, rest)]: the list [rest] with [first] in front of it. *)
  | List  (** [$list(elements)]: a list of the elements of an array. *)
  | Append
      (** [$append(left, right)]: the elements of [left] followed by those of
          [right]. *)
  | Length  (** [$length(text)]: the number of characters of a [String]. *)
  | Offset
      (** [$offset(text, count)]: where the first [count] characters of a
          [String] end, in the units that JavaScript counts: 0 when [count] is 0
          or less, and the length of the [String] when it has no more characters
          than that. *)
  | Take  (** [$take(text, count)]: the first [count] characters. *)
  | Drop  (** [$drop(text, count)]: what follows the first [count]. *)
  | Split
      (** [$split(text, separator)]: the list of the parts of a [String] between
          the places where [separator] is found. The empty one is found before
          every character and at the end. *)
  | Space
      (** [$space(unit)]: whether a unit of UTF-16 is one of the 25 characters
          that are white space. *)
  | Trim_start
      (** [$trim_start(text)]: a [String] without the white space it starts
          with. *)
  | Trim_end
      (** [$trim_end(text)]: a [String] without the white space it ends with. *)
  | Is_int
      (** [$is_int(text)]: whether a [String] writes an [Int]: a [-] or none and
          then digits, for a number that is exact in JavaScript. *)
  | Is_float
      (** [$is_float(text)]: whether a [String] writes a [Float] that is not
          infinite: what [$is_int] reads, then a point with digits after it or
          none, then an exponent or none. *)
  | Compare
      (** [$compare(a, b)]: a number below zero when [a] comes before [b], above
          zero when it comes after, and zero when the two are equal, for two
          [String]s, by their characters, or for two numbers. With a [NaN] among
          two numbers it is a [NaN]. *)
  | Perform
      (** [$perform(handlers, group, operation, ...args)]: call the branch at
          index [operation] of the nearest frame answering [group], with the
          ordinary arguments followed by that frame's parent. *)
  | Retry_io
      (** [$retry_io(error)]: whether to try the same input or output again,
          waiting briefly if the descriptor is not ready. *)
  | Line_reader
      (** [$line_reader()]: make the host answer for [Console.read_line]. Its
          buffer of bytes after a newline belongs to this handler. *)
  | Write_line
      (** [$write_line(text)]: the host answer for [Console.write_line]. Only in
          the runner, which imports Node's [fs] and the library modules that
          supply the constructors of the answer. *)
  | File_request
      (** [$file_request(operation, path, contents, decode)]: request one
          operation from the command's file host. The runner has no paths of its
          own to open and no grants to interpret. *)
  | File_list  (** [$file_list(directory)]: the host answer for [File.list]. *)
  | File_read  (** [$file_read(path)]: the host answer for [File.read]. *)
  | File_write
      (** [$file_write(path, contents)]: the host answer for [File.write]. *)

val all : helper list
(** Every helper, in the order they are written to a module. *)

val name : helper -> string
(** [name helper] is the JavaScript name of the function. *)

val requires : helper -> helper list
(** [requires helper] is the other helpers that [helper] calls. *)

val source : helper -> string
(** [source helper] is the JavaScript function declaration. *)
