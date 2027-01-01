(** JavaScript helpers that compiled programs rely on.

    A helper exists where JavaScript has no operator with the meaning Midnite
    needs: [Int] division rounded down and its remainder, checked exponents and
    shift counts, exact conversions to and from [Float], the text of a
    [Rational] or [Float], structural equality, immutable bytes, what builds a
    list, and what counts the characters of a [String], which JavaScript holds
    in units of UTF-16, splits one, trims it, changes its case or says whether
    it writes a number. Other helpers dispatch operations, save suspended
    callers and schedule owned jobs with real or simulated time. Runners use the
    same value printer for the result of a program and for test diagnostics. A
    module only includes the helpers it uses.

    Helper names start with [$], which cannot appear in a Midnite name. *)

type helper =
  | Div  (** [$div(a, b)]: [Int] division rounded down; fails on zero. *)
  | Mod  (** [$mod(a, b)]: the remainder that goes with [Div]. *)
  | Pow
      (** [$pow(base, exponent)]: integer power; fails on a negative exponent.
      *)
  | Rational_result
      (** Require a [Some] result from the checked rational operation. *)
  | Binary64
      (** [$binary64(n, d, scale)]: round [n/d] times two to the power [scale]
          to nearest, ties to even. [n] and [d] must be positive. *)
  | Float_parts
      (** The exact integer significand and binary exponent of a finite,
          positive [Float], including subnormals. *)
  | Divide_float
      (** [/.] given each operand's representation, then both values. *)
  | Pow_float
      (** [$pow_float(base, exponent)]: [Float] raised to a signed [Int],
          without converting the exponent to a [Float]. *)
  | Shift_count
      (** [$shift_count(count)]: the count for a shift, failing when negative.
      *)
  | Int_to_float
      (** [$int_to_float(n)]: the same number or [null] if not representable. *)
  | Float_ratio
      (** [$float_ratio(x, ratio, invalid)]: pass the exact numerator and
          denominator of a finite [Float] to [ratio], otherwise return
          [invalid]. *)
  | Fixed_decimal
      (** [$fixed_decimal(n, places)]: insert a decimal point in the rounded
          integer digits for positive [places], padding with zeros as needed. *)
  | Terminating_decimal
      (** [$terminating_decimal(value)]: the exact decimal spelling or [null]
          for a repeating expansion. Shared by inspection and JSON. *)
  | Rational_to_string
      (** [$rational_to_string(value)]: the shortest exact decimal with a point,
          or a reduced fraction if the decimal would repeat. *)
  | Float_to_string
      (** [$float_to_string(value)]: a [Float] as text. Finite values have a
          decimal point or exponent and retain the sign of zero. *)
  | Equal_scalar  (** Scalar equality passed as a value. *)
  | Equal_rational  (** Equality of two reduced fractions. *)
  | Equal_bytes  (** Byte sequence equality by content. *)
  | Equal_list  (** List comparison with the supplied element operation. *)
  | Equal_tail
      (** Delegate the last field of a structural comparison to a loop, or start
          the loop if this is the first transfer. *)
  | Empty  (** [$empty]: the empty list. *)
  | Cons
      (** [$cons(first, rest)]: the list [rest] with [first] in front of it. *)
  | List  (** [$list(elements)]: a list of the elements of an array. *)
  | Append
      (** [$append(left, right)]: the elements of [left] followed by those of
          [right]. *)
  | Bytes
      (** [$bytes]: immutable byte sequences. Only the private primitives in the
          Bytes module need access to the underlying storage. *)
  | Length  (** [$length(text)]: the number of characters of a [String]. *)
  | Offset
      (** [$offset(text, count)]: where the first [count] characters of a
          [String] end, in the units that JavaScript counts: 0 when [count] is 0
          or less, and the length of the [String] when it has no more characters
          than that. *)
  | Show
      (** [$show(value, type, types, limit)]: a Midnite value, with constructors
          and fields as described by [types]. Bytes have a short hexadecimal
          preview. The optional limit stops the traversal and returns [null] if
          the complete value would not fit. *)
  | Difference
      (** [$difference(left, right, type, types)]: two short displays of unequal
          values, with a path when showing just the differing parts. For tests
          only. Also provides [$excerpt] for a bounded string literal. *)
  | Take  (** [$take(text, count)]: the first [count] characters. *)
  | Drop  (** [$drop(text, count)]: what follows the first [count]. *)
  | Split
      (** [$split(text, separator)]: the list of the parts of a [String] between
          the places where [separator] is found. The empty one is found before
          every character and at the end. *)
  | Unescape
      (** [$unescape(text, decoded, invalid)]: decode UTF-8 percent escapes once
          in an already separated path or query component. *)
  | Space
      (** [$space(unit)]: whether a unit of UTF-16 is one of the 25 characters
          that are white space. *)
  | Trim_start
      (** [$trim_start(text)]: a [String] without the white space it starts
          with. *)
  | Trim_end
      (** [$trim_end(text)]: a [String] without the white space it ends with. *)
  | Case_map
      (** [$case_map(ranges)]: expand runs of Unicode case mappings into a map
          from each character that changes to its replacement string. *)
  | To_upper
      (** [$to_upper(text)]: Unicode default uppercase, including expansions. *)
  | To_lower
      (** [$to_lower(text)]: Unicode default lowercase, including final sigma.
      *)
  | Is_int
      (** [$is_int(text)]: whether a [String] writes an [Int]: a [-] or none and
          then decimal digits. *)
  | Decimal
      (** The decimal spelling shared by the rational and float readers. *)
  | Read_ratio
      (** [$read_ratio(text, ratio, maxExponent, invalid)]: read a decimal or
          integer ratio without rounding, passing both integers to [ratio] on
          success. Limit the absolute exponent of nonzero values, not the number
          of digits written. *)
  | Is_float
      (** [$is_float(text)]: whether a [String] writes a [Float] that is not
          infinite: what [$is_int] reads, then a point with digits after it or
          none, then an exponent or none. *)
  | Compare
      (** [$compare(a, b)]: a number below zero when [a] comes before [b], above
          zero when it comes after, and zero when the two are equal, for two
          [String]s, by their characters, or for two numbers. With a [NaN] among
          two numbers it is a [NaN]. *)
  | Order
      (** [$order(a, b)]: the primitive implementation of [Order.compare]. *)
  | Order_rational
      (** [$order_rational(a, b)]: order by exact cross products. *)
  | Relation
      (** [$relation(compare, a, b)]: the sign to test against zero at a
          relational operator. With a primitive [NaN] it is a [NaN]. *)
  | Perform
      (** [$perform(handlers, group, operation, ...args)]: call the branch at
          index [operation] of the nearest frame answering [group], with the
          ordinary arguments followed by that frame's parent. *)
  | Step
      (** [$step(frame, value, error)]: drive an invocation to completion or
          attach it to the operation it is waiting for. *)
  | Serial
      (** [$serial()]: make the shared admission queue of one handler with
          state. *)
  | Together  (** [$together]: two jobs joined with a combining function. *)
  | Map_jobs  (** [$map_jobs]: bounded traversal in input order. *)
  | Race  (** [$race]: first answer, cancelling and joining the other job. *)
  | Pause  (** [$pause_job]: resume with a value after a turn. *)
  | Delay  (** [$delay]: resume with a value after a timer. *)
  | Ensure
      (** [$ensure]: protect a job with cleanup, including on cancellation. *)
  | Scheduler  (** [$scheduler]: ready queue, ownership and one-shot wakeups. *)
  | Schedule  (** [$schedule]: drive a closed computation with virtual time. *)
  | Sleep  (** [$sleep]: the host answer for [Task.sleep]. *)
  | Run
      (** [$run(job, manage)]: drive the root job with the host event loop. For
          listening commands, [manage(cancel)] watches the grant channel and
          returns a handler for termination requests. *)
  | Arguments
      (** [$arguments()]: the program's arguments, not the launcher's. *)
  | Now  (** [$now()]: milliseconds since the Unix epoch on the host clock. *)
  | Line_reader
      (** [$line_reader()]: make the host answer for [Console.read_line]. Its
          input buffer belongs to the host, not to any of the waiting jobs. *)
  | Write_line
      (** [$write_line(text)]: the host answer for [Console.write_line]. Only in
          the runner, which imports Node's [fs] and the library modules that
          supply the constructors of the answer. *)
  | Host_request
      (** [$host_request(operation, name, contents, decode, error)]: request a
          file or environment operation or bind authorization. [decode] takes
          the reply text, [error] the reason for failure, including denial
          without a channel. The runner has no grants to interpret. *)
  | Env_get  (** [$env_get(name)]: the host answer for [Env.get]. *)
  | File_kind  (** [$file_kind(path)]: the host answer for [File.kind]. *)
  | File_list  (** [$file_list(directory)]: the host answer for [File.list]. *)
  | File_read  (** [$file_read(path)]: the host answer for [File.read]. *)
  | File_write
      (** [$file_write(path, contents)]: the host answer for [File.write]. *)
  | File_create
      (** [$file_create(path, contents)]: the host answer for [File.create]. *)
  | File_publish
      (** [$file_publish(path, contents)]: the answer for [File.publish]. *)
  | Listen
      (** [$listen]: make private listener and worker closures. Only the managed
          runner has the transport or a channel to request a bind. *)

val all : helper list
(** Every helper, in the order they are written to a module. *)

val name : helper -> string
(** [name helper] is the JavaScript name of the helper. *)

val requires : helper -> helper list
(** [requires helper] is the other helpers that [helper] calls. *)

val source : helper -> string
(** [source helper] is the JavaScript declaration of the helper. *)
