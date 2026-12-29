(** JavaScript helpers that compiled programs rely on.

    A helper exists where JavaScript has no operator with the meaning Midnite
    needs: [Int] arithmetic that must fit in 64 signed bits, division rounded
    down and its remainder, [Int.Wide] limits, checked shift counts, conversions
    from [Float64] to [Int], [Float64] powers and text, structural equality,
    immutable bytes, what builds a list, and what counts the characters of a
    [String], which JavaScript holds in units of UTF-16, splits one, trims it,
    changes its case or says whether it writes a number. Other helpers dispatch
    operations, save suspended callers and schedule owned jobs with real or
    simulated time. Runners use the same value printer for the result of a
    program and for test diagnostics. A module only includes the helpers it
    uses.

    Helper names start with [$], which cannot appear in a Midnite name. *)

type helper =
  | In_range
      (** [$in_range(value)]: whether a [bigint] or a whole [number] is between
          the smallest and largest [Int], inclusive. *)
  | Arithmetic_error
      (** [$arithmetic_error(message)]: a Midnite operator failure, distinct
          from cancellation and host exceptions even across modules. *)
  | Checked  (** [$checked(value)]: a [bigint] result, failing on overflow. *)
  | Int_result
      (** [$int_result(value)]: an [Ok] with the [Int], or [Err(Overflow)]. *)
  | Int_sum
      (** [$int_sum(numbers)]: check the sum only after the last element. *)
  | Divide_product
      (** [$divide_product(n, times, over)]: for a nonzero divisor, the
          truncated quotient as a [Result] and the signed remainder, even if the
          quotient overflows. *)
  | Wide_result
      (** [$wide_result(value, limit)]: an exact sum or product, or
          [Err(TooManyDigits)] if its magnitude exceeds [limit]. *)
  | Power_of_ten
      (** [$power_of_ten(exponent)]: an integer power of ten. Only the private
          primitives of [Int.Wide] call this, with a bounded exponent. *)
  | Wide_gcd
      (** [$wide_gcd(a, b)]: greatest common divisor of two nonnegative
          [bigint]s, or zero if both are zero. *)
  | Div
      (** [$div(a, b)]: [Int] division rounded down; fails on zero or overflow.
      *)
  | Mod  (** [$mod(a, b)]: the remainder that goes with [Div]. *)
  | Pow
      (** [$pow(base, exponent)]: fails on a negative exponent or overflow. *)
  | Shift_count
      (** [$shift_count(count)]: the count for a shift, failing unless it is
          between 0 and 63 inclusive. *)
  | Truncate
      (** [$truncate(value)]: drop the fraction of a [Float64]. Return [None]
          for [NaN], infinities or a result outside [Int]. *)
  | Float_power
      (** [$float_power(base, exponent)]: round the power once to binary64,
          nearest with ties to even. The exponent is a [number] for [^.] and
          [Float64.power], a [bigint] for [Float64.power_int]. *)
  | Float_to_string
      (** [$float_to_string(value)]: a [Float64] as text, preserving signed zero
          and writing a point or an exponent on finite values. *)
  | Equal_scalar  (** Scalar equality passed as a value. *)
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
          and fields as described by [types]. For an exact number, [types] gives
          a function for its bounded public spelling instead of tags. Bytes have
          a short hexadecimal preview. The optional limit stops the traversal
          and returns [null] if the complete value would not fit. *)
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
          then digits, for a number in the range of an [Int]. *)
  | Read_float64
      (** [$read_float64(text)]: read a finite [Float64] or return [None]. *)
  | Compare
      (** [$compare(a, b)]: a number below zero when [a] comes before [b], above
          zero when it comes after, and zero when the two are equal, for two
          [String]s by their characters, two [Int]s, two [Wide]s or two [Char]s.
      *)
  | Order
      (** [$order(a, b)]: the primitive implementation of [Order.compare]. *)
  | Compare_products
      (** [$compare_products(left, right)]: order the exact products of two
          pairs of [Wide] factors without narrowing either product. *)
  | Relation
      (** [$relation(compare, a, b)]: the sign to test against zero at a
          relational operator. *)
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
  | Supervise
      (** [$supervise(job, failed, handlers)]: isolate a request's arithmetic
          failures. Call [failed] only after joining the request's jobs. *)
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
