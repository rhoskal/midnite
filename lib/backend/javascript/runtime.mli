(** JavaScript helpers that compiled programs rely on.

    A helper exists where JavaScript has no operator with the meaning Midnite
    needs: [Int] arithmetic that must fit in 64 signed bits, division rounded
    down and its remainder, checked shift counts, conversions from [Float] to
    [Int] or [Dec], fixed-point arithmetic, numeric text, structural equality,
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
  | Panic
      (** [$panic(message, at)]: make a Midnite runtime failure, distinct from
          host faults and cancellation even across modules. *)
  | Arithmetic_value
      (** Return the [bigint] or formatted text, or panic at the optional source
          location. [Arithmetic_result] handles the same failures as values. *)
  | Int_check
      (** Return an [Int] if in range or an arithmetic failure with an error tag
          and a message. *)
  | Checked
      (** [$checked(value, at)]: [Int_check] followed by [Arithmetic_value]. *)
  | Div
      (** [$div(a, b)]: [Int] division rounded down; fails on zero or overflow.
      *)
  | Mod  (** [$mod(a, b)]: the remainder that goes with [Div]. *)
  | Power
      (** Repeated squaring with a non-negative exponent and a supplied checked
          multiplication, shared by [Int] and [Dec]. *)
  | Pow
      (** [$pow(base, exponent)]: fails on a negative exponent or overflow. *)
  | Float_parts
      (** Decompose a finite non-negative [Float] as [m * 2^(e - 52)], with a
          53-bit significand unless the input is zero. *)
  | Float_power
      (** A [Float] raised to an [Int] by [^] or to a [Float] by [Float.power].
          Keep the exponent exact and round once to binary64, ties to even. *)
  | Shift_count
      (** [$shift_count(count, at)]: the count for a shift, failing at the
          optional source location unless it is between 0 and 63 inclusive. *)
  | To_int
      (** Convert an already rounded [Float] to an [Int]; panic at the optional
          source location for [NaN], an infinity or a value outside the range.
      *)
  | Round  (** [$round(value, at)]: the nearest [Int], halves away from zero. *)
  | Float_to_int
      (** Return the exact [Int] or the supplied failure, without rounding. *)
  | Float_to_dec
      (** Return the exact [Dec] or the supplied failure, without rounding. *)
  | Float_round_to_dec
      (** Round the binary value directly to the requested decimal places.
          Return the supplied failure for a non-finite input, invalid places or
          an out-of-range result. *)
  | Float_to_string
      (** [$float_to_string(value)]: a [Float] as text, always with a decimal
          point or an exponent. *)
  | Dec_scale  (** Ticks in one whole unit. *)
  | Dec_check  (** A count of ticks if it fits a Dec, otherwise [Overflow]. *)
  | Round_ratio
      (** Round an integer ratio once, then apply the supplied range check.
          Defaults to nearest with ties to even. *)
  | Int_mul_div
      (** Divide the full product of two [Int]s, checking only the rounded
          quotient. *)
  | Dec_multiply  (** Full product rescaled once. *)
  | Dec_divide  (** Scaled quotient, or [DivisionByZero] for a zero divisor. *)
  | Dec_power  (** Checked repeated squaring from the low bit. *)
  | Dec_round
      (** Round a count or ratio of ticks to the requested number of places,
          then check the range. *)
  | Dec_mul_div
      (** Divide the full product and round once at the requested precision. *)
  | Dec_format
      (** Round as in [Dec_round] and write exactly that many places. *)
  | Arithmetic_result
      (** Return [Ok] or [Err] for an [Int] or [Dec] operation. *)
  | Dec_to_int
      (** Return a whole [Int] or the supplied failure, never round. *)
  | Dec_to_string
      (** [$dec_to_string(n, places)]: write a decimal already rounded to
          [places]. Omit [places] for exact digits with at least one after the
          point. *)
  | Read_dec  (** Read an exact decimal or return the supplied failure. *)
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
          then digits, for a number in the range of an [Int]. *)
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
  | Supervise
      (** [$supervise(job, failed, handlers)]: contain a request's panics. Call
          [failed] only after joining the request's jobs and cleanup. *)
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

type t
(** The helpers needed by one ES module, including any they call. *)

val create : ?locations:bool -> helper list -> t
(** Start a module with the given helpers. Enable [locations] to include source
    positions in arithmetic failures. By default no paths are embedded. *)

val use : t -> helper -> Js.expr
(** Refer to a helper, adding it to this module if needed. *)

val located : helper -> t * Common.Location.t -> Js.expr list -> Js.expr
(** Like {!use}, but call the helper and include the call site's location as a
    final argument if enabled. *)

val includes : t -> helper -> bool
(** Whether the module needs this helper, directly or indirectly. *)

val declarations : t -> Js.stmt list
(** The requested helpers and their dependencies, once in definition order. *)

val source : helper -> string
(** [source helper] is the JavaScript declaration of the helper. *)
