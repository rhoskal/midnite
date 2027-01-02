type helper =
  | In_range
  | Panic
  | Arithmetic_value
  | Int_check
  | Checked
  | Div
  | Mod
  | Power
  | Pow
  | Float_parts
  | Float_power
  | Shift_count
  | To_int
  | Round
  | Float_to_int
  | Float_to_dec
  | Float_round_to_dec
  | Float_to_string
  | Dec_scale
  | Dec_check
  | Round_ratio
  | Int_mul_div
  | Dec_multiply
  | Dec_divide
  | Dec_power
  | Dec_round
  | Dec_mul_div
  | Dec_format
  | Arithmetic_result
  | Dec_to_int
  | Dec_to_string
  | Read_dec
  | Equal_scalar
  | Equal_bytes
  | Equal_list
  | Equal_tail
  | Empty
  | Cons
  | List
  | Append
  | Bytes
  | Length
  | Offset
  | Show
  | Difference
  | Take
  | Drop
  | Split
  | Unescape
  | Space
  | Trim_start
  | Trim_end
  | Case_map
  | To_upper
  | To_lower
  | Is_int
  | Is_float
  | Compare
  | Order
  | Relation
  | Perform
  | Step
  | Serial
  | Together
  | Map_jobs
  | Race
  | Supervise
  | Pause
  | Delay
  | Ensure
  | Scheduler
  | Schedule
  | Sleep
  | Run
  | Arguments
  | Now
  | Line_reader
  | Write_line
  | Host_request
  | Env_get
  | File_kind
  | File_list
  | File_read
  | File_write
  | File_create
  | File_publish
  | Listen

let all =
  [
    In_range; Panic; Arithmetic_value; Int_check; Checked; Div; Mod; Power; Pow;
    Float_parts; Float_power; Shift_count;
    To_int; Round; Float_to_int; Float_to_dec; Float_round_to_dec; Float_to_string;
    Dec_scale; Dec_check; Round_ratio; Int_mul_div; Dec_multiply; Dec_divide; Dec_power;
    Dec_round; Dec_mul_div; Dec_format; Arithmetic_result; Dec_to_int; Dec_to_string; Read_dec;
    Equal_scalar; Equal_bytes; Equal_list; Equal_tail;
    Empty; Cons; List; Append; Bytes;
    Length; Offset; Show; Difference; Take; Drop; Split; Unescape; Space; Trim_start; Trim_end;
    Case_map; To_upper; To_lower; Is_int; Is_float; Compare; Order; Relation;
    Perform; Step; Serial; Together; Map_jobs;
    Race; Supervise; Pause; Delay; Ensure; Scheduler; Schedule; Sleep; Run;
    Arguments; Now; Line_reader; Write_line;
    Host_request; Env_get; File_kind; File_list; File_read; File_write;
    File_create; File_publish; Listen;
  ]
[@@ocamlformat "disable"]

let name helper =
  match helper with
  | In_range -> "$in_range"
  | Panic -> "$panic"
  | Arithmetic_value -> "$arithmetic_value"
  | Int_check -> "$int_check"
  | Checked -> "$checked"
  | Div -> "$div"
  | Mod -> "$mod"
  | Power -> "$power"
  | Pow -> "$pow"
  | Float_parts -> "$float_parts"
  | Float_power -> "$float_power"
  | Shift_count -> "$shift_count"
  | To_int -> "$int"
  | Round -> "$round"
  | Float_to_int -> "$float_to_int"
  | Float_to_dec -> "$float_to_dec"
  | Float_round_to_dec -> "$float_round_to_dec"
  | Float_to_string -> "$float_to_string"
  | Dec_scale -> "$dec_scale"
  | Dec_check -> "$dec_check"
  | Round_ratio -> "$round_ratio"
  | Int_mul_div -> "$int_mul_div"
  | Dec_multiply -> "$dec_multiply"
  | Dec_divide -> "$dec_divide"
  | Dec_power -> "$dec_power"
  | Dec_round -> "$dec_round"
  | Dec_mul_div -> "$dec_mul_div"
  | Dec_format -> "$dec_format"
  | Arithmetic_result -> "$arithmetic_result"
  | Dec_to_int -> "$dec_to_int"
  | Dec_to_string -> "$dec_to_string"
  | Read_dec -> "$read_dec"
  | Equal_scalar -> "$equal_scalar"
  | Equal_bytes -> "$equal_bytes"
  | Equal_list -> "$equal_list"
  | Equal_tail -> "$equal_tail"
  | Empty -> "$empty"
  | Cons -> "$cons"
  | List -> "$list"
  | Append -> "$append"
  | Bytes -> "$bytes"
  | Length -> "$length"
  | Offset -> "$offset"
  | Show -> "$show"
  | Difference -> "$difference"
  | Take -> "$take"
  | Drop -> "$drop"
  | Split -> "$split"
  | Unescape -> "$unescape"
  | Space -> "$space"
  | Trim_start -> "$trim_start"
  | Trim_end -> "$trim_end"
  | Case_map -> "$case_map"
  | To_upper -> "$to_upper"
  | To_lower -> "$to_lower"
  | Is_int -> "$is_int"
  | Is_float -> "$is_float"
  | Compare -> "$compare"
  | Order -> "$order"
  | Relation -> "$relation"
  | Perform -> "$perform"
  | Step -> "$step"
  | Serial -> "$serial"
  | Together -> "$together"
  | Map_jobs -> "$map_jobs"
  | Race -> "$race"
  | Supervise -> "$supervise"
  | Pause -> "$pause_job"
  | Delay -> "$delay"
  | Ensure -> "$ensure"
  | Scheduler -> "$scheduler"
  | Schedule -> "$schedule"
  | Sleep -> "$sleep"
  | Run -> "$run"
  | Arguments -> "$arguments"
  | Now -> "$now"
  | Line_reader -> "$line_reader"
  | Write_line -> "$write_line"
  | Host_request -> "$host_request"
  | Env_get -> "$env_get"
  | File_kind -> "$file_kind"
  | File_list -> "$file_list"
  | File_read -> "$file_read"
  | File_write -> "$file_write"
  | File_create -> "$file_create"
  | File_publish -> "$file_publish"
  | Listen -> "$listen"

let requires helper =
  match helper with
  | Is_int | Int_check | Float_to_int -> [ In_range ]
  | To_int -> [ In_range; Panic ]
  | Arithmetic_value | Shift_count -> [ Panic ]
  | Checked -> [ Int_check; Arithmetic_value ]
  | Div -> [ Int_check ]
  | Pow -> [ Int_check; Power ]
  | Float_power -> [ Float_parts ]
  | Round -> [ To_int ]
  | Read_dec | Float_to_dec -> [ Dec_check ]
  | Float_round_to_dec -> [ Float_parts; Dec_scale; Dec_round ]
  | Int_mul_div -> [ Round_ratio; Int_check ]
  | Dec_multiply | Dec_divide -> [ Dec_scale; Round_ratio; Dec_check ]
  | Dec_power -> [ Dec_scale; Dec_multiply; Dec_divide; Power ]
  | Dec_round -> [ Round_ratio; Dec_check ]
  | Dec_mul_div -> [ Dec_round ]
  | Dec_format -> [ Dec_round; Dec_to_string ]
  | Dec_to_int -> [ Dec_scale; In_range ]
  | Dec_scale | Dec_check | Round_ratio | Arithmetic_result | Dec_to_string ->
      []
  | List -> [ Empty; Cons ]
  | Append -> [ Cons ]
  | Show -> [ Float_to_string; Dec_to_string ]
  | Difference -> [ Show; Offset ]
  | Take | Drop -> [ Offset ]
  | Split -> [ List ]
  | Trim_start | Trim_end -> [ Space ]
  | To_upper | To_lower -> [ Case_map ]
  | Order -> [ Compare ]
  | Serial -> [ Step ]
  | Ensure | Scheduler -> [ Panic; Step ]
  | Map_jobs | Arguments -> [ List ]
  | Schedule | Run -> [ Scheduler ]
  | Sleep -> [ Delay ]
  | Write_line -> [ Serial ]
  | File_list -> [ Host_request; List ]
  | Listen -> [ Host_request; List; Step ]
  | Env_get | File_kind | File_read | File_write | File_create | File_publish ->
      [ Host_request ]
  | Host_request | Now | In_range | Panic | Mod | Power | Float_parts
  | Float_to_string | Equal_scalar | Equal_bytes | Equal_list | Equal_tail
  | Empty | Cons | Bytes | Length | Offset | Unescape | Space | Case_map
  | Is_float | Compare | Perform | Step | Relation | Together | Race | Supervise
  | Pause | Delay | Line_reader ->
      []

type t = { locations : bool; mutable needed : helper list }

let includes runtime helper = List.mem helper runtime.needed

let rec require runtime helper =
  if not (includes runtime helper) then begin
    runtime.needed <- helper :: runtime.needed;
    List.iter (require runtime) (requires helper)
  end

let create ?(locations = false) helpers =
  let runtime = { locations; needed = [] } in
  List.iter (require runtime) helpers;
  runtime

let use runtime helper =
  require runtime helper;
  Js.Ident (name helper)

let located helper (runtime, at) args =
  let args =
    if runtime.locations then
      args @ [ Js.String (Common.Location.to_string at) ]
    else args
  in
  Js.Call (use runtime helper, args)

let source helper =
  match helper with
  | In_range ->
      (* JavaScript compares a [number] with a [bigint] without rounding the
         bound. In particular the largest [Int] as a [number] is too big. *)
      {|function $in_range(value) {
  return -9223372036854775808n <= value && value <= 9223372036854775807n;
}
|}
  | Panic ->
      (* The operation, cleanup and scheduler can all be in different ES
         modules. A local class wouldn't identify panics across modules,
         and a host exception can have exactly the same message. *)
      {|function $panic(message, at) {
  const error = new Error(at ? message + " at " + at : message);
  error.$panic = true;
  return error;
}
|}
  | Arithmetic_value ->
      (* Success is a bigint or formatted text. Only failures are objects;
         the caller decides between a panic and a Midnite Result. *)
      {|function $arithmetic_value(answer, at) {
  if (typeof answer === "object") throw $panic(answer.message, at);
  return answer;
}
|}
  | Int_check ->
      {|function $int_check(value) {
  return $in_range(value) ? value : { error: "Overflow", message: "integer overflow" };
}
|}
  | Checked ->
      {|function $checked(value, at) {
  return $arithmetic_value($int_check(value), at);
}
|}
  | Div ->
      (* A [bigint] division rounds towards zero. For a negative quotient
         with a fraction, rounding down takes one more step. *)
      {|function $div(a, b) {
  if (b === 0n) return { error: "DivisionByZero", message: "division by zero" };
  const quotient = a / b;
  const down = (a < 0n) !== (b < 0n) && a % b !== 0n;
  return $int_check(down ? quotient - 1n : quotient);
}
|}
  | Mod ->
      (* The remainder always fits, even when the quotient does not. Adjust
         JavaScript's remainder, which takes the sign of [a], to that of [b]. *)
      {|function $mod(a, b) {
  if (b === 0n) return { error: "DivisionByZero", message: "mod by zero" };
  const remainder = a % b;
  if (remainder !== 0n && (remainder < 0n) !== (b < 0n)) {
    return remainder + b;
  }
  return remainder;
}
|}
  | Power ->
      (* The multiplication order is observable for Dec. For both types,
         stop at the first failure and never take an unused final square. *)
      {|function $power(base, exponent, answer, multiply) {
  while (exponent > 0n) {
    if (exponent % 2n !== 0n) {
      answer = multiply(answer, base);
      if (typeof answer !== "bigint") return answer;
    }
    exponent /= 2n;
    if (exponent > 0n) {
      base = multiply(base, base);
      if (typeof base !== "bigint") return base;
    }
  }
  return answer;
}
|}
  | Pow ->
      {|function $pow(base, exponent) {
  if (exponent < 0n) return { error: "NegativeExponent", message: "negative exponent" };
  return $power(base, exponent, 1n, (a, b) => $int_check(a * b));
}
|}
  | Float_parts ->
      (* A finite magnitude as m * 2^(e - 52). Normalise subnormals too,
         so every nonzero significand has exactly 53 bits. *)
      {|const $float_word = new DataView(new ArrayBuffer(8)), $float_hidden = 1n << 52n;
function $float_parts(value) {
  $float_word.setFloat64(0, value);
  const word = $float_word.getBigUint64(0);
  let m = word & ($float_hidden - 1n), e = (word >> 52n) - 1023n;
  if (e !== -1023n) return [m + $float_hidden, e];
  if (m === 0n) return [0n, 0n];
  e++;
  while (m < $float_hidden) { m <<= 1n; e--; }
  return [m, e];
}
|}
  | Float_power ->
      (* Keep the exponent exact, whether an Int or a binary fraction.
         After the cutoffs, |y| = k / 2^roots, k < 2^63 and roots <= 116.
         Round down and up at every step. Retry from the inputs until both
         endpoints round to the same binary64 word. See docs/compiler.md
         for the cutoffs and why exact midpoints terminate. *)
      {|function $float_power(x, y) {
  if (y === 0n || y === 0 || x === 1) return 1;
  if (y === 1n || y === 1) return x;
  if (y === -1n || y === -1) return 1 / x;
  if (y === 2n || y === 2) return x * x;
  if (Number.isNaN(x) || Number.isNaN(y)) return NaN;

  const a = Math.abs(x), inverse = y < 0, magnitude = inverse ? -y : y;
  const limit = (a > 1) !== inverse ? Infinity : 0;
  if (magnitude >= 9223372036854775808n) return a === 1 ? 1 : limit;
  const integer = typeof y === "bigint" || Number.isInteger(y);
  let k = integer ? BigInt(magnitude) : null, roots = 0;
  const negative = x < 0 || Object.is(x, -0);
  const sign = negative && integer && (k & 1n) ? -1 : 1;
  if (a === 0 || a === Infinity) return sign * limit;
  if (negative && !integer) return NaN;
  if (a === 1) return sign;

  if (!integer) {
    const [m, e] = $float_parts(magnitude);
    if (e < -64n) return 1;
    k = m;
    roots = Number(52n - e);
    while (!(k & 1n)) { k >>= 1n; roots--; }
  }
  const [input, exponent] = $float_parts(a);

  function endpoint(bits, up) {
    // [m, e] represents (m / unit) * 2^e, with unit <= m < twice.
    const unit = 1n << (bits - 1n), twice = unit << 1n;
    const threshold = unit * twice;
    function normalize(m, e) {
      return m === twice ? [unit, e + 1n] : [m, e];
    }
    function multiply([m, e], [v, f]) {
      const product = m * v;
      const carry = product >= threshold ? 1n : 0n;
      const drop = bits - 1n + carry;
      const bias = up ? (1n << drop) - 1n : 0n;
      return normalize((product + bias) >> drop, e + f + carry);
    }
    function root([m, e]) {
      // Make the exponent even. Newton's iteration from above stops at the floor.
      const n = m << (bits - 1n + (e & 1n));
      let s = twice;
      for (;;) {
        const next = (s + n / s) >> 1n;
        if (next >= s) break;
        s = next;
      }
      return normalize(up && s * s !== n ? s + 1n : s, e >> 1n);
    }
    const scaled = input << (bits - 53n);
    let factor = inverse
      ? normalize((threshold + (up ? scaled - 1n : 0n)) / scaled, -exponent - 1n)
      : [scaled, exponent];
    for (let i = 0; i < roots; i++) factor = root(factor);
    let result = [unit, 0n];
    for (let n = k; n; n >>= 1n) {
      if (n & 1n) result = multiply(result, factor);
      if (n > 1n) factor = multiply(factor, factor);
    }

    // Round directly to the final spacing, including below the least normal.
    const [m, e] = result;
    if (e > 1023n) return 2047n * $float_hidden;
    if (e < -1075n) return 0n;
    const scale = e < -1022n ? -1022n : e;
    const drop = bits - 53n + scale - e, half = 1n << (drop - 1n);
    const q = m >> drop, r = m - (q << drop);
    const round = r > half || (r === half && (q & 1n));
    return (scale + 1022n) * $float_hidden + q + (round ? 1n : 0n);
  }
  for (let bits = 128n; ; bits *= 2n) {
    const lower = endpoint(bits, false);
    if (lower === endpoint(bits, true)) {
      $float_word.setBigUint64(0, lower);
      return sign * $float_word.getFloat64(0);
    }
  }
}
|}
  | Shift_count ->
      (* Check before shifting: a negative count reverses a JavaScript shift,
         and a large left shift would try to build a huge [bigint]. *)
      {|function $shift_count(count, at) {
  if (count < 0n || count > 63n) {
    throw $panic("shift count must be between 0 and 63", at);
  }
  return count;
}
|}
  | To_int ->
      {|function $int(value, at) {
  if (!$in_range(value)) throw $panic("cannot convert " + value + " to an Int", at);
  return BigInt(value);
}
|}
  | Round ->
      (* [Math.round] rounds halves up, so [-2.5] would become [-2]. *)
      {|function $round(value, at) {
  return $int(value < 0 ? -Math.round(-value) : Math.round(value), at);
}
|}
  | Float_to_int ->
      {|function $float_to_int(value, some, none) {
  return Number.isInteger(value) && $in_range(value) ? some(BigInt(value)) : none;
}
|}
  | Float_to_dec ->
      (* A binary fraction has only twos in its reduced denominator, so
         it fits the scale 10^18 iff multiplying by 2^18 makes it whole.
         This shift is exact unless it overflows. Apply the remaining 5^18
         in integer arithmetic, never to the rounded decimal spelling. *)
      {|function $float_to_dec(value, some, none) {
  const units = value * 2 ** 18;
  if (!Number.isInteger(units)) return none;
  const ticks = $dec_check(BigInt(units) * 5n ** 18n);
  return typeof ticks === "bigint" ? some(ticks) : none;
}
|}
  | Float_round_to_dec ->
      (* Keep the exact ratio of ticks until [Dec_round] chooses a multiple
         of the requested step. Even rounding to whole ticks first can
         turn a near miss into a tie. *)
      {|function $float_round_to_dec(value, some, places, mode, none) {
  if (!Number.isFinite(value)) return none;
  const [m, e] = $float_parts(Math.abs(value));
  const n = (value < 0 ? -m : m) * $dec_scale;
  const ticks = e > 52n
    ? $dec_round(n << (e - 52n), places, mode)
    : $dec_round(n, places, mode, 1n << (52n - e));
  return typeof ticks === "bigint" ? some(ticks) : none;
}
|}
  | Float_to_string ->
      (* The shortest digits that read back as the same number, which is what
         [String] gives, and a [.0] after a whole number so that the text
         distinguishes it from integer text. Leave exponent form as it is. *)
      {|function $float_to_string(value) {
  if (Object.is(value, -0)) return "-0.0";
  const text = String(value);
  return Number.isInteger(value) && !text.includes("e") ? text + ".0" : text;
}
|}
  | Dec_scale -> {|const $dec_scale = 1000000000000000000n;
|}
  | Dec_check ->
      {|const $dec_limit = 1n << 127n;
function $dec_check(n) {
  if (-$dec_limit <= n && n < $dec_limit) return n;
  return { error: "Overflow", message: "decimal overflow" };
}
|}
  | Round_ratio ->
      (* Take magnitudes in the wider representation and check the signed
         result only after rounding, whether it's an Int or a count of ticks. *)
      {|function $round_ratio(n, d, check, mode = "TiesToEven") {
  if (d === 0n) return { error: "DivisionByZero", message: "division by zero" };
  const negative = (n < 0n) !== (d < 0n);
  if (n < 0n) n = -n;
  if (d < 0n) d = -d;
  let q = n / d;
  const r = n % d;
  if (mode === "Floor") {
    if (negative && r !== 0n) q++;
  } else if (mode === "Ceiling") {
    if (!negative && r !== 0n) q++;
  } else if (mode !== "Truncate") {
    const twice = r * 2n;
    if (twice > d || (twice === d && (mode === "TiesAwayFromZero" || q % 2n !== 0n))) q++;
  }
  return check(negative ? -q : q);
}
|}
  | Int_mul_div ->
      {|function $int_mul_div(n, times, over, mode) {
  return $round_ratio(n * times, over, $int_check, mode.$);
}
|}
  | Dec_multiply ->
      {|function $dec_multiply(a, b) {
  return $round_ratio(a * b, $dec_scale, $dec_check);
}
|}
  | Dec_divide ->
      {|function $dec_divide(a, b) {
  return $round_ratio(a * $dec_scale, b, $dec_check);
}
|}
  | Dec_power ->
      {|function $dec_power(base, exponent) {
  if (exponent < 0n) {
    base = $dec_divide($dec_scale, base);
    if (typeof base !== "bigint") return base;
    exponent = -exponent;
  }
  return $power(base, exponent, $dec_scale, $dec_multiply);
}
|}
  | Dec_round ->
      (* Round n/d ticks directly to a multiple of step. Checking the range
         before rescaling would miss overflow from rounding outwards. *)
      {|function $dec_round(n, places, mode, d = 1n) {
  if (places < 0n || places > 18n) {
    return { error: "InvalidPlaces", message: "decimal places must be between 0 and 18" };
  }
  const step = 10n ** (18n - places);
  return $round_ratio(n, d * step, count => $dec_check(count * step), mode.$);
}
|}
  | Dec_mul_div ->
      (* All three arguments have the same scale: the exact answer in ticks
         is n * times / over, with no intermediate division by the scale. *)
      {|function $dec_mul_div(n, times, over, places, mode) {
  return $dec_round(n * times, places, mode, over);
}
|}
  | Dec_format ->
      {|function $dec_format(n, places, mode) {
  const rounded = $dec_round(n, places, mode);
  return typeof rounded === "bigint" ? $dec_to_string(rounded, places) : rounded;
}
|}
  | Arithmetic_result ->
      {|function $arithmetic_result(answer) {
  return typeof answer === "object"
    ? { $: "Err", $0: { $: answer.error } }
    : { $: "Ok", $0: answer };
}
|}
  | Dec_to_int ->
      {|function $dec_to_int(n, some, none) {
  if (n % $dec_scale !== 0n) return none;
  const whole = n / $dec_scale;
  return $in_range(whole) ? some(whole) : none;
}
|}
  | Dec_to_string ->
      {|function $dec_to_string(n, places) {
  const digits = String(n < 0n ? -n : n).padStart(19, "0");
  const whole = (n < 0n ? "-" : "") + digits.slice(0, -18);
  const fraction = digits.slice(-18);
  if (places === undefined) return whole + "." + (fraction.replace(/0+$/, "") || "0");
  return places === 0n ? whole : whole + "." + fraction.slice(0, Number(places));
}
|}
  | Read_dec ->
      (* Validate the complete spelling, but never build a bigint with more
         than 39 digits. Only the positions of digits enter JS arithmetic. *)
      {|function $read_dec(text, some, none) {
  const parts = /^(-?)([0-9]+)(?:\.([0-9]+))?(?:[eE]([+-]?)([0-9]+))?$/.exec(text);
  if (!parts) return none;
  const [, sign, whole, fraction = "", direction, power = ""] = parts;
  const digits = (whole + fraction).replace(/^0+/, "");
  if (!digits.length) return some(0n);
  let exponent = 0;
  for (let i = 0; i < power.length; i++) {
    exponent = exponent * 10 + power.charCodeAt(i) - 48;
    if (exponent > text.length + 39) return none;
  }
  if (direction === "-") exponent = -exponent;
  const length = digits.length + 18 + exponent - fraction.length;
  if (length < 1 || length > 39) return none;
  for (let i = length; i < digits.length; i++) {
    if (digits[i] !== "0") return none;
  }
  const n = BigInt(sign + digits.slice(0, length).padEnd(length, "0"));
  return $dec_check(n) === n ? some(n) : none;
}
|}
  | Equal_scalar -> {|function $equal_scalar(a, b) {
  return a === b;
}
|}
  | Equal_bytes -> {|function $equal_bytes(a, b) {
  return a.equals(b);
}
|}
  | Equal_list ->
      (* A shared element still has to pass its own equality test. *)
      {|function $equal_list(equal, a, b) {
  while (a.$ === "::" && b.$ === "::") {
    if (!equal(a.$0, b.$0)) return false;
    a = a.$1;
    b = b.$1;
  }
  return a.$ === b.$;
}
|}
  | Equal_tail ->
      (* Only last fields pass on [turn]. A chain of final comparisons,
         possibly across modules, reuses the first caller's two slots. *)
      {|function $equal_tail(turn, equal, a, b) {
  if (turn !== undefined) {
    turn.a = a;
    turn.b = b;
    return equal;
  }
  turn = { a, b };
  while (typeof equal === "function") {
    equal = equal(turn.a, turn.b, turn);
  }
  return equal;
}
|}
  | Empty ->
      (* A list is built the way a value of a declared type is: the empty list
         is a constructor without data, [[]], and a list with a first element
         is a constructor, [::], that carries the element and the rest. *)
      {|const $empty = { $: "[]" };
|}
  | Cons ->
      {|function $cons(first, rest) {
  return { $: "::", $0: first, $1: rest };
}
|}
  | List ->
      (* Built from the last element back, in a loop: a literal can be long. *)
      {|function $list(elements) {
  let list = $empty;
  for (let index = elements.length - 1; index >= 0; index--) {
    list = $cons(elements[index], list);
  }
  return list;
}
|}
  | Append ->
      (* The left list is copied in front of the right one, which is shared.
         Both loops take the same stack whatever the length. *)
      {|function $append(left, right) {
  const elements = [];
  for (let rest = left; rest.$ === "::"; rest = rest.$1) {
    elements.push(rest.$0);
  }
  let list = right;
  for (let index = elements.length - 1; index >= 0; index--) {
    list = $cons(elements[index], list);
  }
  return list;
}
|}
  | Bytes ->
      (* The Bytes module checks octets and bounds as Ints before narrowing.
         Only fresh storage is written, and it never escapes, even through a
         JavaScript export. So slices can share storage with the original. *)
      {|class $bytes {
  #data;
  constructor(data) {
    this.$ = "$bytes";
    this.#data = data;
    Object.freeze(this);
  }

  get length() { return this.#data.length; }
  at(index) { return this.#data[Number(index)]; }

  equals(other) {
    if (this === other) return true;
    const a = this.#data, b = other.#data;
    if (a.length !== b.length) return false;
    for (let i = 0; i < a.length; i++) {
      if (a[i] !== b[i]) return false;
    }
    return true;
  }

  static pack(octets, size) {
    const data = new Uint8Array(Number(size));
    for (let i = 0; i < data.length; i++, octets = octets.$1) {
      data[i] = Number(octets.$0);
    }
    return new $bytes(data);
  }

  static read(bytes, index) {
    return BigInt(bytes.at(index));
  }

  static slice(bytes, from, until) {
    return new $bytes(bytes.#data.subarray(Number(from), Number(until)));
  }

  static #empty = new $bytes(new Uint8Array(0));

  static join(parts) {
    let size = 0;
    for (let rest = parts; rest.$ === "::"; rest = rest.$1) {
      size += rest.$0.length;
    }
    if (size === 0) return $bytes.#empty;
    // Reuse a single part only if it won't keep a larger buffer alive.
    if (parts.$1.$ === "[]" && parts.$0.#data.buffer.byteLength === size) {
      return parts.$0;
    }
    const data = new Uint8Array(size);
    let offset = 0;
    for (let rest = parts; rest.$ === "::"; rest = rest.$1) {
      const part = rest.$0.#data;
      data.set(part, offset);
      offset += part.length;
    }
    return new $bytes(data);
  }

  static #encoder = new TextEncoder();
  // Ignore the BOM's special meaning: keep an initial U+FEFF as text.
  static #decoder = new TextDecoder("utf-8", { fatal: true, ignoreBOM: true });

  static encode(text) {
    return new $bytes($bytes.#encoder.encode(text));
  }

  static decode(bytes, decoded, invalid) {
    const data = bytes.#data;
    let text;
    try {
      text = $bytes.#decoder.decode(data);
    } catch (error) {
      if (error instanceof TypeError) return invalid;
      throw error;
    }
    return decoded(text);
  }
}
|}
  | Length ->
      (* JavaScript's [length] counts units of UTF-16, and a character from
         [10000] up takes two. Walking a String with [for … of] goes character
         by character. *)
      {|function $length(text) {
  let count = 0;
  for (const _ of text) {
    count++;
  }
  return BigInt(count);
}
|}
  | Offset ->
      (* A String has no more characters than units, so a [count] that is not
         below its [length] reaches the end without a walk. *)
      {|function $offset(text, count) {
  if (count >= text.length) {
    return text.length;
  }
  let offset = 0;
  for (const char of text) {
    if (count <= 0n) {
      break;
    }
    offset += char.length;
    count--;
  }
  return offset;
}
|}
  | Show ->
      (* The type distinguishes a Char from a Float and tells us how to name
         each constructor and field. A number in a field type stands for a
         parameter of its enclosing type. Both printing and looking for a
         difference substitute the arguments in the same way. Bound the
         text while building it, not after printing every part of a value
         that might share a large subtree many times. *)
      {|function $field_type(part, type) {
  if (typeof part === "number") {
    return type[part + 1];
  }
  return typeof part === "string" ? part : part.map((p) => $field_type(p, type));
}

function $hex(byte) {
  return byte.toString(16).toUpperCase().padStart(2, "0");
}

function $byte_text(bytes, complete = false) {
  const size = bytes.length;
  const count = Math.min(size, 16);
  if (complete && count < size) return null;
  if (!size) return "<0 bytes>";
  let text = "<" + size + (size === 1 ? " byte:" : " bytes:");
  for (let i = 0; i < count; i++) text += " " + $hex(bytes.at(i));
  return text + (count < size ? " …>" : ">");
}

function $literal(value, type) {
  if (type === "Int") {
    return String(value);
  }
  if (type === "Dec") {
    return $dec_to_string(value);
  }
  if (type === "Float") {
    return $float_to_string(value);
  }
  if (type === "Bool") {
    return value ? "True" : "False";
  }
  if (type === "String") {
    const escapes = { '"': '\\"', "\\": "\\\\", "\n": "\\n", "\t": "\\t", "\r": "\\r" };
    const escape = (character) =>
      escapes[character] ??
      "\\u{" + character.charCodeAt(0).toString(16).toUpperCase() + "}";
    return '"' + value.replace(/["\\\x00-\x1f\x7f]/g, escape) + '"';
  }
  if (type === "Char") {
    const escapes = { "'": "\\'", "\\": "\\\\", "\n": "\\n", "\t": "\\t", "\r": "\\r" };
    const character = String.fromCodePoint(value);
    const control = value < 0x20 || value === 0x7f;
    return (
      "'" +
      (escapes[character] ??
        (control ? "\\u{" + value.toString(16).toUpperCase() + "}" : character)) +
      "'"
    );
  }
  return type === "Function" ? "<function>" : "<value>";
}

function $show(value, type, types, limit = Infinity) {
  const pieces = [];
  function write(text) {
    if (text.length > limit) return false;
    limit -= text.length;
    pieces.push(text);
    return true;
  }
  function visit(value, type) {
    if (type === "Bytes") {
      const text = $byte_text(value, limit !== Infinity);
      return text !== null && write(text);
    }
    if (typeof type === "string") {
      // Don't even escape an entire string that cannot fit.
      if (type === "String" && value.length > limit) return false;
      return write($literal(value, type));
    }
    if (type[0] === "List") {
      if (!write("[")) return false;
      for (let rest = value; rest.$ === "::"; rest = rest.$1) {
        if (rest !== value && !write(", ")) return false;
        if (!visit(rest.$0, type[1])) return false;
      }
      return write("]");
    }
    const constructors = types[type[0]];
    if (typeof constructors === "string") return write(constructors);
    const [written, parts, names] = constructors[value.$];
    if (!write(written)) return false;
    if (!parts.length) return true;
    for (let i = 0; i < parts.length; i++) {
      if (!write(i ? ", " : "(")) return false;
      if (names && !write(names[i] + " = ")) return false;
      if (!visit(value["$" + i], $field_type(parts[i], type))) return false;
    }
    return write(")");
  }
  return visit(value, type) ? pieces.join("") : null;
}
|}
  | Difference ->
      (* Equality has already been decided. For two large values, look for
         a useful public difference, not a second verdict. Limit the work
         even for a deliberately constructed Different with two identical,
         heavily shared values. Neither traversal opens an imported opaque
         value. A local type with its own equality can be displayed here,
         but a difference in its representation proves nothing. *)
      {|function $excerpt(text, start = 0, count = 256n) {
  const rest = text.slice(start);
  const stop = $offset(rest, count);
  return (start ? "…" : "") + $literal(rest.slice(0, stop), "String") +
    (stop < rest.length ? "…" : "");
}

function $difference(left, right, type, types) {
  const small = (value, type) => $show(value, type, types, 256);
  const first = small(left, type);
  const second = small(right, type);
  if (first !== null && second !== null) return [first, second];

  function brief(value, type) {
    const text = small(value, type);
    if (text !== null) return text;
    if (type === "String") return $excerpt(value, 0, 48n);
    if (type === "Bytes") return $byte_text(value);
    if (type[0] === "List") return "[…]";
    const constructors = types[type[0]];
    if (typeof constructors === "string") return constructors;
    return constructors[value.$][0] + "(…)";
  }

  const path = [];
  const maxDepth = 24;
  let remaining = 1_000_000;
  function find(a, b, type, depth) {
    if (--remaining < 0 || depth > maxDepth) return null;
    if (typeof type === "string") {
      if (a === b || type === "Function" || type === "Unknown") return null;
      if (type === "Bytes") {
        let index = 0;
        const end = Math.min(a.length, b.length);
        while (index < end && a.at(index) === b.at(index)) {
          if (--remaining < 0) return null;
          index++;
        }
        if (index === a.length && index === b.length) return null;
        path.push("byte index " + index);
        const byte = (s) => index === s.length ? "<end of bytes>" : "0x" + $hex(s.at(index));
        return [byte(a), byte(b)];
      }
      const x = small(a, type);
      const y = small(b, type);
      if (x !== null && y !== null) return [x, y];
      // Only strings can have large literals. Count characters, not UTF-16 units.
      let index = 0, offset = 0;
      for (const char of a) {
        if (!b.startsWith(char, offset)) break;
        offset += char.length;
        index++;
      }
      path.push("character index " + index);
      const suffix = (s) => offset === s.length ? "<end of string>" : $excerpt(s, offset, 48n);
      return [suffix(a), suffix(b)];
    }
    if (type[0] === "List") {
      const head = (xs) => xs.$ === "[]" ? "<end of list>" : brief(xs.$0, type[1]);
      for (let i = 0; remaining > 0; i++) {
        if (a.$ === "[]" && b.$ === "[]") return null;
        const found = a.$ !== b.$
          ? [head(a), head(b)]
          : find(a.$0, b.$0, type[1], depth + 1);
        if (found) {
          path.push("list index " + i);
          return found;
        }
        a = a.$1;
        b = b.$1;
      }
      return null;
    }
    const constructors = types[type[0]];
    if (typeof constructors === "string" || constructors.$whole) return null;
    if (a.$ !== b.$) return [brief(a, type), brief(b, type)];
    const [written, parts, names] = constructors[a.$];
    for (let i = 0; i < parts.length && remaining > 0; i++) {
      const found = find(a["$" + i], b["$" + i], $field_type(parts[i], type), depth + 1);
      if (found) {
        path.push(names ? "field " + names[i] : written + " argument " + (i + 1));
        return found;
      }
    }
    return null;
  }
  const found = find(left, right, type, 0);
  if (!found) return [brief(left, type), brief(right, type)];
  if (path.length) found.push(path.reverse().join(" → "));
  return found;
}
|}
  | Take ->
      {|function $take(text, count) {
  return text.slice(0, $offset(text, count));
}
|}
  | Drop ->
      {|function $drop(text, count) {
  return text.slice($offset(text, count));
}
|}
  | Split ->
      (* JavaScript's own [split] finds a separator where it would be found by
         characters, since neither String holds half of one. The empty
         separator is the exception: JavaScript cuts between two units there
         and leaves out the two ends, and Midnite finds it before every
         character and at the end. Spreading a String goes character by
         character. *)
      {|function $split(text, separator) {
  return $list(separator === "" ? ["", ...text, ""] : text.split(separator));
}
|}
  | Unescape ->
      (* Decode one component, not a URL. [decodeURIComponent] checks both
         the escapes and the UTF-8 they encode. Don't catch a callback error. *)
      {|function $unescape(text, decoded, invalid) {
  let value;
  try {
    value = decodeURIComponent(text);
  } catch (error) {
    if (error instanceof URIError) return invalid;
    throw error;
  }
  return decoded(value);
}
|}
  | Space ->
      (* The 25 characters that are white space in Midnite, which are the ones
         that [Char.whitespace?] says. Each is one unit of UTF-16. JavaScript's
         own [trim] goes by another list. *)
      {|function $space(unit) {
  return unit <= 255
    ? (9 <= unit && unit <= 13) || unit === 32 || unit === 133 || unit === 160
    : unit === 5760 || (8192 <= unit && unit <= 8202) || unit === 8232 || unit === 8233 || unit === 8239 || unit === 8287 || unit === 12288;
}
|}
  | Trim_start ->
      {|function $trim_start(text) {
  let start = 0;
  while (start < text.length && $space(text.charCodeAt(start))) {
    start++;
  }
  return text.slice(start);
}
|}
  | Trim_end ->
      {|function $trim_end(text) {
  let end = text.length;
  while (end > 0 && $space(text.charCodeAt(end - 1))) {
    end--;
  }
  return text.slice(0, end);
}
|}
  | Case_map ->
      (* Expand just the requested mappings, once at module initialisation. *)
      Printf.sprintf
        {|/*!
%s*/
function $case_map(ranges) {
  const map = new Map();
  for (const [first, last, step, change] of ranges) {
    for (let code = first; code <= last; code += step) {
      const mapped = typeof change === "number" ? String.fromCodePoint(code + change) : change;
      map.set(String.fromCodePoint(code), mapped);
    }
  }
  return map;
}
|}
        Case_tables.license
  | To_upper ->
      Printf.sprintf
        {|const $upper = $case_map(%s);

function $to_upper(text) {
  let result = "";
  for (const char of text) {
    result += $upper.get(char) ?? char;
  }
  return result;
}
|}
        Case_tables.upper
  | To_lower ->
      (* Final_Sigma is the only context rule in default casing. Look on both
         sides in the original text, skipping Case_Ignorable even when also
         Cased. A lookahead cannot reach past another sigma, so the whole
         walk is linear. *)
      Printf.sprintf
        {|const $lower = $case_map(%s);
const $cased = %s;
const $case_ignorable = %s;

function $to_lower(text) {
  const hasSigma = text.includes("Σ");
  let afterCased = false;
  let end = 0;
  let result = "";
  for (const char of text) {
    end += char.length;
    if (char === "Σ" && afterCased && !beforeCased(end)) {
      result += "ς";
    } else {
      result += $lower.get(char) ?? char;
    }
    if (hasSigma && !$case_ignorable.test(char)) {
      afterCased = $cased.test(char);
    }
  }
  return result;

  function beforeCased(offset) {
    while (offset < text.length) {
      const char = String.fromCodePoint(text.codePointAt(offset));
      if (!$case_ignorable.test(char)) return $cased.test(char);
      offset += char.length;
    }
    return false;
  }
}
|}
        Case_tables.lower Case_tables.cased Case_tables.case_ignorable
  | Is_int ->
      (* [BigInt] takes white space and prefixes. Check decimal digits only,
         at most 19 apart from leading zeros, before asking it to read them. *)
      {|function $is_int(text) {
  return /^-?0*[0-9]{1,19}$/.test(text) && $in_range(BigInt(text));
}
|}
  | Is_float ->
      (* [Number] gives an infinity for a number beyond the largest Float. *)
      {|function $is_float(text) {
  return /^-?[0-9]+(\.[0-9]+)?([eE][+-]?[0-9]+)?$/.test(text) && Number.isFinite(Number(text));
}
|}
  | Compare ->
      (* Two numbers, or two strings. A [NaN] comes neither before nor after
         anything and is not equal to it, and the answer is then a [NaN] too,
         which is neither below zero nor above it nor zero.

         Two strings are walked to the first unit in which they differ. Where
         that unit starts a character, [codePointAt] reads the whole character,
         and where it is the second half of one, the first halves were the
         same, so the halves are in the order of the characters. *)
      {|function $compare(a, b) {
  if (typeof a !== "string") {
    return a < b ? -1 : a > b ? 1 : a === b ? 0 : NaN;
  }
  const length = Math.min(a.length, b.length);
  for (let index = 0; index < length; index++) {
    if (a.charCodeAt(index) !== b.charCodeAt(index)) {
      return a.codePointAt(index) - b.codePointAt(index);
    }
  }
  return a.length - b.length;
}
|}
  | Order ->
      (* The primitive implementation of [Order.compare] puts NaNs last. *)
      {|const $less = { $: "Less" };
const $tie = { $: "Equal" };
const $greater = { $: "Greater" };

function $order(a, b) {
  if (a !== a) return b !== b ? $tie : $greater;
  if (b !== b) return $less;
  const difference = $compare(a, b);
  return difference < 0 ? $less : difference > 0 ? $greater : $tie;
}
|}
  | Relation ->
      (* Only a primitive NaN is unordered by the operators. A declared type
         can give a perfectly good order to values that contain one. *)
      {|function $relation(compare, a, b) {
  if (a !== a || b !== b) return NaN;
  const order = compare(a, b).$;
  return order === "Less" ? -1 : order === "Greater" ? 1 : 0;
}
|}
  | Perform ->
      (* The group is handled as a whole. Its branches run outside the
         answering frame, even when the search passed other frames first. *)
      {|function $perform(handlers, group, operation, ...args) {
  for (let frame = handlers; frame; frame = frame.parent) {
    if (Object.hasOwn(frame.groups, group)) {
      const answer = frame.groups[group][operation];
      return answer(...args, frame.parent);
    }
  }
  throw new Error("no handler for effect group `" + group + "`");
}
|}
  | Step ->
      (* A yield in generated code does not itself give up a turn. Most
         calls return an ordinary Midnite value. Only a runtime request
         (no Midnite value has a [$wait] field) takes the unfinished caller
         with it. The innermost caller attaches itself first. *)
      {|function $step(frame, value, error) {
  let step = error ? frame.throw(error) : frame.next(value);
  while (!step.done) {
    const result = step.value;
    if (result?.$wait) {
      (result.frames ??= []).push(frame);
      return result;
    }
    step = frame.next(result);
  }
  return step.value;
}
|}
  | Serial ->
      (* One queue for all the groups of a stateful handler, not one per
         operation. Take the snapshot only after admission. Unwinding a
         queued or active call removes its ticket, even on cancellation. *)
      {|function $serial() {
  const turns = new Set();
  return answer => (...args) => {
    if (!turns.size) {
      const result = answer(...args);
      if (!result?.$wait) return result;
      return hold(result);
    }
    return hold();

    function hold(pending) {
      return $step((function* () {
        const ticket = {};
        const first = () => turns.values().next().value;
        turns.add(ticket);
        try {
          if (pending) return yield pending;
          yield { $wait: "turn", start(done) {
            ticket.wake = done;
            if (first() === ticket) done();
            return () => true;
          } };
          return yield answer(...args);
        } finally {
          const owner = first() === ticket;
          turns.delete(ticket);
          if (owner) first()?.wake?.();
        }
      })());
    }
  };
}
|}
  | Together ->
      {|function $together(left, right, combine, handlers) {
  return { $wait: "both", left, right, handlers, finish: xs => combine(xs[0], xs[1]) };
}
|}
  | Map_jobs ->
      {|function $map_jobs(list, f, limit, handlers) {
  return { $wait: "map", list, f, limit: limit < 1n ? 1n : limit, handlers, finish: $list };
}
|}
  | Race ->
      {|function $race(left, right, handlers) {
  return { $wait: "race", left, right, handlers };
}
|}
  | Supervise ->
      {|function $supervise(job, failed, handlers) {
  return { $wait: "supervise", job, failed, handlers };
}
|}
  | Pause ->
      {|function $pause_job(value) {
  return { $wait: "ready", value };
}
|}
  | Delay ->
      {|function $delay(milliseconds, value) {
  return { $wait: "timer", milliseconds, value };
}
|}
  | Ensure ->
      (* Cleanup starts in the same handlers. If it parks, its pending
         work gets a protected lifetime of its own. Keep the original
         failure even if cancellation arrives during that cleanup. *)
      {|function $ensure(job, cleanup, handlers) {
  return $step((function* () {
    let value, failure;
    try {
      value = yield job(handlers);
    } catch (error) {
      failure = error;
    }
    try {
      const end = cleanup(handlers);
      if (end?.$wait) yield { $wait: "cleanup", end, failure };
    } catch (error) {
      // Only defects are Errors. A cancellation during cleanup must not
      // hide an earlier defect, or the failure of cleanup itself.
      if (!(failure instanceof Error)) throw error;
      if (!(error instanceof Error)) throw failure;
      const message = failure.message + "; during cleanup: " + error.message;
      throw failure.$panic && error.$panic ? $panic(message) : new Error(message);
    }
    if (failure) throw failure;
    return value;
  })());
}
|}
  | Scheduler ->
      (* Each invocation owns a queue. The task carrying the continuation
         is independent of handler lookup: an answer can forward to a
         parent frame without changing whose wait it is. Neither a task
         nor a continuation is a value in Midnite. *)
      {|function $scheduler(job, timer, notify) {
  const stopped = Symbol();
  const ready = [], stopping = [];
  let head = 0, pendingHosts = 0, outcome;

  function enqueue(task, value, error, take) {
    task.interrupt = null;
    ready.push({ task, value, error, take });
    notify();
  }

  function start(owner, run, finish) {
    const task = { owner, run, finish, stack: [], cancelled: false };
    enqueue(task);
    return task;
  }

  // A group can own another group at arbitrary depth. Walk the tree
  // without recursing, before any of the jobs can resume.
  function cancel(task) {
    if (task.cancelled) return;
    task.cancelled = true;
    stopping.push(task);
    if (stopping.length === 1) {
      for (const current of stopping) current.interrupt?.();
      stopping.length = 0;
    }
  }

  // Close enclosing groups as soon as a defect is known, before cleanup.
  // Panics stop at the nearest supervisor. A host fault during cleanup
  // must still cross the groups already closing and reach the root.
  // The errors themselves travel back on joining, not on cancellation.
  function stopPeers(task, error) {
    if (!error || error === stopped) return;
    const failure = error.$panic ? "panic" : "fatal";
    for (let child = task; child.owner; child = child.owner) {
      if (child.supervised && failure === "panic") break;
      const owner = child.owner;
      if (owner.failing === failure || owner.failing === "fatal") break;
      owner.failing = failure;
      cancel(owner);
    }
  }

  // A slot belongs to a child until its entire subtree and cleanup have
  // finished. Closing forbids new admissions; only an empty group wakes
  // its parent. An Err or None is just another answer.
  function group(parent, request) {
    const active = new Set(), answers = [], failures = [];
    const { handlers, limit = 2 } = request;
    let index = 0, closing = false, winner;

    function close() {
      if (closing) return;
      closing = true;
      for (const child of active) cancel(child);
    }

    function fill() {
      while (!closing && active.size < limit) {
        let run;
        if (request.$wait === "map") {
          if (request.list.$ === "[]") break;
          const item = request.list.$0;
          request.list = request.list.$1;
          run = () => request.f(item, handlers);
        } else {
          if (index === 2) break;
          const job = index === 0 ? request.left : request.right;
          run = () => job(handlers);
        }
        const slot = index++;
        active.add(start(parent, run, (child, value, error) => {
          active.delete(child);
          if (error && error !== stopped) {
            failures.push({ slot, error });
          } else if (!closing) {
            if (request.$wait === "race") {
              winner = value;
              close();
            } else {
              answers[slot] = value;
            }
          }
          fill();
        }));
      }
      if (active.size) return;
      let failure = failures[0]?.error;
      if (failures.length > 1) {
        const message = failures.map(({ slot, error }) =>
          `job ${slot + 1}: ${error.message}`).join("; ");
        failure = failures.every(({ error }) => error.$panic) ? $panic(message) : new Error(message);
      }
      enqueue(parent, closing ? winner : request.finish(answers), failure);
    }

    parent.interrupt = close;
    fill();
  }

  // No interrupt on the parent. A timeout within protected work still
  // has its own, cancellable children.
  function protect(task, run) {
    task.interrupt = null;
    start(task, run, (_, value, error) => enqueue(task, value, error));
  }

  function park(task, request) {
    const frames = request.frames;
    if (frames) {
      for (let i = frames.length - 1; i >= 0; i--) task.stack.push(frames[i]);
      request.frames = undefined;
    }
    switch (request.$wait) {
      case "both": case "map": case "race": return group(task, request);
      case "ready": return enqueue(task, request.value);
      case "supervise": {
        const { job, failed, handlers } = request;
        const child = start(task, () => job(handlers), (_, value, error) => {
          if (!error?.$panic) return enqueue(task, value, error);
          // The subtree has joined. Report even if the client has gone.
          protect(task, () => failed(error.message, handlers));
        });
        child.supervised = true;
        task.interrupt = () => cancel(child);
        return;
      }
      case "cleanup":
        stopPeers(task, request.failure);
        return protect(task, () => request.end);
    }
    // A provider can wake immediately, when interrupted, or later. A
    // non-revocable operation retains ownership until acknowledgement.
    const external = request.$wait !== "turn";
    if (external) pendingHosts++;
    let pending = true;
    function wake(value, error, take) {
      if (!pending) return;
      pending = false;
      if (external) pendingHosts--;
      enqueue(task, value, error, take);
    }
    try {
      const withdraw = request.$wait === "timer"
        ? timer(request.milliseconds, () => wake(request.value))
        : request.start(wake);
      if (pending && withdraw) task.interrupt = () => {
        if (withdraw()) wake();
      };
    } catch (error) {
      wake(undefined, error);
    }
  }

  function step() {
    if (head === ready.length) return false;
    let { task, value, error, take } = ready[head];
    ready[head++] = undefined; // Release even a large file answer now.
    if (head === ready.length) {
      head = ready.length = 0;
    } else if (head >= 1024 && head * 2 >= ready.length) {
      ready.splice(0, head);
      head = 0;
    }
    // A line offered to a ready task belongs to the input buffer until
    // this point. If cancelled in the queue, give it to the next reader.
    if (take) value = take(task.cancelled);
    if (task.cancelled) error ??= stopped;
    // No recursive continuation calls: a parked chain unwinds iteratively.
    while (task.run || task.stack.length) {
      try {
        if (task.run) {
          const run = task.run;
          task.run = null;
          if (error) break;
          value = run();
        } else {
          value = $step(task.stack.pop(), value, error);
          error = undefined;
        }
      } catch (problem) {
        error = problem;
        continue;
      }
      if (value?.$wait) {
        park(task, value);
        return true;
      }
    }
    stopPeers(task, error);
    task.finish(task, value, error);
    return true;
  }

  const root = start(null, job, (_, value, error) => { outcome = { value, error }; });
  return {
    step,
    cancel() { cancel(root); },
    get interrupted() { return outcome?.error === stopped; },
    get waiting() { return pendingHosts > 0; },
    get done() { return !!outcome; },
    result() {
      if (outcome.error) throw outcome.error;
      return outcome.value;
    }
  };
}
|}
  | Schedule ->
      (* The closed interpreter never reads a clock. Timers with equal
         deadlines wake in registration order, the iteration order of Set. *)
      {|function $schedule(job) {
  let now = 0n;
  const timers = new Set();
  function timer(ms, wake) {
    // No need to wait for quiescence if the timer is due already.
    if (ms <= 0n) return wake();
    const item = { at: now + ms, wake };
    timers.add(item);
    return () => timers.delete(item);
  }
  const tasks = $scheduler(job, timer, () => {});
  while (!tasks.done) {
    if (tasks.step()) continue;
    if (!timers.size) throw new Error("the simulated jobs are waiting for one another");
    let next;
    for (const item of timers) {
      if (next === undefined || item.at < next) next = item.at;
    }
    now = next;
    for (const item of timers) {
      if (item.at === now) {
        timers.delete(item);
        item.wake();
      }
    }
  }
  return tasks.result();
}
|}
  | Sleep ->
      {|function $sleep(milliseconds) {
  return $delay(milliseconds, $Unit.Unit);
}
|}
  | Run ->
      (* Give the host an actual event-loop turn even with a permanently
         ready queue. Chain long delays instead of letting Node truncate
         them to a millisecond. *)
      {|async function $run(job, manage) {
  function timer(ms, wake) {
    const millisecond = 1000000n, maxDelay = 2147483647n;
    const deadline = process.hrtime.bigint() + ms * millisecond;
    let id;
    function check() {
      const left = deadline - process.hrtime.bigint();
      if (left <= 0n) return wake();
      const delay = (left + millisecond - 1n) / millisecond;
      id = setTimeout(check, Number(delay > maxDelay ? maxDelay : delay));
    }
    check();
    return () => { clearTimeout(id); return true; };
  }
  let resume;
  const tasks = $scheduler(job, timer, () => {
    if (resume) {
      resume();
      resume = undefined;
    }
  });
  // The launcher owns terminal signals. Only this runner can unwind the
  // root; doing so must not look like an ordinary exit to Midnite code.
  const port = $worker.parentPort;
  const drain = manage?.(tasks.cancel);
  // A stop may have arrived before even the first turn of the action.
  function signal(message) {
    if (message === "cancel") tasks.cancel();
    if (message === "drain") drain();
  }
  signal(await new Promise(resolve => {
    port.once("message", resolve);
    port.postMessage(null);
  }));
  port.on("message", signal);
  port.unref();
  try {
    let turns = 0;
    while (!tasks.done) {
      if (!tasks.step()) {
        if (!tasks.waiting) throw new Error("the jobs are waiting for one another");
        await new Promise(resolve => { resume = resolve; });
      } else if (++turns % 256 === 0) {
        await new Promise(resolve => setImmediate(resolve));
      }
    }
    return tasks.interrupted ? $Cli.Success : tasks.result();
  } finally {
    port.off("message", signal);
  }
}
|}
  | Arguments ->
      {|const $argv = $list($worker.workerData.args);
function $arguments() {
  return $argv;
}
|}
  | Now -> {|function $now() {
  return BigInt(Date.now());
}
|}
  | Line_reader ->
      (* A worker's process.stdin is not the command's input. Use readiness
         for pipes and terminals: even an asynchronous fs.read can keep a
         worker alive forever after the last waiter has gone. Only the host
         reader owns bytes, including an incomplete character or CRLF. *)
      {|function $line_reader() {
  const utf8 = new TextDecoder("utf-8", { fatal: true, ignoreBOM: true });
  const waiting = new Set(), parts = [];
  let input, ended, offered, unread = Buffer.alloc(0);

  function open() {
    const stat = $fs.fstatSync(0);
    if (stat.isFIFO() || stat.isSocket()) {
      input = new $net.Socket({ fd: 0, readable: true, writable: false });
    } else if ($tty.isatty(0)) {
      input = new $tty.ReadStream(0);
    } else {
      input = $fs.createReadStream(null, { fd: 0, autoClose: false });
    }
    input.on("readable", pump);
    input.on("end", () => { ended = $Console.EndOfInput; pump(); });
    input.on("error", () => { ended = $Console.ReadFailed; pump(); });
  }

  function line(bytes) {
    try {
      return $Result.Ok(utf8.decode(bytes));
    } catch (error) {
      if (error.code !== "ERR_ENCODING_INVALID_ENCODED_DATA") throw error;
      return $Result.Err($Console.InvalidUtf8);
    }
  }

  function pump() {
    if (!waiting.size) {
      if (!ended && !input.destroyed) input.unref?.();
      return;
    }
    if (offered) return;
    while (true) {
      const end = unread.indexOf(10);
      if (end !== -1) {
        parts.push(unread.subarray(0, end));
        unread = unread.subarray(end + 1);
        const bytes = Buffer.concat(parts);
        offered = line(bytes.at(-1) === 13 ? bytes.subarray(0, -1) : bytes);
        break;
      }
      if (unread.length) parts.push(unread);
      unread = input.read() ?? Buffer.alloc(0);
      if (unread.length) continue;
      if (!ended) return;
      offered = parts.length && ended === $Console.EndOfInput
        ? line(Buffer.concat(parts)) : $Result.Err(ended);
      break;
    }
    parts.length = 0;
    deliver();
  }

  function deliver() {
    const first = waiting.values().next().value;
    first(undefined, undefined, cancelled => {
      waiting.delete(first);
      const result = offered;
      if (!cancelled) offered = undefined;
      if (offered && waiting.size) deliver();
      else pump();
      return result;
    });
  }

  return () => ({ $wait: "io", start(done) {
    if (!input) open();
    if (!ended && !input.destroyed) input.ref?.();
    waiting.add(done);
    if (offered && waiting.size === 1) deliver();
    else pump();
    return () => {
      waiting.delete(done);
      pump();
      return true;
    };
  } });
}
|}
  | Write_line ->
      (* Serialize whole lines independently of input. A queued write can
         be withdrawn; once started, drain it before releasing the turn.
         A partial write can split a character, so keep the byte offset. *)
      {|const $write_line = $serial()(text => ({ $wait: "io", start(done) {
  const bytes = Buffer.from(text + "\n");
  let offset = 0;
  function write() {
    $fs.write(1, bytes, offset, bytes.length - offset, null, (error, count) => {
      if (error) {
        if (error.code === "EINTR") return write();
        if (error.code === "EAGAIN" || error.code === "EWOULDBLOCK") {
          return setTimeout(write, 1);
        }
        const closed = error.code === "EPIPE" || error.code === "EBADF";
        return done($Result.Err(closed ? $Console.OutputClosed : $Console.WriteFailed));
      }
      if (!count) return done($Result.Err($Console.WriteFailed));
      offset += count;
      if (offset < bytes.length) write();
      else done($Result.Ok($Unit.Unit));
    });
  }
  write();
} }));
|}
  | Host_request ->
      (* The grants stay in [Request_host]. One private connection, a bounded
         window of requests with distinct IDs, and one reply per admission.
         A queued request can be withdrawn. Once sent, even a cancelled
         request owns its slot until the host has finished using the grant. *)
      {|function $host_channel(fd, disconnected) {
  const socket = new $net.Socket({ fd, readable: true, writable: true });
  socket.unref(); // Only requests in flight should keep the runner alive.
  const waiting = new Set(), active = new Map();
  const slots = [0, 1, 2, 3];
  let failure;

  function send() {
    while (waiting.size && slots.length) {
      const job = waiting.values().next().value;
      waiting.delete(job);
      const id = slots.pop();
      active.set(id, job);
      const header = Buffer.alloc(13);
      header.writeInt32BE(id);
      header[4] = job.operation.charCodeAt(0);
      header.writeInt32BE(Buffer.byteLength(job.name), 5);
      header.writeInt32BE(Buffer.byteLength(job.contents), 9);
      socket.ref();
      socket.cork();
      socket.write(header);
      socket.write(job.name);
      socket.write(job.contents);
      socket.uncork();
    }
    if (!active.size) socket.unref();
  }

  function stop() {
    if (failure) return;
    failure = new Error("the host stopped responding");
    socket.destroy();
    disconnected?.();
    for (const job of active.values()) job.done(undefined, failure);
    for (const job of waiting) job.done(undefined, failure);
    active.clear();
    waiting.clear();
  }

  // Neither the header nor the body need arrive in one piece. A zero
  // length body is a successful write, empty text or empty listing.
  const header = Buffer.alloc(8);
  let id, length, part = header, offset = 0;
  socket.on("error", stop);
  socket.on("end", stop);
  socket.on("close", stop);
  socket.on("data", bytes => {
    let pos = 0;
    while (pos < bytes.length) {
      const n = bytes.copy(part, offset, pos);
      pos += n;
      offset += n;
      if (offset < part.length) return;
      offset = 0;
      if (part === header) {
        id = header.readInt32BE();
        if (!active.has(id)) return stop();
        length = header.readInt32BE(4);
        part = Buffer.alloc(Math.abs(length));
        if (length) continue;
      }
      const text = part.toString("utf8");
      part = header;
      const job = active.get(id);
      active.delete(id);
      slots.push(id);
      job.done(length < 0 ? $Result.Err(job.error(text)) : $Result.Ok(job.decode(text)));
      send();
    }
  });
  return job => {
    if (failure) throw failure;
    waiting.add(job);
    send();
    return () => waiting.delete(job);
  };
}

let $submit;
function $host_request(operation, name, contents, decode, error) {
  const fd = $worker.workerData.channel;
  if (!Number.isInteger(fd) || fd < 3) return $Result.Err(error("Denied"));
  return { $wait: "io", start(done) {
    $submit ??= $host_channel(fd);
    return $submit({ operation, name, contents, decode, error, done });
  } };
}
|}
  | Env_get ->
      {|function $env_get(name) {
  return $host_request("E", name, "", text => text, reason => $Env[reason](name));
}
|}
  | File_kind ->
      {|function $file_kind(path) {
  return $host_request("K", path, "", kind => $File[kind], reason => $File[reason](path));
}
|}
  | File_list ->
      {|function $file_list(directory) {
  return $host_request("L", directory, "",
    names => $list(names === "" ? [] : names.split("\0")), reason => $File[reason](directory));
}
|}
  | File_read ->
      {|function $file_read(path) {
  return $host_request("R", path, "", text => text, reason => $File[reason](path));
}
|}
  | File_write ->
      {|function $file_write(path, contents) {
  return $host_request("W", path, contents, () => $Unit.Unit, reason => $File[reason](path));
}
|}
  | File_create | File_publish ->
      Printf.sprintf
        {|function %s(path, contents) {
  return $host_request("%s", path, contents, () => $Unit.Unit, reason =>
    reason === "AlreadyExists" ? $File.AlreadyExists(path) : $File.CannotCreate($File[reason](path)));
}
|}
        (name helper)
        (if helper = File_create then "C" else "P")
  | Listen ->
      (* Only this adapter crosses between the host and the representations
         of Http and Http.Server. The transport and the slots never call
         Midnite application code. [send] initiates a bounded write and the
         protected [release] joins it, even on cancellation. *)
      Http_host.source
      ^ {|
function $decodeRequest(method, target, raw) {
  const parsed = $Http.parse_target($Http.parse_method(method), target);
  if (parsed.$ === "Err") return parsed.$0.$ === "TargetTooLong" ? 414 : 400;
  const lines = [];
  for (let i = 0; i < raw.length; i += 2) lines.push($Pair.Pair(raw[i], raw[i + 1]));
  const headers = $Http.headers($list(lines));
  if (headers.$ === "Err") return 400;
  const request = parsed.$0;
  return body => $Http.Request(request.$0, request.$1, request.$2, headers.$0, body);
}

function $encodeResponse(response, maxFields, maxBytes) {
  const fields = $Http.fields(response.$1), headers = [];
  let bytes = 0;
  for (let rest = fields; rest.$ === "::"; rest = rest.$1) {
    const { $0: name, $1: value } = rest.$0;
    bytes += name.length + value.length + 4;
    if (bytes > maxBytes) return { error: "response headers exceed the size limit" };
    if (headers.length >= 2 * maxFields) return { error: "too many response headers" };
    headers.push(name, value);
  }
  // A record update can reuse request headers, including framing fields.
  if ($Http.response_headers(fields).$ === "Err") return { error: "invalid response headers" };
  return { status: Number($Http.code(response.$0)), headers, body: response.$2 };
}

const $listeners = new Set();
let $draining = false;
function $manageListeners(cancel) {
  // Watch the grant holder for the whole command, even before the first
  // bind. Losing it is cancellation, not a request for a graceful drain.
  const fd = $worker.workerData.channel;
  if (Number.isInteger(fd) && fd >= 3) $submit = $host_channel(fd, cancel);
  return () => {
    $draining = true;
    if (!$listeners.size) return cancel();
    for (const server of $listeners) server.drain();
  };
}

function $listen(settings, listener, slot) {
  const api = $Http$Server, ok = $Result.Ok($Unit.Unit);
  const endpoint = settings.$0 + ":" + settings.$1;
  const limits = {
    connections: Number(settings.$2), active: Number(settings.$3),
    input: Number(settings.$4), output: Number(settings.$5),
    head: Number(settings.$6), body: Number(settings.$7),
    application: Number(settings.$8), write: Number(settings.$9),
  };
  const service = serving(Number(settings.$10));
  const io = start => ({ $wait: "io", start });
  function outcome(reason) {
    switch (reason) {
      case undefined: return ok;
      case "EADDRINUSE": return $Result.Err(api.AddressInUse(endpoint));
      case "EACCES": case "EADDRNOTAVAIL": return $Result.Err(api.AddressUnavailable(endpoint));
      case "DrainTimedOut": return $Result.Err(api.DrainTimedOut);
      default: return $Result.Err(api.ListenFailed(endpoint));
    }
  }
  function start() {
    return $step((function* () {
      const grant = yield $host_request("B", endpoint, "", value => value,
        reason => reason === "Denied" ? api.Denied(endpoint) : api.InvalidSettings("address"));
      if (grant.$ === "Err" || $draining || $listeners.size >= 4) {
        service.abort();
        if (grant.$ === "Err") return grant;
        return $draining ? ok : $Result.Err(api.ListenerLimit);
      }
      return yield io(done => {
        $listeners.add(service);
        const ready = listening => $worker.parentPort.postMessage({ listening });
        return service.start((offer, fail) =>
          http1(grant.$0, limits, $decodeRequest, $encodeResponse, offer, ready, fail),
          reason => done(outcome(reason)));
      });
    })());
  }
  function close() {
    return io(done => service.close(() => {
      $listeners.delete(service);
      done($Unit.Unit);
    }));
  }
  function report(message) {
    // Keep one bounded diagnostic, not a backlog from a blocked stderr.
    if (!process.stderr.writableNeedDrain) {
      const detail = message.length > 512 ? message.slice(0, 509) + "..." : message;
      console.error("HTTP request failed: " + detail.replace(/[\r\n]/g, " "));
    }
    return $Unit.Unit;
  }
  const slots = Array.from({ length: limits.active }, () => {
    const worker = service.slot();
    return slot(
      () => io(done => worker.next(request => done(request ? $Option.Some(request) : $Option.None))),
      worker.active,
      () => io(done => worker.abandoned(() => done($Unit.Unit))),
      response => { worker.send(response); return $Unit.Unit; },
      report,
      () => io(done => worker.release(() => done($Unit.Unit))),
    );
  });
  return listener(start, $list(slots), close);
}
|}

let declarations runtime =
  List.filter_map
    (fun helper ->
      if includes runtime helper then Some (Js.Raw (source helper)) else None)
    all
