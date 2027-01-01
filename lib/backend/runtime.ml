type helper =
  | Div
  | Mod
  | Pow
  | Rational_result
  | Binary64
  | Float_parts
  | Divide_float
  | Pow_float
  | Int_to_float
  | Float_ratio
  | Fixed_decimal
  | Terminating_decimal
  | Rational_to_string
  | Float_to_string
  | Equal_scalar
  | Equal_rational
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
  | Decimal
  | Read_ratio
  | Is_float
  | Compare
  | Order
  | Order_rational
  | Relation
  | Perform
  | Step
  | Serial
  | Together
  | Map_jobs
  | Race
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
    Div; Mod; Pow; Rational_result; Binary64; Float_parts; Divide_float; Pow_float;
    Int_to_float; Float_ratio; Fixed_decimal; Terminating_decimal;
    Rational_to_string; Float_to_string;
    Equal_scalar; Equal_rational; Equal_bytes; Equal_list; Equal_tail;
    Empty; Cons; List; Append; Bytes;
    Length; Offset; Show; Difference; Take; Drop; Split; Unescape; Space; Trim_start; Trim_end;
    Case_map; To_upper; To_lower; Is_int; Decimal; Read_ratio; Is_float;
    Compare; Order; Order_rational; Relation;
    Perform; Step; Serial; Together; Map_jobs;
    Race; Pause; Delay; Ensure; Scheduler; Schedule; Sleep; Run;
    Arguments; Now; Line_reader; Write_line;
    Host_request; Env_get; File_kind; File_list; File_read; File_write;
    File_create; File_publish; Listen;
  ]
[@@ocamlformat "disable"]

let name helper =
  match helper with
  | Div -> "$div"
  | Mod -> "$mod"
  | Pow -> "$pow"
  | Rational_result -> "$rational_result"
  | Binary64 -> "$binary64"
  | Float_parts -> "$float_parts"
  | Divide_float -> "$divide_float"
  | Pow_float -> "$pow_float"
  | Int_to_float -> "$int_to_float"
  | Float_ratio -> "$float_ratio"
  | Fixed_decimal -> "$fixed_decimal"
  | Terminating_decimal -> "$terminating_decimal"
  | Rational_to_string -> "$rational_to_string"
  | Float_to_string -> "$float_to_string"
  | Equal_scalar -> "$equal_scalar"
  | Equal_rational -> "$equal_rational"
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
  | Decimal -> "$decimal"
  | Read_ratio -> "$read_ratio"
  | Is_float -> "$is_float"
  | Compare -> "$compare"
  | Order -> "$order"
  | Order_rational -> "$order_rational"
  | Relation -> "$relation"
  | Perform -> "$perform"
  | Step -> "$step"
  | Serial -> "$serial"
  | Together -> "$together"
  | Map_jobs -> "$map_jobs"
  | Race -> "$race"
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
  | Divide_float | Pow_float -> [ Binary64; Float_parts ]
  | Float_ratio -> [ Float_parts ]
  | Terminating_decimal -> [ Fixed_decimal ]
  | Rational_to_string -> [ Terminating_decimal ]
  | List -> [ Empty; Cons ]
  | Append -> [ Cons ]
  | Show -> [ Rational_to_string; Float_to_string ]
  | Difference -> [ Show; Offset; Equal_rational ]
  | Take | Drop -> [ Offset ]
  | Split -> [ List ]
  | Trim_start | Trim_end -> [ Space ]
  | To_upper | To_lower -> [ Case_map ]
  | Read_ratio | Is_float -> [ Decimal ]
  | Order -> [ Compare ]
  | Order_rational -> [ Order ]
  | Serial | Ensure | Scheduler -> [ Step ]
  | Map_jobs | Arguments -> [ List ]
  | Schedule | Run -> [ Scheduler ]
  | Sleep -> [ Delay ]
  | Write_line -> [ Serial ]
  | File_list -> [ Host_request; List ]
  | Listen -> [ Host_request; List; Step ]
  | Env_get | File_kind | File_read | File_write | File_create | File_publish ->
      [ Host_request ]
  | Rational_result | Binary64 | Float_parts | Host_request | Now | Div | Mod
  | Pow | Int_to_float | Is_int | Fixed_decimal | Float_to_string | Equal_scalar
  | Equal_rational | Equal_bytes | Equal_list | Equal_tail | Empty | Cons
  | Bytes | Length | Offset | Unescape | Space | Case_map | Decimal | Compare
  | Perform | Step | Relation | Together | Race | Pause | Delay | Line_reader ->
      []

let source helper =
  match helper with
  | Div ->
      (* A [bigint] division rounds towards zero. For a negative quotient
         with a fraction, rounding down takes one more step. *)
      {|function $div(a, b) {
  if (b === 0n) {
    throw new Error("division by zero");
  }
  const quotient = a / b;
  const down = (a < 0n) !== (b < 0n) && a % b !== 0n;
  return down ? quotient - 1n : quotient;
}
|}
  | Mod ->
      (* Adjust JavaScript's remainder, which takes the sign of [a], to that
         of [b]. For parity, just read the low bit, even for a negative [a].
         A full division scans every digit of a growing numerator. *)
      {|function $mod(a, b) {
  if (b === 0n) {
    throw new Error("mod by zero");
  }
  if (b === 2n) return a & 1n;
  const remainder = a % b;
  const adjust = b < 0n ? remainder > 0n : remainder < 0n;
  return adjust ? remainder + b : remainder;
}
|}
  | Pow ->
      (* Keep the exponent a [bigint], even for a huge power of -1. *)
      {|function $pow(base, exponent) {
  if (exponent < 0n) {
    throw new Error("negative exponent");
  }
  return base ** exponent;
}
|}
  | Rational_result ->
      (* The same checked math as the named functions. An operator returns
         the fraction itself, never an Option. *)
      {|function $rational_result(result, message) {
  if (result.$ === "None") throw new Error(message);
  return result.$0;
}
|}
  | Binary64 ->
      (* The bit length difference estimates the leading bit within one.
         At the bottom of the range subnormals all use the same spacing.
         Round the integer count of these units, using the full remainder.
         Both factors of the final product are exactly representable. *)
      {|function $binary64(n, d, scale) {
  const bits = BigInt(n.toString(2).length - d.toString(2).length);
  let top = bits + scale;
  if (top > 1024n) return Infinity;
  if (top < -1075n) return 0;
  if (bits >= 0n ? n < (d << bits) : (n << -bits) < d) top--;
  if (top > 1023n) return Infinity;
  const unit = top < -1022n ? -1074n : top - 52n;
  if (scale > unit) n <<= scale - unit;
  else d <<= unit - scale;
  let count = n / d;
  const twice = 2n * (n % d);
  if (twice > d || (twice === d && count % 2n !== 0n)) count++;
  return Number(count) * 2 ** Number(unit);
}
|}
  | Float_parts ->
      {|function $float_parts(magnitude) {
  const view = new DataView(new ArrayBuffer(8));
  view.setFloat64(0, magnitude);
  const bits = view.getBigUint64(0);
  const exponent = bits >> 52n;
  if (exponent === 0n) return [bits, -1074n];
  const leading = 1n << 52n;
  return [leading | (bits & (leading - 1n)), exponent - 1075n];
}
|}
  | Divide_float ->
      (* A native division suffices when both operands are already exact in
         binary64. A safe converted integer proves this; for larger integers
         and fractions keep the full magnitudes until the quotient rounds.
         Only zero and non-finite cases depend solely on signs and classes. *)
      {|function $divide_float(left, right, x, y) {
  if (left !== "Rational" && right !== "Rational") {
    const a = Number(x), b = Number(y);
    if ((left === "Float" || Number.isSafeInteger(a)) &&
        (right === "Float" || Number.isSafeInteger(b))) return a / b;
  }
  function signed(kind, value) {
    if (kind === "Float") return value;
    const n = kind === "Int" ? value : value.n;
    return n < 0n ? -1 : n > 0n ? 1 : 0;
  }
  const a = signed(left, x), b = signed(right, y);
  if (a === 0 || b === 0 || !Number.isFinite(a) || !Number.isFinite(b)) return a / b;
  function parts(kind, value) {
    if (kind === "Float") {
      const [n, scale] = $float_parts(Math.abs(value));
      return [n, 1n, scale];
    }
    const n = kind === "Int" ? value : value.n;
    return [n < 0n ? -n : n, kind === "Int" ? 1n : value.d, 0n];
  }
  const [n, d, p] = parts(left, x), [m, e, q] = parts(right, y);
  const result = $binary64(n * e, d * m, p - q);
  return (a < 0) !== (b < 0) ? -result : result;
}
|}
  | Pow_float ->
      (* Squaring and taking a reciprocal each need just one rounding.
         Never round the exponent or intermediate powers to binary64.
         Even the closest non-unit magnitude to 1 is at least 2^-53 away,
         so |exponent| >= 2^64 certainly overflows or underflows.

         Square outward-rounded bounds with a shared binary scale. Refine
         only if the bounds would round differently. Take reciprocals before
         rounding for negative powers. An exact halfway value has at most
         54 significant bits, as do all the powers needed to reach it, so
         rounding outwards cannot straddle a tie forever. *)
      {|function $pow_float(base, exponent) {
  if (exponent === 0n) return 1;
  if (exponent === 1n) return base;
  if (exponent === 2n) return base * base;
  if (exponent === -1n) return 1 / base;
  if (Number.isNaN(base)) return NaN;
  const negative = base < 0 || Object.is(base, -0);
  const sign = negative && exponent % 2n !== 0n ? -1 : 1;
  const x = Math.abs(base);
  if (x === 1) return sign;
  const inverse = exponent < 0n;
  const power = inverse ? -exponent : exponent;
  if (x === 0 || x === Infinity || power >= (1n << 64n)) {
    return sign * ((x > 1) !== inverse ? Infinity : 0);
  }
  const [n, offset] = $float_parts(x);
  const digits = power.toString(2);
  for (let precision = 128; ; precision *= 2) {
    let lo = 1n, hi = 1n, scale = 0n;
    for (const digit of digits) {
      lo *= lo;
      hi *= hi;
      scale *= 2n;
      if (digit === "1") {
        lo *= n;
        hi *= n;
        scale += offset;
      }
      const trim = hi.toString(2).length - precision;
      if (trim > 0) {
        const shift = BigInt(trim);
        lo >>= shift;
        hi = ((hi - 1n) >> shift) + 1n;
        scale += shift;
      }
    }
    const round = bound => inverse ? $binary64(1n, bound, -scale) : $binary64(bound, 1n, scale);
    const result = round(lo);
    if (lo === hi || result === round(hi)) return sign * result;
  }
}
|}
  | Int_to_float ->
      (* The range of safe integers is not the range of exact conversions:
         an integer above 2^53 can still round-trip without loss. *)
      {|function $int_to_float(n) {
  const x = Number(n);
  return Number.isFinite(x) && BigInt(x) === n ? x : null;
}
|}
  | Float_ratio ->
      {|function $float_ratio(value, ratio, invalid) {
  if (!Number.isFinite(value)) return invalid;
  if (value === 0) return ratio(0n, 1n);
  const [magnitude, scale] = $float_parts(Math.abs(value));
  const n = value < 0 ? -magnitude : magnitude;
  return scale < 0n ? ratio(n, 1n << -scale) : ratio(n << scale, 1n);
}
|}
  | Fixed_decimal ->
      {|function $fixed_decimal(n, places) {
  if (places <= 0n) return String(n);
  const count = Number(places);
  if (!Number.isSafeInteger(count)) throw new RangeError("too many decimal places");
  const digits = String(n < 0n ? -n : n).padStart(count + 1, "0");
  return (n < 0n ? "-" : "") + digits.slice(0, -count) + "." + digits.slice(-count);
}
|}
  | Terminating_decimal ->
      (* A reduced fraction terminates exactly when its denominator divides
         a power of ten. Count the twos and fives by repeated squaring so
         even a long decimal needs only logarithmically many divisions.
         Only counts of digits in the resulting text are host numbers. *)
      {|function $terminating_decimal({ n, d }) {
  if (d === 1n) return n + ".0";
  let rest = d;
  function strip(factor) {
    if (rest % factor !== 0n) return 0;
    const pairs = strip(factor * factor);
    if (rest % factor !== 0n) return 2 * pairs;
    rest /= factor;
    return 2 * pairs + 1;
  }
  const twos = strip(2n), fives = strip(5n);
  if (rest !== 1n) return null;
  const places = Math.max(twos, fives);
  const scale = 2n ** BigInt(places - twos) * 5n ** BigInt(places - fives);
  return $fixed_decimal(n * scale, BigInt(places));
}
|}
  | Rational_to_string ->
      {|function $rational_to_string(value) {
  return $terminating_decimal(value) ?? value.n + "/" + value.d;
}
|}
  | Float_to_string ->
      (* [String] gives the shortest digits, but drops the sign of -0.
         Keep the sign and a decimal point or exponent for finite values. *)
      {|function $float_to_string(value) {
  if (Object.is(value, -0)) return "-0.0";
  const text = String(value);
  return Number.isInteger(value) && !text.includes("e") ? text + ".0" : text;
}
|}
  | Equal_scalar -> {|function $equal_scalar(a, b) {
  return a === b;
}
|}
  | Equal_rational ->
      {|function $equal_rational(a, b) {
  return a.n === b.n && a.d === b.d;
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
    if (size > Number.MAX_SAFE_INTEGER) throw new Error("too many bytes");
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
      if (!Number.isSafeInteger(size)) throw new Error("too many bytes");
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
  if (type === "Rational") {
    return $rational_to_string(value);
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
      // Don't format an entire string or number that cannot fit.
      if (type === "String" && value.length > limit) return false;
      if ((type === "Int" || type === "Rational") && limit !== Infinity) {
        // A decimal with p places has a reduced denominator of at most 10^p.
        const bound = 10n ** BigInt(limit);
        const n = type === "Int" ? value : value.n;
        if (n >= bound || n <= -bound || (type === "Rational" && value.d >= bound)) return false;
      }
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

  function brief(value, type, text = small(value, type)) {
    if (text !== null) return text;
    if (type === "Int") {
      const tail = value % (10n ** 16n);
      return (value < 0n ? "-…" : "…") + String(tail < 0n ? -tail : tail).padStart(16, "0");
    }
    if (type === "Rational") return brief(value.n, "Int") + "/" + brief(value.d, "Int");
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
      if (type === "Rational" && $equal_rational(a, b)) return null;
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
      if (type === "Rational") {
        const part = a.n !== b.n ? "n" : "d";
        path.push(part === "n" ? "numerator" : "denominator");
        return find(a[part], b[part], "Int", depth + 1);
      }
      if (type === "Int") {
        const one = brief(a, type, x), two = brief(b, type, y);
        if (one !== two) return [one, two];
        // Powers of ten, for example, can share the whole visible suffix.
        const smaller = one + " (smaller)", larger = one + " (larger)";
        return a < b ? [smaller, larger] : [larger, smaller];
      }
      // Count characters, not UTF-16 units.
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
  if (!found) return [brief(left, type, first), brief(right, type, second)];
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
      (* [BigInt] takes white space and prefixes. Check the decimal spelling
         before asking it to read the digits, once. *)
      {|function $is_int(text) {
  return /^-?[0-9]+$/.test(text);
}
|}
  | Decimal ->
      {|const $decimal = /^(-?[0-9]+)(?:\.([0-9]+))?(?:[eE]([+-]?[0-9]+))?$/;
|}
  | Read_ratio ->
      (* Read the signed digits together, including the sign in [-0.12].
         A zero needs no power of ten, however large its exponent. Only the
         exponent is a host number: its spelling is integral and every
         accepted exponent fits exactly. Reject even a long run of exponent
         digits without building an arbitrary-precision integer from it. *)
      {|function $read_ratio(text, ratio, maxExponent, invalid) {
  const parts = /^(-?[0-9]+)\/(-?[0-9]+)$/.exec(text);
  if (parts) return ratio(BigInt(parts[1]), BigInt(parts[2]));
  const decimal = $decimal.exec(text);
  if (!decimal) return invalid;
  const [, whole, fraction = "", exponent = "0"] = decimal;
  const n = BigInt(whole + fraction);
  if (n === 0n) return ratio(0n, 1n);
  const shift = Number(exponent);
  if (Math.abs(shift) > maxExponent) return invalid;
  const places = BigInt(fraction.length) - BigInt(shift);
  return places > 0n ? ratio(n, 10n ** places) : ratio(n * 10n ** -places, 1n);
}
|}
  | Is_float ->
      (* [Number] gives an infinity for a number beyond the largest Float. *)
      {|function $is_float(text) {
  return $decimal.test(text) && Number.isFinite(Number(text));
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
  | Order_rational ->
      (* Both denominators are positive. *)
      {|function $order_rational(a, b) {
  return $order(a.n * b.d, b.n * a.d);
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
      throw new Error(failure.message + "; during cleanup: " + error.message);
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

  // Close every enclosing group as soon as a defect is known, not after
  // the failing job finishes cleanup. A cancelled loser can still have a
  // defect, so cancellation alone does not end this walk. The error itself
  // travels back on joining, along with any other cleanup errors.
  function stopPeers(task, error) {
    if (!error || error === stopped) return;
    for (let owner = task.owner; owner && !owner.failing; owner = owner.owner) {
      owner.failing = true;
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
      const failure = failures.length < 2 ? failures[0]?.error : new Error(
        failures.map(({ slot, error }) => `job ${slot + 1}: ${error.message}`).join("; "));
      enqueue(parent, closing ? winner : request.finish(answers), failure);
    }

    parent.interrupt = close;
    fill();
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
      case "cleanup":
        // No interrupt on the parent. A timeout within the cleanup still
        // has its own, cancellable children.
        stopPeers(task, request.failure);
        start(task, () => request.end, (_, value, error) => enqueue(task, value, error));
        return;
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
  const slots = Array.from({ length: limits.active }, () => {
    const worker = service.slot();
    return slot(
      () => io(done => worker.next(request => done(request ? $Option.Some(request) : $Option.None))),
      worker.active,
      () => io(done => worker.abandoned(() => done($Unit.Unit))),
      response => { worker.send(response); return $Unit.Unit; },
      () => io(done => worker.release(() => done($Unit.Unit))),
    );
  });
  return listener(start, $list(slots), close);
}
|}
