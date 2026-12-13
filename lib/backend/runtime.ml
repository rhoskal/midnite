type helper =
  | Div
  | Mod
  | Pow
  | To_int
  | Round
  | Float_to_string
  | Equal
  | Empty
  | Cons
  | List
  | Append
  | Length
  | Offset
  | Take
  | Drop

let all =
  [
    Div; Mod; Pow; To_int; Round; Float_to_string; Equal; Empty; Cons; List;
    Append; Length; Offset; Take; Drop;
  ]
[@@ocamlformat "disable"]

let name helper =
  match helper with
  | Div -> "$div"
  | Mod -> "$mod"
  | Pow -> "$pow"
  | To_int -> "$int"
  | Round -> "$round"
  | Float_to_string -> "$float_to_string"
  | Equal -> "$equal"
  | Empty -> "$empty"
  | Cons -> "$cons"
  | List -> "$list"
  | Append -> "$append"
  | Length -> "$length"
  | Offset -> "$offset"
  | Take -> "$take"
  | Drop -> "$drop"

let requires helper =
  match helper with
  | Round -> [ To_int ]
  | List -> [ Empty; Cons ]
  | Append -> [ Cons ]
  | Take | Drop -> [ Offset ]
  | Div | Mod | Pow | To_int | Float_to_string | Equal | Empty | Cons | Length
  | Offset ->
      []

let source helper =
  match helper with
  | Div ->
      (* The division is rounded before [Math.floor] sees it, but that never
         changes the answer: the quotient of two whole numbers that JavaScript
         holds exactly is either whole or too far from a whole number to be
         rounded onto one. *)
      {|function $div(a, b) {
  if (b === 0) {
    throw new Error("division by zero");
  }
  return Math.floor(a / b);
}
|}
  | Mod ->
      (* [a - b * $div(a, b)] could leave the range of exact whole numbers
         along the way. Adjusting JavaScript's remainder, which takes the sign
         of [a], cannot. *)
      {|function $mod(a, b) {
  if (b === 0) {
    throw new Error("mod by zero");
  }
  const remainder = a % b;
  if (remainder !== 0 && (remainder < 0) !== (b < 0)) {
    return remainder + b;
  }
  return remainder;
}
|}
  | Pow ->
      (* [base ** exponent] is not required to be exact, even when the result
         is a whole number. Repeated multiplication is. *)
      {|function $pow(base, exponent) {
  if (exponent < 0) {
    throw new Error("negative exponent");
  }
  let result = 1;
  let factor = base;
  let remaining = exponent;
  while (remaining > 0) {
    if (remaining % 2 === 1) {
      result *= factor;
    }
    factor *= factor;
    remaining = Math.floor(remaining / 2);
  }
  return result;
}
|}
  | To_int ->
      {|function $int(value) {
  if (!Number.isSafeInteger(value)) {
    throw new Error("cannot convert " + value + " to an Int");
  }
  return value;
}
|}
  | Round ->
      (* [Math.round] rounds halves up, so [-2.5] would become [-2]. *)
      {|function $round(value) {
  return $int(value < 0 ? -Math.round(-value) : Math.round(value));
}
|}
  | Float_to_string ->
      (* The shortest digits that read back as the same number, which is what
         [String] gives, and a [.0] after a whole number so that the text
         reads as a Float. A number in exponent form is left as it is. *)
      {|function $float_to_string(value) {
  const text = String(value);
  return Number.isInteger(value) && !text.includes("e") ? text + ".0" : text;
}
|}
  | Equal ->
      (* The two values have the same type, so they are both numbers, both
         booleans, both strings, or both built by constructors of one type.
         Two values that are one object are still taken apart: a [NaN] inside
         is not equal to itself, and whether two values share an object must
         not show.

         Every part but the last is compared by a call, and the last by going
         round the loop again. A list holds the rest of itself in its last
         part, so comparing two lists takes no more stack for a long one than
         for a short one. *)
      {|function $equal(a, b) {
  while (typeof a === "object") {
    if (a.$ !== b.$) {
      return false;
    }
    let last = "$";
    for (const key in a) {
      if (last !== "$" && !$equal(a[last], b[last])) {
        return false;
      }
      last = key;
    }
    if (last === "$") {
      return true;
    }
    a = a[last];
    b = b[last];
  }
  return a === b;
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
  | Length ->
      (* JavaScript's [length] counts units of UTF-16, and a character from
         [10000] up takes two. Walking a String with [for … of] goes character
         by character. *)
      {|function $length(text) {
  let count = 0;
  for (const _ of text) {
    count++;
  }
  return count;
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
    if (count <= 0) {
      break;
    }
    offset += char.length;
    count--;
  }
  return offset;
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
