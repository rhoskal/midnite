type helper = Div | Mod | Pow | To_int | Round

let all = [ Div; Mod; Pow; To_int; Round ]

let name helper =
  match helper with
  | Div -> "$div"
  | Mod -> "$mod"
  | Pow -> "$pow"
  | To_int -> "$int"
  | Round -> "$round"

let requires helper =
  match helper with Round -> [ To_int ] | Div | Mod | Pow | To_int -> []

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
