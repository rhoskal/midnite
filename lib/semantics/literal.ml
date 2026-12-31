open Common
open Frontend

type t =
  | Int of Z.t
  | Rational of Q.t
  | Float of float
  | Generic of {
      parameter : int;
      integer : Z.t option;
      rational : Q.t;
      float : float option;
    }
  | Char of Uchar.t
  | String of string

(* Beyond 53 bits it is the significant bits, not the magnitude alone, that
   matter. The top bit of a finite binary64 is at most 2^1023. *)
let fits_float n =
  let bits = Z.numbits n in
  bits <= 53 || (bits <= 1024 && bits - Z.trailing_zeros n <= 53)

let requirement (n : Ast.number) : Types.need =
  match n with
  | Integer { value; _ } -> if fits_float value then Numeric else Exact
  | Decimal _ -> Fractional

(* A short exponent can ask the compiler to allocate an arbitrarily large
   constant. Limit expansion, not the number of digits in the source. Zero
   needs no expansion at all. *)
let decimal at text =
  match String.split_on_char 'e' text with
  | [ digits; power ] -> (
      if not (String.exists (function '1' .. '9' -> true | _ -> false) digits)
      then Q.zero
      else
        match int_of_string_opt power with
        | Some n when -1_000_000 <= n && n <= 1_000_000 -> Q.of_string text
        | _ ->
            Diagnostics.fail at
              ~hint:"use a smaller exponent or compute the value at run time"
              "this exact literal exceeds the compiler's exponent limit of \
               1,000,000")
  | _ -> Q.of_string text

let exact (n : Ast.number Ast.located) =
  match n.node with
  | Integer { value; _ } -> Q.of_bigint value
  | Decimal text -> decimal n.location text

let rounded (n : Ast.number Ast.located) =
  match n.node with
  | Integer { value; _ } -> Z.to_float value
  | Decimal text -> float_of_string text

let number (n : Ast.number Ast.located) (representation : Evidence.argument) =
  match representation with
  | Representation Integers -> (
      match n.node with
      | Integer { value; _ } -> Int value
      | Decimal _ -> invalid_arg "Literal: decimal resolved to Int")
  | Representation Rationals -> Rational (exact n)
  | Representation Floats -> Float (rounded n)
  | Bound parameter ->
      let integer, float =
        match n.node with
        | Integer { value; _ } ->
            ( Some value,
              if fits_float value then Some (Z.to_float value) else None )
        | Decimal _ -> (None, Some (rounded n))
      in
      Generic { parameter; integer; rational = exact n; float }
  | _ -> invalid_arg "Literal: expected numeric evidence"

let negate = function
  | Int n -> Int (Z.neg n)
  | Rational q -> Rational (Q.neg q)
  | Float f -> Float (-.f)
  | Generic n ->
      Generic
        {
          n with
          integer = Option.map Z.neg n.integer;
          rational = Q.neg n.rational;
          float = Option.map Float.neg n.float;
        }
  | String _ | Char _ -> invalid_arg "Literal: not a number"

let pattern_key ty n =
  match Types.resolve ty with Float -> Q.of_float (rounded n) | _ -> exact n
