open Common
open Semantics

(* What a call to each foreign function of the standard library compiles to,
   by the module and the name of the function. The code is written in place
   rather than called by name. *)
let calls : (string * (Runtime.t * Location.t -> Js.expr list -> Js.expr)) list
    =
  let helper (runtime, _) = Runtime.use runtime in
  let located = Runtime.located in
  let convert name _ arguments = Js.Call (Js.Ident name, arguments) in
  (* A [bigint] has as many copies of the sign bit on the left as it needs.
     Combining two signed 64-bit values or inverting one still fits. *)
  let bitwise op _ = function
    | [ n; mask ] -> Js.Binary (op, n, mask)
    | _ -> invalid_arg "Foreign: a bitwise binary operation takes two arguments"
  in
  let shift move context = function
    | [ n; by ] -> move n (located Shift_count context [ by ])
    | _ -> invalid_arg "Foreign: a shift takes two arguments"
  in
  let bits method_name n =
    Js.Call (Js.Member (Js.Ident "BigInt", method_name), [ Js.Number "64"; n ])
  in
  let signed = bits "asIntN" and unsigned = bits "asUintN" in
  let math name _ arguments =
    Js.Call (Js.Member (Js.Ident "Math", name), arguments)
  in
  let whole name context arguments =
    located To_int context [ math name context arguments ]
  in
  (* JavaScript looks for one String in another by UTF-16 units, and finds it
     where it would be found by characters. A String of Midnite never holds
     half of a pair of surrogates, so the String that is looked for starts
     and ends with a whole character, and so does every place it is found. *)
  let search string_method name _ arguments =
    match arguments with
    | [ text; other ] -> Js.Call (Js.Member (text, string_method), [ other ])
    | _ -> invalid_arg (Printf.sprintf "Foreign: %s takes two arguments" name)
  in
  let runtime wanted context arguments =
    Js.Call (helper context wanted, arguments)
  in
  let value operation context arguments =
    located Arithmetic_value context [ operation context arguments ]
  in
  let result operation context arguments =
    runtime Arithmetic_result context [ operation context arguments ]
  in
  let binary check op context = function
    | [ a; b ] -> runtime check context [ Js.Binary (op, a, b) ]
    | _ -> invalid_arg "Foreign: a binary operation takes two arguments"
  in
  let negate check context = function
    | [ n ] -> runtime check context [ Js.Unary (Negate, n) ]
    | _ -> invalid_arg "Foreign: negation takes one argument"
  in
  (* Foreign calls are inlined into their callers. Only private primitives of
     Bytes can use this helper: a class emitted in another module would have
     its own, incompatible private fields. *)
  let bytes method_name context arguments =
    Js.Call (Js.Member (helper context Runtime.Bytes, method_name), arguments)
  in
  [
    ("Task.together", runtime Together);
    ("Task.map", runtime Map_jobs);
    ("Task.race", runtime Race);
    ("Task.pause", runtime Pause);
    ("Task.delay", runtime Delay);
    ("Task.ensure", runtime Ensure);
    ("Task.schedule", runtime Schedule);
    ("Http.unescape", runtime Unescape);
    ("Http.Server.supervise", runtime Supervise);
    (* A private factory, not an operation receiving the application. The
       worker calls the application with the handlers at [serve]. *)
    ( "Http.Server.prepare",
      fun context -> function
        | [ settings; listener; slot; handlers ] ->
            Js.Call
              ( helper context Perform,
                [
                  handlers;
                  Js.String "Http.Server.Listen";
                  Js.Number "0";
                  settings;
                  listener;
                  slot;
                ] )
        | _ -> invalid_arg "Foreign: expected the private listener factory" );
    ("Bitwise.band", bitwise BitAnd);
    ("Bitwise.bor", bitwise BitOr);
    ("Bitwise.bxor", bitwise BitXor);
    ( "Bitwise.bnot",
      fun _ -> function
        | [ n ] -> Js.Unary (BitNot, n)
        | _ -> invalid_arg "Foreign: Bitwise.bnot takes one argument" );
    (* A left shift discards the bits that pass the sign bit. A logical
       right shift starts with zeros above it and must give a signed [Int]
       back even when the count is zero. *)
    ( "Bitwise.shift_left",
      shift (fun n by -> signed (Js.Binary (ShiftLeft, n, by))) );
    ("Bitwise.shift_right", shift (fun n by -> Js.Binary (ShiftRight, n, by)));
    ( "Bitwise.shift_right_logical",
      shift (fun n by -> signed (Js.Binary (ShiftRight, unsigned n, by))) );
    ("Int.mul_div", value (runtime Int_mul_div));
    ( "Int.to_dec",
      fun context -> function
        | [ n ] -> Js.Binary (Multiply, n, helper context Runtime.Dec_scale)
        | _ -> invalid_arg "Foreign: Int.to_dec takes one argument" );
    ("Dec.whole", runtime Dec_to_int);
    (* Read the exact digits in one rounding. Converting the tick count to
       a number before dividing by the scale would round twice. *)
    ( "Dec.to_float",
      fun context arguments ->
        convert "Number" context [ runtime Dec_to_string context arguments ] );
    ("Dec.to_string", runtime Dec_to_string);
    ("Dec.round", value (runtime Dec_round));
    ("Dec.mul_div", value (runtime Dec_mul_div));
    ("Dec.format", value (runtime Dec_format));
    ("Checked.add_dec", result (binary Dec_check Add));
    ("Checked.subtract_dec", result (binary Dec_check Subtract));
    ("Checked.negate_dec", result (negate Dec_check));
    ("Checked.multiply_dec", result (runtime Dec_multiply));
    ("Checked.divide_dec", result (runtime Dec_divide));
    ("Checked.mul_div_dec", result (runtime Dec_mul_div));
    ("Checked.power_dec", result (runtime Dec_power));
    ("Checked.round_dec", result (runtime Dec_round));
    ("Checked.format_dec", result (runtime Dec_format));
    ("Checked.add_int", result (binary Int_check Add));
    ("Checked.subtract_int", result (binary Int_check Subtract));
    ("Checked.negate_int", result (negate Int_check));
    ("Checked.multiply_int", result (binary Int_check Multiply));
    ("Checked.mul_div_int", result (runtime Int_mul_div));
    ("Checked.divide_int", result (runtime Div));
    ("Checked.remainder_int", result (runtime Mod));
    ("Checked.power_int", result (runtime Pow));
    ("Int.to_float", convert "Number");
    ("Int.to_string", convert "String");
    (* [Int.to_char] checks the scalar value before calling [as_char]. *)
    ("Int.as_char", convert "Number");
    ("Char.to_int", convert "BigInt");
    ( "Char.to_string",
      fun _ arguments ->
        Js.Call (Js.Member (Js.Ident "String", "fromCodePoint"), arguments) );
    ("Float.abs", math "abs");
    ("Float.sqrt", math "sqrt");
    ("Float.hypot", math "hypot");
    ("Float.exp", math "exp");
    ("Float.log", math "log");
    ("Float.log2", math "log2");
    ("Float.log10", math "log10");
    ("Float.sin", math "sin");
    ("Float.cos", math "cos");
    ("Float.tan", math "tan");
    ("Float.asin", math "asin");
    ("Float.acos", math "acos");
    ("Float.atan", math "atan");
    ("Float.atan2", math "atan2");
    ("Float.power", runtime Float_power);
    ("Float.whole", runtime Float_to_int);
    ("Float.decimal", runtime Float_to_dec);
    ("Float.rounded_decimal", runtime Float_round_to_dec);
    ("Float.round", located Round);
    ("Float.floor", whole "floor");
    ("Float.ceiling", whole "ceil");
    ("Float.truncate", whole "trunc");
    ("Float.to_string", runtime Float_to_string);
    ( "Bytes.length",
      fun _ -> function
        | [ value ] ->
            Js.Call (Js.Ident "BigInt", [ Js.Member (value, "length") ])
        | _ -> invalid_arg "Foreign: Bytes.length takes one argument" );
    ("Bytes.pack", bytes "pack");
    ("Bytes.read", bytes "read");
    ("Bytes.slice", bytes "slice");
    ("Bytes.join", bytes "join");
    ("Bytes.encode_utf8", bytes "encode");
    ("Bytes.decode_utf8", bytes "decode");
    ("String.contains?", search "includes" "String.contains?");
    ("String.starts_with?", search "startsWith" "String.starts_with?");
    ("String.ends_with?", search "endsWith" "String.ends_with?");
    (* What counts characters is a helper: JavaScript counts units of UTF-16,
       of which a character from [10000] up takes two. *)
    ("String.length", runtime Length);
    ("String.take", runtime Take);
    ("String.drop", runtime Drop);
    ("String.split", runtime Split);
    ("String.trim_start", runtime Trim_start);
    ("String.trim_end", runtime Trim_end);
    ("String.to_upper", runtime To_upper);
    ("String.to_lower", runtime To_lower);
    (* Both readers accept more than Midnite does. Check the spelling and
       range before converting, and never read an [Int] through [Number]. *)
    ("String.int?", runtime Is_int);
    ("String.as_int", convert "BigInt");
    ("String.read_dec", runtime Read_dec);
    ("String.float?", runtime Is_float);
    ("String.as_float", convert "Number");
    ( "String.to_list",
      fun context arguments ->
        match arguments with
        | [ text ] ->
            (* [Array.from] walks a String character by character, and a Char
               is the number of its character. *)
            Js.Call
              ( helper context Runtime.List,
                [
                  Js.Call
                    ( Js.Member (Js.Ident "Array", "from"),
                      [
                        text;
                        Js.Arrow
                          ( [ "char" ],
                            Js.Expression
                              (Js.Call
                                 ( Js.Member (Js.Ident "char", "codePointAt"),
                                   [ Js.Number "0" ] )) );
                      ] );
                ] )
        | _ -> invalid_arg "Foreign: String.to_list takes one argument" );
  ]

let implemented = List.map fst calls

let call site (binding : Core.binding) arguments =
  let key = Option.get binding.id.owner ^ "." ^ binding.name in
  match List.assoc_opt key calls with
  | Some compile -> compile site arguments
  | None -> invalid_arg (Printf.sprintf "Foreign: no code for %s" key)
