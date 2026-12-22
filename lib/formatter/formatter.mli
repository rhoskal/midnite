(** The Midnite source formatter. No loading, type checking or file access. *)

type error =
  | Input of Common.Diagnostics.t
  | Internal of string
      (** [Input] is a problem in the original source. [Internal] means that the
          formatter could not produce or verify a safe result. *)

val format : filename:string -> string -> (string, error) result
(** [format ~filename source] formats a whole source file. It sorts module
    exports by name, capitalised names first, but leaves imports and
    declarations in order. It returns changed text only after checking its
    parse, spelling and second formatting. *)

val verify : filename:string -> source:string -> string -> (unit, error) result
(** [verify ~filename ~source candidate] runs the same checks on a supplied
    candidate. Never substitute an unchecked candidate for the source. *)
