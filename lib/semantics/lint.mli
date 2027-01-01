(** Advice about valid Midnite, independent of formatting and execution. *)

type rule =
  | Predicate_suffix
  | Unused_parameter
  | Recursive_equality
  | Hex_float_suffix

val id : rule -> string
(** The stable name shown with a finding. *)

type finding = { rule : rule; diagnostic : Common.Diagnostics.t }

val check : ?source:string -> Type_checker.checked -> finding list
(** Findings in this file, in source order. Pass the original [source] to
    include checks on literal spellings. Imports inform the checks but are not
    themselves linted. *)
