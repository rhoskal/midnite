(** Advice about valid Midnite, independent of formatting and execution. *)

type rule = Predicate_suffix | Unused_parameter | Recursive_equality

val id : rule -> string
(** The stable name shown with a finding. *)

type finding = { rule : rule; diagnostic : Common.Diagnostics.t }

val check : Type_checker.checked -> finding list
(** All findings in this file, in source order. Imports inform the checks but
    are not themselves linted. *)
