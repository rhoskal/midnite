(** Syntax at a byte offset in a possibly unfinished Midnite expression. *)

open Common
open Frontend

type t

val prepare :
  filename:string ->
  string ->
  offset:int ->
  (t * Ast.program * string option) option
(** The cursor, syntax for inspecting its scope and the name of any repaired
    declaration, whose body must not contribute to inference. Try the actual
    source first, then a name at the cursor and missing closing delimiters. If
    the declarations still don't parse, keep only the header and imports. None
    of these repairs are for diagnostics, formatting or editing the file. *)

val offset : t -> int

val word : t -> Location.span
(** The name being edited, including any trailing [?] and leading [~], but never
    the module qualifier. *)

val prefix : t -> string
val qualifier : t -> string option
val named : t -> bool
val followed_by_equals : t -> bool
val piped : t -> bool
val context : t -> [ `Expression | `Upper | `Constraint | `Pattern | `None ]

val argument : t -> Ast.expr -> Ast.argument list -> (int * bool) option
(** If the cursor is inside the arguments of this callee, return the index of
    the written argument and whether its label could start here. The caller
    accounts for a piped argument. *)
