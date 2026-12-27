(** The standard library of Midnite, as source text.

    The library is written in Midnite, in the [.nite] files beside this one, and
    it is part of the compiler: there is nothing to install, and its version is
    the compiler's. This module is generated from those files when the compiler
    is built. *)

val modules : (string * string) list
(** Every module of the library: its name, such as ["Float64"], and the text of
    its file. *)
