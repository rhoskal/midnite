(** Writes the OCaml module that holds the standard library.

    The program is given the paths of the [.nite] files of this directory and
    prints the source of {!Standard_library}: a list with the name of each
    module and its text. Dune runs it when the compiler is built, so the library
    is inside the binary and a file added here is part of it. An accompanying
    [.nite.inc] file holds generated Midnite declarations appended to the same
    module. *)
