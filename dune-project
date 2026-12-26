(lang dune 3.20)

(using directory-targets 0.1)

(name midnite)

(version "0.1.0")

(generate_opam_files true)

(source
 (github rhoskal/midnite))

(homepage "https://github.com/rhoskal/midnite")

(bug_reports "https://github.com/rhoskal/midnite/issues")

(authors "Hans Hoffman (rhoskal)")

(maintainers "Hans Hoffman (rhoskal)")

(license Apache-2.0)

(package
 (name midnite)
 (synopsis "Midnite: A modern language compiler inspired by Elm, Elixir, and OCaml")
 (description "Midnite is a new programming language that combines the delightful syntax and type safety of Elm, the productivity of Elixir, and the power/expressiveness of OCaml.")

 (depends
  ocaml
  (dune (>= 3.24))
  (alcotest :with-test)
  cmarkit
  cmdliner
  (jsonrpc (>= 1.28.1))
  (lsp (>= 1.28.1))
  (otoml (>= 2.0.0))
  (uucp (and :build (= 18.0.0)))
  yojson)

 (tags
  ("compiler" "language" "elm" "elixir" "ocaml" "functional" "type-system")))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
