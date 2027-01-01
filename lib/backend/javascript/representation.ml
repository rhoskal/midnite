open Frontend
open Semantics

(* The name that a module exports [identifier] under. It is the Midnite name,
   except that no JavaScript name holds a [?]: [empty?] is [empty$q]. A [$]
   cannot appear in a Midnite name, so the suffix cannot clash. *)
let exported identifier =
  if Ast.is_predicate identifier then
    String.sub identifier 0 (String.length identifier - 1) ^ "$q"
  else identifier

(* Midnite names are valid JavaScript names unless they end in [?] or
   JavaScript reserves them. A name that it reserves is no longer one with
   either suffix, and the two suffixes differ, so [class] and [class?] can
   stand side by side. *)
let name identifier =
  if Js.reserved identifier then identifier ^ "$" else exported identifier

(* What a file calls the ES module of [module_name], whatever the Midnite
   file calls the module. Its exports are reached through this one name. A
   Midnite name has no [$] in it, so no name of the file can be the same, no
   helper starts with a capital, and the dots of a module's name can be
   written with it: [$Geometry$Shape]. *)
let namespace module_name =
  "$" ^ String.concat "$" (String.split_on_char '.' module_name)

(* The directories that the module [module_name] is down from the directory
   that holds the program: one for each dot in its name. *)
let directories module_name =
  List.length (String.split_on_char '.' module_name) - 1

let standard_file name = Loader.standard_directory ^ "/" ^ name ^ ".mjs"

(* Where the ES module of a file goes, from the directory that holds the
   program: a module of the program under its own name, in the directories
   that the dots in the name spell, and a module of the standard library in a
   directory of its own, which no module of a program can be called. *)
let module_file (file : Checked.file) =
  match file.name with
  | Some module_name when file.standard -> standard_file module_name
  | Some module_name ->
      String.concat "/" (String.split_on_char '.' module_name) ^ ".mjs"
  | None -> invalid_arg "Representation: a module needs a header"

(* Where the ES module of the examples of [module_name] goes. A module of a
   program is written under a name with no dot in it, [Shape.mjs], so this is
   the file of none. *)
let examples_file module_name = module_name ^ ".examples.mjs"

(* A value of a declared type is an object: its constructor under [$], and the
   arguments of that constructor under [$0], [$1] and so on. A list is one of
   those, built by the two constructors that {!Semantics.Coverage} names. *)
let tag = "$"
let field_at index = Printf.sprintf "$%d" index

(* Whether [target] was built by [constructor]. *)
let built_by target constructor =
  Js.Binary (Js.StrictEqual, Js.Member (target, tag), Js.String constructor)
