open Alcotest
open Frontend

let parse source =
  match Parser.parse_expression ~filename:"test.nite" source with
  | Ok expr -> expr
  | Error diagnostic -> fail diagnostic.message

let test_basic () =
  let expr = parse "42" in

  match expr.node with
  | Ast.Int n -> check int64 "value" 42L n
  | _ -> fail "Expected Int Node"

let test_zero () =
  let expr = parse "0" in

  match expr.node with
  | Ast.Int n -> check int64 "value" 0L n
  | _ -> fail "Expected Int 0"

let test_addition () =
  let expr = parse "1 + 2" in

  match expr.node with
  | Ast.Binary (Ast.Add, lhs, rhs) -> (
      match (lhs.node, rhs.node) with
      | Ast.Int l, Ast.Int r ->
          check int64 "lhs operand" 1L l;
          check int64 "rhs operand" 2L r
      | _ -> fail "Expected Int operands")
  | _ -> fail "Expected Add binary expression"

let test_left_associativity () =
  let expr = parse "1 + 2 + 3" in

  match expr.node with
  | Ast.Binary (Ast.Add, lhs, rhs) -> (
      match rhs.node with
      | Ast.Int 3L -> (
          match lhs.node with
          | Ast.Binary (Ast.Add, l, r) -> (
              match (l.node, r.node) with
              | Ast.Int 1L, Ast.Int 2L -> ()
              | _ -> fail "Expected lhs to be (1 + 2)")
          | _ -> fail "Expected lhs to be a binary expression")
      | _ -> fail "Expected rhs operand to be 3")
  | _ -> fail "Expected top-level Add binary expression"

let test_precedence () =
  let expr = parse "2 * 3 + 4" in

  match expr.node with
  | Ast.Binary (Ast.Add, lhs, rhs) -> (
      match rhs.node with
      | Ast.Int 4L -> (
          match lhs.node with
          | Ast.Binary (Ast.Mul, l, r) -> (
              match (l.node, r.node) with
              | Ast.Int 2L, Ast.Int 3L -> ()
              | _ -> fail "Expected lhs to be (2 * 3)")
          | _ -> fail "Expected lhs to be a multiplication")
      | _ -> fail "Expected rhs operand to be 4")
  | _ -> fail "Expected top-level Add expression"

let test_parentheses_override_precedence () =
  let expr = parse "(2 + 3) * 4" in

  match expr.node with
  | Ast.Binary (Ast.Mul, lhs, rhs) -> (
      match rhs.node with
      | Ast.Int 4L -> (
          match lhs.node with
          | Ast.Binary (Ast.Add, l, r) -> (
              match (l.node, r.node) with
              | Ast.Int 2L, Ast.Int 3L -> ()
              | _ -> fail "Expected (2 + 3) inside parentheses")
          | _ -> fail "Expected lhs to be an addition")
      | _ -> fail "Expected rhs operand to be 4")
  | _ -> fail "Expected top-level multiplication"

let test_parentheses_single_value () =
  let expr = parse "(42)" in

  match expr.node with
  | Ast.Int n -> check int64 "value" 42L n
  | _ -> fail "Expected Int inside parentheses"

let test_nested_parentheses () =
  let expr = parse "((1 + 2))" in

  match expr.node with
  | Ast.Binary (Ast.Add, lhs, rhs) -> (
      match (lhs.node, rhs.node) with
      | Ast.Int 1L, Ast.Int 2L -> ()
      | _ -> fail "Expected (1 + 2)")
  | _ -> fail "Expected addition expression"

let test_unary_minus_basic () =
  let expr = parse "-5" in

  match expr.node with
  | Ast.Unary (Ast.Negate, inner) -> (
      match inner.node with
      | Ast.Int 5L -> ()
      | _ -> fail "Expected inner Int 5")
  | _ -> fail "Expected UnaryMinus"

let test_double_unary_minus () =
  let expr = parse "--5" in

  match expr.node with
  | Ast.Unary (Ast.Negate, inner) -> (
      match inner.node with
      | Ast.Unary (Ast.Negate, inner2) -> (
          match inner2.node with Ast.Int 5L -> () | _ -> fail "Expected Int 5")
      | _ -> fail "Expected nested UnaryMinus")
  | _ -> fail "Expected UnaryMinus"

let test_unary_with_addition () =
  let expr = parse "-5 + 3" in

  match expr.node with
  | Ast.Binary (Ast.Add, lhs, rhs) -> (
      match (lhs.node, rhs.node) with
      | Ast.Unary (Ast.Negate, inner), Ast.Int 3L -> (
          match inner.node with Ast.Int 5L -> () | _ -> fail "Expected Int 5")
      | _ -> fail "Expected (-5) + 3")
  | _ -> fail "Expected Add expression"

let test_unary_precedence () =
  let expr = parse "-3 * 4" in

  match expr.node with
  | Ast.Binary (Ast.Mul, lhs, rhs) -> (
      match (lhs.node, rhs.node) with
      | Ast.Unary (Ast.Negate, inner), Ast.Int 4L -> (
          match inner.node with Ast.Int 3L -> () | _ -> fail "Expected Int 3")
      | _ -> fail "Expected (-3) * 4")
  | _ -> fail "Expected multiplication"

let test_unary_parentheses () =
  let expr = parse "-(1 + 2)" in

  match expr.node with
  | Ast.Unary (Ast.Negate, inner) -> (
      match inner.node with
      | Ast.Binary (Ast.Add, l, r) -> (
          match (l.node, r.node) with
          | Ast.Int 1L, Ast.Int 2L -> ()
          | _ -> fail "Expected (1 + 2)")
      | _ -> fail "Expected addition inside unary")
  | _ -> fail "Expected UnaryMinus"

let test_multiple_unary () =
  let expr = parse "-2 * -3" in

  match expr.node with
  | Ast.Binary (Ast.Mul, lhs, rhs) -> (
      match (lhs.node, rhs.node) with
      | Ast.Unary (Ast.Negate, l), Ast.Unary (Ast.Negate, r) -> (
          match (l.node, r.node) with
          | Ast.Int 2L, Ast.Int 3L -> ()
          | _ -> fail "Expected Ints inside unary")
      | _ -> fail "Expected unary operands")
  | _ -> fail "Expected multiplication"

(* The remaining tests compare against a compact prefix notation, which keeps
   the shape of a tree readable: [1 - 2 + 3] is [(+ (- 1 2) 3)]. *)

let rec show_type (annotation : Ast.type_expr) =
  match annotation.node with
  | Ast.TypeName (name, []) -> name.node
  | Ast.TypeVariable name -> name
  | Ast.TypeName (name, arguments) ->
      Printf.sprintf "%s<%s>" name.node
        (String.concat ", " (List.map show_type arguments))
  | Ast.TypeQualified (name, []) -> Ast.qualified_source name
  | Ast.TypeQualified (name, arguments) ->
      Printf.sprintf "%s<%s>"
        (Ast.qualified_source name)
        (String.concat ", " (List.map show_type arguments))
  | Ast.TypeFunction (params, uses, result) ->
      Printf.sprintf "((%s)%s -> %s)"
        (String.concat ", " (List.map show_type params))
        (Ast.uses_source uses) (show_type result)

let rec show (expr : Ast.expr) =
  match expr.node with
  | Ast.Int n -> Int64.to_string n
  | Ast.Dec n -> Decimal.to_string n
  | Ast.Float f -> Printf.sprintf "%F" f
  | Ast.String text -> Token.string_literal text
  | Ast.Char character -> Token.char_literal character
  | Ast.List elements ->
      Printf.sprintf "[%s]" (String.concat " " (List.map show elements))
  | Ast.Var name | Ast.Constructor name -> name.node
  | Ast.QualifiedVar name | Ast.QualifiedConstructor name ->
      Ast.qualified_source name
  | Ast.Unary (op, operand) ->
      Printf.sprintf "(%s %s)" (Ast.unary_op_symbol op) (show operand)
  | Ast.Binary (op, left, right) ->
      Printf.sprintf "(%s %s %s)" (Ast.binary_op_symbol op) (show left)
        (show right)
  | Ast.Call (callee, arguments) ->
      Printf.sprintf "(call %s)"
        (String.concat " " (show callee :: List.map show_argument arguments))
  | Ast.Pipe { value; callee; arguments; _ } ->
      Printf.sprintf "(|> %s (call %s))" (show value)
        (String.concat " " (show callee :: List.map show_argument arguments))
  | Ast.Access (value, field) ->
      Printf.sprintf "(. %s %s)" (show value) field.node
  | Ast.Update { constructor; from; changes } ->
      Printf.sprintf "(update %s ..%s %s)" (show constructor) (show from)
        (String.concat " " (List.map show_argument changes))
  | Ast.If (condition, then_branch, else_branch) ->
      Printf.sprintf "(if %s %s %s)" (show condition) (show then_branch)
        (show else_branch)
  | Ast.Let (locals, body) ->
      Printf.sprintf "(let [%s] %s)"
        (String.concat " " (List.map show_local locals))
        (show body)
  | Ast.Lambda (params, body) ->
      Printf.sprintf "(fn (%s) %s)" (show_params params) (show body)
  | Ast.Match { subject; branches; _ } ->
      Printf.sprintf "(match %s %s)" (show subject)
        (String.concat " "
           (List.map
              (fun (branch : Ast.branch) ->
                Printf.sprintf "[%s -> %s]"
                  (Ast.pattern_source branch.pattern)
                  (show branch.body))
              branches))
  | Ast.Handle { target; state; branches; _ } ->
      let branch (branch : Ast.handler_branch) =
        Printf.sprintf "[%s(%s) -> %s]" (show branch.operation)
          (String.concat ", "
             (List.map
                (fun (name : string Ast.located) -> name.node)
                branch.params))
          (show branch.answer)
      in
      let state =
        match state with
        | None -> ""
        | Some (name, initial) ->
            Printf.sprintf " (%s = %s)" name.node (show initial)
      in
      Printf.sprintf "(handle %s%s %s)" (show target) state
        (String.concat " " (List.map branch branches))

and show_local (local : Ast.local) =
  match local with
  | Declared decl -> show_decl decl
  | TakenApart { pattern; body } ->
      Printf.sprintf "(%s = %s)" (Ast.pattern_source pattern) (show body)
  | Fallible { pattern; body; _ } ->
      Printf.sprintf "(%s <- %s)" (Ast.pattern_source pattern) (show body)

and show_argument (argument : Ast.argument) =
  match argument with
  | Positional value -> show value
  | Field (name, value) -> Printf.sprintf "%s=%s" name.node (show value)
  | Named (name, value) -> Printf.sprintf "~%s=%s" name.node (show value)

and show_params (params : Ast.param list) =
  let param (param : Ast.param) =
    let name = (if param.named then "~" else "") ^ param.name.node in
    match param.annotation with
    | None -> name
    | Some annotation -> Printf.sprintf "%s : %s" name (show_type annotation)
  in
  String.concat ", " (List.map param params)

and show_where constraints =
  let show_constraint = function
    | Ast.TypeConstraint { variable; constraint_name } ->
        Printf.sprintf "%s : %s" variable.node
          (Ast.constraint_source constraint_name).node
    | Ast.Fits { variable; allowance } ->
        Printf.sprintf "%s fits (%s)" variable.node
          (Ast.requirements_source allowance.node)
  in
  match constraints with
  | [] -> ""
  | _ -> " where " ^ String.concat ", " (List.map show_constraint constraints)

and show_decl (decl : Ast.decl) =
  match decl.node with
  | Ast.Value { name; annotation = None; body; _ } ->
      Printf.sprintf "(%s = %s)" name.node (show body)
  | Ast.Value { name; annotation = Some annotation; body; _ } ->
      Printf.sprintf "(%s : %s = %s)" name.node (show_type annotation)
        (show body)
  | Ast.Function { name; params; uses; return_type; constraints; body; _ } ->
      Printf.sprintf "(fun %s (%s)%s%s%s = %s)" name.node (show_params params)
        (Ast.uses_source uses)
        (match return_type with
        | None -> ""
        | Some return_type -> " : " ^ show_type return_type)
        (show_where constraints) (show body)

let parses_as expected source () =
  check string source expected (show (parse source))

let show_type_decl (decl : Ast.type_decl) =
  Printf.sprintf "(type %s%s = %s)" decl.name.node
    (match decl.params with
    | [] -> ""
    | params ->
        Printf.sprintf "<%s>"
          (String.concat ", "
             (List.map (fun (param : string Ast.located) -> param.node) params)))
    (String.concat " | "
       (List.map
          (fun (constructor : Ast.constructor_decl) ->
            match constructor.fields with
            | [] -> constructor.name.node
            | fields ->
                Printf.sprintf "%s(%s)" constructor.name.node
                  (String.concat ", "
                     (List.map
                        (fun (field : Ast.field_decl) ->
                          match field.name with
                          | None -> show_type field.field_type
                          | Some name ->
                              Printf.sprintf "%s : %s" name.node
                                (show_type field.field_type))
                        fields)))
          decl.constructors))

let show_exposing (exposing : Ast.exposed list) =
  Printf.sprintf "[%s]"
    (String.concat " " (List.map Ast.exposed_source exposing))

let show_header (header : Ast.header) =
  Printf.sprintf "(module %s %s)" header.module_name.node
    (show_exposing header.exposing)

let test_header_only () =
  let filename = "Shape.nite" in
  let header = Parser.parse_header ~filename in
  let source =
    "## Shapes.\nmodule Geometry.Shape\n exposing (Shape(..), area)\n"
  in
  (match header (source ^ "import\nfun") with
  | Ok (Some parsed) ->
      check string "the full header" "(module Geometry.Shape [Shape(..) area])"
        (show_header parsed);
      check bool "docs and locations match a complete parse" true
        (match Parser.parse_program ~filename source with
        | Ok program -> program.header = Some parsed
        | Error _ -> false)
  | _ -> fail "expected the header without parsing imports");
  check bool "no header" true (header "main =" = Ok None);
  let bad = "module Shape exposing (area,)" in
  match (header bad, Parser.parse_program ~filename bad) with
  | Error here, Error whole ->
      check bool "same header diagnostic" true (here = whole)
  | _ -> fail "expected a malformed header to fail"

let show_import (import : Ast.import) =
  Printf.sprintf "(import %s%s%s)" import.module_name.node
    (match import.alias with None -> "" | Some alias -> " as " ^ alias.node)
    (match import.exposing with
    | [] -> ""
    | exposing -> " " ^ show_exposing exposing)

let show_foreign (foreign : Ast.foreign_decl) =
  Printf.sprintf "(foreign %s (%s)%s : %s%s)" foreign.name.node
    (show_params foreign.params)
    (Ast.uses_source foreign.uses)
    (show_type foreign.return_type)
    (show_where foreign.constraints)

let show_effect (effect_ : Ast.effect_decl) =
  let show_operation (operation : Ast.operation) =
    Printf.sprintf "(%s (%s) : %s)" operation.name.node
      (show_params operation.params)
      (show_type operation.return_type)
  in
  match effect_.operations with
  | [] -> Printf.sprintf "(foreign effect %s)" effect_.name.node
  | ops ->
      Printf.sprintf "(effect %s %s)" effect_.name.node
        (String.concat " " (List.map show_operation ops))

let show_capability (decl : Ast.capability) =
  let member = decl.member in
  Printf.sprintf "(constraint %s<%s> (%s (%s) : %s))" decl.name.node
    decl.parameter.node member.name.node
    (show_params member.params)
    (show_type member.return_type)

let show_implementation (decl : Ast.implementation) =
  Printf.sprintf "(implement %s for %s%s%s)"
    (Ast.constraint_source decl.capability).node (show_type decl.target)
    (show_where decl.constraints)
    (match decl.provider with None -> "" | Some name -> " = " ^ name.node)

(* Declarations grouped by kind, as the parser returns them. *)
let program source =
  match Parser.parse_program ~filename:"test.nite" source with
  | Ok program ->
      String.concat " "
        (List.map show_header (Option.to_list program.header)
        @ List.map show_import program.imports
        @ List.map show_type_decl program.types
        @ List.map show_effect program.effects
        @ List.map show_capability program.capabilities
        @ List.map show_implementation program.implementations
        @ List.map show_foreign program.foreign
        @ List.map show_decl program.declarations)
  | Error diagnostic -> fail diagnostic.message

let source_order () =
  let source =
    {|module Sample exposing (f)
import Option
x = 1
type T = T
effect Time = fun now() : Int end
fun f() = x
constraint Size<a> = fun size(x : a) : Int end
implement Size for T = measure
foreign fun measure(x : T) : Int
y = f()|}
  in
  match Parser.parse_program ~filename:"Sample.nite" source with
  | Error diagnostic -> fail diagnostic.message
  | Ok p -> (
      match Ast.definitions p with
      | [
       Term x;
       Type t;
       Effect e;
       Term f;
       Capability c;
       Implementation i;
       Foreign m;
       Term y;
      ] ->
          check bool "original nodes" true
            (x == List.hd p.declarations
            && t == List.hd p.types
            && e == List.hd p.effects
            && f == List.nth p.declarations 1
            && c == List.hd p.capabilities
            && i == List.hd p.implementations
            && m == List.hd p.foreign
            && y == List.nth p.declarations 2)
      | _ -> fail "definitions out of source order")

let program_parses_as expected source () =
  check string source expected (program source)

(* The diagnostic for [source] parsed as a whole file: "line:column: message". *)
let program_error source =
  match Parser.parse_program ~filename:"test.nite" source with
  | Ok _ -> fail ("expected a parse error for: " ^ source)
  | Error diagnostic ->
      Printf.sprintf "%d:%d: %s" diagnostic.location.position.line
        diagnostic.location.position.column diagnostic.message

let fails_with expected source () =
  check string source expected (program_error source)

let misplaced_dots column =
  fails_with
    (Printf.sprintf
       "1:%d: `..` is not an operator in Midnite; write `List.range(~from = 1, \
        ~through = 5)` for the numbers from 1 to 5"
       column)

(* The hint of the diagnostic for [source] parsed as a whole file. *)
let hints ?related expected source () =
  match Parser.parse_program ~filename:"test.nite" source with
  | Ok _ -> fail ("expected a parse error for: " ^ source)
  | Error diagnostic ->
      Option.iter
        (fun expected ->
          check
            (list (pair string string))
            "related" [ expected ]
            (List.map
               (fun (r : Common.Diagnostics.related) ->
                 (Common.Location.to_string r.location, r.message))
               diagnostic.related))
        related;
      check (option string) source (Some expected) diagnostic.hint

(* [source], parsed as a whole file, is rejected without a hint. *)
let has_no_hint source () =
  match Parser.parse_program ~filename:"test.nite" source with
  | Ok _ -> fail ("expected a parse error for: " ^ source)
  | Error diagnostic -> check (option string) source None diagnostic.hint

(* What [source] documents, in the order that [program] shows a file in: each
   thing that has a doc comment, with the lines of that comment. *)
let documented source =
  let lines doc = String.split_on_char '\n' (Doc_comment.text doc) in
  let entry name doc = Option.map (fun doc -> (name, lines doc)) doc in
  match Parser.parse_program ~filename:"test.nite" source with
  | Ok program ->
      List.filter_map Fun.id
        (List.map
           (fun (header : Ast.header) ->
             entry ("module " ^ header.module_name.node) header.doc)
           (Option.to_list program.header)
        @ List.map
            (fun (decl : Ast.type_decl) ->
              entry ("type " ^ decl.name.node) decl.doc)
            program.types
        @ List.map
            (fun (foreign : Ast.foreign_decl) ->
              entry ("foreign fun " ^ foreign.name.node) foreign.doc)
            program.foreign
        @ List.map
            (fun (decl : Ast.decl) ->
              entry
                ((match decl.node with
                   | Ast.Function _ -> "fun "
                   | Ast.Value _ -> "")
                ^ (Ast.decl_name decl).node)
                (Ast.decl_doc decl))
            program.declarations)
  | Error diagnostic -> fail diagnostic.message

let documents expected source () =
  check (list (pair string (list string))) source expected (documented source)

(* The doc comment of the only declaration of [source]. *)
let only_doc source =
  match Parser.parse_program ~filename:"test.nite" source with
  | Ok { declarations = [ decl ]; _ } -> (
      match Ast.decl_doc decl with
      | Some doc -> doc
      | None -> fail ("expected a doc comment in: " ^ source))
  | Ok _ -> fail ("expected one declaration in: " ^ source)
  | Error diagnostic -> fail diagnostic.message

let test_doc_locations () =
  let doc = only_doc "  ## One.\n  ##\n  ##   Really.\n  one = 1" in
  let place (location : Common.Location.t) =
    ( (location.position.line, location.position.column),
      (location.span.start, location.span.stop) )
  in
  let places = pair (pair int int) (pair int int) in
  check places "the doc comment, from its first `#` to its end"
    ((1, 3), (2, 29))
    (place doc.location);
  match doc.parts with
  | [ Prose [ first; empty; last ] ] ->
      check places "the text of a line" ((1, 6), (5, 9)) (place first.location);
      check places "a line with no text is its `##`"
        ((2, 3), (12, 14))
        (place empty.location);
      check string "the blanks after the first one belong to the text"
        "  Really." last.node;
      check places "and its place starts with them"
        ((3, 6), (20, 29))
        (place last.location)
  | _ -> fail "expected three lines"

(* The parts of the doc comment of the only declaration of [source]: "prose"
   or "code", what a code block says it holds, and the lines. *)
let doc_parts source =
  let text lines =
    String.concat "|"
      (List.map (fun (line : string Ast.located) -> line.node) lines)
  in
  List.map
    (fun (part : Ast.doc_part) ->
      match part with
      | Prose lines -> Printf.sprintf "prose: %s" (text lines)
      | Code { kind = Examples; lines; _ } ->
          Printf.sprintf "code: %s" (text lines)
      | Code { kind = Display info; lines; _ } ->
          Printf.sprintf "code %s: %s" info (text lines))
    (only_doc source).parts

let has_parts expected source () =
  check (list string) source expected (doc_parts source)

let test_doc_text () =
  let doc =
    only_doc "## The area\n## of a shape.\n##\n## More about it.\none = 1"
  in
  check string "the text is the lines" "The area\nof a shape.\n\nMore about it."
    (Doc_comment.text doc);
  check string "the summary is the first paragraph, on one line"
    "The area of a shape." (Doc_comment.summary doc);
  check string "a doc comment of one line is its own summary" "One."
    (Doc_comment.summary (only_doc "## One.\none = 1"))

let test_doc_tags () =
  let doc =
    only_doc
      "## One.\n\
       ## ~~~text\n\
       ## @since not a version\n\
       ## ~~~~\n\
       ##\n\
       ## @since 12.0.34\n\
       ## @stability experimental\n\
       one = 1"
  in
  check string "body, including both fences"
    "One.\n~~~text\n@since not a version\n~~~~" (Doc_comment.text doc);
  check string "only the first paragraph" "One." (Doc_comment.summary doc);
  check string "no blank line needed before a tag" "One."
    (Doc_comment.summary (only_doc "## One.\n## @since 0.1.0\none = 1"));
  match (doc.stability, doc.since) with
  | Some { node = Experimental; location }, Some since ->
      check string "stability" "test.nite:7:4"
        (Common.Location.to_string location);
      check string "version" "12.0.34" since.node;
      check string "where it was written" "test.nite:6:4"
        (Common.Location.to_string since.location)
  | _ -> fail "expected both tags"

let test_doc_deprecation () =
  let doc =
    only_doc
      "## One.\n\
       ## ```text\n\
       ## @deprecated is literal here\n\
       ## ```\n\
       ## @deprecated 1.10.0  Use `two` instead.\n\
       ## @since 1.9.0\n\
       ## @stability stable\n\
       one = 1"
  in
  check string "a notice is not part of the body"
    "One.\n```text\n@deprecated is literal here\n```" (Doc_comment.text doc);
  check string "summary" "One." (Doc_comment.summary doc);
  match (doc.stability, doc.deprecated) with
  | Some { node = Stable; _ }, Some { node = { version; message }; location } ->
      check string "the first version to discourage use" "1.10.0" version;
      check string "migration advice" "Use `two` instead." message;
      check string "the original tag" "test.nite:5:4"
        (Common.Location.to_string location)
  | _ -> fail "a stable API can also be deprecated"

(* The examples of the doc comment of the only declaration of [source], each
   as its lines. *)
let examples_of source =
  match Example.of_doc (only_doc source) with
  | Ok examples ->
      List.map
        (fun (example : Example.t) ->
          List.map (fun (line : string Ast.located) -> line.node) example.lines)
        examples
  | Error diagnostic -> fail diagnostic.message

let has_examples expected source () =
  check (list (list string)) source expected (examples_of source)

(* The mistake in the examples of the doc comment of the only declaration of
   [source], which is in how they are laid out or in how one of them is
   written. *)
let example_error source =
  let ( let* ) = Result.bind in
  match
    let* examples = Example.of_doc (only_doc source) in
    List.fold_left
      (fun parsed example ->
        let* () = parsed in
        Result.map ignore (Example.parse example))
      (Ok ()) examples
  with
  | Ok () -> fail ("expected a mistake in an example of: " ^ source)
  | Error diagnostic -> diagnostic

let example_fails_with expected source () =
  let diagnostic = example_error source in
  check string source expected
    (Printf.sprintf "%d:%d: %s" diagnostic.location.position.line
       diagnostic.location.position.column diagnostic.message)

let example_hints expected source () =
  check (option string) source (Some expected) (example_error source).hint

(* An example is read where it stands: every location in it is one of the file
   that its doc comment is in. *)
let test_example_locations () =
  let source =
    "one = 1\n\n\
     ## Twö.\n\
     ##\n\
     ##   ```\n\
     ##   two ==\n\
     ##     1 + one\n\
     ##   ```\n\
     two = 2"
  in
  let doc =
    match Parser.parse_program ~filename:"test.nite" source with
    | Ok { declarations = [ _; two ]; _ } -> Option.get (Ast.decl_doc two)
    | Ok _ -> fail "expected two declarations"
    | Error diagnostic -> fail diagnostic.message
  in
  let example =
    match Example.of_doc doc with
    | Ok [ example ] -> example
    | Ok _ -> fail "expected one example"
    | Error diagnostic -> fail diagnostic.message
  in
  let written (location : Common.Location.t) =
    String.sub source location.span.start
      (location.span.stop - location.span.start)
  in
  let place (location : Common.Location.t) =
    (location.position.line, location.position.column)
  in
  check string "the example, from its first character to its last"
    "two ==\n##     1 + one" (written example.location);
  check string "on one line" "two == 1 + one" (Example.text example);
  match Example.parse example with
  | Ok ({ node = Binary (Eq, left, right); _ } as whole) ->
      check string "the file" "test.nite" whole.location.filename;
      check (pair int int) "where it starts" (6, 6) (place whole.location);
      check string "the left side" "two" (written left.location);
      check (pair int int) "the right side, on the next line" (7, 8)
        (place right.location);
      check string "and what is written there" "1 + one"
        (written right.location)
  | Ok _ -> fail "expected a comparison"
  | Error diagnostic -> fail diagnostic.message

let test_multiline_example () =
  let source =
    String.concat "\r\n"
      [
        "## A page.";
        "## ```";
        {|## """|};
        "##   Title";
        "##";
        "##   First  ";
        "##   Second";
        {|##   """ == page|};
        "## ```";
        {|page = ""|};
      ]
  in
  match Example.of_doc (only_doc source) with
  | Ok [ example ] -> (
      match Example.parse example with
      | Ok ({ node = Binary (Eq, _, right); _ } as expr) ->
          check string "padding for omitted bytes isn't part of the string"
            {|(== "Title\n\nFirst\nSecond" page)|} (show expr);
          check (pair int int) "after the closing quotes" (8, 13)
            (right.location.position.line, right.location.position.column);
          check string "the original byte offset" "page"
            (String.sub source right.location.span.start 4)
      | Ok _ -> fail "expected a comparison"
      | Error diagnostic -> fail diagnostic.message)
  | _ -> fail "expected one example"

let test_foreign_locations () =
  match
    Parser.parse_program ~filename:"test.nite"
      "foreign fun same(a : t, b : t) : Bool where t : Eq\nx = 1"
  with
  | Ok { foreign = [ same ]; declarations = [ _ ]; _ } ->
      let span (location : Common.Location.t) =
        (location.span.start, location.span.stop)
      in
      check (pair int int) "the keyword" (0, 7) (span same.keyword);
      check (pair int int) "its name" (12, 16) (span same.name.location);
      check (pair int int) "the declaration" (0, 50) (span same.location)
  | Ok _ -> fail "expected a foreign function and a value"
  | Error diagnostic -> fail diagnostic.message

let test_expression_must_end () =
  match Parser.parse_expression ~filename:"test.nite" "1 2" with
  | Ok _ -> fail "trailing input was accepted"
  | Error diagnostic ->
      check string "message"
        "expected the end of the expression, but found the number `2`"
        diagnostic.message

let test_locations () =
  let expr = parse "f(1) + (2 * 3)" in
  check (pair int int) "whole expression" (0, 14)
    (expr.location.span.start, expr.location.span.stop);
  match expr.node with
  | Ast.Binary (_, call, product) ->
      check (pair int int) "call" (0, 4)
        (call.location.span.start, call.location.span.stop);
      (* Parentheses leave no node, but the location covers them. *)
      check (pair int int) "parenthesized" (7, 14)
        (product.location.span.start, product.location.span.stop)
  | _ -> fail "expected a binary expression"

(* A pipe covers its value and its call, and keeps where the call is: that is
   what a message about the call points at. *)
let test_pipe_locations () =
  let expr = parse "numbers |> List.take(~count = 3) |> f()" in
  let span (location : Common.Location.t) =
    (location.span.start, location.span.stop)
  in
  match expr.node with
  | Ast.Pipe { value = { node = Ast.Pipe first; _ } as inner; call; _ } ->
      check (pair int int) "the whole pipeline" (0, 39) (span expr.location);
      check (pair int int) "the last call" (36, 39) (span call);
      check (pair int int) "what is piped into it" (0, 32) (span inner.location);
      check (pair int int) "the first call" (11, 32) (span first.call);
      check (pair int int) "the first value" (0, 7) (span first.value.location)
  | _ -> fail "expected a pipe into a pipe"

(* Looking for a placeholder by scanning the entire call after each pipe
   would read the innermost argument once per enclosing call. *)
let test_nested_pipes () =
  let allocated count last =
    let source =
      String.concat "" (List.init count (fun _ -> "x |> f("))
      ^ last ^ String.make count ')'
    in
    let before = Gc.allocated_bytes () in
    let result = Parser.parse_expression ~filename:"test.nite" source in
    let bytes = Gc.allocated_bytes () -. before in
    check bool "only the placeholder fails" (last = "_")
      (Result.is_error result);
    bytes
  in
  List.iter
    (fun last ->
      let small = allocated 64 last and large = allocated 256 last in
      check bool "four times the depth, under eight times the allocation" true
        (large < 8. *. small))
    [ "x"; "_" ]

let test_call_inputs () =
  let inputs expr =
    match Ast.call_inputs expr with
    | Some (callee, arguments) -> List.map show (callee :: arguments)
    | None -> fail "expected a call"
  in
  let piped = parse "read() |> choose()(extra())" in
  check (list string) "as written"
    [ "(call read)"; "(call choose)"; "(call extra)" ]
    (List.map show (Ast.children piped));
  let order = [ "(call choose)"; "(call read)"; "(call extra)" ] in
  check (list string) "piped" order (inputs piped);
  check (list string) "direct" order
    (inputs (parse "choose()(read(), extra())"));
  check (list string) "a named argument follows the input"
    [ "List.take"; "xs"; "(call count)" ]
    (inputs (parse "xs |> List.take(~count = count())"))

let test_fallible_locations () =
  match (parse "let Some(n)<-read() in Some(n)").node with
  | Ast.Let ([ Fallible { pattern; arrow; body } ], _) ->
      let span (location : Common.Location.t) =
        (location.span.start, location.span.stop)
      in
      check (pair int int) "the pattern" (4, 11) (span pattern.location);
      check (pair int int) "the arrow" (11, 13) (span arrow);
      check (pair int int) "the value" (13, 19) (span body.location)
  | _ -> fail "expected a fallible binding"

let test_fn_location () =
  let expr = parse "f(fn (x) -> x + 1, 2)" in
  match expr.node with
  | Ast.Call (_, [ Positional lambda; _ ]) ->
      (* From the keyword to the end of the body. *)
      check (pair int int) "fn" (2, 17)
        (lambda.location.span.start, lambda.location.span.stop)
  | _ -> fail "expected a call with two arguments"

(* The span of a node: where it starts and where it stops. *)
let span (location : Common.Location.t) =
  (location.span.start, location.span.stop)

let test_module_locations () =
  let source =
    "module Shape exposing (Shape(..), area)\n\
     import Geometry.Point as Point exposing (Point, origin)\n\
     import Palette\n\
     area = 1"
  in
  match Parser.parse_program ~filename:"test.nite" source with
  | Error diagnostic -> fail diagnostic.message
  | Ok { header = Some header; imports = [ point; palette ]; _ } -> (
      check (pair int int) "the header" (0, 39) (span header.location);
      check (pair int int) "its name" (7, 12) (span header.module_name.location);
      (match header.exposing with
      | [
       (Ast.ExposedUpper { location; name; members = true } as shape);
       (Ast.ExposedValue area as value);
      ] ->
          check (pair int int) "a type with its constructors" (23, 32)
            (span location);
          check (pair int int) "the name of the type" (23, 28)
            (span name.location);
          check (pair int int) "the same, as a name" (23, 28)
            (span (Ast.exposed_name shape).location);
          check (pair int int) "a value" (34, 38) (span area.location);
          check string "a value, as a name" "area" (Ast.exposed_name value).node
      | _ -> fail "expected a type and a value");
      check (pair int int) "an import with a list" (40, 95)
        (span point.location);
      check (pair int int) "a dotted name" (47, 61)
        (span point.module_name.location);
      (match point.alias with
      | Some alias ->
          check (pair int int) "an alias" (65, 70) (span alias.location)
      | None -> fail "expected an alias");
      check (pair int int) "an import on its own" (96, 110)
        (span palette.location);
      match palette.alias with None -> () | Some _ -> fail "expected no alias")
  | Ok _ -> fail "expected a header and two imports"

let test_name_locations () =
  let source = "match (Box) with | ((item)) -> ((item)) end" in
  let text (at : Common.Location.t) =
    String.sub source at.span.start (at.span.stop - at.span.start)
  in
  match (parse source).node with
  | Ast.Match
      {
        subject = { node = Constructor box; _ };
        branches =
          [
            {
              pattern = { node = PatternName binding; location };
              body = { node = Var use; _ };
            };
          ];
        _;
      } ->
      check string "whole pattern" "((item))" (text location);
      check string "constructor" "Box" (text box.location);
      check string "binding" "item" (text binding.location);
      check string "reference" "item" (text use.location);
      check bool "distinct tokens" true (binding.location <> use.location)
  | _ -> fail "expected parenthesized names"

let test_qualified_locations () =
  let expr = parse "Geometry.Shape.area(Shape.Circle)" in
  match expr.node with
  | Ast.Call
      ( { node = Ast.QualifiedVar area; location },
        [
          Positional
            { node = Ast.QualifiedConstructor circle; location = argument };
        ] ) ->
      check (pair int int) "the whole name" (0, 19) (span location);
      check string "the module" "Geometry.Shape" area.qualifier.node;
      check (pair int int) "where the module is" (0, 14)
        (span area.qualifier.location);
      check (pair int int) "the name" (15, 19) (span area.name.location);
      check (pair int int) "a constructor" (20, 32) (span argument);
      check string "its module" "Shape" circle.qualifier.node;
      check (pair int int) "its name" (26, 32) (span circle.name.location)
  | _ -> fail "expected a call of a qualified name"

(* A [>] that the lexer read as part of a [>=] closes the type, and the [=]
   is a token of its own after it. *)
let test_angle_bracket_locations () =
  (match Parser.parse_program ~filename:"test.nite" "x : List<Int>= []" with
  | Ok
      {
        declarations =
          [ { node = Ast.Value { annotation = Some list; body; _ }; _ } ];
        _;
      } ->
      check (pair int int) "a type closed by the `>` of a `>=`" (4, 13)
        (span list.location);
      (match list.node with
      | TypeName (name, _) ->
          check (pair int int) "just the name" (4, 8) (span name.location)
      | _ -> fail "expected a type name");
      check (pair int int) "what follows the `=`" (15, 17) (span body.location)
  | Ok _ -> fail "expected one value with an annotation"
  | Error diagnostic -> fail diagnostic.message);
  match Parser.parse_program ~filename:"test.nite" "x : List<Int>=\n  )" with
  | Ok _ -> fail "expected a parse error"
  | Error diagnostic ->
      check (pair int int) "an error after the `=`" (2, 3)
        (diagnostic.location.position.line, diagnostic.location.position.column)

let test_qualified_type_and_pattern_locations () =
  let source =
    "fun f(s : Shape.Shape, o : Option.Option<Int>) =\n\
    \  match s with | Shape.Circle(r) -> r | Shape.Dot -> 0 end"
  in
  match Parser.parse_program ~filename:"test.nite" source with
  | Ok
      {
        declarations =
          [
            {
              node =
                Ast.Function
                  {
                    params =
                      [
                        { annotation = Some shape; _ };
                        { annotation = Some option; _ };
                      ];
                    body =
                      { node = Ast.Match { branches = [ circle; dot ]; _ }; _ };
                    _;
                  };
              _;
            };
          ];
        _;
      } ->
      check (pair int int) "a type" (10, 21) (span shape.location);
      check (pair int int) "a type with arguments" (27, 45)
        (span option.location);
      check (pair int int) "a pattern with arguments" (66, 81)
        (span circle.pattern.location);
      check (pair int int) "a pattern alone" (89, 98)
        (span dot.pattern.location)
  | Ok _ -> fail "expected one function with a match"
  | Error diagnostic -> fail diagnostic.message

let test_hint_for_missing_operator () =
  match
    Parser.parse_program ~filename:"test.nite" "main = let total = a b in total"
  with
  | Ok _ -> fail "expected a parse error"
  | Error diagnostic ->
      check int "points at the stray name" 22
        diagnostic.location.position.column;
      check (option string) "hint"
        (Some
           "if `b` was meant to continue the expression before it, an operator \
            or `,` is missing")
        diagnostic.hint

let test_match_location () =
  let expr = parse "1 + match x with | A -> 2 end" in
  match expr.node with
  | Ast.Binary (_, _, matched) -> (
      (* From the keyword to [end]. *)
      check (pair int int) "match" (4, 29)
        (matched.location.span.start, matched.location.span.stop);
      match matched.node with
      | Ast.Match { keyword; branches = [ branch ]; _ } ->
          check (pair int int) "keyword" (4, 9)
            (keyword.span.start, keyword.span.stop);
          check (pair int int) "pattern" (19, 20)
            ( branch.pattern.location.span.start,
              branch.pattern.location.span.stop )
      | _ -> fail "expected a match with one branch")
  | _ -> fail "expected a binary expression"

let test_handler_locations () =
  let expr = parse "(handle run() with | C.ask(a, _) -> a end)" in
  match expr.node with
  | Ast.Handle { keyword; target; state = None; branches = [ branch ] } ->
      check (pair int int) "whole" (0, 42) (span expr.location);
      check (pair int int) "keyword" (1, 7) (span keyword);
      check (pair int int) "target" (8, 13) (span target.location);
      check (pair int int) "operation" (21, 26) (span branch.operation.location);
      check
        (list (pair int int))
        "parameters"
        [ (27, 28); (30, 31) ]
        (List.map
           (fun (name : string Ast.located) -> span name.location)
           branch.params);
      check (pair int int) "answer" (36, 37) (span branch.answer.location);
      check (list string) "the head is not a call" [ "(call run)"; "a" ]
        (List.map show (Ast.children expr))
  | _ -> fail "expected a handler with one branch"

let test_handler_state () =
  let expr =
    parse "handle x with count = start() | step() -> Pair(x, count) end"
  in
  match expr.node with
  | Ast.Handle { state = Some (name, initial); _ } ->
      check (pair int int) "state name" (14, 19) (span name.location);
      check (pair int int) "initial value" (22, 29) (span initial.location);
      check (list string) "children in source order"
        [ "x"; "(call start)"; "(call Pair x count)" ]
        (List.map show (Ast.children expr))
  | _ -> fail "expected a handler with state"

let test_field_locations () =
  let expr = parse "Point(x = 1, y)" in
  match expr.node with
  | Ast.Call (_, [ Field (name, value); Positional alone ]) ->
      check string "the name" "x" name.node;
      check (pair int int) "where the name is" (6, 7) (span name.location);
      check (pair int int) "where the value is" (10, 11) (span value.location);
      check (pair int int) "a name on its own" (13, 14) (span alone.location)
  | _ -> fail "expected a call with a field and a name"

let test_named_argument_locations () =
  let expr = parse "pad(text, ~width = 3, ~fill)" in
  match expr.node with
  | Ast.Call (_, [ Positional _; Named (width, three); Named (fill, variable) ])
    ->
      check (pair int int) "the name, without its tilde" (11, 16)
        (span width.location);
      check (pair int int) "the value" (19, 20) (span three.location);
      check (pair int int) "a name on its own" (23, 27) (span fill.location);
      check (pair int int) "the variable it passes" (23, 27)
        (span variable.location)
  | _ -> fail "expected a call with two named arguments"

let test_access_locations () =
  let expr = parse "line.start.x" in
  match expr.node with
  | Ast.Access (({ node = Ast.Access (_, start); _ } as inner), x) ->
      check (pair int int) "the whole read" (0, 12) (span expr.location);
      check (pair int int) "the value it reads from" (0, 10)
        (span inner.location);
      check (pair int int) "the first field" (5, 10) (span start.location);
      check (pair int int) "the second field" (11, 12) (span x.location)
  | _ -> fail "expected a field of a field"

let test_update_locations () =
  let expr = parse "Point(..line.start, x = 1)" in
  match expr.node with
  | Ast.Update { constructor; from; changes = [ Field (name, value) ] } ->
      check (pair int int) "the whole update" (0, 26) (span expr.location);
      check (pair int int) "the constructor" (0, 5) (span constructor.location);
      check (pair int int) "the value it copies" (8, 18) (span from.location);
      check (pair int int) "the name of the field" (20, 21) (span name.location);
      check (pair int int) "the new value" (24, 25) (span value.location)
  | _ -> fail "expected an update of one field"

(* In every base, only a prefix minus with just these digits for its
   operand can make the magnitude fit. Errors point at the digits alone. *)
let test_smallest_int digits largest () =
  let signed = "-" ^ digits in
  let expr = parse signed in
  check string signed "-9223372036854775808" (show expr);
  check (pair int int) "including the sign"
    (0, String.length signed)
    (span expr.location);
  parses_as "(match n [-9223372036854775808 -> 1])"
    ("match n with | - " ^ digits ^ " -> 1 end")
    ();
  let rejected before after =
    fails_with
      (Printf.sprintf
         "1:%d: the integer `%s` is too large; the largest Int is %s"
         (String.length before + 1)
         digits largest)
      (before ^ digits ^ after)
      ()
  in
  rejected "main = " "";
  rejected "main = match n with | " " -> 1 end";
  rejected "main = 0-" "";
  rejected "main = -(" ")";
  rejected "main = -" " ^ 0";
  rejected "main = -" "()";
  rejected "main = -" ".field"

let test_pattern_locations () =
  let expr = parse "match x with | Some(-1) -> 2 end" in
  match expr.node with
  | Ast.Match { branches = [ { pattern; _ } ]; _ } -> (
      check (pair int int) "constructor pattern" (15, 23)
        (pattern.location.span.start, pattern.location.span.stop);
      match pattern.node with
      | Ast.PatternConstructor (constructor, [ PatternPositional number ]) ->
          check (pair int int) "constructor name" (15, 19)
            (constructor.location.span.start, constructor.location.span.stop);
          (* The sign is part of the number. *)
          check (pair int int) "negative number" (20, 22)
            (number.location.span.start, number.location.span.stop)
      | _ -> fail "expected a constructor pattern with one argument")
  | _ -> fail "expected a match with one branch"

let test_list_pattern_locations () =
  let span (pattern : Ast.pattern) =
    (pattern.location.span.start, pattern.location.span.stop)
  in
  (match (parse "match x with | [a, b] -> 2 end").node with
  | Ast.Match { branches = [ { pattern; _ } ]; _ } -> (
      check (pair int int) "list" (15, 21) (span pattern);
      match pattern.node with
      | Ast.PatternList [ _; second ] ->
          check (pair int int) "element" (19, 20) (span second)
      | _ -> fail "expected a list pattern of two elements")
  | _ -> fail "expected a match with one branch");
  (match (parse "match x with | a :: (b :: c) -> 2 end").node with
  | Ast.Match { branches = [ { pattern; _ } ]; _ } -> (
      check (pair int int) "cons" (15, 28) (span pattern);
      match pattern.node with
      | Ast.PatternCons (first, rest) ->
          check (pair int int) "first" (15, 16) (span first);
          (* Parentheses leave no node, but the location covers them. *)
          check (pair int int) "rest" (20, 28) (span rest)
      | _ -> fail "expected a cons pattern")
  | _ -> fail "expected a match with one branch");
  match (parse {|match x with | "hé" -> 2 end|}).node with
  | Ast.Match { branches = [ { pattern; _ } ]; _ } ->
      (* A span counts bytes, and the [é] is two of them. *)
      check (pair int int) "string" (15, 20) (span pattern)
  | _ -> fail "expected a match with one branch"

let test_list_and_string_locations () =
  let span (expr : Ast.expr) =
    (expr.location.span.start, expr.location.span.stop)
  in
  (match (parse {|[1, "two"] ++ []|}).node with
  | Ast.Binary (Ast.Append, left, right) -> (
      check (pair int int) "list" (0, 10) (span left);
      check (pair int int) "empty list" (14, 16) (span right);
      match left.node with
      | Ast.List [ _; text ] ->
          (* A string covers its quotes. *)
          check (pair int int) "string" (4, 9) (span text)
      | _ -> fail "expected a list of two elements")
  | _ -> fail "expected an append");
  (* A column counts characters, so text that is not ASCII moves what follows
     it by one column for each character, whatever its bytes. *)
  match
    Parser.parse_program ~filename:"test.nite"
      "main = \"h\xC3\xA9 \xF0\x9F\x98\x80\" + $"
  with
  | Ok _ -> fail "expected a parse error"
  | Error diagnostic ->
      check int "column" 17 diagnostic.location.position.column

let test_type_declaration_location () =
  match
    Parser.parse_program ~filename:"test.nite"
      "type Option<a>\n  = Some(a)\n  | None\nmain = 1"
  with
  | Ok { types = [ decl ]; _ } -> (
      (* From the keyword to the end of the last constructor. *)
      check (pair int int) "declaration" (0, 35)
        (decl.location.span.start, decl.location.span.stop);
      check (pair int int) "name" (5, 11)
        (decl.name.location.span.start, decl.name.location.span.stop);
      match decl.constructors with
      | [ some; none ] ->
          check int "first constructor" 2 some.name.location.position.line;
          check int "second constructor" 3 none.name.location.position.line
      | _ -> fail "expected two constructors")
  | Ok _ -> fail "expected one type declaration"
  | Error diagnostic -> fail diagnostic.message

let () =
  run "Parser tests"
    [
      ( "literals",
        [
          test_case "single integer" `Quick test_basic;
          test_case "0" `Quick test_zero;
          test_case "an Int in hexadecimal" `Quick
            (parses_as "(+ 31 65535)" "0x1F + 0xFF_FF");
          test_case "a minus in front of an Int in hexadecimal" `Quick
            (parses_as "(- (- 16) 16)" "-0x10 - 0x10");
          test_case "the minus still covers a power" `Quick
            (parses_as "(- (^ 16 2))" "-0x10 ^ 2");
          test_case "binary and octal in an expression" `Quick
            (parses_as "(+ (- (^ 2 2)) 8)" "-0b10 ^ 2 + 0o1_0");
        ] );
      ( "the smallest Int",
        [
          test_case "decimal" `Quick
            (test_smallest_int "9223372036854775808" "9223372036854775807");
          test_case "binary" `Quick
            (test_smallest_int
               ("0b1" ^ String.make 63 '0')
               ("0b" ^ String.make 63 '1'));
          test_case "octal" `Quick
            (test_smallest_int "0o1_000_000_000_000_000_000_000"
               "0o777777777777777777777");
          test_case "hexadecimal" `Quick
            (test_smallest_int "0x8000_0000_0000_0000" "0x7FFFFFFFFFFFFFFF");
          test_case "a comment, leading zeros and separators" `Quick
            (parses_as "(+ -9223372036854775808 1)"
               "- # sign\n  00_9_223_372_036_854_775_808 + 1");
          test_case "parentheses around the signed base" `Quick
            (parses_as "(^ -9223372036854775808 0)" "(-9223372036854775808) ^ 0");
          test_case "a second minus still negates" `Quick
            (parses_as "(- -9223372036854775808)" "--9223372036854775808");
          test_case "a minus after a comparison" `Quick
            (parses_as "(< n -9223372036854775808)" "n<-0x8000000000000000");
          test_case "a larger whole Dec needs a point even with an annotation"
            `Quick
            (hints "write `9223372036854775808.0` for an exact Dec"
               "main : Dec = 9223372036854775808");
          test_case "a prefixed magnitude cannot take a decimal point" `Quick
            (has_no_hint "main = 0x8000_0000_0000_0000");
          test_case "a power suggests grouping the signed base" `Quick
            (hints
               "a power binds more tightly than `-`; write \
                `(-0x8000_0000_0000_0000) ^ …` to use the smallest Int as the \
                base"
               "main = -0x8000_0000_0000_0000 ^ 0");
          test_case "one below the minimum" `Quick
            (fails_with
               "1:9: the integer `9223372036854775809` is too large; the \
                largest Int is 9223372036854775807; write \
                `9223372036854775809.0` for an exact Dec"
               "main = -9223372036854775809");
          test_case "a larger magnitude in a negative pattern" `Quick
            (fails_with
               "1:24: the integer `0xFFFF_FFFF_FFFF_FFFF` is too large; the \
                largest Int is 0x7FFFFFFFFFFFFFFF"
               "main = match n with | -0xFFFF_FFFF_FFFF_FFFF -> 0 end");
        ] );
      ("binary operators", [ test_case "1 + 2" `Quick test_addition ]);
      ( "associativity",
        [ test_case "1 + 2 + 3 (lhs assoc)" `Quick test_left_associativity ] );
      ( "precedence",
        [ test_case "2 * 3 + 4 (precedence)" `Quick test_precedence ] );
      ( "parentheses",
        [
          test_case "parentheses override precedence" `Quick
            test_parentheses_override_precedence;
          test_case "parentheses around single value" `Quick
            test_parentheses_single_value;
          test_case "nested parentheses" `Quick test_nested_parentheses;
        ] );
      ( "unary minus",
        [
          test_case "basic unary" `Quick test_unary_minus_basic;
          test_case "double unary" `Quick test_double_unary_minus;
          test_case "unary with addition" `Quick test_unary_with_addition;
          test_case "unary precedence" `Quick test_unary_precedence;
          test_case "unary parentheses" `Quick test_unary_parentheses;
          test_case "multiple unary" `Quick test_multiple_unary;
        ] );
      ( "operator precedence",
        [
          test_case "or is loosest" `Quick
            (parses_as "(or a (and b c))" "a or b and c");
          test_case "not sits between and and comparison" `Quick
            (parses_as "(and (not (== a b)) c)" "not a == b and c");
          test_case "comparison is looser than arithmetic" `Quick
            (parses_as "(<= (+ a 1) (* b 2))" "a + 1 <= b * 2");
          test_case "mod binds like multiplication" `Quick
            (parses_as "(== (+ a (mod b 2)) 0)" "a + b mod 2 == 0");
          test_case "multiplication and division before addition" `Quick
            (parses_as "(- (+ a (* b c)) (/ d e))" "a + b * c - d / e");
          test_case "power is right-associative" `Quick
            (parses_as "(^ a (^ b c))" "a ^ b ^ c");
          test_case "fractional division is left-associative" `Quick
            (parses_as "(/ (/ a b) c)" "a / b / c");
          test_case "power binds tighter than negation" `Quick
            (parses_as "(- (^ a b))" "-a ^ b");
          test_case "power binds tighter than negation of a float" `Quick
            (parses_as "(- (^ 2. b))" "-2.0f64 ^ b");
          test_case "power binds tighter than multiplication" `Quick
            (parses_as "(* a (^ b 2))" "a * b ^ 2");
          test_case "negation in an exponent" `Quick
            (parses_as "(* (^ a (- b)) c)" "a ^ -b * c");
          test_case "subtraction is left-associative" `Quick
            (parses_as "(- (- a b) c)" "a - b - c");
          test_case "division and multiplication share a level" `Quick
            (parses_as "(* (div a b) c)" "a div b * c");
          test_case "div and mod group from the left" `Quick
            (parses_as "(mod (div a b) c)" "a div b mod c");
          test_case "parentheses allow comparing comparisons" `Quick
            (parses_as "(== (< a b) (< c d))" "(a < b) == (c < d)");
        ] );
      ( "negative literals",
        [
          test_case "minus on a float literal" `Quick
            (parses_as "(- 1.5)" "-1.5f64");
          test_case "the smallest Dec includes its minus" `Quick
            (parses_as "-170141183460469231731.687303715884105728"
               "-170141183460469231731.687303715884105728");
          test_case "the magnitude cannot be a power base" `Quick
            (hints
               "a power binds more tightly than `-`; write \
                `(-170141183460469231731.687303715884105728) ^ …` to use the \
                smallest Dec as the base"
               "main = -170141183460469231731.687303715884105728 ^ 0");
          test_case "space after the minus makes no difference" `Quick
            (parses_as "(- 1.5)" "- 1.5");
          test_case "minus on an int literal negates an int" `Quick
            (parses_as "(- 1)" "-1");
          test_case "minus on a name" `Quick (parses_as "(- x)" "-x");
          test_case "minus on a parenthesized decimal" `Quick
            (parses_as "(- 1.5)" "-(1.5)");
          test_case "as an operand" `Quick
            (parses_as "(* a (- 1.5))" "a * -1.5");
          test_case "as an argument" `Quick
            (parses_as "(call f (- 1.5) (- 2))" "f(-1.5, -2)");
          test_case "the minus still covers a power" `Quick
            (parses_as "(- (^ 2.0 2))" "-2.0 ^ 2");
          test_case "binary minus is unaffected" `Quick
            (parses_as "(- a 1.5)" "a - 1.5");
          test_case "minus on a float literal with an exponent" `Quick
            (parses_as "(- 1500.)" "-1.5e3f64");
          test_case "a minus in the exponent is part of the literal" `Quick
            (parses_as "(- 0.0015 1.0)" "1.5e-3 - 1.0");
        ] );
      ( "strings",
        [
          test_case "a string" `Quick (parses_as {|"hello"|} {|"hello"|});
          test_case "the empty string" `Quick (parses_as {|""|} {|""|});
          test_case "a string holds what its escapes stand for" `Quick
            (parses_as {|"a\tb\\\"A"|} {|"a\tb\\\"\u{41}"|});
          test_case "a string as an argument" `Quick
            (parses_as {|(call f "a" 1)|} {|f("a", 1)|});
          test_case "a multiline argument" `Quick
            (parses_as {|(call f "a\n  b" 1)|}
               "f(\"\"\"\n  a\n    b\n  \"\"\", 1)");
          test_case "<> joins two strings" `Quick
            (parses_as {|(<> "hello, " name)|} {|"hello, " <> name|});
          test_case "<> groups from the right" `Quick
            (parses_as "(<> a (<> b c))" "a <> b <> c");
          test_case "arithmetic binds tighter than <>" `Quick
            (parses_as "(<> a (+ b c))" "a <> b + c");
          test_case "<> binds tighter than a comparison" `Quick
            (parses_as {|(== (<> a b) "ab")|} {|a <> b == "ab"|});
          test_case "<> binds tighter than ::" `Quick
            (parses_as "(:: (<> a b) rest)" "a <> b :: rest");
          test_case "<> binds tighter than ++" `Quick
            (parses_as "(++ words [(<> a b)])" "words ++ [a <> b]");
          test_case "a call binds tighter than <>" `Quick
            (parses_as "(<> (call f a) (call g b))" "f(a) <> g(b)");
          test_case "an if takes the rest of a <>" `Quick
            (parses_as {|(<> a (if c "!" (<> "?" b)))|}
               {|a <> if c then "!" else "?" <> b|});
        ] );
      ( "characters",
        [
          test_case "a character" `Quick (parses_as "'a'" "'a'");
          test_case "a character is what its escape stands for" `Quick
            (parses_as {|'\n'|} {|'\u{a}'|});
          test_case "its own quote" `Quick (parses_as {|'\''|} {|'\''|});
          test_case "a character as an argument" `Quick
            (parses_as "(call f 'a' 1)" "f('a', 1)");
          test_case "characters in a list" `Quick
            (parses_as "['a' 'b']" "['a', 'b']");
          test_case "a comparison with one" `Quick
            (parses_as "(== c 'a')" "c == 'a'");
          test_case "one before a pipe" `Quick
            (parses_as "(|> 'a' (call Char.to_int))" "'a' |> Char.to_int()");
        ] );
      ( "character errors",
        [
          test_case "a Char beside a constructor" `Quick
            (fails_with "1:12: the arguments of a constructor go in parentheses"
               "main = Key 'a'");
          test_case "a Char beside a constructor is told the parentheses" `Quick
            (hints "write `Key('a')`" "main = Key 'a'");
          test_case "two characters side by side in a list" `Quick
            (fails_with
               "1:13: expected `,` or `]` in this list, but found the \
                character `'b'`"
               "main = ['a' 'b']");
          test_case "two characters side by side in a list are told the comma"
            `Quick
            (hints "the elements of a list are separated by `,`"
               "main = ['a' 'b']");
          test_case "one colon before a Char" `Quick
            (fails_with
               "1:10: `:` is not an operator in Midnite; write `::` to put an \
                element in front of a list"
               "main = c : 'a'");
          test_case "a literal that is not one" `Quick
            (fails_with
               "1:8: `''` holds no character, and a Char is exactly one; the \
                empty String is `\"\"`"
               "main = ''");
        ] );
      ( "lists",
        [
          test_case "the empty list" `Quick (parses_as "[]" "[]");
          test_case "a list of one element" `Quick (parses_as "[1]" "[1]");
          test_case "a list of several elements" `Quick
            (parses_as "[1 2 3]" "[1, 2, 3]");
          test_case "a list across lines" `Quick
            (parses_as "[1 2 3]" "[\n  1,\n  2,\n  3\n]");
          test_case "lists nest" `Quick
            (parses_as "[[1] [2 3] []]" "[[1], [2, 3], []]");
          test_case "an element is a whole expression" `Quick
            (parses_as "[(if c 1 2) (fn (x) x) (+ a b)]"
               "[if c then 1 else 2, fn (x) -> x, a + b]");
          test_case "a list as an argument" `Quick
            (parses_as "(call f [1 2] [])" "f([1, 2], [])");
          test_case ":: puts an element in front" `Quick
            (parses_as "(:: 1 rest)" "1 :: rest");
          test_case ":: groups from the right" `Quick
            (parses_as "(:: 1 (:: 2 []))" "1 :: 2 :: []");
          test_case "++ appends two lists" `Quick
            (parses_as "(++ [1] rest)" "[1] ++ rest");
          test_case "++ groups from the right" `Quick
            (parses_as "(++ a (++ b c))" "a ++ b ++ c");
          test_case ":: and ++ share a level, ++ last" `Quick
            (parses_as "(:: a (++ b c))" "a :: b ++ c");
          test_case ":: and ++ share a level, :: last" `Quick
            (parses_as "(++ a (:: b c))" "a ++ b :: c");
          test_case "arithmetic binds tighter than ::" `Quick
            (parses_as "(:: (+ n 1) (:: (* n 2) rest))" "n + 1 :: n * 2 :: rest");
          test_case "a negation binds tighter than ::" `Quick
            (parses_as "(:: (- 1) rest)" "-1 :: rest");
          test_case "a call binds tighter than ::" `Quick
            (parses_as "(:: (call f first) (call map rest f))"
               "f(first) :: map(rest, f)");
          test_case ":: binds tighter than a comparison" `Quick
            (parses_as "(== (:: a b) (++ c d))" "a :: b == c ++ d");
          test_case "not is looser than ::" `Quick
            (parses_as "(not (== (:: a b) c))" "not a :: b == c");
          test_case "and is looser than ++" `Quick
            (parses_as "(and (== (++ a b) c) d)" "a ++ b == c and d");
          test_case "a match can stand in front of ::" `Quick
            (parses_as "(:: (match x [_ -> 1]) rest)"
               "match x with | _ -> 1 end :: rest");
          test_case "an fn takes the rest of a ::" `Quick
            (parses_as "(fn (x) (:: x rest))" "fn (x) -> x :: rest");
        ] );
      ( "list errors",
        [
          test_case "a list that is not closed" `Quick
            (fails_with
               "2:1: expected `,` or `]` in this list, but found the name \
                `other`"
               "main = [1, 2\nother = 3");
          test_case "a comma after the last element" `Quick
            (fails_with "1:14: expected an element after `,`, but found `]`"
               "main = [1, 2,]");
          test_case "a comma after the last element can be dropped" `Quick
            (hints "a list has no comma after its last element" "main = [1, 2,]");
          test_case "a comma with nothing before it" `Quick
            (fails_with "1:9: expected an expression, but found `,`"
               "main = [, 1]");
          test_case "semicolons between the elements, as in OCaml" `Quick
            (fails_with
               "1:10: the elements of a list are separated by `,`, not `;`"
               "main = [1; 2]");
          test_case "semicolons between the elements become commas" `Quick
            (hints "write a comma, as in `[1, 2, 3]`" "main = [1; 2]");
          test_case "elements side by side" `Quick
            (fails_with
               "1:11: expected `,` or `]` in this list, but found the number \
                `2`"
               "main = [1 2]");
          test_case "elements side by side are missing a comma" `Quick
            (hints "the elements of a list are separated by `,`" "main = [1 2]");
          test_case "a bar, as in Elixir" `Quick
            (fails_with "1:15: expected `,` or `]` in this list, but found `|`"
               "main = [first | rest]");
          test_case "a bar is told how to put an element in front" `Quick
            (hints
               "to put an element in front of a list, write `first :: rest`; \
                there are no list comprehensions"
               "main = [first | rest]");
          test_case "a comprehension, as in Python" `Quick
            (fails_with
               "1:15: expected `,` or `]` in this list, but found the name \
                `for`"
               "main = [x * 2 for x in xs]");
          test_case "a comprehension is told there is none" `Quick
            (hints
               "there are no list comprehensions; `List.map(list, f)` and \
                `List.filter(list, f)` do their work"
               "main = [x * 2 for x in xs]");
          test_case "a closing bracket that opens nothing" `Quick
            (fails_with "1:10: expected a declaration, but found `]`"
               "main = []]");
          test_case "an element taken by its position" `Quick
            (fails_with "1:10: Midnite doesn't support indexing with brackets"
               "main = xs[0]");
          test_case "keep the name and the index expression" `Quick
            (hints
               "use `List.at(xs, ~index = i + 1)` for a list, `String.at` for \
                text or `Bytes.at` for bytes. The first index is 0; an invalid \
                index gives `None`"
               "main = xs[i + 1]");
          test_case "a string literal needs only String.at" `Quick
            (hints
               {|use `String.at("é", ~index = 0)`. The first index is 0; an invalid index gives `None`|}
               {|main = "é"[0]|});
          test_case "a list literal needs only List.at" `Quick
            (hints
               "use `List.at([1, 2], ~index = n)`. The first index is 0; an \
                invalid index gives `None`"
               "main = [1, 2][n]");
          test_case "a malformed index still points at the opening bracket"
            `Quick
            (fails_with "1:10: Midnite doesn't support indexing with brackets"
               "main = xs[0 + ]");
          test_case "don't copy only part of an index" `Quick
            (hints
               "use `List.at(xs, ~index = …)` for a list, `String.at` for text \
                or `Bytes.at` for bytes. The first index is 0; an invalid \
                index gives `None`"
               "main = xs[0, 1]");
          test_case "a list beside a function, as in Elm" `Quick
            (fails_with "1:12: the arguments of a function go in parentheses"
               "main = sum [1, 2]");
          test_case "a list beside a function gets the parentheses" `Quick
            (hints "write `sum([…])`" "main = sum [1, 2]");
          test_case "a list beside a constructor" `Quick
            (fails_with "1:13: the arguments of a constructor go in parentheses"
               "main = Some [1, 2]");
          test_case "a list beside a constructor gets the parentheses" `Quick
            (hints "write `Some([…])`" "main = Some [1, 2]");
          test_case "a string beside a constructor" `Quick
            (fails_with "1:13: the arguments of a constructor go in parentheses"
               {|main = Some "a"|});
          test_case "a string beside a constructor gets the parentheses" `Quick
            (hints {|write `Some("a")`|} {|main = Some "a"|});
          test_case "one colon in front of a name, as in Haskell" `Quick
            (fails_with
               "1:10: `:` is not an operator in Midnite; write `::` to put an \
                element in front of a list"
               "main = x : xs");
          test_case "one colon in front of a list" `Quick
            (fails_with
               "1:10: `:` is not an operator in Midnite; write `::` to put an \
                element in front of a list"
               "main = 1 : [2]");
          test_case "one colon in a branch" `Quick
            (fails_with
               "1:41: `:` is not an operator in Midnite; write `::` to put an \
                element in front of a list"
               "main = match x with | [] -> [] | _ -> 1 : x end");
          test_case "the colon of the next declaration is not one" `Quick
            (program_parses_as "(a = 1) (b : Int = 2)" "a = 1\nb : Int = 2");
          test_case "three dots, as in JavaScript" `Quick
            (fails_with
               "1:16: `...` is not an operator in Midnite; write `first :: \
                rest` for a first element and the rest of a list, or `++` to \
                append two lists"
               "main = [first, ...rest]");
          test_case "two dots, as in Elixir" `Quick
            (misplaced_dots 10 "main = [1..5]");
          test_case "an at sign, as in OCaml" `Quick
            (fails_with
               "1:10: `@` is not an operator in Midnite; write `++` to append \
                two lists"
               "main = a @ b");
        ] );
      ( "string errors",
        [
          test_case "a string that is not closed" `Quick
            (fails_with
               "1:8: this string is not closed; close it on this line and \
                write line breaks as `\\n`, or use `\"\"\"` for a multiline \
                string"
               "main = \"hello\nother = 1");
          test_case "a missing operator on the closing line" `Quick
            (hints
               "if `name` was meant to continue the expression before it, an \
                operator or `,` is missing"
               "main = \"\"\"\n  hello\n  \"\"\" name");
          test_case "single quotes" `Quick
            (fails_with
               "1:8: `'hello'` is not a string in Midnite; write `\"hello\"`, \
                with double quotes"
               "main = 'hello'");
          test_case "interpolation, as in JavaScript" `Quick
            (fails_with
               "1:16: `${` does not put a value into a string; join the parts \
                with `<>`, as in `\"hello, \" <> name`, or write `\\u{24}{` \
                for the two characters themselves"
               {|main = "hello, ${name}"|});
          test_case "interpolation, as in Elixir" `Quick
            (fails_with
               "1:16: `#{` does not put a value into a string; join the parts \
                with `<>`, as in `\"hello, \" <> name`, or write `\\u{23}{` \
                for the two characters themselves"
               {|main = "hello, #{name}"|});
          test_case "an escape that is not one" `Quick
            (fails_with
               "1:10: `\\q` is not an escape in a string; the escapes are \
                `\\n`, `\\t`, `\\r`, `\\\"`, `\\\\` and `\\u{…}`"
               {|main = "a\qb"|});
          test_case "two strings side by side" `Quick
            (fails_with
               "1:12: expected a declaration, but found the string `\"b\"`"
               {|main = "a" "b"|});
        ] );
      ( "calls",
        [
          test_case "no arguments" `Quick (parses_as "(call f)" "f()");
          test_case "several arguments" `Quick
            (parses_as "(call f 1 (+ x 2) (call g y))" "f(1, x + 2, g(y))");
          test_case "a call binds tighter than any operator" `Quick
            (parses_as "(- (- (call f x)) (^ (call g y) 2))" "-f(x) - g(y) ^ 2");
          test_case "a call result can be called" `Quick
            (parses_as "(call (call f 1) 2)" "f(1)(2)");
        ] );
      ( "if and let",
        [
          test_case "if" `Quick
            (parses_as "(if (< a b) a b)" "if a < b then a else b");
          test_case "else extends as far as it can" `Quick
            (parses_as "(if c 1 (+ 2 3))" "if c then 1 else 2 + 3");
          test_case "else if chains" `Quick
            (parses_as "(if a 1 (if b 2 3))"
               "if a then 1 else if b then 2 else 3");
          test_case "if as an operand" `Quick
            (parses_as "(+ 1 (if c 2 3))" "1 + if c then 2 else 3");
          test_case "let with one binding" `Quick
            (parses_as "(let [(x = 1)] (+ x 1))" "let x = 1 in x + 1");
          test_case "let with several bindings needs no separators" `Quick
            (parses_as "(let [(a = (call f x)) (b : Int = (* a 2))] (+ a b))"
               "let a = f(x) b : Int = a * 2 in a + b");
          test_case "let with a local function without annotations" `Quick
            (parses_as "(let [(fun twice (n) = (+ n n))] (call twice 2))"
               "let fun twice(n) = n + n in twice(2)");
          test_case "let with a local function" `Quick
            (parses_as
               "(let [(fun twice (n : Int) : Int = (+ n n)) (t = (call twice \
                2))] t)"
               "let fun twice(n : Int) : Int = n + n t = twice(2) in t");
          test_case "nested let" `Quick
            (parses_as "(let [(x = (let [(y = 1)] y))] x)"
               "let x = let y = 1 in y in x");
        ] );
      ( "anonymous functions",
        [
          test_case "one parameter" `Quick
            (parses_as "(fn (x) (* x 2))" "fn (x) -> x * 2");
          test_case "annotated parameters" `Quick
            (parses_as "(fn (a : Int, b : Int) (+ a b))"
               "fn (a : Int, b : Int) -> a + b");
          test_case "annotations are optional one by one" `Quick
            (parses_as "(fn (a : Int, b) (+ a b))" "fn (a : Int, b) -> a + b");
          test_case "no parameters" `Quick
            (parses_as "(fn () 42)" "fn () -> 42");
          test_case "a parameter that is a function" `Quick
            (parses_as "(fn (f : ((Int) -> Int)) (call f 1))"
               "fn (f : (Int) -> Int) -> f(1)");
          test_case "the body extends as far as it can" `Quick
            (parses_as "(fn (x) (== (+ x 1) (* y 2)))"
               "fn (x) -> x + 1 == y * 2");
          test_case "a call after the body belongs to the body" `Quick
            (parses_as "(fn (x) (call x 1))" "fn (x) -> x(1)");
          test_case "called on the spot when parenthesized" `Quick
            (parses_as "(call (fn (x) x) 1)" "(fn (x) -> x)(1)");
          test_case "as an argument, the body stops at the comma" `Quick
            (parses_as "(call twice (fn (x) (* x 2)) 5)"
               "twice(fn (x) -> x * 2, 5)");
          test_case "returning an fn" `Quick
            (parses_as "(fn (a) (fn (b) (+ a b)))" "fn (a) -> fn (b) -> a + b");
          test_case "in both branches of an if" `Quick
            (parses_as "(if c (fn (x) x) (fn (x) (+ x 1)))"
               "if c then fn (x) -> x else fn (x) -> x + 1");
          test_case "a minus right after the arrow" `Quick
            (parses_as "(fn (x) (- x))" "fn (x) ->-x");
        ] );
      ( "function types",
        [
          test_case "as a parameter and as a return type" `Quick
            (program_parses_as
               "(fun twice (f : ((Int) -> Int), x : Int) : Int = (call f (call \
                f x))) (fun adder (n : Int) : ((Int) -> Int) = (fn (x) (+ x \
                n)))"
               "fun twice(f : (Int) -> Int, x : Int) : Int = f(f(x))\n\
                fun adder(n : Int) : (Int) -> Int = fn (x) -> x + n");
          test_case "several parameters, and none" `Quick
            (program_parses_as
               "(f : ((Int, Float) -> Bool) = g) (h : (() -> Int) = k)"
               "f : (Int, Float) -> Bool = g\nh : () -> Int = k");
          test_case "the arrow groups to the right" `Quick
            (program_parses_as "(f : ((Int) -> ((Int) -> Int)) = g)"
               "f : (Int) -> (Int) -> Int = g");
          test_case "a function that takes a function" `Quick
            (program_parses_as "(f : ((((Int) -> Int), Int) -> Int) = g)"
               "f : ((Int) -> Int, Int) -> Int = g");
        ] );
      ( "type variables",
        [
          test_case "in the signature of a fun" `Quick
            (program_parses_as
               "(fun apply (f : ((a) -> b), x : a) : b = (call f x))"
               "fun apply(f : (a) -> b, x : a) : b = f(x)");
          test_case "with longer names" `Quick
            (program_parses_as
               "(fun first (x : left_side, y : other2) : left_side = x)"
               "fun first(x : left_side, y : other2) : left_side = x");
          test_case "on an fn parameter and on a value" `Quick
            (parses_as "(let [(y : a = x)] (fn (z : a) z))"
               "let y : a = x in fn (z : a) -> z");
          test_case "a lowercase name is a variable, whatever it spells" `Quick
            (program_parses_as "(fun f (x : int) = x)" "fun f(x : int) = x");
        ] );
      ( "declarations",
        [
          test_case "function" `Quick
            (program_parses_as "(fun add (x : Int, y : Int) : Int = (+ x y))"
               "fun add(x : Int, y : Int) : Int = x + y");
          test_case "function without parameters" `Quick
            (program_parses_as "(fun one () : Int = 1)" "fun one() : Int = 1");
          test_case "function without annotations" `Quick
            (program_parses_as "(fun add (x, y) = (+ x y))"
               "fun add(x, y) = x + y");
          test_case "function without parameters or annotations" `Quick
            (program_parses_as "(fun one () = 1)" "fun one() = 1");
          test_case "annotations are optional one by one" `Quick
            (program_parses_as
               "(fun f (a : Int, b) = a) (fun g (a, b) : Int = a) (fun h (a, b \
                : Bool) = b)"
               "fun f(a : Int, b) = a\n\
                fun g(a, b) : Int = a\n\
                fun h(a, b : Bool) = b");
          test_case "a body that starts on the next line" `Quick
            (program_parses_as "(fun f (x) = (call g x)) (main = (call f 1))"
               "fun f(x) =\n  g(x)\nmain = f(1)");
          test_case "value with and without annotation" `Quick
            (program_parses_as "(a = 1) (b : Bool = True)"
               "a = 1 b : Bool = True");
          test_case "declarations need no separators" `Quick
            (program_parses_as
               "(fun f (n : Int) : Int = (call g n)) (fun g (n : Int) : Int = \
                n) (main = (call f 1))"
               "fun f(n : Int) : Int = g(n)\n\
                fun g(n : Int) : Int = n\n\
                main = f(1)");
          test_case "comments and blank lines are ignored" `Quick
            (program_parses_as "(main = 1)" "# leading\n\nmain = 1 # trailing\n");
          test_case "empty file" `Quick (program_parses_as "" "");
        ] );
      ( "errors",
        [
          test_case "an expression must end" `Quick test_expression_must_end;
          test_case "chained comparison" `Quick
            (fails_with "1:14: `<` cannot be chained onto another comparison"
               "main = 1 < 2 < 3");
          test_case "chained equality" `Quick
            (fails_with "1:15: `==` cannot be chained onto another comparison"
               "main = a == b == c");
          test_case "missing else" `Quick
            (fails_with "1:22: expected `else`, but found the end of the file"
               "main = if c then 1   ");
          test_case "missing then" `Quick
            (fails_with
               "1:13: expected `then` after the condition of this `if`, but \
                found the number `1`"
               "main = if c 1 else 2");
          test_case "unclosed parenthesis" `Quick
            (fails_with
               "1:14: expected `)` to close this `(`, but found the end of the \
                file"
               "main = (1 + 2");
          test_case "missing operand" `Quick
            (fails_with "1:12: expected an expression, but found `)`"
               "main = (1 +)");
          test_case "unclosed argument list" `Quick
            (fails_with
               "1:12: expected `,` or `)` in this argument list, but found the \
                number `2`"
               "main = f(1 2)");
          test_case "a number is named as it is written" `Quick
            (fails_with
               "1:15: expected `,` or `)` in this argument list, but found the \
                number `0x20`"
               "main = f(0x1F 0x20)");
          test_case "a number with underscores and a Float too" `Quick
            (fails_with
               "1:16: expected `,` or `)` in this argument list, but found the \
                number `2.50`"
               "main = f(1_000 2.50)");
          test_case "a Float with an exponent is named as it is written" `Quick
            (fails_with
               "1:16: expected `,` or `)` in this argument list, but found the \
                number `2.0e3`"
               "main = f(1.0e3 2.0e3)");
          test_case "an exponent without a point" `Quick
            (fails_with
               "1:8: `1e3` is not a valid number: a number with an exponent \
                needs a point, with a digit on each side of it; write `1.0e3`"
               "main = 1e3");
          test_case "a Float that is too large, under a minus" `Quick
            (fails_with
               "1:9: the Float `1.0e400f64` is too large; the largest Float is \
                1.7976931348623157e308f64"
               "main = -1.0e400f64");
          test_case "a hexadecimal number that is not one" `Quick
            (fails_with
               "1:8: `0X1F` is not a valid number: a hexadecimal number starts \
                with `0x`, in lowercase; write `0x1F`"
               "main = 0X1F");
          test_case "a malformed binary number in a pattern" `Quick
            (fails_with
               "1:23: `0b102` is not a valid number: `2` is not a binary \
                digit; those are `0` and `1`"
               "main = match x with | 0b102 -> 1 | _ -> 0 end");
          test_case "let without bindings" `Quick
            (fails_with "1:12: this `let` block has no bindings"
               "main = let in 1");
          test_case "let without in" `Quick
            (fails_with
               "1:18: expected a binding or `in`, but found the number `2`"
               "main = let x = 1 2");
          test_case "function without fun" `Quick
            (fails_with
               "1:1: `square(` looks like the start of a function, but \
                functions are declared with `fun`"
               "square(n : Int) : Int = n * n");
          test_case "function without `=`" `Quick
            (fails_with
               "1:10: expected `=` before the body of `f`, but found the name \
                `x`"
               "fun f(x) x");
          test_case "return type after an arrow" `Quick
            (fails_with
               "1:16: expected `=` before the body of `f`, but found `->`"
               "fun f(x : Int) -> Int = x");
          test_case "return type after an arrow is pointed to the colon" `Quick
            (hints
               "a return type is written after `:`, as in `fun f(…) : Int = …`"
               "fun f(x : Int) -> Int = x");
          test_case "fat arrow before the body" `Quick
            (fails_with
               "1:10: expected `=` before the body of `f`, but found `=>`"
               "fun f(x) => x");
          test_case "fat arrow before the body, after a return type" `Quick
            (fails_with
               "1:16: expected `=` before the body of `f`, but found `=>`"
               "fun f(x) : Int => x");
          test_case "fat arrow before the body is pointed to `=`" `Quick
            (hints "the body of a `fun` follows `=`, as in `fun f(…) = …`"
               "fun f(x) => x");
          test_case "an arrow after a return type gets no such hint" `Quick
            (fails_with
               "1:18: the parameters of a function type go in parentheses"
               "fun f(x : Int) : Int -> Int = x");
          test_case "underscore as a type" `Quick
            (fails_with "1:11: expected a type, but found the name `_`"
               "fun f(x : _) = x");
          test_case "underscore as a type is told to leave it out" `Quick
            (hints
               "a type variable starts with a lowercase letter, as in `a`; to \
                have a type inferred, leave the annotation out"
               "fun f(x : _rest) = x");
          test_case "fun without a name" `Quick
            (fails_with "1:5: expected a function name after `fun`"
               "fun (x : Int) : Int = x");
          test_case "top-level let" `Quick
            (fails_with "1:1: top-level values are written without `let`"
               "let main = 1");
          test_case "expression at the top level" `Quick
            (fails_with "1:1: expected a declaration, but found the number `1`"
               "1 + 2");
          test_case "value that is only an fn" `Quick
            (fails_with
               "1:1: `double` is defined as an anonymous function, but a \
                function with a name is declared with `fun`"
               "double = fn (x) -> x * 2");
          test_case "value that is only an fn, annotated" `Quick
            (fails_with
               "1:1: `double` is defined as an anonymous function, but a \
                function with a name is declared with `fun`"
               "double : (Int) -> Int = fn (x) -> x * 2");
          test_case "binding that is only an fn, in parentheses" `Quick
            (fails_with
               "1:12: `double` is defined as an anonymous function, but a \
                function with a name is declared with `fun`"
               "main = let double = (fn (x) -> x * 2) in double(1)");
          test_case "value that is only an fn gets the fun to write" `Quick
            (hints "write `fun double(…) : Type = …`" "double = fn (x) -> x * 2");
          test_case "fn without parentheses" `Quick
            (fails_with
               "1:13: the parameters of an anonymous function go in parentheses"
               "main = f(fn x -> x)");
          test_case "fn without parentheses gets them in the hint" `Quick
            (hints "write `fn (x) -> …`" "main = f(fn x -> x)");
          test_case "fn without parameters" `Quick
            (fails_with "1:13: expected `(` after `fn`, but found `->`"
               "main = f(fn -> 1)");
          test_case "fn parameter that is not a name" `Quick
            (fails_with
               "1:14: expected a parameter name, but found the number `1`"
               "main = f(fn (1) -> 1)");
          test_case "fn without an arrow" `Quick
            (fails_with
               "1:17: expected `->` after the parameters of this `fn`, but \
                found the name `x`"
               "main = f(fn (x) x)");
          test_case "fn with a return type" `Quick
            (fails_with "1:17: an anonymous function takes no return type"
               "main = f(fn (x) : Int -> x)");
          test_case "fn with a return type is pointed to fun" `Quick
            (hints
               "the body decides what it returns; to state the type, declare \
                the function with `fun`"
               "main = f(fn (x) : Int -> x)");
          test_case "fn with a fat arrow" `Quick
            (fails_with
               "1:17: `=>` is not an arrow in Midnite; write `->` instead"
               "main = f(fn (x) => x)");
          test_case "backslash function" `Quick
            (fails_with
               "1:10: `\\` is not the start of a function in Midnite; write \
                `fn (x) -> …` instead"
               "main = f(\\x -> x)");
          test_case "fun inside an expression" `Quick
            (fails_with
               "1:10: `fun` declares a named function, so it cannot appear \
                inside an expression"
               "main = f(fun (x) -> x)");
          test_case "anonymous fun is pointed to fn" `Quick
            (hints "anonymous functions are written with `fn`, not `fun`"
               "main = f(fun (x) -> x)");
          test_case "named fun in an expression is pointed to let" `Quick
            (hints
               "to define a local helper, put the `fun` inside a `let … in` \
                block"
               "main = 1 + fun one() : Int = 1");
          test_case "parenthesized type on its own" `Quick
            (fails_with
               "1:5: parentheses in a type are only for the parameters of a \
                function, so `->` has to follow them"
               "x : (Int) = 1");
          test_case "parenthesized type on its own can drop them" `Quick
            (hints
               "write the type without parentheses, or finish the function \
                type, as in `(Int) -> Int`"
               "x : (Int) = 1");
          test_case "several parenthesized types are not a tuple" `Quick
            (hints
               "finish the function type, as in `(Int, Float) -> Bool`; two \
                values together are a pair, whose type is written `Pair<Int, \
                Float>`"
               "x : (Int, Float) = 1");
          test_case "two values in parentheses are not a pair" `Quick
            (fails_with "1:10: expected `)` to close this `(`, but found `,`"
               "main = (1, \"one\")");
          test_case "two values in parentheses are told how a pair is written"
            `Quick
            (hints
               "parentheses around a value only group; two values together are \
                a pair, written `Pair(first, second)`, and three or more \
                belong in a type that names each one"
               "main = (1, \"one\")");
          test_case "parentheses that are not closed have nothing to suggest"
            `Quick
            (has_no_hint "main = (1 + 2");
          test_case "empty parentheses are not a type" `Quick
            (hints
               "a function that takes nothing is written with a result, as in \
                `() -> Int`"
               "x : () = 1");
          test_case "function type without parentheses" `Quick
            (fails_with
               "1:11: the parameters of a function type go in parentheses"
               "fun f(g : Int -> Int) : Int = g(1)");
          test_case "function type without parentheses gets them in the hint"
            `Quick
            (hints "write `(Int) -> …`" "fun f(g : Int -> Int) : Int = g(1)");
          test_case "function type from a type variable, without parentheses"
            `Quick
            (fails_with
               "1:11: the parameters of a function type go in parentheses"
               "fun f(g : a -> a) = g");
          test_case "type variable without parentheses gets them in the hint"
            `Quick
            (hints "write `(a) -> …`" "fun f(g : a -> a) = g");
          test_case "returned function type without parentheses" `Quick
            (fails_with
               "1:20: the parameters of a function type go in parentheses"
               "fun f(g : (Int) -> Int -> Int) : Int = 1");
          test_case "unclosed parameter types" `Quick
            (fails_with
               "1:15: expected `,` or `)` in this list of parameter types, but \
                found `=`"
               "x : (Int, Int = 1");
          test_case "lexer errors are reported where they occur" `Quick
            (fails_with "2:3: unexpected character `&`" "main = 1 +\n  & 2");
          test_case "dotted division" `Quick
            (fails_with
               "1:10: `/.` is not an operator in Midnite; write `/` and mark \
                Float literals with `f64`"
               "main = 7 /. 2");
          test_case "double-star power" `Quick
            (fails_with
               "1:12: `**` is not an operator in Midnite; write `^` for powers"
               "main = 2.0 ** 3.0");
          test_case "missing operator gets a hint" `Quick
            test_hint_for_missing_operator;
        ] );
      ( "constructors",
        [
          test_case "a constructor without data" `Quick
            (parses_as "None" "None");
          test_case "a constructor with data is a call" `Quick
            (parses_as "(call Circle 1.0)" "Circle(1.0)");
          test_case "constructors nest" `Quick
            (parses_as "(call Some (call Pair 1 None))" "Some(Pair(1, None))");
          test_case "a constructor as an argument" `Quick
            (parses_as "(call map option Some)" "map(option, Some)");
          test_case "a constructor ends where the next declaration starts"
            `Quick
            (program_parses_as "(a = None) (b = 1)" "a = None b = 1");
          test_case "a constructor before an annotated declaration" `Quick
            (program_parses_as "(a = None) (b : Int = 1)"
               "a = None\nb : Int = 1");
          test_case "data by name" `Quick
            (parses_as "(call Point x=0.0 y=(+ a 1))"
               "Point(x = 0.0, y = a + 1)");
          test_case "a name on its own beside one with a value" `Quick
            (parses_as "(call Point x y=1.0)" "Point(x, y = 1.0)");
          test_case "data by name for a constructor of another module" `Quick
            (parses_as "(call Shape.Circle radius=1.0)"
               "Shape.Circle(radius = 1.0)");
          test_case "a value by name can be anything" `Quick
            (parses_as "(call Line from=(call Point x=0.0 y=0.0) to=(if a b c))"
               "Line(from = Point(x = 0.0, y = 0.0), to = if a then b else c)");
          test_case "a comparison is not a name and a value" `Quick
            (parses_as "(call f (== x 1))" "f(x == 1)");
          test_case "the parser leaves a name in a call to the type checker"
            `Quick
            (parses_as "(call f x=1)" "f(x = 1)");
          test_case "a field knows where its name is" `Quick
            test_field_locations;
        ] );
      ( "named parameters and arguments",
        [
          test_case "a parameter with a name for the call" `Quick
            (program_parses_as
               "(fun pad (text : String, ~width : Int, ~fill : String) : \
                String = text)"
               "fun pad(text : String, ~width : Int, ~fill : String) : String \
                = text");
          test_case "a named parameter needs no type" `Quick
            (program_parses_as "(fun add (a, ~to) = (+ a to))"
               "fun add(a, ~to) = a + to");
          test_case "every parameter can have a name" `Quick
            (program_parses_as "(fun box (~width, ~height) = width)"
               "fun box(~width, ~height) = width");
          test_case "a local function" `Quick
            (parses_as
               "(let [(fun add (a, ~to) = (+ a to))] (call add 1 ~to=2))"
               "let fun add(a, ~to) = a + to in add(1, ~to = 2)");
          test_case "a foreign function" `Quick
            (program_parses_as
               "(foreign pad (text : String, ~width : Int) : String)"
               "foreign fun pad(text : String, ~width : Int) : String");
          test_case "an argument by name" `Quick
            (parses_as "(call pad text ~width=3 ~fill=\"0\")"
               "pad(text, ~width = 3, ~fill = \"0\")");
          test_case "a variable with the name of the parameter" `Quick
            (parses_as "(call pad text ~width=width ~fill=fill)"
               "pad(text, ~width, ~fill)");
          test_case "a name on its own beside one with a value" `Quick
            (parses_as "(call pad text ~width=width ~fill=\"0\")"
               "pad(text, ~width, ~fill = \"0\")");
          test_case "every argument by name" `Quick
            (parses_as "(call box ~width=1 ~height=2)"
               "box(~width = 1, ~height = 2)");
          test_case "a function of another module" `Quick
            (parses_as "(call Text.pad text ~width=3)"
               "Text.pad(text, ~width = 3)");
          test_case "a value by name can be anything" `Quick
            (parses_as "(call f ~a=(if b c d) ~e=(call g ~h=1))"
               "f(~a = if b then c else d, ~e = g(~h = 1))");
          test_case "no space is needed around the equals sign" `Quick
            (parses_as "(call pad text ~width=3)" "pad(text, ~width=3)");
          test_case "the parser leaves the names to the type checker" `Quick
            (parses_as "(call f ~b=1 ~a=2)" "f(~b = 1, ~a = 2)");
          test_case "an argument by name knows where its name is" `Quick
            test_named_argument_locations;
        ] );
      ( "pipes",
        [
          test_case "a value and the call that takes it" `Quick
            (parses_as "(|> numbers (call List.length))"
               "numbers |> List.length()");
          test_case "the arguments that are written" `Quick
            (parses_as "(|> numbers (call List.take ~count=3))"
               "numbers |> List.take(~count = 3)");
          test_case "pipes group from the left" `Quick
            (parses_as "(|> (|> a (call f)) (call g b))" "a |> f() |> g(b)");
          test_case "looser than arithmetic" `Quick
            (parses_as "(|> (+ a (* b c)) (call f))" "a + b * c |> f()");
          test_case "looser than the operators that make a list" `Quick
            (parses_as "(|> (:: a (++ b c)) (call f))" "a :: b ++ c |> f()");
          test_case "looser than the one that joins strings" `Quick
            (parses_as "(|> (<> a b) (call f))" "a <> b |> f()");
          test_case "looser than a minus sign in front" `Quick
            (parses_as "(|> (- a) (call f))" "-a |> f()");
          test_case "tighter than a comparison after it" `Quick
            (parses_as "(== (|> a (call f)) b)" "a |> f() == b");
          test_case "tighter than a comparison before it" `Quick
            (parses_as "(< a (|> b (call f)))" "a < b |> f()");
          test_case "tighter than not" `Quick
            (parses_as "(not (|> a (call f)))" "not a |> f()");
          test_case "tighter than and and or" `Quick
            (parses_as "(or (and (|> a (call f)) (|> b (call g))) c)"
               "a |> f() and b |> g() or c");
          test_case "a comparison of two pipelines is still one comparison"
            `Quick
            (fails_with "1:21: `<` cannot be chained onto another comparison"
               "main = a < b |> f() < c");
          test_case "a pipeline in parentheses is an operand" `Quick
            (parses_as "(+ (|> a (call f)) 1)" "(a |> f()) + 1");
          test_case "over several lines" `Quick
            (parses_as
               "(|> (|> numbers (call List.filter even?)) (call List.length))"
               "numbers\n|> List.filter(even?)\n|> List.length()");
          test_case "with the pipe at the end of a line" `Quick
            (parses_as
               "(|> (|> numbers (call List.filter even?)) (call List.length))"
               "numbers |>\nList.filter(even?) |>\nList.length()");
          test_case "into a constructor" `Quick
            (parses_as "(|> n (call Some))" "n |> Some()");
          test_case "into a constructor of another module" `Quick
            (parses_as "(|> radius (call Shape.Circle))"
               "radius |> Shape.Circle()");
          test_case "into the function that a call returns" `Quick
            (parses_as "(|> x (call (call adder 3)))" "x |> adder(3)()");
          test_case "into a function that a field holds" `Quick
            (parses_as "(|> event (call (. button on_click)))"
               "event |> button.on_click()");
          test_case "parentheses around the call change nothing" `Quick
            (parses_as "(|> x (call f a))" "x |> (f(a))");
          test_case "an fn as an argument ends at the parenthesis" `Quick
            (parses_as
               "(|> (|> numbers (call List.map (fn (n) (* n 2)))) (call f))"
               "numbers |> List.map(fn (n) -> n * 2) |> f()");
          test_case "the else of an if takes a pipe that follows it" `Quick
            (parses_as "(if c a (|> b (call f)))" "if c then a else b |> f()");
          test_case "an if in parentheses is piped whole" `Quick
            (parses_as "(|> (if c a b) (call f))" "(if c then a else b) |> f()");
          test_case "each branch of an if can hold one" `Quick
            (parses_as "(if c (|> a (call f)) (|> b (call g)))"
               "if c then a |> f() else b |> g()");
          test_case "the body of an fn takes a pipe that follows it" `Quick
            (parses_as "(fn (x) (|> x (call f)))" "fn (x) -> x |> f()");
          test_case "a match is piped whole" `Quick
            (parses_as "(|> (match x [_ -> a]) (call f))"
               "match x with | _ -> a end |> f()");
          test_case "in a branch of a match, before the next branch" `Quick
            (parses_as "(match x [A -> (|> a (call f))] [B -> b])"
               "match x with | A -> a |> f() | B -> b end");
          test_case "a branch that goes on over lines" `Quick
            (parses_as "(match x [A -> (|> (|> a (call f)) (call g))] [B -> b])"
               "match x with\n| A -> a\n  |> f()\n  |> g()\n| B -> b\nend");
          test_case "the value of a binding and the body of a let" `Quick
            (parses_as "(let [(a = (|> x (call f)))] (|> a (call g)))"
               "let a = x |> f() in a |> g()");
          test_case "a pipe knows where its call is" `Quick test_pipe_locations;
          test_case "nested pipes" `Quick test_nested_pipes;
          test_case "source order and call input order" `Quick test_call_inputs;
        ] );
      ( "field reads",
        [
          test_case "a field of a name" `Quick
            (parses_as "(. point x)" "point.x");
          test_case "a field of a field" `Quick
            (parses_as "(. (. line start) x)" "line.start.x");
          test_case "a field of a call" `Quick
            (parses_as "(. (call f x) y)" "f(x).y");
          test_case "a field of a value of another module" `Quick
            (parses_as "(. Shape.origin x)" "Shape.origin.x");
          test_case "a field of a value that was just built" `Quick
            (parses_as "(. (call Point x=0.0 y=1.0) y)"
               "Point(x = 0.0, y = 1.0).y");
          test_case "a field of something in parentheses" `Quick
            (parses_as "(. (if a b c) x)" "(if a then b else c).x");
          test_case "a field that is called" `Quick
            (parses_as "(call (. button on_click) 1)" "button.on_click(1)");
          test_case "a read binds tighter than an operator" `Quick
            (parses_as "(+ (. a x) (. b x))" "a.x + b.x");
          test_case "a read binds tighter than a power" `Quick
            (parses_as "(^ (. a n) 2)" "a.n ^ 2");
          test_case "a read binds tighter than a minus sign" `Quick
            (parses_as "(- (. a n))" "-a.n");
          test_case "a read binds tighter than not" `Quick
            (parses_as "(not (. user active))" "not user.active");
          test_case "a read as an argument" `Quick
            (parses_as "(call f (. a x) (. b y))" "f(a.x, b.y)");
          test_case "a read as the value of a field" `Quick
            (parses_as "(call Point x=(. a x) y=0.0)" "Point(x = a.x, y = 0.0)");
          test_case "a read in a list" `Quick
            (parses_as "[(. a x) (. b x)]" "[a.x, b.x]");
          test_case "a read as the subject of a match" `Quick
            (parses_as "(match (. user role) [Admin -> 1] [_ -> 2])"
               "match user.role with | Admin -> 1 | _ -> 2 end");
          test_case "a read ends where the next declaration starts" `Quick
            (program_parses_as "(a = (. b c)) (d = 1)" "a = b.c d = 1");
          test_case "a field of a number is for the type checker to refuse"
            `Quick
            (parses_as "(. 1 x)" "1.x");
          test_case "a read knows where its parts are" `Quick
            test_access_locations;
        ] );
      ( "updates",
        [
          test_case "one field" `Quick
            (parses_as "(update Point ..point x=1.0)" "Point(..point, x = 1.0)");
          test_case "several fields" `Quick
            (parses_as "(update User ..user name=\"Ada\" active=True)"
               "User(..user, name = \"Ada\", active = True)");
          test_case "a name on its own" `Quick
            (parses_as "(update Point ..point x)" "Point(..point, x)");
          test_case "a constructor of another module" `Quick
            (parses_as "(update Shape.Point ..point x=1.0 y)"
               "Shape.Point(..point, x = 1.0, y)");
          test_case "the value it copies can be a read" `Quick
            (parses_as "(update Point ..(. line start) x=0.0)"
               "Point(..line.start, x = 0.0)");
          test_case "the value it copies can be a call" `Quick
            (parses_as "(update Point ..(call f a b) x=0.0)"
               "Point(..f(a, b), x = 0.0)");
          test_case "the value it copies can be any expression" `Quick
            (parses_as "(update Point ..(if a b c) x=0.0)"
               "Point(..if a then b else c, x = 0.0)");
          test_case "the new value can read the old one" `Quick
            (parses_as "(update Point ..point x=(+ (. point x) 1.0))"
               "Point(..point, x = point.x + 1.0)");
          test_case "an update inside an update" `Quick
            (parses_as
               "(update Line ..line start=(update Point ..(. line start) \
                x=0.0))"
               "Line(..line, start = Point(..line.start, x = 0.0))");
          test_case "a field of an update" `Quick
            (parses_as "(. (update Point ..point x=1.0) y)"
               "Point(..point, x = 1.0).y");
          test_case "a space after the two dots" `Quick
            (parses_as "(update Point ..point x=1.0)" "Point(.. point, x = 1.0)");
          test_case
            "the parser leaves a field without a name to the type checker"
            `Quick
            (parses_as "(update Point ..point 1.0)" "Point(..point, 1.0)");
          test_case "an update knows where its parts are" `Quick
            test_update_locations;
        ] );
      ( "patterns in a let",
        [
          test_case "Unit on its own can stand there more than once" `Quick
            (parses_as "(let [(Unit = (call f)) (Unit.Unit = Unit)] Unit)"
               "let Unit = f() Unit.Unit = Unit in Unit");
          test_case "a constructor on the left of a binding" `Quick
            (parses_as "(let [(Pair(a, b) = pair)] (+ a b))"
               "let Pair(a, b) = pair in a + b");
          test_case "between other bindings, with no separators" `Quick
            (parses_as
               "(let [(x = (call f y)) (Pair(a, b) = x) (c = a)] (+ b c))"
               "let x = f(y) Pair(a, b) = x c = a in b + c");
          test_case "on a line of its own after a name" `Quick
            (parses_as "(let [(x = y) (Pair(a, b) = x)] a)"
               "let\n  x = y\n  Pair(a, b) = x\nin a");
          test_case "after a constructor that takes nothing" `Quick
            (parses_as "(let [(x = None) (Pair(a, b) = p)] a)"
               "let x = None Pair(a, b) = p in a");
          test_case "after a constructor of another module" `Quick
            (parses_as "(let [(x = Shape.Unit) (Shape.Point(a, b) = p)] a)"
               "let x = Shape.Unit Shape.Point(a, b) = p in a");
          test_case "two of them" `Quick
            (parses_as "(let [(Pair(a, b) = p) (Pair(c, d) = q)] (+ a c))"
               "let Pair(a, b) = p Pair(c, d) = q in a + c");
          test_case "before a local function" `Quick
            (parses_as
               "(let [(Pair(a, b) = p) (fun g (n) = (+ n a))] (call g b))"
               "let Pair(a, b) = p fun g(n) = n + a in g(b)");
          test_case "the names of fields" `Quick
            (parses_as "(let [(Point(x, y = up) = point)] (+ x up))"
               "let Point(x, y = up) = point in x + up");
          test_case "a pattern inside a pattern" `Quick
            (parses_as "(let [(Pair(Pair(a, _), c) = nested)] (+ a c))"
               "let Pair(Pair(a, _), c) = nested in a + c");
          test_case "a constructor of another module" `Quick
            (parses_as "(let [(Shape.Point(x, y) = point)] x)"
               "let Shape.Point(x, y) = point in x");
          test_case "the value can be any expression" `Quick
            (parses_as "(let [(Pair(a, b) = (if c p q))] a)"
               "let Pair(a, b) = if c then p else q in a");
          test_case "the value can be another let" `Quick
            (parses_as "(let [(Pair(a, b) = (let [(p = (call f))] p))] a)"
               "let Pair(a, b) = let p = f() in p in a");
          test_case
            "the parser leaves a pattern that can fail to the type checker"
            `Quick
            (parses_as "(let [(Some(n) = option)] n)"
               "let Some(n) = option in n");
          test_case "a pattern that is a list of a first and the rest" `Quick
            (parses_as "(let [(Pair(a, b) :: rest = pairs)] a)"
               "let Pair(a, b) :: rest = pairs in a");
        ] );
      ( "fallible bindings",
        [
          test_case "two successes with no separators" `Quick
            (parses_as
               "(let [(Some(w) <- (call parse x)) (Some(h) <- (call parse y))] \
                (call Some (call Pair w h)))"
               "let Some(w)<-parse(x) Some(h)<-parse(y) in Some(Pair(w, h))");
          test_case "a qualified pattern after a bare constructor" `Quick
            (parses_as
               "(let [(Unit = Unit) (Result.Ok(Pair(n, Unit)) <- x) (Ok(_) <- \
                (call f n))] (call Ok n))"
               "let Unit = Unit Result.Ok(Pair(n, Unit)) <- x Ok(_) <- f(n) in \
                Ok(n)");
          test_case "a step after a failure, with no names" `Quick
            (parses_as "(let [(Some(_) <- None) (Some(Unit) <- (call f))] None)"
               "let Some(_) <- None Some(Unit) <- f() in None");
          test_case "a comparison next to a binding" `Quick
            (parses_as
               "(let [(low = (< n (- 1))) (Some(x) <- value)] (call Some (< x \
                (- 2))))"
               "let low = n<-1 Some(x)<-value in Some(x<-2)");
          test_case "locations" `Quick test_fallible_locations;
        ] );
      ( "type application",
        [
          test_case "a type applied to a type" `Quick
            (program_parses_as "(x : Option<Int> = None)"
               "x : Option<Int> = None");
          test_case "a type applied to several types" `Quick
            (program_parses_as "(fun f (p : Pair<Int, b>) : b = p)"
               "fun f(p : Pair<Int, b>) : b = p");
          test_case "applied types nest" `Quick
            (program_parses_as
               "(fun f (t : Tree<Option<a>>) : Option<Tree<a>> = t)"
               "fun f(t : Tree<Option<a>>) : Option<Tree<a>> = t");
          test_case "an applied type in a function type" `Quick
            (program_parses_as "(fun f (g : ((Option<a>) -> Option<b>)) = g)"
               "fun f(g : (Option<a>) -> Option<b>) = g");
          test_case "a function type as a type argument" `Quick
            (program_parses_as "(x : Option<((Int) -> Int)> = None)"
               "x : Option<(Int) -> Int> = None");
          test_case "a type of another module applied to a type" `Quick
            (program_parses_as "(x : Tree.Tree<Shape.Shape> = y)"
               "x : Tree.Tree<Shape.Shape> = y");
          test_case "spaces inside the angle brackets" `Quick
            (program_parses_as "(x : Pair<Int, Float> = y)"
               "x : Pair < Int , Float > = y");
          test_case "a `>` right in front of the `=`" `Quick
            (program_parses_as "(x : List<Int> = [])" "x : List<Int>= []");
          test_case "two `>` right in front of the `=`" `Quick
            (program_parses_as "(x : List<List<Int>> = [])"
               "x : List<List<Int>>= []");
          test_case "a `>` right in front of the `=` of a `fun`" `Quick
            (program_parses_as "(fun f (xs : List<a>) : List<a> = xs)"
               "fun f(xs : List<a>) : List<a>= xs");
          test_case "a `>` right in front of an arrow" `Quick
            (program_parses_as "(fun f (g : ((Option<a>) -> a)) = g)"
               "fun f(g : (Option<a>)->a) = g");
          test_case "a `>=` after a type that takes nothing is a comparison"
            `Quick
            (program_parses_as "(x : Bool = (>= 2 1))" "x : Bool = 2>= 1");
          test_case "a `<` after a constructor is a comparison" `Quick
            (program_parses_as "(x : Bool = (< Low High))" "x : Bool = Low<High");
          test_case "locations" `Quick test_angle_bracket_locations;
        ] );
      ( "type declarations",
        [
          test_case "constructors without data" `Quick
            (program_parses_as "(type Colour = Red | Green | Blue)"
               "type Colour = Red | Green | Blue");
          test_case "constructors with data" `Quick
            (program_parses_as
               "(type Shape = Circle(Float) | Rectangle(Float, Float))"
               "type Shape = Circle(Float) | Rectangle(Float, Float)");
          test_case "one constructor" `Quick
            (program_parses_as "(type Meters = Meters(Float))"
               "type Meters = Meters(Float)");
          test_case "a parameter" `Quick
            (program_parses_as "(type Option<a> = Some(a) | None)"
               "type Option<a> = Some(a) | None");
          test_case "several parameters" `Quick
            (program_parses_as "(type Either<a, b> = Left(a) | Right(b))"
               "type Either<a, b> = Left(a) | Right(b)");
          test_case "a `>` right in front of the `=`" `Quick
            (program_parses_as "(type Option<a> = Some(a) | None)"
               "type Option<a>= Some(a) | None");
          test_case "a type that refers to itself" `Quick
            (program_parses_as
               "(type Tree<a> = Leaf | Node(Tree<a>, a, Tree<a>))"
               "type Tree<a> = Leaf | Node(Tree<a>, a, Tree<a>)");
          test_case "a constructor that carries a function" `Quick
            (program_parses_as "(type Handler = Handler(((Int) -> Int), Bool))"
               "type Handler = Handler((Int) -> Int, Bool)");
          test_case "constructors on lines of their own" `Quick
            (program_parses_as "(type Shape = Circle(Float) | Square(Float))"
               "type Shape\n  = Circle(Float)\n  | Square(Float)");
          test_case "a bar in front of the first constructor too" `Quick
            (program_parses_as "(type Shape = Circle(Float) | Square(Float))"
               "type Shape =\n  | Circle(Float)\n  | Square(Float)");
          test_case "a bar in front of the first constructor, on one line"
            `Quick
            (program_parses_as "(type Colour = Red | Green | Blue)"
               "type Colour = | Red | Green | Blue");
          test_case
            "a bar in front of the first constructor of a type with parameters"
            `Quick
            (program_parses_as "(type Option<a> = Some(a) | None)"
               "type Option<a>= | Some(a) | None");
          test_case "types come first, in the order they are written" `Quick
            (program_parses_as
               "(type A = A) (type B = B) (one = 1) (fun two () = 2)"
               "one = 1\ntype A = A\nfun two() = 2\ntype B = B");
          test_case "a type ends where the next declaration starts" `Quick
            (program_parses_as "(type A = B | C) (main = B)"
               "type A = B | C main = B");
          test_case "a type before an annotated declaration" `Quick
            (program_parses_as "(type A = B | C) (main : A = B)"
               "type A = B | C\nmain : A = B");
          test_case "a declaration spans its constructors" `Quick
            test_type_declaration_location;
          test_case "data with names" `Quick
            (program_parses_as "(type Point = Point(x : Float, y : Float))"
               "type Point = Point(x : Float, y : Float)");
          test_case "names in some constructors and not in others" `Quick
            (program_parses_as
               "(type Shape = Circle(radius : Float) | Square(Float) | Dot)"
               "type Shape = Circle(radius : Float) | Square(Float) | Dot");
          test_case "a named field of any type" `Quick
            (program_parses_as
               "(type Box<a> = Box(value : Option<a>, show : ((a) -> String)))"
               "type Box<a> = Box(value : Option<a>, show : (a) -> String)");
          test_case
            "a type with named data ends where the next declaration starts"
            `Quick
            (program_parses_as "(type P = P(x : Int)) (main : P = (call P x=1))"
               "type P = P(x : Int) main : P = P(x = 1)");
        ] );
      ( "match",
        [
          test_case "branches" `Quick
            (parses_as "(match x [A -> 1] [B -> 2])"
               "match x with | A -> 1 | B -> 2 end");
          test_case "one branch" `Quick
            (parses_as "(match x [y -> y])" "match x with | y -> y end");
          test_case "branches on lines of their own" `Quick
            (parses_as "(match x [A -> 1] [B -> 2])"
               "match x with\n| A -> 1\n| B -> 2\nend");
          test_case "the subject is any expression" `Quick
            (parses_as "(match (+ (call f x) 1) [0 -> 1] [_ -> 2])"
               "match f(x) + 1 with | 0 -> 1 | _ -> 2 end");
          test_case "a body extends as far as it can" `Quick
            (parses_as "(match x [A -> (+ 1 2)] [B -> (if c 3 4)])"
               "match x with | A -> 1 + 2 | B -> if c then 3 else 4 end");
          test_case "a match in a branch ends at its own end" `Quick
            (parses_as "(match a [A -> (match b [B -> 1] [C -> 2])] [D -> 3])"
               "match a with | A -> match b with | B -> 1 | C -> 2 end | D -> \
                3 end");
          test_case "a match as the subject" `Quick
            (parses_as "(match (match a [A -> b]) [B -> 1])"
               "match match a with | A -> b end with | B -> 1 end");
          test_case "an operator after end" `Quick
            (parses_as "(+ (+ 1 (match x [A -> 2])) 3)"
               "1 + match x with | A -> 2 end + 3");
          test_case "a call after end" `Quick
            (parses_as "(call (match x [A -> f]) 5)"
               "match x with | A -> f end(5)");
          test_case "a match as an argument" `Quick
            (parses_as "(call f (match x [A -> 1]) 2)"
               "f(match x with | A -> 1 end, 2)");
          test_case "a match in an if" `Quick
            (parses_as "(if c (match x [A -> 1]) 2)"
               "if c then match x with | A -> 1 end else 2");
          test_case "a match as the body of an fn" `Quick
            (parses_as "(fn (x) (match x [A -> 1]))"
               "fn (x) -> match x with | A -> 1 end");
          test_case "a let in a branch" `Quick
            (parses_as "(match x [A -> (let [(y = 1)] y)] [B -> 2])"
               "match x with | A -> let y = 1 in y | B -> 2 end");
          test_case "a match in a let" `Quick
            (parses_as "(let [(y = (match x [A -> 1]))] y)"
               "let y = match x with | A -> 1 end in y");
          test_case "a match spans from its keyword to end" `Quick
            test_match_location;
        ] );
      ( "handle",
        [
          test_case "local and qualified operations" `Quick
            (parses_as
               "(handle (+ (call now) 2) [now() -> 42] [Device.Clock.after?(n, \
                _) -> (> n 1)])"
               "handle now() + 2 with\n\
                | now() -> 42\n\
                | Device.Clock.after?(n, _) -> n > 1\n\
                end");
          test_case "a match in an answer, a handler in a match" `Quick
            (parses_as
               "(match x [A -> (handle y [op(v) -> (match v [B -> 2])])] [C -> \
                1])"
               "match x with | A -> handle y with | op(v) -> match v with | B \
                -> 2 end end | C -> 1 end");
          test_case "a handler as the target and in an answer" `Quick
            (parses_as
               "(handle (handle x [f() -> y]) [g() -> (handle z [h() -> 1])] \
                [i() -> 2])"
               "handle handle x with | f() -> y end with | g() -> handle z \
                with | h() -> 1 end | i() -> 2 end");
          test_case "a call and an operator after end" `Quick
            (parses_as "(+ (call (handle f [op() -> 2]) x) 1)"
               "handle(f)with|op()->2 end(x) + 1");
          test_case "a pipeline into a returned function" `Quick
            (parses_as "(|> x (call (handle (call get) [get() -> f])))"
               "x |> handle get() with | get() -> f end()");
          test_case "a let and a pipeline inside the target" `Quick
            (parses_as
               "(call f (handle (let [(n = 2)] (|> n (call op))) [op(x) -> x]) \
                0)"
               "f(handle let n = 2 in n |> op() with | op(x) -> x end, 0)");
          test_case "the keyword, head, parameters and answer" `Quick
            test_handler_locations;
          test_case "state binding locations and traversal" `Quick
            test_handler_state;
          test_case "a state binding with a pipeline" `Quick
            (parses_as
               "(handle (call job) (s = (|> x (call start))) [next() -> (call \
                Pair s (+ s 1))])"
               "handle job() with s=x|>start()|next()->Pair(s,s+1)end");
          test_case "a handler can initialize another handler" `Quick
            (parses_as
               "(handle y (s = (handle x [read() -> 3])) [read() -> (call Pair \
                s s)])"
               "handle y with s = handle x with | read() -> 3 end | read() -> \
                Pair(s, s) end");
        ] );
      ( "patterns",
        [
          test_case "a constructor without data" `Quick
            (parses_as "(match x [None -> 1])" "match x with | None -> 1 end");
          test_case "a constructor with data" `Quick
            (parses_as "(match x [Rectangle(w, h) -> w])"
               "match x with | Rectangle(w, h) -> w end");
          test_case "constructors nest" `Quick
            (parses_as "(match x [Some(Node(_, value, Leaf)) -> value])"
               "match x with | Some(Node(_, value, Leaf)) -> value end");
          test_case "a name" `Quick
            (parses_as "(match x [other -> other])"
               "match x with | other -> other end");
          test_case "an underscore" `Quick
            (parses_as "(match x [_ -> 1])" "match x with | _ -> 1 end");
          test_case "a name that starts with an underscore" `Quick
            (parses_as "(match x [_rest -> 1])" "match x with | _rest -> 1 end");
          test_case "an Int" `Quick
            (parses_as "(match x [0 -> 1] [42 -> 2])"
               "match x with | 0 -> 1 | 42 -> 2 end");
          test_case "a negative Int" `Quick
            (parses_as "(match x [-1 -> 1])" "match x with | -1 -> 1 end");
          test_case "a negative Int with a space after the sign" `Quick
            (parses_as "(match x [-1 -> 1])" "match x with | - 1 -> 1 end");
          test_case "an Int in hexadecimal" `Quick
            (parses_as "(match x [65 -> 1] [65535 -> 2])"
               "match x with | 0x41 -> 1 | 0xFF_FF -> 2 end");
          test_case "a negative Int in hexadecimal" `Quick
            (parses_as "(match x [-16 -> 1])" "match x with | -0x10 -> 1 end");
          test_case "binary and octal in patterns" `Quick
            (parses_as "(match x [10 -> 1] [-15 -> 2])"
               "match x with | 0b1_010 -> 1 | -0o17 -> 2 end");
          test_case "an Int in hexadecimal inside a constructor and a list"
            `Quick
            (parses_as "(match x [Some([10, _]) -> 1])"
               "match x with | Some([0xA, _]) -> 1 end");
          test_case "True and False" `Quick
            (parses_as "(match x [True -> 1] [False -> 2])"
               "match x with | True -> 1 | False -> 2 end");
          test_case "an Int inside a constructor" `Quick
            (parses_as "(match x [Some(-1) -> 1])"
               "match x with | Some(-1) -> 1 end");
          test_case "a pattern covers its arguments" `Quick
            test_pattern_locations;
          test_case "a field by name" `Quick
            (parses_as "(match x [Rectangle(width = w, height = h) -> w])"
               "match x with | Rectangle(width = w, height = h) -> w end");
          test_case "a field on its own, and one that is not used" `Quick
            (parses_as "(match x [Rectangle(width, _) -> width])"
               "match x with | Rectangle(width, _) -> width end");
          test_case "a pattern inside a field" `Quick
            (parses_as
               "(match x [Line(from = Point(x = 0, y), to = first :: _) -> y])"
               "match x with | Line(from = Point(x = 0, y), to = first :: _) \
                -> y end");
          test_case "a field of a constructor of another module" `Quick
            (parses_as "(match x [Shape.Circle(radius = r) -> r])"
               "match x with | Shape.Circle(radius = r) -> r end");
        ] );
      ( "list patterns",
        [
          test_case "the empty list" `Quick
            (parses_as "(match x [[] -> 1])" "match x with | [] -> 1 end");
          test_case "a list of one element" `Quick
            (parses_as "(match x [[only] -> only])"
               "match x with | [only] -> only end");
          test_case "a list of several elements" `Quick
            (parses_as "(match x [[a, _, 3] -> a])"
               "match x with | [a, _, 3] -> a end");
          test_case "a list across lines" `Quick
            (parses_as "(match x [[a, b] -> a])"
               "match x with | [\n  a,\n  b\n] -> a end");
          test_case "a first element and the rest" `Quick
            (parses_as "(match x [first :: rest -> first])"
               "match x with | first :: rest -> first end");
          test_case "the two colons group from the right" `Quick
            (parses_as "(match x [a :: b :: rest -> a])"
               "match x with | a :: b :: rest -> a end");
          test_case "parentheses group the other way" `Quick
            (parses_as "(match x [(a :: b) :: rest -> a])"
               "match x with | (a :: b) :: rest -> a end");
          test_case "parentheses that change nothing leave nothing behind"
            `Quick
            (parses_as "(match x [a :: b :: rest -> a])"
               "match x with | (a) :: ((b :: rest)) -> a end");
          test_case "a list in front of a list" `Quick
            (parses_as "(match x [[] :: [a] :: _ -> a])"
               "match x with | [] :: [a] :: _ -> a end");
          test_case "lists nest" `Quick
            (parses_as "(match x [[[a], []] -> a])"
               "match x with | [[a], []] -> a end");
          test_case "a list inside a constructor" `Quick
            (parses_as "(match x [Some(first :: _) -> first] [Some([]) -> 0])"
               "match x with | Some(first :: _) -> first | Some([]) -> 0 end");
          test_case "a constructor in front of a list" `Quick
            (parses_as "(match x [Some(n) :: None :: _ -> n])"
               "match x with | Some(n) :: None :: _ -> n end");
          test_case "a negative Int in front of a list" `Quick
            (parses_as "(match x [-1 :: _ -> 1])"
               "match x with | -1 :: _ -> 1 end");
          test_case "a constructor in parentheses" `Quick
            (parses_as "(match x [Some(n) -> n])"
               "match x with | (Some(n)) -> n end");
          test_case "a list pattern covers its brackets and a cons its sides"
            `Quick test_list_pattern_locations;
        ] );
      ( "string patterns",
        [
          test_case "a String" `Quick
            (parses_as {|(match x ["hello" -> 1] ["" -> 2])|}
               {|match x with | "hello" -> 1 | "" -> 2 end|});
          test_case "a String is written with its escapes" `Quick
            (parses_as {|(match x ["a\n\"b\"" -> 1])|}
               {|match x with | "a\n\u{22}b\"" -> 1 end|});
          test_case "a String inside a constructor" `Quick
            (parses_as {|(match x [Some("a") -> 1])|}
               {|match x with | Some("a") -> 1 end|});
          test_case "Strings in a list" `Quick
            (parses_as {|(match x [["a", _] -> 1] ["b" :: _ -> 2])|}
               {|match x with | ["a", _] -> 1 | "b" :: _ -> 2 end|});
        ] );
      ( "patterns for the start of a String",
        [
          test_case "a literal, then a name for the rest" `Quick
            (parses_as {|(match x ["http:" <> rest -> 1] [_ -> 2])|}
               {|match x with | "http:" <> rest -> 1 | _ -> 2 end|});
          test_case "a rest that is not named" `Quick
            (parses_as {|(match x ["#" <> _ -> 1] [_ -> 2])|}
               {|match x with | "#" <> _ -> 1 | _ -> 2 end|});
          test_case "the literal is written with its escapes" `Quick
            (parses_as {|(match x ["a\n" <> rest -> 1])|}
               {|match x with | "\u{61}\n" <> rest -> 1 end|});
          test_case "inside a constructor" `Quick
            (parses_as {|(match x [Some("id:" <> id) -> 1])|}
               {|match x with | Some("id:" <> id) -> 1 end|});
          test_case "as a field of a constructor" `Quick
            (parses_as {|(match x [Link(url = "http:" <> rest) -> 1])|}
               {|match x with | Link(url = "http:" <> rest) -> 1 end|});
          test_case "in a list" `Quick
            (parses_as {|(match x [["set", "x=" <> value] -> 1])|}
               {|match x with | ["set", "x=" <> value] -> 1 end|});
          test_case "<> binds more tightly than ::" `Quick (fun () ->
              match
                (parse {|match x with | "--" <> flag :: rest -> 1 end|}).node
              with
              | Ast.Match
                  {
                    branches =
                      [
                        {
                          pattern =
                            {
                              node =
                                PatternCons
                                  ( {
                                      node =
                                        PatternPrefix
                                          ( "--",
                                            {
                                              node =
                                                PatternName { node = "flag"; _ };
                                              _;
                                            } );
                                      _;
                                    },
                                    {
                                      node = PatternName { node = "rest"; _ };
                                      _;
                                    } );
                              _;
                            };
                          _;
                        };
                      ];
                    _;
                  } ->
                  ()
              | _ -> fail "expected a list whose first element has a start");
          test_case "after the two colons" `Quick
            (parses_as {|(match x [first :: "--" <> flag -> 1])|}
               {|match x with | first :: "--" <> flag -> 1 end|});
          test_case "in parentheses" `Quick
            (parses_as {|(match x ["a" <> rest -> 1])|}
               {|match x with | ("a" <> rest) -> 1 end|});
          test_case "a literal in parentheses" `Quick
            (parses_as {|(match x ["a" <> rest -> 1])|}
               {|match x with | ("a") <> rest -> 1 end|});
          test_case "the pattern covers the literal and the name" `Quick
            (fun () ->
              match (parse {|match x with | "ab" <> rest -> 1 end|}).node with
              | Ast.Match
                  {
                    branches =
                      [
                        {
                          pattern =
                            { node = PatternPrefix (_, rest); _ } as pattern;
                          _;
                        };
                      ];
                    _;
                  } ->
                  check (pair int int) "pattern" (15, 27)
                    (pattern.location.span.start, pattern.location.span.stop);
                  check (pair int int) "rest" (23, 27)
                    (rest.location.span.start, rest.location.span.stop)
              | _ -> fail "expected a match of one branch");
          test_case "a multiline prefix" `Quick
            (parses_as {|(match x ["a\nb" <> rest -> rest])|}
               "match x with | \"\"\"\n  a\n  b\n  \"\"\" <> rest -> rest end");
          test_case "a String on its own is still a whole String" `Quick
            (fun () ->
              match (parse {|match x with | "ab" -> 1 end|}).node with
              | Ast.Match
                  {
                    branches =
                      [ { pattern = { node = PatternString "ab"; _ }; _ } ];
                    _;
                  } ->
                  ()
              | _ -> fail "expected a String pattern");
        ] );
      ( "errors in a pattern for the start of a String",
        [
          test_case "a name on the left" `Quick
            (fails_with
               "1:23: only a String literal can stand on the left of `<>` in a \
                pattern"
               {|main = match x with | scheme <> rest -> 1 end|});
          test_case "a name on the left is told why not" `Quick
            (hints
               "a name there has nowhere to stop: `\"http:\" <> rest` matches \
                a String that starts with `http:`"
               {|main = match x with | scheme <> rest -> 1 end|});
          test_case "the end of a String" `Quick
            (fails_with
               "1:23: only a String literal can stand on the left of `<>` in a \
                pattern"
               {|main = match x with | name <> ".nite" -> 1 end|});
          test_case "the end of a String is told the function that asks" `Quick
            (hints
               "a name there has nowhere to stop: `\"http:\" <> rest` matches \
                a String that starts with `http:`; `String.ends_with?(text, \
                ~suffix = \".nite\")` asks about the end of one"
               {|main = match x with | name <> ".nite" -> 1 end|});
          test_case "the end of a String inside a constructor" `Quick
            (fails_with
               "1:28: only a String literal can stand on the left of `<>` in a \
                pattern"
               {|main = match x with | Some(name <> ".nite") -> 1 end|});
          test_case "a constructor on the left" `Quick
            (fails_with
               "1:23: only a String literal can stand on the left of `<>` in a \
                pattern"
               {|main = match x with | Some(a) <> rest -> 1 end|});
          test_case "a constructor on the left is told what the pattern is"
            `Quick
            (hints
               "`\"http:\" <> rest` matches a String that starts with `http:`"
               {|main = match x with | Some(a) <> rest -> 1 end|});
          test_case "an Int on the left" `Quick
            (fails_with
               "1:23: only a String literal can stand on the left of `<>` in a \
                pattern"
               {|main = match x with | 5 <> rest -> 1 end|});
          test_case "two literals and a name" `Quick
            (fails_with
               "1:23: two literals that are joined in a pattern are written as \
                one"
               {|main = match x with | "a" <> "b" <> rest -> 1 end|});
          test_case "two literals and a name are told the one literal" `Quick
            (hints {|write `"ab" <> rest`|}
               {|main = match x with | "a" <> "b" <> rest -> 1 end|});
          test_case "two literals" `Quick
            (fails_with
               "1:23: two literals that are joined in a pattern are written as \
                one"
               {|main = match x with | "a" <> "b" -> 1 end|});
          test_case "two literals are told the one literal" `Quick
            (hints {|write `"ab"`|}
               {|main = match x with | "a" <> "b" -> 1 end|});
          test_case "two literals are joined with their escapes" `Quick
            (hints {|write `"a\"\n" <> _`|}
               {|main = match x with | "a\"" <> "\n" <> _ -> 1 end|});
          test_case "the empty String on the left" `Quick
            (fails_with {|1:23: `"" <> rest` matches every String|}
               {|main = match x with | "" <> rest -> 1 end|});
          test_case "the empty String on the left is told to write the name"
            `Quick
            (hints "write `rest`" {|main = match x with | "" <> rest -> 1 end|});
          test_case "the empty String in front of _" `Quick
            (fails_with {|1:23: `"" <> _` matches every String|}
               {|main = match x with | "" <> _ -> 1 end|});
          test_case "the empty String in front of _ is told to write _" `Quick
            (hints "write `_`" {|main = match x with | "" <> _ -> 1 end|});
          test_case "a Char on the left" `Quick
            (fails_with
               "1:23: a Char is not a String, and a String starts with a String"
               "main = match x with | 'a' <> rest -> 1 end");
          test_case "a Char on the left is told the String" `Quick
            (hints {|write `"a" <> rest`|}
               "main = match x with | 'a' <> rest -> 1 end");
          test_case "a Char on the left keeps the _ after it" `Quick
            (hints {|write `"a" <> _`|}
               "main = match x with | 'a' <> _ -> 1 end");
          test_case "a double quote as a Char on the left" `Quick
            (hints {|write `"\"" <> rest`|}
               "main = match x with | '\"' <> rest -> 1 end");
          test_case "a Char on the left with no name after it" `Quick
            (hints {|write `"a" <> rest`|}
               "main = match x with | 'a' <> \"b\" -> 1 end");
          test_case "the operator that appends lists" `Quick
            (fails_with
               "1:31: two Strings are joined with `<>`, in a pattern too, and \
                not with `++`"
               {|main = match x with | "http:" ++ rest -> 1 end|});
          test_case "the operator that appends lists is told what to write"
            `Quick
            (hints {|write `"http:" <> rest`|}
               {|main = match x with | "http:" ++ rest -> 1 end|});
          test_case "a plus" `Quick
            (fails_with
               "1:31: two Strings are joined with `<>`, in a pattern too, and \
                not with `+`"
               {|main = match x with | "http:" + rest -> 1 end|});
          test_case "a plus keeps the name after it" `Quick
            (hints {|write `"http:" <> tail`|}
               {|main = match x with | "http:" + tail -> 1 end|});
          test_case "two names appended are still about lists" `Quick
            (hints
               "a pattern cannot split a list where two were appended; match \
                its first element and the rest with `first :: rest`"
               "main = match x with | a ++ b -> 1 end");
          test_case "something joined to the rest" `Quick
            (fails_with
               "1:35: `rest` is the whole rest of the String, so the pattern \
                ends there"
               {|main = match x with | "a" <> rest <> "b" -> 1 end|});
          test_case "something joined to the rest is told to look in the branch"
            `Quick
            (hints
               "nothing can be joined to it; take the rest apart in the \
                branch, where `String.ends_with?` asks about its end"
               {|main = match x with | "a" <> rest <> "b" -> 1 end|});
          test_case "a constructor on the right" `Quick
            (fails_with
               "1:30: expected a name or `_` after `<>` in this pattern, but \
                found the name `Some`"
               {|main = match x with | "a" <> Some(b) -> 1 end|});
          test_case "a constructor on the right is told what the pattern is"
            `Quick
            (hints
               "`\"http:\" <> rest` matches a String that starts with `http:`, \
                and `rest` is the name of what follows; `_` in its place names \
                nothing"
               {|main = match x with | "a" <> Some(b) -> 1 end|});
          test_case "a number on the right" `Quick
            (fails_with
               "1:30: expected a name or `_` after `<>` in this pattern, but \
                found the number `5`"
               {|main = match x with | "a" <> 5 -> 1 end|});
          test_case "nothing on the right" `Quick
            (fails_with
               "1:30: expected a name or `_` after `<>` in this pattern, but \
                found `->`"
               {|main = match x with | "a" <> -> 1 end|});
          test_case "a name that ends in a question mark" `Quick
            (fails_with
               "1:30: `rest?` is a name in a pattern, and only the name of a \
                function can end in `?`"
               {|main = match x with | "a" <> rest? -> 1 end|});
          test_case "on the left of a binding in a let" `Quick
            (fails_with
               "1:12: expected a binding or `in`, but found the string \
                `\"http:\"`"
               {|main = let "http:" <> rest = url in rest|});
          test_case "on the left of a binding is told to use a match" `Quick
            (hints
               "a binding takes a value apart only with a pattern that matches \
                every value, and a String may start with something else; use a \
                `match`"
               {|main = let "http:" <> rest = url in rest|});
          test_case "after another binding in a let" `Quick
            (hints
               "a binding takes a value apart only with a pattern that matches \
                every value, and a String may start with something else; use a \
                `match`"
               "main = let a = 1\n\"http:\" <> rest = url in rest");
        ] );
      ( "character patterns",
        [
          test_case "a Char" `Quick
            (parses_as {|(match x ['a' -> 1] ['\n' -> 2])|}
               {|match x with | 'a' -> 1 | '\n' -> 2 end|});
          test_case "a Char is written with its escape" `Quick
            (parses_as {|(match x ['a' -> 1] ['\'' -> 2])|}
               {|match x with | '\u{61}' -> 1 | '\'' -> 2 end|});
          test_case "a Char inside a constructor" `Quick
            (parses_as "(match x [Some('a') -> 1])"
               "match x with | Some('a') -> 1 end");
          test_case "Chars in a list" `Quick
            (parses_as "(match x [['a', _] -> 1] ['b' :: _ -> 2])"
               "match x with | ['a', _] -> 1 | 'b' :: _ -> 2 end");
          test_case "a Char pattern covers its quotes" `Quick (fun () ->
              match (parse "match x with | 'a' -> 1 end").node with
              | Ast.Match { branches = [ { pattern; _ } ]; _ } ->
                  check (pair int int) "char" (15, 18)
                    (pattern.location.span.start, pattern.location.span.stop)
              | _ -> fail "expected a match of one branch");
        ] );
      ( "ranges are not patterns",
        [
          test_case "a range of Chars" `Quick
            (fails_with "1:23: a range cannot be a pattern"
               "main = match x with | 'a'..'z' -> 1 | _ -> 0 end");
          test_case "a range of Chars is told to compare in the branch" `Quick
            (hints
               "match a name and compare it in the branch, as in `| c -> if \
                'a' <= c and c <= 'z' then … else …`"
               "main = match x with | 'a'..'z' -> 1 | _ -> 0 end");
          test_case "a range of Ints" `Quick
            (fails_with "1:23: a range cannot be a pattern"
               "main = match x with | 1..5 -> 1 | _ -> 0 end");
          test_case "a range of Ints is told to compare in the branch" `Quick
            (hints
               "match a name and compare it in the branch, as in `| n -> if 1 \
                <= n and n <= 5 then … else …`"
               "main = match x with | 1..5 -> 1 | _ -> 0 end");
          test_case "a range of Ints in hexadecimal keeps how they are written"
            `Quick
            (hints
               "match a name and compare it in the branch, as in `| n -> if \
                0x41 <= n and n <= 0x5A then … else …`"
               "main = match x with | 0x41..0x5A -> 1 | _ -> 0 end");
          test_case "a range from a negative Int" `Quick
            (hints
               "match a name and compare it in the branch, as in `| n -> if -1 \
                <= n and n <= 5 then … else …`"
               "main = match x with | -1..5 -> 1 | _ -> 0 end");
          test_case "a range inside a constructor" `Quick
            (fails_with "1:28: a range cannot be a pattern"
               "main = match x with | Some('0'..'9') -> 1 | _ -> 0 end");
          test_case "a range inside a list" `Quick
            (fails_with "1:24: a range cannot be a pattern"
               "main = match x with | ['a'..'z'] -> 1 | _ -> 0 end");
          test_case "a range with no end" `Quick
            (fails_with "1:23: a range cannot be a pattern"
               "main = match x with | 1.. -> 1 | _ -> 0 end");
          test_case "a range with no end is told to compare in the branch"
            `Quick
            (hints "match a name and compare it in the branch"
               "main = match x with | 1.. -> 1 | _ -> 0 end");
          test_case "the whole range is underlined" `Quick (fun () ->
              match
                Parser.parse_program ~filename:"test.nite"
                  "main = match x with | 'a'..'z' -> 1 | _ -> 0 end"
              with
              | Ok _ -> fail "expected a parse error"
              | Error diagnostic ->
                  check (pair int int) "range" (22, 30)
                    ( diagnostic.location.span.start,
                      diagnostic.location.span.stop ));
        ] );
      ( "underscore",
        [
          test_case "as a parameter of a fun" `Quick
            (program_parses_as "(fun first (x, _) = x)" "fun first(x, _) = x");
          test_case "as several parameters" `Quick
            (program_parses_as "(fun first (x, _, _) = x)"
               "fun first(x, _, _) = x");
          test_case "as an annotated parameter" `Quick
            (program_parses_as "(fun zero (_ : Float) : Int = 0)"
               "fun zero(_ : Float) : Int = 0");
          test_case "as a parameter of an fn" `Quick
            (parses_as "(fn (_) 1)" "fn (_) -> 1");
          test_case "as an expression" `Quick
            (fails_with
               "1:8: `_` stands for something that is not used, so it has no \
                value"
               "main = _");
          test_case "as an operand" `Quick
            (fails_with
               "1:12: `_` stands for something that is not used, so it has no \
                value"
               "main = 1 + _");
          test_case "as an expression is told to name it" `Quick
            (hints
               "`_` marks a parameter or a part of a pattern that is not used; \
                give it a name to use it"
               "fun f(_) = _");
          test_case "as the name of a value" `Quick
            (fails_with "1:1: `_` cannot name a value" "_ = 1");
          test_case "as the name of a binding" `Quick
            (fails_with "1:12: `_` cannot name a value" "main = let _ = 1 in 2");
          test_case "as the name of a value is told to name it" `Quick
            (hints
               "`_` marks a parameter or a part of a pattern that is not used; \
                a value is declared to be used, so give it a name"
               "_ = 1");
          test_case "as the name of a function" `Quick
            (fails_with "1:5: `_` cannot name a function" "fun _() = 1");
          test_case "as the name of a function gets a hint" `Quick
            (hints
               "`_` marks a parameter or a part of a pattern that is not used"
               "fun _() = 1");
          test_case "a name that starts with an underscore is a name" `Quick
            (program_parses_as "(_x = 1) (main = _x)" "_x = 1 main = _x");
        ] );
      ( "names that end in a question mark",
        [
          test_case "a function" `Quick
            (program_parses_as
               "(fun even? (n) = (== (mod n 2) 0)) (main = (call even? 2))"
               "fun even?(n) = n mod 2 == 0\nmain = even?(2)");
          test_case "a function with its return type" `Quick
            (program_parses_as "(fun zero? (n : Int) : Bool = (== n 0))"
               "fun zero?(n : Int) : Bool = n == 0");
          test_case "a function in a let block" `Quick
            (program_parses_as
               "(main = (let [(fun small? (n) = (< n 10))] (call small? 1)))"
               "main = let fun small?(n) = n < 10 in small?(1)");
          test_case "a function passed along" `Quick
            (parses_as "(call List.filter numbers even?)"
               "List.filter(numbers, even?)");
          test_case "a function of another module" `Quick
            (parses_as "(not (call List.empty? numbers))"
               "not List.empty?(numbers)");
          test_case "in a header and in an import" `Quick
            (program_parses_as
               "(module Shape [round? Shape]) (import List [empty? any?])"
               "module Shape exposing (round?, Shape)\n\
                import List exposing (empty?, any?)");
          test_case "a foreign function" `Quick
            (program_parses_as
               "(foreign contains? (text : String, part : String) : Bool)"
               "foreign fun contains?(text : String, part : String) : Bool");
          test_case "a value" `Quick
            (fails_with
               "1:1: `ready?` is a value, and only the name of a function can \
                end in `?`"
               "ready? = True");
          test_case "a value gets a hint" `Quick
            (hints
               "a `?` says that a function returns a Bool, as in `fun \
                ready?(…) = …`; name this one `ready`"
               "ready? = True");
          test_case "a value with an annotation" `Quick
            (fails_with
               "1:1: `ready?` is a value, and only the name of a function can \
                end in `?`"
               "ready? : Bool = True");
          test_case "a value in a let block" `Quick
            (fails_with
               "1:12: `ok?` is a value, and only the name of a function can \
                end in `?`"
               "main = let ok? = True in ok?");
          test_case "a function without `fun` is told about `fun` first" `Quick
            (fails_with
               "1:1: `even?(` looks like the start of a function, but \
                functions are declared with `fun`"
               "even?(n) = n mod 2 == 0");
          test_case "a parameter" `Quick
            (fails_with
               "1:13: `keep?` is a parameter, and only the name of a function \
                can end in `?`"
               "fun f(list, keep?) = list");
          test_case "a parameter gets a hint" `Quick
            (hints
               "a `?` says that a function returns a Bool, as in `fun keep?(…) \
                = …`; name this one `keep`"
               "fun f(list, keep?) = list");
          test_case "a parameter of an anonymous function" `Quick
            (fails_with
               "1:12: `odd?` is a parameter, and only the name of a function \
                can end in `?`"
               "main = fn (odd?) -> odd?");
          test_case "a name in a pattern" `Quick
            (fails_with
               "1:28: `found?` is a name in a pattern, and only the name of a \
                function can end in `?`"
               "main = match x with | Some(found?) -> 1 | None -> 0 end");
          test_case "a type variable" `Quick
            (fails_with
               "1:11: `a?` is a type variable, and only the name of a function \
                can end in `?`"
               "fun f(x : a?) = x");
          test_case "a type variable is told about Option" `Quick
            (hints "the type of a value that may be missing is `Option<a>`"
               "fun f(x : a?) = x");
          test_case "a type variable in a constraint" `Quick
            (fails_with
               "1:31: `a?` is a type variable, and only the name of a function \
                can end in `?`"
               "fun f(x : a, y : a) : a where a? : Eq = x");
          test_case "a parameter of a type" `Quick
            (fails_with
               "1:10: `a?` is a type variable, and only the name of a function \
                can end in `?`"
               "type Box<a?> = Box(a)");
          test_case "a type" `Quick
            (fails_with
               "1:5: `Int?` is not a valid name: a `?` can only end a name \
                that starts with a lowercase letter; a value that may be \
                missing has the type `Option<Int>`"
               "x : Int? = 1");
          test_case "an underscore" `Quick
            (fails_with "1:5: `_` cannot name a function" "fun _?() = True");
          test_case "a choice as C writes it" `Quick
            (fails_with
               "1:14: `?` is not an operator in Midnite; it can only end the \
                name of a function, as in `empty?`, and a choice between two \
                values is written `if … then … else …`"
               "main = a > b ? a : b");
        ] );
      ( "reserved words",
        [
          test_case "type" `Quick
            (fails_with "1:7: expected a parameter name, but found `type`"
               "fun f(type) = 1");
          test_case "match" `Quick
            (fails_with "1:1: expected a declaration, but found `match`"
               "match = 1");
          test_case "with" `Quick
            (fails_with "1:8: expected an expression, but found `with`"
               "main = with");
          test_case "end" `Quick
            (fails_with "1:1: expected a declaration, but found `end`" "end = 1");
          test_case "where" `Quick
            (fails_with "1:1: expected a declaration, but found `where`"
               "where = 1");
          test_case "where as a name is not taken for a clause" `Quick
            (hints
               "a file is a list of declarations: `type Name = …`, `fun \
                name(…) : Type = …` or `name = …`"
               "where : Int = 1");
          test_case "where as a parameter" `Quick
            (fails_with "1:7: expected a parameter name, but found `where`"
               "fun f(where) = 1");
          test_case "xor is a function name" `Quick
            (parses_as "(call xor a b)" "xor(a, b)");
          test_case "xor starts the next binding after a constructor" `Quick
            (parses_as "(let [(a = True) (xor = False)] (/= a xor))"
               "let a = True xor = False in a /= xor");
          test_case "xor is not an operator" `Quick
            (fails_with "1:13: `xor` is not an operator in Midnite"
               "main = True xor False");
          test_case "xor between names suggests inequality or Bitwise.bxor"
            `Quick
            (hints
               "write `a /= b` for two Bools, or `Bitwise.bxor(a, b)` for two \
                Ints after `import Bitwise`"
               "main = a xor b");
          test_case "case and of are names" `Quick
            (program_parses_as "(fun f (case, of) = (+ case of))"
               "fun f(case, of) = case + of");
          test_case "case and of as arguments" `Quick
            (parses_as "(call f case of)" "f(case, of)");
          test_case "case called with of" `Quick
            (parses_as "(call case of)" "case(of)");
          test_case "case before a binding named of" `Quick
            (parses_as "(let [(x = case) (of = 2)] (+ x of))"
               "let x = case of = 2 in x + of");
          test_case "switch is a name" `Quick
            (parses_as "(call switch 1)" "switch(1)");
          test_case "data and enum are names" `Quick
            (program_parses_as "(data = 1) (enum : Int = data)"
               "data = 1 enum : Int = data");
          test_case "alias and when are names" `Quick
            (program_parses_as "(alias = 1) (when = alias)"
               "alias = 1 when = alias");
        ] );
      ( "constructor errors",
        [
          test_case "a field with `:` in front of its value" `Quick
            (fails_with "1:15: a field is given its value with `=`, not `:`"
               "main = Point(x: 0.0, y: 0.0)");
          test_case "a field with `:` is told both things it could be" `Quick
            (hints
               "write `x = …`; to put an element in front of a list, write `::`"
               "main = Point(x: 0.0, y: 0.0)");
          test_case "one colon in the argument of a function is still a list"
            `Quick
            (fails_with
               "1:12: `:` is not an operator in Midnite; write `::` to put an \
                element in front of a list"
               "main = f(x : xs)");
          test_case "a value in braces" `Quick
            (fails_with "1:8: a value is not written between braces"
               "main = { x = 0.0, y = 0.0 }");
          test_case "a value in braces is told how to build one" `Quick
            (hints
               "a value with named fields is built by its constructor: after \
                `type Point = Point(x : Dec, y : Dec)`, write `Point(x = 0.0, \
                y = 0.0)`"
               "main = { x = 0.0, y = 0.0 }");
          test_case "a name without a value" `Quick
            (fails_with "1:17: expected an expression, but found `)`"
               "main = Point(x =)");
          test_case "an argument beside a constructor" `Quick
            (fails_with "1:15: the arguments of a constructor go in parentheses"
               "main = Circle 1.0");
          test_case "an argument beside a constructor gets the parentheses"
            `Quick
            (hints "write `Circle(1.0)`" "main = Circle 1.0");
          test_case "a name beside a constructor" `Quick
            (hints "write `Some(x)`" "main = Some x");
          test_case "several arguments beside a constructor" `Quick
            (hints "write `Pair(1, x)`" "main = Pair 1 x");
          test_case "a constructor beside a constructor" `Quick
            (hints "write `Some(None)`" "main = Some None");
          test_case "the arguments stop where the next declaration starts"
            `Quick
            (hints "write `Some(1)`" "main = Some 1 other = 2");
          test_case "a capitalised name at the top level" `Quick
            (fails_with
               "1:1: expected a declaration, but found the name `Shape`"
               "Shape = Circle | Square");
          test_case "a capitalised name at the top level is pointed to type"
            `Quick
            (hints
               "a type is declared with `type`, as in `type Shape = …`; the \
                names of values and functions start with a lowercase letter"
               "Shape = Circle | Square");
        ] );
      ( "named parameter and argument errors",
        [
          test_case "a parameter without a tilde after one that has it" `Quick
            (fails_with
               "1:11: a parameter without a `~` comes before the ones that \
                have one"
               "fun f(~a, b) = a + b");
          test_case "a parameter out of place gets a hint" `Quick
            (hints "move `b` in front of `~a`, or give it a `~` as well"
               "fun f(~a, b) = a + b");
          test_case "a named parameter of a foreign function comes last too"
            `Quick
            (fails_with
               "1:25: a parameter without a `~` comes before the ones that \
                have one"
               "foreign fun f(~a : Int, b : Int) : Int");
          test_case "a named parameter called `_`" `Quick
            (fails_with "1:8: a parameter with a `~` needs a name"
               "fun f(~_) = 1");
          test_case "a named parameter called `_` gets a hint" `Quick
            (hints
               "a call gives the argument by the name of the parameter; give \
                it one, or leave out the `~`"
               "fun f(~_) = 1");
          test_case "a space after the tilde of a parameter" `Quick
            (fails_with
               "1:7: a `~` is written right in front of the name it marks"
               "fun f(~ a) = a");
          test_case "a space after the tilde gets a hint" `Quick
            (hints "write `~a`" "fun f(~ a) = a");
          test_case "a tilde without a parameter" `Quick
            (fails_with
               "1:8: expected the name of a parameter after `~`, but found `)`"
               "fun f(~) = 1");
          test_case "a capitalised name after the tilde" `Quick
            (fails_with
               "1:8: expected the name of a parameter after `~`, but found the \
                name `Width`"
               "fun f(~Width) = 1");
          test_case "a named parameter that ends in a question mark" `Quick
            (fails_with
               "1:8: `empty?` is a parameter, and only the name of a function \
                can end in `?`"
               "fun f(~empty?) = 1");
          test_case "a named parameter of an anonymous function" `Quick
            (fails_with "1:13: a parameter of an `fn` has no `~`"
               "main = (fn (~a) -> a)");
          test_case "a named parameter of an anonymous function gets a hint"
            `Quick
            (hints
               "a `~` gives a parameter a name for the calls of its function, \
                and an `fn` has no name to be called by; write the parameter \
                on its own"
               "main = (fn (~a) -> a)");
          test_case "an argument without a name after one that has it" `Quick
            (fails_with
               "1:24: an argument without a name comes before the ones that \
                are passed by name"
               "main = pad(~width = 3, text)");
          test_case "an argument out of place gets a hint" `Quick
            (hints
               "the arguments without a name come first, in the order of the \
                parameters, and then the ones with a `~`"
               "main = pad(~width = 3, text)");
          test_case "a colon after the name of an argument, as in OCaml" `Quick
            (fails_with "1:24: an argument is given its value with `=`, not `:`"
               "main = pad(text, ~width:3)");
          test_case "a colon after the name of an argument gets a hint" `Quick
            (hints "write `~width = …`" "main = pad(text, ~width:3)");
          test_case "a colon without the tilde, as in Swift" `Quick
            (fails_with
               "1:23: `:` is not an operator in Midnite; write `::` to put an \
                element in front of a list"
               "main = pad(text, width: 3)");
          test_case "a colon without the tilde is told about the tilde" `Quick
            (hints "an argument that is passed by name is written `~width = …`"
               "main = pad(text, width: 3)");
          test_case "a space after the tilde of an argument" `Quick
            (fails_with
               "1:18: a `~` is written right in front of the name it marks"
               "main = pad(text, ~ width = 3)");
          test_case "a tilde without an argument" `Quick
            (fails_with
               "1:19: expected the name of a parameter after `~`, but found \
                the number `3`"
               "main = pad(text, ~3)");
          test_case "an argument under the name of a keyword" `Quick
            (fails_with
               "1:42: `with` is a reserved word, so no argument is given by \
                that name"
               {|main = String.replace("a", ~each = "a", ~with = "b")|});
          test_case "an argument named with is told the name of String.replace"
            `Quick
            (hints
               "`String.replace` takes what it puts in as `~by`: \
                `String.replace(text, ~each = \"a\", ~by = \"b\")`"
               {|main = String.replace("a", ~each = "a", ~with = "b")|});
          test_case "an argument under the name of another keyword" `Quick
            (fails_with
               "1:31: `end` is a reserved word, so no argument is given by \
                that name"
               "main = List.range(~from = 1, ~end = 5)");
          test_case "another keyword gets no hint" `Quick
            (has_no_hint "main = List.range(~from = 1, ~end = 5)");
          test_case "an argument by name without its value" `Quick
            (fails_with "1:26: expected an expression, but found `)`"
               "main = pad(text, ~width =)");
          test_case "a tilde in the data of a constructor" `Quick
            (fails_with
               "1:14: the data of a constructor is given by name without a `~`"
               "main = Point(~x = 1.0, ~y = 2.0)");
          test_case "a tilde in the data of a constructor gets a hint" `Quick
            (hints
               "write `x = …`, or `x` on its own for a variable of that name"
               "main = Point(~x = 1.0, ~y = 2.0)");
          test_case "a tilde in an update" `Quick
            (fails_with
               "1:23: the data of a constructor is given by name without a `~`"
               "main = Point(..point, ~x = 1.0)");
          test_case "a tilde in a pattern" `Quick
            (fails_with "1:29: a field is matched by name without a `~`"
               "main = match p with | Point(~x, _) -> x end");
          test_case "a tilde in a pattern gets a hint" `Quick
            (hints "write `x = …`, or `x` on its own to give the part that name"
               "main = match p with | Point(~x, _) -> x end");
          test_case "a tilde in the declaration of a type" `Quick
            (fails_with "1:20: the data of a constructor is named without a `~`"
               "type Point = Point(~x : Float, ~y : Float)");
          test_case "a tilde in the declaration of a type gets a hint" `Quick
            (hints "write `x : …`; a `~` is for a parameter of a `fun`"
               "type Point = Point(~x : Float, ~y : Float)");
          test_case "a tilde in front of a value" `Quick
            (fails_with
               "1:8: a `~` stands in front of the name of a parameter or of an \
                argument"
               "main = ~x");
          test_case "a tilde in front of a value gets a hint" `Quick
            (hints
               "a `~` marks an argument that a call passes by name, as in \
                `pad(text, ~width = 3)`, and the parameter that takes it"
               "main = ~x");
          test_case "a tilde in a list" `Quick
            (fails_with
               "1:9: a `~` stands in front of the name of a parameter or of an \
                argument"
               "main = [~x]");
          test_case "not equal, as in Lua" `Quick
            (fails_with
               "1:10: `~=` is not an operator in Midnite; write `/=` instead"
               "main = a ~= b");
        ] );
      ( "pipe errors",
        [
          test_case "a function without its parentheses" `Quick
            (fails_with "1:19: `List.length` needs parentheses after `|>`"
               "main = numbers |> List.length");
          test_case "a function without its parentheses gets a hint" `Quick
            (hints
               "write `numbers |> List.length()`; the pipe supplies the first \
                argument"
               "main = numbers |> List.length");
          test_case "a name of the file without its parentheses" `Quick
            (hints "write `2 |> double()`; the pipe supplies the first argument"
               "main = 2 |> double");
          test_case "a constructor without its parentheses" `Quick
            (fails_with "1:13: `Some` needs parentheses after `|>`"
               "main = 2 |> Some");
          test_case "a constructor without its parentheses gets a hint" `Quick
            (hints
               "write `2.0 |> Shape.Circle()`; the pipe supplies the first \
                argument"
               "main = 2.0 |> Shape.Circle");
          test_case "a step in the middle without its parentheses" `Quick
            (fails_with "1:19: `List.reverse` needs parentheses after `|>`"
               "main = numbers |> List.reverse |> List.length()");
          test_case "an fn" `Quick
            (fails_with "1:19: `fn` defines a function, but `|>` needs a call"
               "main = numbers |> fn (list) -> List.length(list)");
          test_case "an fn gets a hint" `Quick
            (hints
               "give the value a name with `let`: `let list = numbers in \
                List.length(list)`"
               "main = numbers |> fn (list) -> List.length(list)");
          test_case "keep the type of the fn parameter" `Quick
            (hints
               "give the value a name with `let`: `let n : Int = 3 in n + 1`"
               "main = 3 |> fn (n : Int) -> n + 1");
          test_case "don't introduce a let that shadows its input" `Quick
            (hints "pipe into a named call, as in `n |> f()`"
               "main = n |> fn (n) -> n + 1");
          test_case "don't name an anonymous function with a let" `Quick
            (hints "pipe into a named call, as in `(fn (x) -> x) |> f()`"
               "main = (fn (x) -> x) |> fn (g) -> g(1)");
          test_case "an incomplete fn still points at fn" `Quick
            (fails_with "1:13: `fn` defines a function, but `|>` needs a call"
               "main = 1 |> fn (");
          test_case "an operator after the call" `Quick
            (fails_with
               "1:19: `|>` needs a call on the right, not `List.length() + 1`"
               "main = numbers |> List.length() + 1");
          test_case "an operator after the call gets a hint" `Quick
            (hints
               "put the pipeline in parentheses before `+`: `(numbers |> \
                List.length()) + 1`"
               "main = numbers |> List.length() + 1");
          test_case "keep the arguments and their labels" `Quick
            (hints
               "put the pipeline in parentheses before `++`: `(numbers |> \
                List.take(~count = 1)) ++ [4]`"
               "main = numbers |> List.take(~count = 1) ++ [4]");
          test_case "the operator that took the call, not the last one" `Quick
            (hints
               "put the pipeline in parentheses before `*`: `(1 |> double()) * \
                2 + 3`"
               "main = 1 |> double() * 2 + 3");
          test_case "an operator after the last call of several" `Quick
            (fails_with
               {|1:25: `|>` needs a call on the right, not `Int.to_string() <> "!"`|}
               "main = 1 |> double() |> Int.to_string() <> \"!\"");
          test_case "an operator after a call that has no name" `Quick
            (hints
               "put the pipeline in parentheses before `+`: `(1 |> adder(3)()) \
                + 1`"
               "main = 1 |> adder(3)() + 1");
          test_case "keep earlier steps and grouping around the call" `Quick
            (hints
               "put the pipeline in parentheses before `*`: `((1 |> f() |> \
                g()) * 2) + 3`"
               "main = 1 |> f() |> (g() * 2) + 3");
          test_case "a multiline call keeps its name, not the whole block"
            `Quick
            (hints
               "put the pipeline in parentheses before `++`: `(numbers |> \
                List.take(…)) ++ …`"
               "main = numbers |> List.take(\n  ~count = 1\n) ++ [4]");
          test_case "a long call keeps its name without the arguments" `Quick
            (hints
               "put the pipeline in parentheses before `++`: `(numbers |> \
                List.take(…)) ++ …`"
               "main = numbers |> List.take(~count = \
                a_really_rather_long_expression + 2) ++ [4]");
          test_case "backticks in a string don't break the hint" `Quick
            (hints
               "put the pipeline in parentheses before `+`: `(1 |> f(…)) + …`"
               {|main = 1 |> f("`x`") + 1|});
          test_case "a number" `Quick
            (fails_with "1:13: `|>` needs a call on the right, not `2`"
               "main = 1 |> 2");
          test_case "a number gets a hint" `Quick
            (hints "write `value |> f()` to call `f(value)`" "main = 1 |> 2");
          test_case "an if" `Quick
            (fails_with
               "1:13: `|>` needs a call on the right, not `if ready then \
                double() else triple()`"
               "main = 1 |> if ready then double() else triple()");
          test_case "a field of what a call returns" `Quick
            (fails_with "1:13: `|>` needs a call on the right, not `point().x`"
               "main = 1 |> point().x");
          test_case "an update" `Quick
            (fails_with "1:17: you can't pipe into a record update"
               "main = point |> Point(..other, x = 1.0)");
          test_case "an update gets a hint" `Quick
            (hints "put the value after `..` instead: `Point(..point, x = 1.0)`"
               "main = point |> Point(..other, x = 1.0)");
          test_case "an update keeps the module alias and changes" `Quick
            (hints
               {|put the value after `..` instead: `UI.Row(..row, text = "é", count = 2)`|}
               {|main = row |> UI.Row(..other, text = "é", count = 2)|});
          test_case "nothing after it" `Quick
            (fails_with
               "1:13: expected a call after `|>`, but found the end of the file"
               "main = 1 |> ");
          test_case "nothing after it gets a hint" `Quick
            (hints "write `value |> f()` to call `f(value)`" "main = 1 |> ");
          test_case "a parenthesis that closes after it" `Quick
            (fails_with "1:14: expected a call after `|>`, but found `)`"
               "main = (1 |> )");
          test_case "two in a row" `Quick
            (fails_with "1:13: expected a call after `|>`, but found `|>`"
               "main = 1 |> |> double()");
          test_case "the next declaration after it" `Quick
            (fails_with "2:1: expected a call after `|>`, but found `fun`"
               "main = 1 |>\nfun double(n) = n * 2");
          test_case "nothing before it" `Quick
            (fails_with "1:8: expected an expression, but found `|>`"
               "main = |> double()");
          test_case "nothing before it gets a hint" `Quick
            (hints "write `value |> f()` to call `f(value)`"
               "main = |> double()");
          test_case "invalid input after it is reported as that" `Quick
            (fails_with
               "1:13: `%` is not an operator in Midnite; write `mod` instead"
               "main = 1 |> % 2");
        ] );
      ( "what other languages write for a pipe",
        [
          test_case "a bar between a value and a call" `Quick
            (fails_with
               "1:16: `|` is not an operator in Midnite; write `|>` to pass a \
                value to a function, or `or` between two Bools"
               "main = numbers | List.map(double)");
          test_case "a bar has nothing more to suggest" `Quick
            (has_no_hint "main = numbers | List.map(double)");
          test_case "a bar between two Bools" `Quick
            (fails_with
               "1:10: `|` is not an operator in Midnite; write `|>` to pass a \
                value to a function, or `or` between two Bools"
               "main = a | b");
          test_case "a bar on the next line" `Quick
            (fails_with
               "2:3: `|` is not an operator in Midnite; write `|>` to pass a \
                value to a function, or `or` between two Bools"
               "main = numbers\n  | List.length()");
          test_case "a bar in a branch starts the next branch" `Quick
            (parses_as "(match x [A -> a] [B -> b])"
               "match x with | A -> a | B -> b end");
          test_case "a bar in a branch that no pattern follows" `Quick
            (fails_with
               "1:34: expected `->` after this pattern, but found `end`"
               "main = match x with | A -> a | b end");
          test_case "a bar in the parentheses of a branch" `Quick
            (fails_with
               "1:31: `|` is not an operator in Midnite; write `|>` to pass a \
                value to a function, or `or` between two Bools"
               "main = match x with | A -> (a | b) | B -> c end");
          test_case "a bar in the arguments of a call in a branch" `Quick
            (fails_with
               "1:32: `|` is not an operator in Midnite; write `|>` to pass a \
                value to a function, or `or` between two Bools"
               "main = match x with | A -> f(a | b) | B -> c end");
          test_case "a bar after the end of a match" `Quick
            (fails_with
               "1:34: `|` is not an operator in Midnite; write `|>` to pass a \
                value to a function, or `or` between two Bools"
               "main = match x with | A -> a end | b");
          test_case "a branch after a match in parentheses" `Quick
            (parses_as "(match x [A -> (match y [B -> b])] [C -> c])"
               "match x with | A -> (match y with | B -> b end) | C -> c end");
          test_case "a branch after a match in the arguments of a call" `Quick
            (parses_as "(match x [A -> (call f (match y [B -> b]))] [C -> c])"
               "match x with | A -> f(match y with | B -> b end) | C -> c end");
          test_case "a branch after a list" `Quick
            (parses_as "(match x [A -> [(call f a)]] [C -> c])"
               "match x with | A -> [f(a)] | C -> c end");
          test_case "a match in the parentheses of a list" `Quick
            (parses_as "[(match x [A -> a] [B -> b])]"
               "[(match x with | A -> a | B -> b end)]");
          test_case "a list says what it has for a bar" `Quick
            (fails_with "1:11: expected `,` or `]` in this list, but found `|`"
               "main = [a | b]");
          test_case "a bar in the parentheses of an element" `Quick
            (fails_with
               "1:12: `|` is not an operator in Midnite; write `|>` to pass a \
                value to a function, or `or` between two Bools"
               "main = [(a | b)]");
          test_case "a bar after a list" `Quick
            (fails_with
               "1:15: `|` is not an operator in Midnite; write `|>` to pass a \
                value to a function, or `or` between two Bools"
               "main = [1, 2] | List.length()");
          test_case "a space in the pipe" `Quick
            (fails_with
               "1:16: `| >` is not an operator in Midnite; write `|>`, without \
                a space"
               "main = numbers | > List.length()");
          test_case "a space in the pipe, in a branch" `Quick
            (fails_with
               "1:30: `| >` is not an operator in Midnite; write `|>`, without \
                a space"
               "main = match x with | A -> a | > f() end");
          test_case "a pipe the other way round" `Quick
            (fails_with
               "1:15: `<|` is not an operator in Midnite; write the call with \
                its parentheses, as in `f(x)`"
               "main = double <| 2");
          test_case "a dollar sign between a function and its argument" `Quick
            (fails_with
               "1:15: `$` is not an operator in Midnite; write the call with \
                its parentheses, as in `f(x)`"
               "main = double $ 2");
          test_case "one function of two, the first on the left" `Quick
            (fails_with "1:15: `>>` is not an operator in Midnite"
               "main = double >> negate");
          test_case "one function of two, the first on the left, gets a hint"
            `Quick
            (hints
               "no operator makes one function of two: for `f >> g`, write `fn \
                (x) -> g(f(x))`, or pipe a value through both, `x |> f() |> \
                g()`"
               "main = double >> negate");
          test_case "one function of two, the first on the right" `Quick
            (fails_with "1:15: `<<` is not an operator in Midnite"
               "main = negate << double");
          test_case "one function of two, the first on the right, gets a hint"
            `Quick
            (hints
               "no operator makes one function of two: for `f << g`, write `fn \
                (x) -> f(g(x))`, or pipe a value through both, `x |> g() |> \
                f()`"
               "main = negate << double");
          test_case "one function of two, in the arguments of a call" `Quick
            (fails_with "1:33: `>>` is not an operator in Midnite"
               "main = List.map(numbers, double >> negate)");
          test_case "a number shifted to the left" `Quick
            (fails_with "1:10: `<<` is not an operator in Midnite"
               "main = 1 << 4");
          test_case "a number on the left suggests a shift" `Quick
            (hints
               "after `import Bitwise`, write `Bitwise.shift_left(n, ~by = \
                count)`"
               "main = 1 << count");
          test_case "a value shifted by a number" `Quick
            (fails_with "1:14: `>>` is not an operator in Midnite"
               "main = flags >> 2");
          test_case "a number on the right suggests both right shifts" `Quick
            (hints
               "after `import Bitwise`, write `Bitwise.shift_right(n, ~by = \
                count)` to keep the sign or `Bitwise.shift_right_logical(n, \
                ~by = count)` to fill with zeros"
               "main = flags >> 2");
          test_case "two comparisons with a space between them" `Quick
            (fails_with "1:12: expected an expression, but found `>`"
               "main = a > > b");
          test_case "a mark for the place of the value" `Quick
            (fails_with
               "1:32: `|>` passes the first argument, not the one marked `_`"
               "main = 3 |> List.take(numbers, _)");
          test_case "a mark for the place of the value gets a hint" `Quick
            (hints "remove the pipe and pass `3` in place of `_`"
               "main = 3 |> List.take(numbers, _)");
          test_case "a mark in the first place" `Quick
            (fails_with "1:29: `|>` already supplies the first argument"
               "main = numbers |> List.take(_, ~count = 3)");
          test_case "a mark in the first place gets a hint" `Quick
            (hints "remove `_` and the comma after it"
               "main = numbers |> List.take(_, ~count = 3)");
          test_case "a mark on its own leaves an empty call" `Quick
            (hints "remove `_` but keep the parentheses"
               "main = numbers |> List.length(_)");
          test_case "a mark for an argument that has a name" `Quick
            (fails_with
               "1:41: `|>` passes the first argument, not the one marked `_`"
               "main = 3 |> List.take(numbers, ~count = _)");
          test_case "a mark at the end of a named call gets the whole fix"
            `Quick
            (hints
               "call the function directly: `List.take(numbers, ~count = 3)`"
               "main = 3 |> List.take(numbers, ~count = _)");
          test_case "a nested pipe into a field gets its own fix" `Quick
            (hints "call the function directly: `item.f(~count = y)`"
               "main = x |> g(y |> item.f(~count = _))");
          test_case "a mark in a later call of a pipeline" `Quick
            (fails_with
               "1:25: `|>` passes the first argument, not the one marked `_`"
               "main = x |> f() |> g(a, _)");
          test_case "an underscore inside an argument is not a mark" `Quick
            (fails_with
               "1:15: `_` stands for something that is not used, so it has no \
                value"
               "main = 3 |> f(_ + 1)");
          test_case "an underscore in a call inside is not a mark" `Quick
            (fails_with
               "1:17: `_` stands for something that is not used, so it has no \
                value"
               "main = 3 |> f(g(_))");
          test_case "an underscore in a call without a pipe is not a mark"
            `Quick
            (fails_with
               "1:13: `_` stands for something that is not used, so it has no \
                value"
               "main = f(a, _)");
          test_case "a parameter that is not used, in a piped call" `Quick
            (parses_as "(|> x (call f (fn (_) 1)))" "x |> f(fn (_) -> 1)");
          test_case "invalid input before a mark is reported first" `Quick
            (fails_with
               "1:17: `%` is not an operator in Midnite; write `mod` instead"
               "main = 3 |> f(a % 2, _)");
        ] );
      ( "field read errors",
        [
          test_case "a space before the dot" `Quick
            (fails_with "1:14: a field is read without spaces around the dot"
               "main = point .x");
          test_case "a space before the dot gets a hint" `Quick
            (hints "write `.x` right after the value" "main = point .x");
          test_case "a space after the dot" `Quick
            (fails_with "1:13: a field is read without spaces around the dot"
               "main = point. x");
          test_case "spaces around the dot" `Quick
            (fails_with "1:14: a field is read without spaces around the dot"
               "main = point . x");
          test_case "a dot at the start of the next line" `Quick
            (fails_with "2:3: a field is read without spaces around the dot"
               "main = point\n  .x");
          test_case "a dot at the end of a line" `Quick
            (fails_with
               "1:13: expected the name of a field after `.`, but the line \
                ends here"
               "main = point.\nother = 1");
          test_case "a dot at the end of a line has nothing to suggest" `Quick
            (has_no_hint "main = point.\nother = 1");
          test_case "a dot at the end of the file" `Quick
            (fails_with
               "1:14: expected the name of a field after `.`, but found the \
                end of the file"
               "main = point.");
          test_case "a capitalised name after the dot" `Quick
            (fails_with
               "1:14: expected the name of a field after `.`, but found the \
                name `X`"
               "main = point.X");
          test_case "a capitalised name after the dot gets a hint" `Quick
            (hints
               "a dot after a value reads a field, and the name of a field \
                starts with a lowercase letter, as in `.x`"
               "main = point.X");
          test_case "a number after the dot, as in Rust" `Quick
            (fails_with
               "1:13: expected the name of a field after `.`, but found the \
                number `0`"
               "main = pair.0");
          test_case "a number after the dot gets a hint" `Quick
            (hints
               "a field is read by its name; data without names is taken apart \
                with `match`"
               "main = pair.0");
          test_case "an underscore after the dot" `Quick
            (fails_with
               "1:14: expected the name of a field after `.`, but found the \
                name `_`"
               "main = point._");
          test_case "a string after the dot" `Quick
            (fails_with
               "1:14: expected the name of a field after `.`, but found the \
                string `\"x\"`"
               "main = point.\"x\"");
          test_case "a parenthesis after the dot" `Quick
            (fails_with
               "1:14: expected the name of a field after `.`, but found `(`"
               "main = point.(x)");
          test_case "a field that ends in a question mark" `Quick
            (fails_with
               "1:13: `active?` is a field, and only the name of a function \
                can end in `?`"
               "main = user.active?");
          test_case "a field that ends in a question mark gets its name" `Quick
            (hints
               "a `?` says that a function returns a Bool; a field has a name \
                without one, such as `active`"
               "main = user.active?");
          test_case "two dots after a value" `Quick
            (misplaced_dots 13 "main = point..x");
          test_case "a field is not assigned" `Quick
            (fails_with "1:16: expected a declaration, but found `=`"
               "main = point.x = 1");
        ] );
      ( "update errors",
        [
          test_case "two dots in the call of a function" `Quick
            (fails_with "1:10: `..` stands in the parentheses of a constructor"
               "main = f(..point, x = 1.0)");
          test_case "two dots in the call of a function get a hint" `Quick
            (hints
               "`..` copies the fields of a value into a new one, after the \
                constructor of that value: `Point(..point, x = 1.0)`"
               "main = f(..point, x = 1.0)");
          test_case "no field after the value" `Quick
            (fails_with "1:14: this copies every field and changes none"
               "main = Point(..point)");
          test_case "no field after the value gets a hint" `Quick
            (hints
               "an update gives at least one field a new value, as in \
                `Point(..point, x = 1.0)`; without one, write the value itself"
               "main = Point(..point)");
          test_case "no field after the comma" `Quick
            (fails_with "1:14: this copies every field and changes none"
               "main = Point(..point, )");
          test_case "no comma after the value" `Quick
            (fails_with
               "1:22: expected `,` after the value that this `..` copies, but \
                found the name `x`"
               "main = Point(..point x = 1.0)");
          test_case "the value after the fields" `Quick
            (fails_with
               "1:23: the value that an update copies comes before the fields \
                it changes"
               "main = Point(x = 1.0, ..point)");
          test_case "the value after the fields gets a hint" `Quick
            (hints
               "write the `..` and the value it copies first, as in \
                `Point(..point, x = 1.0)`"
               "main = Point(x = 1.0, ..point)");
          test_case "two values to copy" `Quick
            (fails_with "1:23: an update copies the fields of one value"
               "main = Point(..point, ..other, x = 1.0)");
          test_case "two values to copy get a hint" `Quick
            (hints
               "to take fields from two values, read each one where it is \
                given, as in `x = other.x`"
               "main = Point(..point, ..other, x = 1.0)");
          test_case "nothing after the two dots" `Quick
            (fails_with "1:16: expected an expression, but found `)`"
               "main = Point(..)");
          test_case "three dots, as in JavaScript" `Quick
            (fails_with
               "1:14: the value that an update copies follows two dots, not \
                three"
               "main = Point(...point, x = 1.0)");
          test_case "three dots get a hint" `Quick
            (hints "write `Point(..value, …)`" "main = Point(...point, x = 1.0)");
          test_case "three dots after a constructor of another module" `Quick
            (hints "write `Shape.Point(..value, …)`"
               "main = Shape.Point(...point, x = 1.0)");
          test_case "three dots in the call of a function" `Quick
            (fails_with
               "1:10: `...` is not an operator in Midnite; write `first :: \
                rest` for a first element and the rest of a list, or `++` to \
                append two lists"
               "main = f(...point)");
          test_case "two dots in a list" `Quick
            (misplaced_dots 9 "main = [..xs]");
          test_case "an update in braces, as in Elm" `Quick
            (fails_with "1:8: a value is not written between braces"
               "main = { point | x = 1.0 }");
          test_case "an update in braces, as in Elm, gets a hint" `Quick
            (hints
               "a value is copied with some of its fields changed by its \
                constructor, with `..` in front of the value: `Point(..point, \
                x = 1.0)`"
               "main = { point | x = 1.0 }");
          test_case "an update in braces, as in OCaml" `Quick
            (hints
               "a value is copied with some of its fields changed by its \
                constructor, with `..` in front of the value: `Point(..point, \
                x = 1.0)`"
               "main = { point with x = 1.0 }");
          test_case "an update in braces, as in JavaScript" `Quick
            (hints
               "a value is copied with some of its fields changed by its \
                constructor, with `..` in front of the value: `Point(..point, \
                x = 1.0)`"
               "main = { ...point, x: 1.0 }");
        ] );
      ( "errors in a fallible binding",
        [
          test_case "a bare name" `Quick
            (fails_with
               "1:12: the pattern before `<-` has to name a success: `Some(…)` \
                or `Ok(…)`"
               "main = let x <- read() in Ok(x)");
          test_case "a bare wildcard does not discard an answer" `Quick
            (hints
               "in a `let` block, write `Some(_) <- …` for an `Option` or \
                `Ok(_) <- …` for a `Result`"
               "main = let Unit = Unit _ <- read() in Ok(Unit)");
          test_case "a failure is not a success" `Quick
            (fails_with
               "1:12: the pattern before `<-` has to name a success: `Some(…)` \
                or `Ok(…)`"
               "main = let Err(e) <- read() in Err(e)");
          test_case "a pattern for the whole value" `Quick
            (hints
               "write `Some(value) <- …` for an `Option` or `Ok(value) <- …` \
                for a `Result`; use `=` to bind the whole answer"
               "main = let Pair(a, b) <- pair in a");
          test_case "the arrow cannot be split" `Quick
            (fails_with
               "1:20: the `<` and `-` of a fallible binding belong together"
               "main = let Some(n) < - read() in Some(n)");
          test_case "a split arrow after a bare constructor" `Quick
            (hints "write `<-`, without a space"
               "main = let Unit = Unit Some(n) < - read() in Some(n)");
          test_case "a success without a name still needs the arrow" `Quick
            (hints
               "use `<-` to require success, as in `Ok(Unit) <- …` or `Some(_) \
                <- …`, or use a `match` to handle both cases"
               "main = let Ok(Unit) = write() in Ok(Unit)");
          test_case "an arrow pointing the other way" `Quick
            (hints "write `Some(n) <- …` to bind a success"
               "main = let Some(n) -> read() in Some(n)");
          test_case "not a top-level declaration" `Quick
            (fails_with "1:7: `<-` binds a success only inside a `let` block"
               "Ok(n) <- read()\nmain = n");
        ] );
      ( "errors in a pattern in a let",
        [
          test_case "an annotation" `Quick
            (fails_with
               "1:23: a binding that takes a value apart has no annotation"
               "main = let Pair(a, b) : Pair<Int, Int> = pair in a");
          test_case "an annotation gets a hint" `Quick
            (hints
               "the names get their types from the value that is taken apart; \
                leave the annotation out, or annotate that value where it is \
                declared"
               "main = let Pair(a, b) : Pair<Int, Int> = pair in a");
          test_case "no `=`" `Quick
            (fails_with
               "1:23: expected `=` after the pattern `Pair(a, b)`, but found \
                `in`"
               "main = let Pair(a, b) in a");
          test_case "no `=` gets a hint" `Quick
            (hints
               "a capitalised name at the start of a binding is a pattern that \
                takes a value apart, as in `Pair(a, b) = …`; a value or a \
                function has a lowercase name"
               "main = let Pair(a, b) in a");
          test_case "`==` in place of `=`" `Quick
            (fails_with
               "1:23: expected `=` after the pattern `Pair(a, b)`, but found \
                `==`"
               "main = let Pair(a, b) == pair in a");
          test_case "a capitalised name and no `=`" `Quick
            (fails_with
               "1:18: expected `=` after the pattern `Total`, but found `in`"
               "main = let Total in 1");
          test_case "a capitalised name and no `=` gets a hint" `Quick
            (hints
               "a capitalised name at the start of a binding is a pattern that \
                takes a value apart, as in `Pair(first, second) = …`; a value \
                or a function has a lowercase name"
               "main = let Total in 1");
          test_case "a capitalised name for a value" `Quick
            (fails_with
               "1:12: a capitalised name is a constructor, so the binding of \
                `Total` gives no name to anything"
               "main = let Total = 1 in Total");
          test_case "a capitalised name for a value gets a hint" `Quick
            (hints
               "the name of a value starts with a lowercase letter: write \
                `total = …`"
               "main = let Total = 1 in Total");
          test_case "a capitalised name after a constructor" `Quick
            (fails_with
               "1:21: a capitalised name is a constructor, so the binding of \
                `Total` gives no name to anything"
               "main = let x = None Total = 1 in x");
          test_case "a pattern that names nothing" `Quick
            (fails_with "1:12: this binding gives no name to anything"
               "main = let Pair(_, _) = pair in 1");
          test_case "a pattern that names nothing gets a hint" `Quick
            (hints
               "a pattern in a binding is there to name the parts of a value; \
                name the part that is needed, or leave the binding out"
               "main = let Pair(_, _) = pair in 1");
          test_case "Unit inside a pattern does not give a name" `Quick
            (fails_with "1:12: this binding gives no name to anything"
               "main = let Pair(Unit, _) = pair in 1");
          test_case "a pattern of another module that names nothing" `Quick
            (fails_with "1:12: this binding gives no name to anything"
               "main = let Shape.Unit = unit in 1");
          test_case "parentheses in place of a pair" `Quick
            (fails_with "1:12: expected a binding or `in`, but found `(`"
               "main = let (a, b) = pair in a");
          test_case "parentheses in place of a pair get a hint" `Quick
            (hints
               "a binding starts with a name, or with a constructor that takes \
                a value apart; two values together are a pair, taken apart \
                with `Pair(first, second) = …`"
               "main = let (a, b) = pair in a");
          test_case "parentheses after another binding are a call" `Quick
            (fails_with "4:12: expected a binding or `in`, but found `=`"
               "main =\n  let\n    c = d\n    (a, b) = pair\n  in a");
          test_case "parentheses after another binding get a hint" `Quick
            (hints
               "a binding starts with a name, or with a constructor that takes \
                a value apart, as in `Pair(first, second) = …`; parentheses at \
                the start of a line continue the line before"
               "main =\n  let\n    c = d\n    (a, b) = pair\n  in a");
          test_case "a list on the left" `Quick
            (fails_with "1:12: expected a binding or `in`, but found `[`"
               "main = let [a, b] = list in a");
          test_case "a list on the left gets a hint" `Quick
            (hints
               "a binding takes a value apart only with a pattern that matches \
                every value, and a list can always be longer or shorter; use a \
                `match`"
               "main = let [a, b] = list in a");
          test_case "arguments beside a constructor stop at the pattern" `Quick
            (hints "write `Some(1)`" "main = let x = Some 1 Pair(a, b) = p in a");
          test_case "at the top level" `Quick
            (fails_with "1:1: expected a declaration, but found the name `Pair`"
               "Pair(low, high) = bounds(numbers)\nmain = low");
          test_case "at the top level gets a hint" `Quick
            (hints
               "a pattern takes a value apart only in a `let` block, and a \
                definition at the top level gives one name: write `name = …` \
                here, and `let Pair(low, high) = name in …` where the parts \
                are used"
               "Pair(low, high) = bounds(numbers)\nmain = low");
          test_case "at the top level, with its module" `Quick
            (hints
               "a pattern takes a value apart only in a `let` block, and a \
                definition at the top level gives one name: write `name = …` \
                here, and `let Shape.Point(x, y) = name in …` where the parts \
                are used"
               "Shape.Point(x, y) = origin\nmain = x");
          test_case "a type without its keyword is still pointed to type" `Quick
            (hints
               "a type is declared with `type`, as in `type Option = …`; the \
                names of values and functions start with a lowercase letter"
               "Option<a> = Some(a) | None");
          test_case
            "a type without its keyword, with its parameter in parentheses"
            `Quick
            (hints
               "a type is declared with `type`, as in `type Option = …`; the \
                names of values and functions start with a lowercase letter"
               "Option(a) = Some(a) | None");
          test_case
            "a capitalised value at the top level is still pointed to type"
            `Quick
            (hints
               "a type is declared with `type`, as in `type Main = …`; the \
                names of values and functions start with a lowercase letter"
               "Main = 1");
          test_case "a broken pattern at the top level is still pointed to type"
            `Quick
            (hints
               "a type is declared with `type`, as in `type Pair = …`; the \
                names of values and functions start with a lowercase letter"
               "Pair(low, = bounds(numbers)");
        ] );
      ( "type errors",
        [
          test_case "arguments beside a type" `Quick
            (fails_with "1:12: the arguments of a type go in angle brackets"
               "x : Option Int = None");
          test_case "arguments beside a type get the angle brackets" `Quick
            (hints "write `Option<Int>`" "x : Option Int = None");
          test_case "a type variable beside a type" `Quick
            (hints "write `Tree<a>`" "fun size(tree : Tree a) = 1");
          test_case "several arguments beside a type" `Quick
            (hints "write `Either<Int, b>`" "fun f(e : Either Int b) = 1");
          test_case "a type applied to nothing" `Quick
            (fails_with "1:5: `Option<>` has nothing between its angle brackets"
               "x : Option<> = None");
          test_case "a type applied to nothing, with a space" `Quick
            (fails_with "1:5: `Option<>` has nothing between its angle brackets"
               "x : Option< > = None");
          test_case "a type applied to nothing is told what goes there" `Quick
            (hints
               "the types that `Option` is applied to go between the angle \
                brackets, as in `Option<Int>`"
               "x : Option<> = None");
          test_case "unclosed type arguments" `Quick
            (fails_with
               "1:16: expected `,` or `>` in this list of type arguments, but \
                found `=`"
               "x : Option<Int = None");
          test_case "type arguments closed by a parenthesis" `Quick
            (fails_with
               "1:20: expected `,` or `>` in this list of type arguments, but \
                found `)`"
               "fun f(xs : List<Int) = 1");
          test_case "an applied type before an arrow" `Quick
            (fails_with
               "1:11: the parameters of a function type go in parentheses"
               "fun f(g : Option<a> -> a) = g");
          test_case "an applied type before an arrow gets the parentheses"
            `Quick
            (hints "write `(Option<a>) -> …`" "fun f(g : Option<a> -> a) = g");
          test_case "a type variable with a quote, as in OCaml" `Quick
            (fails_with
               "1:11: `'a` is not a type variable in Midnite; write `a`, \
                without the quote"
               "fun f(x : 'a) : 'a = x");
          test_case "a type parameter with a quote" `Quick
            (fails_with
               "1:13: `'a` is not a type variable in Midnite; write `a`, \
                without the quote"
               "type Option<'a> = Some('a) | None");
          test_case "the type of a list in brackets, as in Haskell" `Quick
            (fails_with "1:12: expected a type such as `Int`, but found `[`"
               "fun f(xs : [Int]) = 1");
          test_case "the type of a list in brackets is told its name" `Quick
            (hints "the type of a list is written `List<Int>`"
               "fun f(xs : [Int]) = 1");
          test_case "a type variable in brackets" `Quick
            (hints "the type of a list is written `List<a>`"
               "fun f(xs : [a]) = 1");
          test_case "brackets around a longer type" `Quick
            (hints
               "the type of a list is written with its name, as in `List<Int>`"
               "fun f(xs : [(Int) -> Int]) = 1");
          test_case "arguments in parentheses, as in Gleam" `Quick
            (fails_with "1:16: the arguments of a type go in angle brackets"
               "fun f(xs : List(Int)) = 1");
          test_case "arguments in parentheses get the angle brackets" `Quick
            (hints "write `List<Int>`" "fun f(xs : List(Int)) = 1");
          test_case "nested parentheses" `Quick
            (hints "write `Map<String, List<a>>`"
               "fun f(xs : Map(String, List(a))) = 1");
          test_case "parentheses around a function type" `Quick
            (hints "write `List<(Int) -> Option<Int>>`"
               "fun f(xs : List((Int) -> Option(Int))) = 1");
          test_case "parentheses around a type of another module" `Quick
            (hints "write `List<Shape.Shape>`"
               "fun f(xs : List(Shape.Shape)) = 1");
          test_case "parentheses around angle brackets" `Quick
            (hints "write `List<Option<Int>>`"
               "fun f(xs : List(Option<Int>)) = 1");
          test_case "parentheses inside angle brackets" `Quick
            (fails_with "1:23: the arguments of a type go in angle brackets"
               "fun f(xs : List<Option(Int)>) = 1");
          test_case "parentheses inside angle brackets get their own hint"
            `Quick
            (hints "write `Option<Int>`" "fun f(xs : List<Option(Int)>) = 1");
          test_case "empty parentheses" `Quick
            (fails_with "1:11: the arguments of a type go in angle brackets"
               "x : Option() = None");
          test_case "empty parentheses get a hint without the types" `Quick
            (hints "write `Option<…>`" "x : Option() = None");
          test_case "unclosed parentheses" `Quick
            (fails_with "1:11: the arguments of a type go in angle brackets"
               "x : Option(Int = None");
          test_case "unclosed parentheses get a hint without the types" `Quick
            (hints "write `Option<…>`" "x : Option(Int = None");
          test_case "parentheses around something that is no type" `Quick
            (hints "write `Option<…>`" "x : Option(1) = None");
        ] );
      ( "type declaration errors",
        [
          test_case "no name" `Quick
            (fails_with "1:6: expected a type name after `type`, but found `=`"
               "type = A");
          test_case "a lowercase name" `Quick
            (fails_with "1:6: type names start with an uppercase letter"
               "type shape = Circle");
          test_case "an alias" `Quick
            (fails_with "1:6: there are no type aliases"
               "type alias Meters = Float");
          test_case "an alias is pointed to a constructor" `Quick
            (hints
               "to give a type a name of its own, wrap it in a constructor, as \
                in `type Meters = Meters(Float)`"
               "type alias Meters = Float");
          test_case "a parameter beside the name" `Quick
            (fails_with "1:13: the parameters of a type go in angle brackets"
               "type Option a = Some(a) | None");
          test_case "a parameter beside the name gets the angle brackets" `Quick
            (hints "write `type Option<a> = …`" "type Option a = Some(a) | None");
          test_case "several parameters beside the name" `Quick
            (hints "write `type Either<a, b> = …`"
               "type Either a b = Left(a) | Right(b)");
          test_case "a parameter in parentheses, as in Gleam" `Quick
            (fails_with "1:12: the parameters of a type go in angle brackets"
               "type Option(a) = Some(a) | None");
          test_case "parameters in parentheses get the angle brackets" `Quick
            (hints "write `type Either<a, b> = …`"
               "type Either(a, b) = Left(a) | Right(b)");
          test_case "parameters in parentheses on the next line" `Quick
            (hints "write `type Either<a, b> = …`"
               "type Either\n  (a, b) = Left(a) | Right(b)");
          test_case "a name on the next line is not a parameter" `Quick
            (fails_with
               "2:1: expected `=` before the constructors of `Shape`, but \
                found the name `main`"
               "type Shape\nmain = 1");
          test_case "empty parameters" `Quick
            (fails_with "1:12: `Option` has nothing between its angle brackets"
               "type Option<> = None");
          test_case "empty parameters, with a space" `Quick
            (fails_with "1:12: `Option` has nothing between its angle brackets"
               "type Option< > = None");
          test_case "empty parameters can be dropped" `Quick
            (hints
               "a type without parameters is written without angle brackets: \
                `type Option = …`"
               "type Option<> = None");
          test_case "empty parentheses" `Quick
            (fails_with "1:12: `Option` has nothing between its parentheses"
               "type Option() = None");
          test_case "empty parentheses can be dropped" `Quick
            (hints
               "a type without parameters is written without parentheses: \
                `type Option = …`"
               "type Option() = None");
          test_case "a capitalised parameter" `Quick
            (fails_with
               "1:13: expected a type parameter, but found the name `A`"
               "type Option<A> = None");
          test_case "a parameter that starts with an underscore" `Quick
            (fails_with
               "1:13: expected a type parameter, but found the name `_a`"
               "type Option<_a> = None");
          test_case "a parameter that is not a variable gets a hint" `Quick
            (hints
               "the parameters of a type are type variables, which start with \
                a lowercase letter, as in `type Option<a> = …`"
               "type Option<Int> = None");
          test_case "unclosed parameters" `Quick
            (fails_with
               "1:15: expected `,` or `>` in this list of type parameters, but \
                found `=`"
               "type Option<a = Some(a)");
          test_case "the data of a constructor in angle brackets" `Quick
            (fails_with
               "1:18: angle brackets apply a type, and what stands here is a \
                constructor"
               "type Names = List<String>");
          test_case "the data of a constructor in angle brackets gets a hint"
            `Quick
            (hints
               "if `List` is a constructor, its data goes in parentheses: \
                `List(String)`; if `List<String>` is meant as a type, there \
                are no type aliases, and a constructor gives it a name of its \
                own: `Names(List<String>)`"
               "type Names = List<String>");
          test_case "the data of a later constructor in angle brackets" `Quick
            (hints
               "if `Rectangle` is a constructor, its data goes in parentheses: \
                `Rectangle(Float, Float)`; if `Rectangle<Float, Float>` is \
                meant as a type, there are no type aliases, and a constructor \
                gives it a name of its own: `Shape(Rectangle<Float, Float>)`"
               "type Shape = Circle(Float) | Rectangle<Float, Float>");
          test_case "empty angle brackets after a constructor" `Quick
            (hints
               "if `Circle` is a constructor, its data goes in parentheses: \
                `Circle(…)`; if `Circle<…>` is meant as a type, there are no \
                type aliases, and a constructor gives it a name of its own: \
                `Shape(Circle<…>)`"
               "type Shape = Circle<>");
          test_case "no `=`" `Quick
            (fails_with
               "1:12: expected `=` before the constructors of `Shape`, but \
                found the name `Circle`"
               "type Shape Circle");
          test_case "a bar before the only constructor" `Quick
            (fails_with
               "1:14: the constructor of a type with one has no `|` in front \
                of it"
               "type Point = | Point(x : Float, y : Float)");
          test_case "a bar before the only constructor, on its own line" `Quick
            (fails_with
               "2:3: the constructor of a type with one has no `|` in front of \
                it"
               "type Unit =\n  | Unit\nmain = Unit");
          test_case "a bar before the only constructor is told to go" `Quick
            (hints
               "write `type Point = Point(…)`; a `|` in front of the first \
                constructor is for a type with more than one"
               "type Point = | Point(x : Float, y : Float)");
          test_case "a bar before the only constructor, which has no data"
            `Quick
            (hints
               "write `type Unit = Unit`; a `|` in front of the first \
                constructor is for a type with more than one"
               "type Unit = | Unit");
          test_case "two bars before the first constructor" `Quick
            (fails_with "1:16: expected a constructor, but found `|`"
               "type Shape = | | Circle | Square");
          test_case "no constructor after the first bar" `Quick
            (fails_with "2:1: expected a constructor, but found the name `main`"
               "type Shape = |\nmain = 1");
          test_case "commas between constructors, after a bar" `Quick
            (fails_with
               "1:22: the constructors of a type are separated by `|`, not `,`"
               "type Shape = | Circle, Square");
          test_case "a lowercase constructor after the first bar" `Quick
            (fails_with "1:16: constructor names start with an uppercase letter"
               "type Shape = | circle | Square");
          test_case "commas between constructors" `Quick
            (fails_with
               "1:20: the constructors of a type are separated by `|`, not `,`"
               "type Shape = Circle, Square");
          test_case "commas between constructors get the bar" `Quick
            (hints "write `type Shape = First | Second`"
               "type Shape = Circle, Square");
          test_case "a lowercase constructor" `Quick
            (fails_with "1:14: constructor names start with an uppercase letter"
               "type Shape = circle | Square");
          test_case "a lowercase constructor after a bar" `Quick
            (fails_with "1:23: constructor names start with an uppercase letter"
               "type Shape = Circle | square");
          test_case "no constructors" `Quick
            (fails_with
               "1:13: expected a constructor, but found the end of the file"
               "type Shape =");
          test_case "no constructors before the next declaration" `Quick
            (fails_with "2:1: expected a constructor, but found the name `main`"
               "type Shape =\nmain = 1");
          test_case "no constructor after a bar" `Quick
            (fails_with "2:1: expected a constructor, but found `fun`"
               "type Shape = Circle |\nfun f() = 1");
          test_case "no constructors before a foreign function" `Quick
            (fails_with
               "2:1: expected a constructor, but found the name `foreign`"
               "type Shape =\nforeign fun now() : Int");
          test_case "no constructor after a bar, before a foreign function"
            `Quick
            (fails_with
               "2:1: expected a constructor, but found the name `foreign`"
               "type Shape = Circle |\nforeign fun now() : Int");
          test_case "no constructors gets an example" `Quick
            (hints
               "a type lists its constructors, as in `type Shape = \
                Circle(Float) | Square(Float)`"
               "type Shape =");
          test_case "a function type without parentheses in the data" `Quick
            (fails_with
               "1:24: the parameters of a function type go in parentheses"
               "type Handler = Handler(Int -> Int)");
          test_case "empty parentheses after a constructor" `Quick
            (fails_with
               "1:20: a constructor without data is written without parentheses"
               "type Shape = Circle()");
          test_case "empty parentheses after a constructor can be dropped"
            `Quick
            (hints "write `Circle`" "type Shape = Circle()");
          test_case "a name for the first of the data only" `Quick
            (fails_with
               "1:39: `Rectangle` names some of its data and not the rest"
               "type Shape = Rectangle(width : Float, Float)");
          test_case "a name for the second of the data only" `Quick
            (fails_with
               "1:31: `Rectangle` names some of its data and not the rest"
               "type Shape = Rectangle(Float, height : Float)");
          test_case "data that is partly named is told the rule" `Quick
            (hints "a constructor names all of its data or none of it"
               "type Shape = Rectangle(width : Float, Float)");
          test_case "a field with `=` in front of its type" `Quick
            (fails_with "1:28: the type of a field follows a `:`, not a `=`"
               "type Shape = Circle(radius = Float)");
          test_case "a field with `=` is told what each sign gives" `Quick
            (hints
               "write `radius : …`; a `:` gives a type and a `=` gives a value"
               "type Shape = Circle(radius = Float)");
          test_case "a capitalised field" `Quick
            (fails_with
               "1:21: the name of a field starts with a lowercase letter"
               "type Shape = Circle(Radius : Float)");
          test_case "a capitalised field gets its name" `Quick
            (hints "write `radius : …`" "type Shape = Circle(Radius : Float)");
          test_case "a field named `_`" `Quick
            (fails_with "1:21: `_` cannot name the data of a constructor"
               "type Shape = Circle(_ : Float)");
          test_case "a field named `_` is told what `_` is for" `Quick
            (hints
               "`_` marks a parameter or a part of a pattern that is not used; \
                give the data a name, or write its type alone"
               "type Shape = Circle(_ : Float)");
          test_case "a field that ends in a question mark" `Quick
            (fails_with
               "1:18: `active?` is a field, and only the name of a function \
                can end in `?`"
               "type User = User(active? : Bool)");
          test_case "a field that ends in a question mark gets its name" `Quick
            (hints
               "a `?` says that a function returns a Bool; name the field \
                `active`"
               "type User = User(active? : Bool)");
          test_case "a field without a type" `Quick
            (fails_with "1:29: expected a type such as `Int`, but found `)`"
               "type Shape = Circle(radius :)");
          test_case "a record in braces" `Quick
            (fails_with "1:14: a type is not declared between braces"
               "type Point = { x : Float, y : Float }");
          test_case "a record in braces is told how to declare one" `Quick
            (hints
               "a record is a type with one constructor whose data has names: \
                write `type Point = Point(…)`, with each field as `name : \
                Type`"
               "type Point = { x : Float, y : Float }");
          test_case "`record` in place of `type`" `Quick
            (fails_with
               "1:1: `record` is not a keyword in Midnite; a type is declared \
                with `type`"
               "record Point(x : Float, y : Float)");
          test_case "`struct` in place of `type`" `Quick
            (fails_with
               "1:1: `struct` is not a keyword in Midnite; a type is declared \
                with `type`"
               "struct Point { x : Float }");
          test_case "`record` is told how to declare one" `Quick
            (hints
               "a record is a type with one constructor whose data has names: \
                write `type Point = Point(…)`, with each field as `name : \
                Type`"
               "record Point(x : Float, y : Float)");
          test_case "a value named `record` is a value" `Quick
            (program_parses_as "(record = 1)" "record = 1");
          test_case "data beside a constructor" `Quick
            (fails_with "1:21: the data of a constructor goes in parentheses"
               "type Shape = Circle Float");
          test_case "data beside a constructor gets the parentheses" `Quick
            (hints "write `Circle(Float)`" "type Shape = Circle Float");
          test_case "several types beside a constructor" `Quick
            (hints "write `Rectangle(Float, Float)`"
               "type Shape = Rectangle Float Float | Square");
          test_case "a type variable beside a constructor" `Quick
            (hints "write `Some(a)`" "type Option<a> = Some a | None");
          test_case "data beside a constructor stops at the next declaration"
            `Quick
            (hints "write `Circle(Float)`" "type Shape = Circle Float\nmain = 1");
          test_case "data beside a constructor stops at a foreign function"
            `Quick
            (hints "write `Circle(Float)`"
               "type Shape = Circle Float\nforeign fun now() : Int");
          test_case "data named `foreign` beside a constructor" `Quick
            (fails_with "1:21: the data of a constructor goes in parentheses"
               "type Shape = Circle foreign\nmain = 1");
          test_case
            "data named `foreign` beside a constructor gets the parentheses"
            `Quick
            (hints "write `Circle(foreign)`"
               "type Shape = Circle foreign\nmain = 1");
          test_case "data after `of`" `Quick
            (fails_with "1:19: the data of a constructor goes in parentheses"
               "type Shape = Rect of float * float");
          test_case "data after `of` gets the parentheses" `Quick
            (hints "write `Rect(Float, Float)`"
               "type Shape = Rect of float * float");
          test_case "unclosed data" `Quick
            (fails_with
               "1:26: expected `,` or `)` in the data of `Circle`, but found \
                the end of the file"
               "type Shape = Circle(Float");
          test_case "a type inside a let" `Quick
            (fails_with
               "1:12: a type is declared at the top level of a file, not \
                inside a `let` block"
               "main = let type A = B in 1");
          test_case "a type inside a let is told to move" `Quick
            (hints
               "move it out of the `let` block; a type can be used anywhere in \
                the file"
               "main = let type A = B in 1");
          test_case "data" `Quick
            (fails_with
               "1:1: `data` is not a keyword in Midnite; a type is declared \
                with `type`"
               "data Shape = Circle | Square");
          test_case "enum" `Quick
            (fails_with
               "1:1: `enum` is not a keyword in Midnite; a type is declared \
                with `type`"
               "enum Shape { Circle, Square }");
          test_case "data is pointed to type" `Quick
            (hints "write `type Shape = …`" "data Shape = Circle | Square");
          test_case "mixed definitions retain source order and identity" `Quick
            source_order;
          test_case "a file is a list of declarations" `Quick
            (hints
               "a file is a list of declarations: `type Name = …`, `fun \
                name(…) : Type = …` or `name = …`"
               "1 + 2");
        ] );
      ( "handle errors",
        [
          test_case "handle is reserved" `Quick
            (fails_with
               "1:5: expected a function name after `fun`, but found `handle`"
               "fun handle(x) = x");
          test_case "no with" `Quick
            (fails_with
               "1:17: expected `with` after the expression to handle, but \
                found `|`"
               "main = handle x | f() -> 1 end");
          test_case "no branches" `Quick
            (fails_with "1:22: this `handle` has no branches"
               "main = handle x with end");
          test_case "no first bar" `Quick
            (fails_with
               "1:22: expected `|` in front of the first branch, but found the \
                name `x`"
               "main = handle x with x() -> 1 end");
          test_case "an underscore is not a state name" `Quick
            (fails_with "1:22: `_` cannot name the state of a handler"
               "main = handle x with _ = 0 | f() -> 1 end");
          test_case "a state name is lowercase" `Quick
            (fails_with
               "1:22: the name of the state starts with a lowercase letter"
               "main = handle x with N = 0 | f() -> 1 end");
          test_case "a state name is not a predicate" `Quick
            (fails_with
               "1:22: `n?` is a state name, and only the name of a function \
                can end in `?`"
               "main = handle x with n? = 0 | f() -> 1 end");
          test_case "a state binding needs an equals sign" `Quick
            (fails_with
               "1:24: expected `=` after the name of the state, but found `|`"
               "main = handle x with n | f() -> 1 end");
          test_case "a state binding needs an initializer" `Quick
            (fails_with "1:26: expected the initial state after `=`"
               "main = handle x with n = | f() -> 1 end");
          test_case "only one state binding" `Quick
            (fails_with "1:28: a handler has only one state binding"
               "main = handle x with n = 1 m = 2 | f() -> 1 end");
          test_case "state without a branch" `Quick
            (fails_with "1:28: this `handle` has no branches"
               "main = handle x with n = 0 end");
          test_case "no end" `Quick
            (hints
               ~related:("test.nite:2:3", "this `handle` is still open")
               "close the `handle` with `end`"
               "main =\n  handle x with | f() -> 1");
          test_case "no parentheses" `Quick
            (fails_with
               "1:26: expected `(` after the name of the operation, but found \
                `->`"
               "main = handle x with | f -> 1 end");
          test_case "no arrow" `Quick
            (fails_with
               "1:28: expected `->` after the parameters of this operation, \
                but found `=`"
               "main = handle x with | f() = 1 end");
          test_case "no catch-all" `Quick
            (fails_with "1:24: a `handle` has no catch-all branch"
               "main = handle x with | _ -> 1 end");
          test_case "a group is not an operation" `Quick
            (fails_with
               "1:26: the name of an operation starts with a lowercase letter"
               "main = handle x with | C.Time() -> 1 end");
          test_case "no tilde on a binding" `Quick
            (fails_with "1:29: a parameter of a handler branch has no `~`"
               "main = handle x with | f(a, ~b) -> 1 end");
          test_case "no annotation on a binding" `Quick
            (fails_with
               "1:28: a parameter of a handler branch takes no annotation"
               "main = handle x with | f(a : Int) -> 1 end");
          test_case "no pattern on an argument" `Quick
            (fails_with
               "1:26: expected a parameter name or `_`, but found the name \
                `Some`"
               "main = handle x with | f(Some(a)) -> 1 end");
          test_case "a parameter is not a predicate" `Quick
            (fails_with
               "1:26: `a?` is a parameter, and only the name of a function can \
                end in `?`"
               "main = handle x with | f(a?) -> 1 end");
        ] );
      ( "match errors",
        [
          test_case "no with" `Quick
            (fails_with
               "1:16: expected `with` after the value to match, but found `|`"
               "main = match x | A -> 1 end");
          test_case "no with gets the shape of a match" `Quick
            (hints "a match looks like `match x with | pattern -> … end`"
               "main = match x | A -> 1 end");
          test_case "braces" `Quick
            (fails_with
               "1:16: expected `with` after the value to match, but found `{`"
               "main = match x { A -> 1 }");
          test_case "braces are told to go" `Quick
            (hints
               "a match looks like `match x with | pattern -> … end`, without \
                braces"
               "main = match x { A -> 1 }");
          test_case "no subject" `Quick
            (fails_with "1:14: expected an expression, but found `with`"
               "main = match with | A -> 1 end");
          test_case "no branches" `Quick
            (fails_with "1:21: this `match` has no branches"
               "main = match x with end");
          test_case "no bar before the first branch" `Quick
            (fails_with
               "1:21: expected `|` in front of the first branch, but found the \
                name `A`"
               "main = match x with A -> 1 | B -> 2 end");
          test_case "no bar before the first branch gets a hint" `Quick
            (hints "every branch starts with `|`, the first one too"
               "main = match x with A -> 1 | B -> 2 end");
          test_case "no end" `Quick
            (fails_with
               "1:29: expected `|` or `end`, but found the end of the file"
               "main = match x with | A -> 1");
          test_case "no end before the next declaration" `Quick
            (fails_with "4:1: expected `|` or `end`, but found the name `other`"
               "main =\n  match x with\n  | A -> 1\nother = 2");
          test_case "no end is told which match is open" `Quick
            (hints
               ~related:("test.nite:2:3", "this `match` is still open")
               "close the `match` with `end`"
               "main =\n  match x with\n  | A -> 1\nother = 2");
          test_case "no end before a parenthesis" `Quick
            (fails_with "1:31: expected `|` or `end`, but found `)`"
               "main = f(match x with | A -> 1)");
          test_case "the inner match takes the end" `Quick
            (hints
               ~related:("test.nite:1:8", "this `match` is still open")
               "close the `match` with `end`"
               "main = match a with\n  | A -> match b with\n    | B -> 1\n  end");
          test_case "an end too many" `Quick
            (fails_with "1:34: expected a declaration, but found `end`"
               "main = match x with | A -> 1 end end");
          test_case "no body" `Quick
            (fails_with "1:28: expected an expression, but found `end`"
               "main = match x with | A -> end");
          test_case "no arrow" `Quick
            (fails_with "1:25: expected `->` after this pattern, but found `=`"
               "main = match x with | A = 1 end");
          test_case "a fat arrow" `Quick
            (fails_with
               "1:25: `=>` is not an arrow in Midnite; write `->` instead"
               "main = match x with | A => 1 end");
          test_case "a guard" `Quick
            (fails_with "1:25: expected `->` after this pattern, but found `if`"
               "main = match x with | n if n > 0 -> 1 end");
          test_case "a guard after a constructor" `Quick
            (fails_with
               "1:25: expected `->` after this pattern, but found the name \
                `when`"
               "main = match x with | A when c -> 1 end");
          test_case "a guard is told to test in the branch" `Quick
            (hints
               "a branch has no condition of its own; test inside it, as in `| \
                n -> if n > 0 then … else …`"
               "main = match x with | n when n > 0 -> 1 end");
          test_case "two patterns in a branch" `Quick
            (fails_with "1:25: expected `->` after this pattern, but found `|`"
               "main = match x with | A | B -> 1 end");
          test_case "two patterns in a branch get a hint" `Quick
            (hints "a branch has one pattern; write a branch for each"
               "main = match x with | A | B -> 1 end");
          test_case "case of" `Quick
            (fails_with
               "1:8: `case` is not a keyword in Midnite; a match is written \
                `match … with | pattern -> … end`"
               "main = case x of A -> 1");
          test_case "case of with a call" `Quick
            (fails_with
               "2:3: `case` is not a keyword in Midnite; a match is written \
                `match … with | pattern -> … end`"
               "main =\n  case f(x, y) of\n    A -> 1");
          test_case "switch" `Quick
            (fails_with
               "1:8: `switch` is not a keyword in Midnite; a match is written \
                `match … with | pattern -> … end`"
               "main = switch (x) { A -> 1 }");
        ] );
      ( "pattern errors",
        [
          test_case "a field with `:` in front of its pattern" `Quick
            (fails_with "1:36: a field is matched with `=`, not `:`"
               "main = match x with | Circle(radius: r) -> r end");
          test_case
            "a field with `:` in a pattern is told both things it could be"
            `Quick
            (hints
               "write `radius = …`; the pattern for a first element and the \
                rest of a list takes two colons: `first :: rest`"
               "main = match x with | Circle(radius: r) -> r end");
          test_case "a field without a pattern" `Quick
            (fails_with "1:38: expected a pattern, but found `)`"
               "main = match x with | Circle(radius =) -> 1 end");
          test_case "a Dec" `Quick
            (fails_with "1:23: a Dec cannot be a pattern"
               "main = match x with | 1.5 -> 1 end");
          test_case "a negative Float" `Quick
            (fails_with "1:23: a Float cannot be a pattern"
               "main = match x with | -1.5f64 -> 1 end");
          test_case "a Float with an exponent" `Quick
            (fails_with "1:23: a Float cannot be a pattern"
               "main = match x with | 1.5e3f64 -> 1 end");
          test_case "a Float inside a constructor" `Quick
            (fails_with "1:30: a Float cannot be a pattern"
               "main = match x with | Circle(1.0f64) -> 1 end");
          test_case "a Float is told to compare in the branch" `Quick
            (hints
               "two Floats that should be equal often are not quite; match a \
                name and compare it in the branch, as in `| x -> if x == \
                1.5f64 then … else …`"
               "main = match x with | 1.5f64 -> 1 end");
          test_case "a minus sign before a name" `Quick
            (fails_with
               "1:24: expected a number after `-` in this pattern, but found \
                the name `x`"
               "main = match x with | -x -> 1 end");
          test_case "empty parentheses" `Quick
            (fails_with
               "1:23: a constructor without data is written without parentheses"
               "main = match x with | None() -> 1 end");
          test_case "empty parentheses can be dropped" `Quick
            (hints "write `None`" "main = match x with | None() -> 1 end");
          test_case "an argument beside a constructor" `Quick
            (fails_with "1:28: the arguments of a constructor go in parentheses"
               "main = match x with | Some y -> 1 end");
          test_case "an argument beside a constructor gets the parentheses"
            `Quick
            (hints "write `Some(y)`" "main = match x with | Some y -> 1 end");
          test_case "several arguments beside a constructor" `Quick
            (hints "write `Pair(a, 1)`"
               "main = match x with | Pair a 1 -> 1 end");
          test_case "a comma in parentheses" `Quick
            (fails_with "1:25: expected `)` to close this `(`, but found `,`"
               "main = match x with | (a, b) -> 1 end");
          test_case "parentheses only group" `Quick
            (hints
               "parentheses in a pattern only group, as in `(first :: rest) :: \
                others`; two values together are a pair, which is matched with \
                `Pair(first, second)`"
               "main = match x with | (a, b) -> 1 end");
          test_case "parentheses that are not closed" `Quick
            (fails_with "1:31: expected `)` to close this `(`, but found `->`"
               "main = match x with | (a :: b -> 1 end");
          test_case "parentheses that are not closed get no hint" `Quick
            (has_no_hint "main = match x with | (a :: b -> 1 end");
          test_case "empty parentheses on their own" `Quick
            (fails_with "1:24: expected a pattern, but found `)`"
               "main = match x with | () -> 1 end");
          test_case "else" `Quick
            (fails_with "1:32: expected a pattern, but found `else`"
               "main = match x with | A -> 1 | else -> 2 end");
          test_case "else is pointed to the underscore" `Quick
            (hints "the branch that matches everything else is `| _ -> …`"
               "main = match x with | A -> 1 | else -> 2 end");
          test_case "no pattern" `Quick
            (fails_with "1:23: expected a pattern, but found `->`"
               "main = match x with | -> 1 end");
          test_case "unclosed arguments" `Quick
            (fails_with
               "1:30: expected `,` or `)` in this pattern, but found `->`"
               "main = match x with | Some(y -> 1 end");
        ] );
      ( "list pattern errors",
        [
          test_case "a list that is not closed" `Quick
            (fails_with
               "1:29: expected `,` or `]` in this pattern, but found `->`"
               "main = match x with | [a, b -> 1 end");
          test_case "a comma after the last element" `Quick
            (fails_with "1:29: expected a pattern after `,`, but found `]`"
               "main = match x with | [a, b,] -> 1 end");
          test_case "a comma after the last element can be dropped" `Quick
            (hints "a list has no comma after its last element"
               "main = match x with | [a, b,] -> 1 end");
          test_case "semicolons between the elements" `Quick
            (fails_with
               "1:25: the elements of a list are separated by `,`, not `;`"
               "main = match x with | [a; b] -> 1 end");
          test_case "semicolons between the elements become commas" `Quick
            (hints "write a comma, as in `[first, second]`"
               "main = match x with | [a; b] -> 1 end");
          test_case "elements side by side" `Quick
            (fails_with
               "1:26: expected `,` or `]` in this pattern, but found the name \
                `b`"
               "main = match x with | [a b] -> 1 end");
          test_case "a bar for the rest, as in Elixir" `Quick
            (fails_with
               "1:30: expected `,` or `]` in this pattern, but found `|`"
               "main = match x with | [first | rest] -> 1 end");
          test_case "a bar for the rest is told the pattern" `Quick
            (hints
               "the pattern for a first element and the rest of a list is \
                `first :: rest`; brackets hold a fixed number of elements"
               "main = match x with | [first | rest] -> 1 end");
          test_case "three dots for the rest, as in JavaScript" `Quick
            (fails_with "1:31: expected a pattern, but found `...`"
               "main = match x with | [first, ...rest] -> 1 end");
          test_case "three dots for the rest are told the pattern" `Quick
            (hints
               "the pattern for a first element and the rest of a list is \
                `first :: rest`; brackets hold a fixed number of elements"
               "main = match x with | [first, ...rest] -> 1 end");
          test_case "two dots for the rest, as in Rust" `Quick
            (fails_with "1:31: expected a pattern, but found `..`"
               "main = match x with | [first, ..] -> 1 end");
          test_case "two dots for the rest are told the pattern" `Quick
            (hints
               "the pattern for a first element and the rest of a list is \
                `first :: rest`; brackets hold a fixed number of elements"
               "main = match x with | [first, ..] -> 1 end");
          test_case "a star for the rest, as in Python" `Quick
            (fails_with "1:31: expected a pattern, but found `*`"
               "main = match x with | [first, *rest] -> 1 end");
          test_case "a star for the rest is told the pattern" `Quick
            (hints
               "the pattern for a first element and the rest of a list is \
                `first :: rest`; brackets hold a fixed number of elements"
               "main = match x with | [first, *rest] -> 1 end");
          test_case "one colon, as in Haskell" `Quick
            (fails_with "1:25: expected `->` after this pattern, but found `:`"
               "main = match x with | x : xs -> 1 end");
          test_case "one colon is told to be two" `Quick
            (hints
               "the pattern for a first element and the rest of a list takes \
                two colons: `first :: rest`"
               "main = match x with | x : xs -> 1 end");
          test_case "two lists appended" `Quick
            (fails_with "1:25: expected `->` after this pattern, but found `++`"
               "main = match x with | a ++ b -> 1 end");
          test_case "two lists appended cannot be split" `Quick
            (hints
               "a pattern cannot split a list where two were appended; match \
                its first element and the rest with `first :: rest`"
               "main = match x with | a ++ b -> 1 end");
          test_case "nothing after the two colons" `Quick
            (fails_with "1:28: expected a pattern, but found `->`"
               "main = match x with | a :: -> 1 end");
          test_case "nothing before the two colons" `Quick
            (fails_with "1:23: expected a pattern, but found `::`"
               "main = match x with | :: a -> 1 end");
          test_case "a Float in a list" `Quick
            (fails_with "1:24: a Float cannot be a pattern"
               "main = match x with | [1.5f64] -> 1 end");
        ] );
      ( "string pattern errors",
        [
          test_case "a String beside a constructor" `Quick
            (fails_with "1:28: the arguments of a constructor go in parentheses"
               {|main = match x with | Some "a" -> 1 end|});
          test_case "a String beside a constructor gets the parentheses" `Quick
            (hints {|write `Some("a")`|}
               {|main = match x with | Some "a" -> 1 end|});
          test_case "a String that is not closed" `Quick
            (fails_with
               "1:23: this string is not closed; close it on this line and \
                write line breaks as `\\n`, or use `\"\"\"` for a multiline \
                string"
               "main = match x with | \"a -> 1 end");
        ] );
      ( "declaring and implementing constraints",
        [
          test_case "the member has a signature and no body" `Quick
            (program_parses_as
               "(constraint Encode<a> (encode (item : a, ~indent : Int) : \
                String))"
               "constraint Encode<a> = fun encode(item : a, ~indent : Int) : \
                String end");
          test_case "qualified names, with two constraints on one parameter"
            `Quick
            (program_parses_as
               "(implement Data.Json.Encode for Box<a> where a : \
                Data.Json.Encode, a : Comparable = encode_box)"
               "implement Data.Json.Encode for Box<a> where a : \
                Data.Json.Encode, a : Comparable = encode_box");
          test_case "only Eq can omit the provider" `Quick
            (program_parses_as
               "(implement Eq for Day) (implement Eq for Key<a> where a : \
                Id.Numbered) (main = 1)"
               "implement Eq for Day\n\
                implement Eq for Key<a> where a : Id.Numbered\n\
                main = 1");
          test_case "ordering still needs a provider" `Quick
            (fails_with
               "1:29: expected `=` before the name of the implementing \
                function, but found the end of the file"
               "implement Comparable for Day");
          test_case "the new words are still names" `Quick
            (program_parses_as
               "(fun constraint (for) = for) (implement = (call constraint 3))"
               "fun constraint(for) = for implement = constraint(3)");
          test_case "no member" `Quick
            (fails_with
               "1:22: a constraint declares the signature of one pure `fun`"
               "constraint Show<a> = end");
          test_case "no second member" `Quick
            (fails_with
               "1:47: expected `end` after the single signature of this \
                constraint, but found `fun`"
               "constraint Show<a> = fun show(x : a) : String fun see(y : a) : \
                String end");
          test_case "no missing annotation" `Quick
            (fails_with
               "1:31: the parameter `x` of the constraint function `show` \
                needs its type"
               "constraint Show<a> = fun show(x) : String end");
          test_case "no uses clause" `Quick
            (fails_with
               "1:38: a constraint function must be pure, with no `uses`"
               "constraint Show<a> = fun show(x : a) uses Log : String end");
          test_case "no local implementations" `Quick
            (fails_with
               "1:12: `implement` belongs at the top level of a file, not \
                inside a `let` block"
               "main = let implement Show for Int = digits in show(1)");
          test_case "the provider is a name" `Quick
            (fails_with
               "1:26: expected the name of a `fun` declared in this file"
               "implement Show for Box = 0");
        ] );
      ( "where clauses",
        [
          test_case "bounds and type constraints in one list" `Quick
            (program_parses_as
               "(fun go (f : (() uses e -> a)) uses h : a where e fits \
                (Clock.Time, h), a : Eq, h fits (Log) = (call f))"
               "fun go(f : () uses e -> a) uses h : a where e fits \
                (Clock.Time,h), a : Eq, h fits (Log) = f()");
          test_case "a bound without a return type" `Quick
            (program_parses_as
               "(fun go (f : (() uses e -> a)) uses h where e fits (h) = (call \
                f))"
               "fun go(f : () uses e -> a) uses h where e fits(h) = f()");
          test_case "fits is still a name" `Quick
            (program_parses_as "(fun fits (x) = x) (main = (call fits 1))"
               "fun fits(x) = x main = fits(1)");
          test_case "an effect bound is not a type constraint" `Quick
            (fails_with
               "1:15: expected an effect variable, but found the name `Time`"
               "fun f() where Time fits (e) = 0");
          test_case "a bound has parentheses" `Quick
            (fails_with
               "1:22: expected `(` after `fits`, but found the name `Time`"
               "fun f() where e fits Time = 0");
          test_case "a bound ends at its parenthesis" `Quick
            (fails_with
               "1:28: expected `,` or `)` in this `fits`, but found `=`"
               "fun f() where e fits (Time = 0");
          test_case "a bound has no trailing comma" `Quick
            (fails_with
               "1:28: expected an effect group or an effect variable, but \
                found `)`"
               "fun f() where e fits (Time,) = 0");
          test_case "one constraint" `Quick
            (program_parses_as
               "(fun max (a : t, b : t) : t where t : Comparable = a)"
               "fun max(a : t, b : t) : t where t : Comparable = a");
          test_case "several constraints" `Quick
            (program_parses_as
               "(fun f (a : t, b : u) : Bool where t : Eq, u : Comparable = \
                True)"
               "fun f(a : t, b : u) : Bool where t : Eq, u : Comparable = True");
          test_case "without a return type" `Quick
            (program_parses_as "(fun f (a : t) where t : Eq = a)"
               "fun f(a : t) where t : Eq = a");
          test_case "over several lines" `Quick
            (program_parses_as
               "(fun f (a : t, b : u) : Bool where t : Eq, u : Comparable = \
                True)"
               "fun f(a : t, b : u) : Bool\n\
               \  where t : Eq,\n\
               \        u : Comparable\n\
               \  = True");
          test_case "on a fun in a let block" `Quick
            (parses_as
               "(let [(fun same (x : a, y : a) : Bool where a : Eq = (== x \
                y))] (call same 1 2))"
               "let fun same(x : a, y : a) : Bool where a : Eq = x == y in \
                same(1, 2)");
          test_case "the next declaration starts after the body" `Quick
            (program_parses_as "(fun f (a : t) where t : Eq = a) (main = 1)"
               "fun f(a : t) where t : Eq = a main = 1");
          test_case "any capitalised name is taken for a constraint" `Quick
            (program_parses_as "(fun f (a : t) where t : Whatever = a)"
               "fun f(a : t) where t : Whatever = a");
          test_case "a type variable with digits and underscores" `Quick
            (program_parses_as "(fun f (a : key_1) where key_1 : Eq = a)"
               "fun f(a : key_1) where key_1 : Eq = a");
        ] );
      ( "where clause errors",
        [
          test_case "nothing after where" `Quick
            (fails_with
               "1:27: expected a constraint such as `a : Eq`, but found `=`"
               "fun f(x : a) : Bool where = True");
          test_case "a type variable without a constraint" `Quick
            (fails_with
               "1:29: expected `:` after the type variable `a`, but found `=`"
               "fun f(x : a) : Bool where a = True");
          test_case "a type variable without a constraint gets a hint" `Quick
            (hints
               "a constraint says what a type variable has to be, as in `a : \
                Eq`"
               "fun f(x : a) : Bool where a = True");
          test_case "nothing after the colon" `Quick
            (fails_with
               "1:31: expected a constraint such as `Eq`, but found `=`"
               "fun f(x : a) : Bool where a : = True");
          test_case "a constraint in lowercase" `Quick
            (fails_with "1:31: expected a constraint, but found the name `eq`"
               "fun f(x : a) : Bool where a : eq = True");
          test_case "a constraint in lowercase gets a hint" `Quick
            (hints
               "the name of a constraint starts with an uppercase letter, like \
                `Eq`"
               "fun f(x : a) : Bool where a : eq = True");
          test_case "comparable, as in Elm" `Quick
            (hints
               "the name of a constraint starts with an uppercase letter, like \
                `Comparable`"
               "fun f(x : a) : Bool where a : comparable = True");
          test_case "the constraint first, as in Haskell" `Quick
            (fails_with
               "1:27: expected a type variable, but found the name `Eq`"
               "fun f(x : a) : Bool where Eq a = True");
          test_case "the constraint first gets a hint" `Quick
            (hints "a constraint names the type variable first: write `a : Eq`"
               "fun f(x : a) : Bool where Eq a = True");
          test_case "the constraint applied to the type variable" `Quick
            (hints "a constraint names the type variable first: write `a : Eq`"
               "fun f(x : a) : Bool where Eq(a) = True");
          test_case "the constraint applied to the type variable, as a type is"
            `Quick
            (hints "a constraint names the type variable first: write `a : Eq`"
               "fun f(x : a) : Bool where Eq<a> = True");
          test_case "a constraint on its own" `Quick
            (hints "a constraint names the type variable first, as in `a : Eq`"
               "fun f(x : a) : Bool where Eq = True");
          test_case "a capitalised type variable, as in Rust" `Quick
            (fails_with "1:27: expected a type variable, but found the name `T`"
               "fun f(x : T) : Bool where T : Eq = True");
          test_case "a capitalised type variable gets a hint" `Quick
            (hints "a type variable starts with a lowercase letter, as in `t`"
               "fun f(x : T) : Bool where T : Eq = True");
          test_case "constraints without a comma" `Quick
            (fails_with
               "1:41: expected `=` before the body of `f`, but found the name \
                `b`"
               "fun f(x : a, y : b) : Bool where a : Eq b : Eq = True");
          test_case "constraints without a comma get a hint" `Quick
            (hints
               "constraints are separated by commas, as in `where a : Eq, b : \
                Comparable`"
               "fun f(x : a, y : b) : Bool where a : Eq b : Eq = True");
          test_case "constraints joined by and" `Quick
            (fails_with
               "1:41: expected `=` before the body of `f`, but found `and`"
               "fun f(x : a, y : b) : Bool where a : Eq and b : Eq = True");
          test_case "constraints joined by and get a hint" `Quick
            (hints
               "one `where` lists every constraint, separated by commas, as in \
                `where a : Eq, b : Comparable`"
               "fun f(x : a, y : b) : Bool where a : Eq and b : Eq = True");
          test_case "where twice" `Quick
            (hints
               "one `where` lists every constraint, separated by commas, as in \
                `where a : Eq, b : Comparable`"
               "fun f(x : a, y : b) : Bool where a : Eq where b : Eq = True");
          test_case "two constraints joined by a plus, as in Rust" `Quick
            (fails_with
               "1:34: expected `=` before the body of `f`, but found `+`"
               "fun f(x : a) : Bool where a : Eq + Comparable = True");
          test_case "two constraints joined by a plus get a hint" `Quick
            (hints
               "separate constraints with commas; `Comparable` already \
                includes `Eq`"
               "fun f(x : a) : Bool where a : Eq + Comparable = True");
          test_case "where before the return type" `Quick
            (fails_with
               "1:27: expected `=` before the body of `f`, but found `:`"
               "fun f(x : a) where a : Eq : Bool = True");
          test_case "where before the return type gets a hint" `Quick
            (hints
               "the return type goes before `where`, as in `fun f(…) : Int \
                where a : Eq = …`"
               "fun f(x : a) where a : Eq : Bool = True");
          test_case "two type variables for one constraint" `Quick
            (fails_with
               "1:35: expected `:` after the type variable `a`, but found `,`"
               "fun f(x : a, y : b) : Bool where a, b : Eq = True");
          test_case "two type variables for one constraint get a hint" `Quick
            (hints
               "each type variable takes its own constraint, as in `a : Eq, b \
                : Eq`"
               "fun f(x : a, y : b) : Bool where a, b : Eq = True");
          test_case "a comma after the last constraint" `Quick
            (fails_with
               "1:42: expected a constraint such as `a : Eq`, but found `=`"
               "fun f(x : a, y : b) : Bool where a : Eq, = True");
          test_case "a fat arrow after the constraints" `Quick
            (fails_with
               "1:34: expected `=` before the body of `f`, but found `=>`"
               "fun f(x : a) : Bool where a : Eq => True");
          test_case "a fat arrow after the constraints gets a hint" `Quick
            (hints "the body of a `fun` follows `=`, as in `fun f(…) = …`"
               "fun f(x : a) : Bool where a : Eq => True");
          test_case "an underscore for the type variable" `Quick
            (fails_with
               "1:27: expected a constraint such as `a : Eq`, but found the \
                name `_`"
               "fun f(x : a) : Bool where _ : Eq = True");
          test_case "a body without its equals sign" `Quick
            (fails_with
               "1:34: expected `=` before the body of `f`, but found the name \
                `x`"
               "fun f(x : a) : Bool where a : Eq x == x");
          test_case "a constraint with an argument" `Quick
            (fails_with
               "1:33: expected `=` before the body of `f`, but found `<`"
               "fun f(x : a) : Bool where a : Eq<Int> = True");
          test_case "on an annotated value" `Quick
            (fails_with "1:9: the value `x` cannot have a `where` clause"
               "x : Int where a : Eq = 1");
          test_case "on an annotated value gets a hint" `Quick
            (hints
               "a constraint is about a type variable, and a value has one \
                type, so it has none; only a `fun` takes a `where` clause"
               "x : Int where a : Eq = 1");
          test_case "on a value" `Quick
            (fails_with "1:3: the value `x` cannot have a `where` clause"
               "x where a : Eq = 1");
          test_case "on an fn" `Quick
            (fails_with "1:21: an anonymous function takes no `where` clause"
               "main = apply(fn (x) where x : Eq -> x, 1)");
          test_case "on an fn gets a hint" `Quick
            (hints
               "a constraint is about a type variable, and only the signature \
                of a `fun` introduces one; write the constraint there"
               "main = apply(fn (x) where x : Eq -> x, 1)");
          test_case "after an expression, as in Haskell" `Quick
            (fails_with "1:15: expected a declaration, but found `where`"
               "total = a + b where a = 1");
          test_case "after an expression gets a hint" `Quick
            (hints
               "`where` states the constraints of a `fun`, between its \
                signature and its `=`; local declarations go before the \
                expression, in a `let … in` block"
               "total = a + b where a = 1");
          test_case "after an expression, on the next line" `Quick
            (fails_with "2:3: expected a declaration, but found `where`"
               "total = a + b\n  where\n    a = 1");
          test_case "nothing after where has no hint" `Quick
            (has_no_hint "fun f(x : a) : Bool where = True");
          test_case "a body without its equals sign is not told about commas"
            `Quick
            (has_no_hint "fun f(x : a) : Bool where a : Eq x == x");
        ] );
      ( "modules",
        [
          test_case "the header alone" `Quick test_header_only;
          test_case "a header" `Quick
            (program_parses_as "(module Shape [area]) (area = 1)"
               "module Shape exposing (area)\narea = 1");
          test_case "a header with types" `Quick
            (program_parses_as
               "(module Shape [Shape(..) Size area]) (type Shape = Circle) \
                (type Size = Size) (area = 1)"
               "module Shape exposing (Shape(..), Size, area)\n\
                type Shape = Circle\n\
                type Size = Size\n\
                area = 1");
          test_case "a header on several lines" `Quick
            (program_parses_as "(module Shape [Shape area]) (area = 1)"
               "module Shape\n  exposing\n  ( Shape\n  , area\n  )\narea = 1");
          test_case "a header and nothing else" `Quick
            (program_parses_as "(module Shape [area])"
               "module Shape exposing (area)");
          test_case "a header with a dotted name" `Quick
            (program_parses_as "(module Geometry.Shape [area]) (area = 1)"
               "module Geometry.Shape exposing (area)\narea = 1");
          test_case "a header that lists main" `Quick
            (program_parses_as "(module App [main]) (main = 1)"
               "module App exposing (main)\nmain = 1");
          test_case "an import" `Quick
            (program_parses_as "(import Shape) (main = 1)"
               "import Shape\nmain = 1");
          test_case "an import with a list" `Quick
            (program_parses_as
               "(import Palette [Colour(..) Swatch mix]) (main = 1)"
               "import Palette exposing (Colour(..), Swatch, mix)\nmain = 1");
          test_case "an import under another name" `Quick
            (program_parses_as "(import Geometry.Angle as Angle) (main = 1)"
               "import Geometry.Angle as Angle\nmain = 1");
          test_case "an import under another name with a list" `Quick
            (program_parses_as
               "(import Geometry.Point as Point [Point]) (main = 1)"
               "import Geometry.Point as Point exposing (Point)\nmain = 1");
          test_case "a deeper module" `Quick
            (program_parses_as "(import A.B.C.D) (main = 1)"
               "import A.B.C.D\nmain = 1");
          test_case "several imports" `Quick
            (program_parses_as
               "(import Shape) (import Palette [mix]) (import Style as S) \
                (main = 1)"
               "import Shape\n\
                import Palette exposing (mix)\n\
                import Style as S\n\
                main = 1");
          test_case "imports on one line" `Quick
            (program_parses_as "(import Shape) (import Palette) (main = 1)"
               "import Shape import Palette main = 1");
          test_case "a header and imports" `Quick
            (program_parses_as
               "(module App [main]) (import Shape [Shape(..)]) (type T = T) \
                (main = 1)"
               "module App exposing (main)\n\
                import Shape exposing (Shape(..))\n\
                type T = T\n\
                main = 1");
          test_case "a comment before the header" `Quick
            (program_parses_as "(module Shape [area]) (area = 1)"
               "# Shapes.\nmodule Shape exposing (area)\narea = 1");
          test_case "imports and nothing else" `Quick
            (program_parses_as "(import Shape)" "import Shape");
          test_case "a file without a header has none" `Quick
            (program_parses_as "(main = 1)" "main = 1");
          test_case "locations" `Quick test_module_locations;
        ] );
      ( "qualified names",
        [
          test_case "a value" `Quick (parses_as "Shape.unit" "Shape.unit");
          test_case "a call" `Quick
            (parses_as "(call Shape.area shape)" "Shape.area(shape)");
          test_case "a constructor" `Quick
            (parses_as "Option.None" "Option.None");
          test_case "a constructor with data" `Quick
            (parses_as "(call Shape.Circle 1.0)" "Shape.Circle(1.0)");
          test_case "a dotted module" `Quick
            (parses_as "(call Geometry.Shape.area s)" "Geometry.Shape.area(s)");
          test_case "a constructor of a dotted module" `Quick
            (parses_as "Geometry.Shape.Circle" "Geometry.Shape.Circle");
          test_case "in an operation" `Quick
            (parses_as "(+ Shape.unit (* Shape.unit 2))"
               "Shape.unit + Shape.unit * 2");
          test_case "next to Float operators" `Quick
            (parses_as "(- (* 2. Float.pi) Float.e)" "2.0f64*Float.pi-Float.e");
          test_case "as an argument and in a list" `Quick
            (parses_as "(call f Shape.area [Shape.unit Shape.Dot])"
               "f(Shape.area, [Shape.unit, Shape.Dot])");
          test_case "a pattern" `Quick
            (parses_as "(match s [Shape.Circle(r) -> r] [Shape.Dot -> 0])"
               "match s with | Shape.Circle(r) -> r | Shape.Dot -> 0 end");
          test_case "a pattern inside a pattern" `Quick
            (parses_as "(match s [Some(Shape.Circle(_)) :: rest -> 1] [_ -> 0])"
               "match s with | Some(Shape.Circle(_)) :: rest -> 1 | _ -> 0 end");
          test_case "a pattern of a dotted module" `Quick
            (parses_as "(match s [Geometry.Shape.Dot -> 0])"
               "match s with | Geometry.Shape.Dot -> 0 end");
          test_case "a type" `Quick
            (program_parses_as "(fun f (s : Shape.Shape) : Shape.Shape = s)"
               "fun f(s : Shape.Shape) : Shape.Shape = s");
          test_case "a type with arguments" `Quick
            (program_parses_as
               "(type T = T(Tree.Tree<a, Int>)) (x : \
                Option.Option<Shape.Shape> = y)"
               "x : Option.Option<Shape.Shape> = y\n\
                type T = T(Tree.Tree<a, Int>)");
          test_case "a type of a dotted module" `Quick
            (program_parses_as "(x : List<Geometry.Shape.Shape> = y)"
               "x : List<Geometry.Shape.Shape> = y");
          test_case "a type in a function type" `Quick
            (program_parses_as "(x : ((Shape.Shape) -> Shape.Size) = y)"
               "x : (Shape.Shape) -> Shape.Size = y");
          test_case "locations" `Quick test_qualified_locations;
          test_case "locations of types and patterns" `Quick
            test_qualified_type_and_pattern_locations;
        ] );
      ( "header errors",
        [
          test_case "no exposing" `Quick
            (fails_with
               "2:1: expected `exposing` after `module Shape`, but found the \
                name `main`"
               "module Shape\nmain = 1");
          test_case "no exposing gets a hint" `Quick
            (hints
               "a header says what the module exposes, as in `module Shape \
                exposing (area, Shape)`"
               "module Shape\nmain = 1");
          test_case "the names without exposing" `Quick
            (fails_with
               "1:14: the names that a module exposes follow the word \
                `exposing`"
               "module Shape (area)\nmain = 1");
          test_case "the names without exposing get a hint" `Quick
            (hints "write `module Shape exposing (…)`"
               "module Shape (area)\nmain = 1");
          test_case "a module as a declaration, as in OCaml" `Quick
            (fails_with
               "1:14: expected `exposing` after `module Shape`, but found `=`"
               "module Shape = struct end");
          test_case "a module as a declaration gets a hint" `Quick
            (hints
               "a module is a file, not a declaration: its header is `module \
                Shape exposing (…)`, and the declarations of the file follow"
               "module Shape = struct end");
          test_case "where, as in Haskell" `Quick
            (fails_with
               "1:14: expected `exposing` after `module Shape`, but found \
                `where`"
               "module Shape where\nmain = 1");
          test_case "where gets a hint" `Quick
            (hints
               "a header says what the module exposes, as in `module Shape \
                exposing (area, Shape)`"
               "module Shape where\nmain = 1");
          test_case "a lowercase name" `Quick
            (fails_with "1:8: module names start with an uppercase letter"
               "module shape exposing (area)");
          test_case "a lowercase name gets a hint" `Quick
            (hints "write `module Shape`" "module shape exposing (area)");
          test_case "a lowercase part of a name" `Quick
            (fails_with
               "1:17: every part of a module's name starts with an uppercase \
                letter"
               "module Geometry.shape exposing (area)");
          test_case "a lowercase part of a name gets a hint" `Quick
            (hints "write `module Geometry.Shape`"
               "module Geometry.shape exposing (area)");
          test_case "spaces in a dotted name" `Quick
            (fails_with
               "1:17: the name of a module is written without spaces around \
                its dots"
               "module Geometry . Shape exposing (area)");
          test_case "spaces in a dotted name get a hint" `Quick
            (hints "write `Geometry.Shape`"
               "module Geometry . Shape exposing (area)");
          test_case "a name that ends in a dot" `Quick
            (fails_with
               "1:18: expected a name after `Geometry.`, but found `exposing`"
               "module Geometry. exposing (area)");
          test_case "a path in quotes" `Quick
            (fails_with
               "1:8: a module goes by its name, not by a path in quotes"
               "module \"shape\" exposing (a)");
          test_case "no name" `Quick
            (fails_with
               "1:8: expected a module name after `module`, but found \
                `exposing`"
               "module exposing (area)");
          test_case "no parentheses" `Quick
            (fails_with
               "1:23: expected `(` after `exposing`, but found the name `area`"
               "module Shape exposing area");
          test_case "no parentheses gets a hint" `Quick
            (hints
               "the names go in parentheses, as in `module Shape exposing \
                (area, Shape)`"
               "module Shape exposing area");
          test_case "an empty list" `Quick
            (fails_with "1:23: this list of names is empty"
               "module Shape exposing ()");
          test_case "an empty list gets a hint" `Quick
            (hints
               "list what other modules can use, as in `module Shape exposing \
                (area, Shape)`; a file that nothing imports needs no header"
               "module Shape exposing ()");
          test_case "everything, as in Elm" `Quick
            (fails_with "1:24: a module lists every name it exposes"
               "module Shape exposing (..)");
          test_case "everything gets a hint" `Quick
            (hints
               "list the names that other modules can use, as in `module Shape \
                exposing (area, Shape)`; what is not listed stays private"
               "module Shape exposing (..)");
          test_case "a comma after the last name" `Quick
            (fails_with "1:29: expected a name in this list, but found `)`"
               "module Shape exposing (area,)");
          test_case "a comma after the last name gets a hint" `Quick
            (hints "a list has no comma after its last name"
               "module Shape exposing (area,)");
          test_case "another name for an exposed name" `Quick
            (fails_with "1:29: a name in this list cannot be given another name"
               "module Shape exposing (area as size)");
          test_case "another name for an exposed name gets a hint" `Quick
            (hints
               "a module exposes a name as it is declared; rename the \
                declaration of `area` instead"
               "module Shape exposing (area as size)");
          test_case "one constructor of a type" `Quick
            (fails_with
               "1:30: a type comes with all of its constructors or with none"
               "module Shape exposing (Shape(Circle))");
          test_case "one constructor of a type gets a hint" `Quick
            (hints
               "write `Shape(..)` for the type with all of its constructors, \
                or `Shape` for the type alone"
               "module Shape exposing (Shape(Circle))");
          test_case "no constructors between the parentheses" `Quick
            (fails_with
               "1:30: a type comes with all of its constructors or with none"
               "module Shape exposing (Shape())");
          test_case "something else between the parentheses" `Quick
            (fails_with
               "1:30: expected `..` after `Shape(`, but found the name `circle`"
               "module Shape exposing (Shape(circle))");
          test_case "an operation in a group in a header" `Quick
            (hints
               "write `Read(..)` to expose the group with all its operations"
               "module File exposing (Read(read))");
          test_case "an operation in a group in an import" `Quick
            (hints
               "write `Read(..)` for all the operations, or list `read` on its \
                own"
               "import File exposing (Read(read))");
          test_case "three dots between the parentheses" `Quick
            (fails_with "1:30: expected `..` after `Shape(`, but found `...`"
               "module Shape exposing (Shape(...))");
          test_case "three dots between the parentheses get a hint" `Quick
            (hints
               "write `Shape(..)` for the type with all of its constructors, \
                or `Shape` for the type alone"
               "module Shape exposing (Shape(...))");
          test_case "the dots without their closing parenthesis" `Quick
            (fails_with "1:32: expected `)` after `Shape(..`, but found `,`"
               "module Shape exposing (Shape(.., area)");
          test_case "a list that does not end" `Quick
            (fails_with
               "1:28: expected `,` or `)` in this list of names, but found the \
                end of the file"
               "module Shape exposing (area");
          test_case "no comma between two names" `Quick
            (fails_with
               "1:29: expected `,` or `)` in this list of names, but found the \
                name `b`"
               "module Shape exposing (area b)");
          test_case "a number in the list" `Quick
            (fails_with
               "1:24: expected a name in this list, but found the number `1`"
               "module Shape exposing (1)");
          test_case "a qualified name in the list" `Quick
            (fails_with "1:29: unexpected character `.`"
               "module Shape exposing (Other.area)");
          test_case "a second header" `Quick
            (fails_with "2:1: this file already has a header"
               "module Foo exposing (a)\nmodule Bar exposing (b)");
          test_case "a second header gets a hint" `Quick
            (hints
               ~related:("test.nite:1:8", "module declared here")
               "a file holds one module; put this one in a file of its own"
               "module Foo exposing (a)\nmodule Bar exposing (b)");
          test_case "a header after a declaration" `Quick
            (fails_with
               "2:1: the header of a module comes before everything else in \
                its file"
               "main = 1\nmodule Foo exposing (a)");
          test_case "a header after an import" `Quick
            (fails_with
               "2:1: the header of a module comes before everything else in \
                its file"
               "import Shape\nmodule Foo exposing (a)");
          test_case "a late header gets a hint" `Quick
            (hints "move it to the top: a file that has a header starts with it"
               "import Shape\nmodule Foo exposing (a)");
          test_case "an end that closes a module" `Quick
            (fails_with "3:1: expected a declaration, but found `end`"
               "module Foo exposing (a)\na = 1\nend");
          test_case "an end that closes a module gets a hint" `Quick
            (hints
               "a module runs to the end of its file, and nothing closes it; \
                remove this `end`"
               "module Foo exposing (a)\na = 1\nend");
        ] );
      ( "import errors",
        [
          test_case "a lowercase name" `Quick
            (fails_with "1:8: module names start with an uppercase letter"
               "import shape");
          test_case "a lowercase name gets a hint" `Quick
            (hints "write `import Shape`" "import shape");
          test_case "a path in quotes, as in Go" `Quick
            (fails_with
               "1:8: a module goes by its name, not by a path in quotes"
               "import \"shape\"");
          test_case "a path in quotes gets a hint" `Quick
            (hints
               "write `import Shape` for the module in the file `Shape.nite`"
               "import \"shape\"");
          test_case "no name" `Quick
            (fails_with
               "1:7: expected a module name after `import`, but found the end \
                of the file"
               "import");
          test_case "a name of a module, not a module" `Quick
            (fails_with
               "1:17: every part of a module's name starts with an uppercase \
                letter"
               "import Geometry.shape");
          test_case "a name of a module gets a hint" `Quick
            (hints
               "`Geometry.shape` is a name of the module `Geometry`; write \
                `import Geometry`, and then `Geometry.shape` where it is used"
               "import Geometry.shape");
          test_case "everything, as in Java" `Quick
            (fails_with "1:13: an import lists every name it brings in"
               "import Shape.*");
          test_case "everything, as in Java, gets a hint" `Quick
            (hints
               "write `import Shape` and then `Shape.name`, or list the names \
                to use on their own, as in `import Shape exposing (area, \
                Shape)`"
               "import Shape.*");
          test_case "everything, as in Elm" `Quick
            (fails_with "1:24: an import lists every name it brings in"
               "import Shape exposing (..)");
          test_case "everything, as in Elm, gets a hint" `Quick
            (hints
               "list the names to use without `Shape.` in front, as in `import \
                Shape exposing (area, Shape)`; every other name of the module \
                is written `Shape.name`"
               "import Shape exposing (..)");
          test_case "an empty list" `Quick
            (fails_with "1:23: this list of names is empty"
               "import Shape exposing ()");
          test_case "an empty list gets a hint" `Quick
            (hints
               "write `import Shape` on its own to use its names as \
                `Shape.name`"
               "import Shape exposing ()");
          test_case "no name after as" `Quick
            (fails_with
               "1:16: expected a name for the module after `as`, but found the \
                end of the file"
               "import Shape as");
          test_case "a lowercase name after as" `Quick
            (fails_with
               "1:17: the name that `as` gives a module starts with an \
                uppercase letter"
               "import Shape as shape");
          test_case "a lowercase name after as gets a hint" `Quick
            (hints "write `as Shape`" "import Shape as shape");
          test_case "a dotted name after as" `Quick
            (fails_with
               "1:17: the name that `as` gives a module has no dots in it"
               "import Shape as Geometry.Shape");
          test_case "a dotted name after as gets a hint" `Quick
            (hints
               "`as` gives the module a short name for this file, such as the \
                last part of its own"
               "import Shape as Geometry.Shape");
          test_case "the names without exposing, as in Haskell" `Quick
            (fails_with
               "1:14: the names that an import brings in follow the word \
                `exposing`"
               "import Shape (area)");
          test_case "the names without exposing get a hint" `Quick
            (hints "write `import Shape exposing (…)`" "import Shape (area)");
          test_case "hiding" `Quick
            (fails_with "1:14: an import cannot leave names out"
               "import Shape hiding (area)");
          test_case "hiding gets a hint" `Quick
            (hints
               "an import brings in the names it lists and no others: write \
                `import Shape exposing (…)`, or `Shape.name` where a name is \
                used"
               "import Shape hiding (area)");
          test_case "hiding after as is told the name in this file" `Quick
            (hints
               "an import brings in the names it lists and no others: write \
                `import Shape exposing (…)`, or `S.name` where a name is used"
               "import Shape as S hiding (area)");
          test_case "hiding is still a name" `Quick
            (program_parses_as "(import Shape) (hiding = 2) (main = hiding)"
               "import Shape\nhiding = 2\nmain = hiding");
          test_case "as after exposing" `Quick
            (fails_with "1:30: `as` comes before `exposing`"
               "import Shape exposing (area) as S");
          test_case "as after exposing gets a hint" `Quick
            (hints "write `import Shape as … exposing (…)`"
               "import Shape exposing (area) as S");
          test_case "another name for an imported name" `Quick
            (fails_with "1:29: a name in this list cannot be given another name"
               "import Shape exposing (area as size)");
          test_case "another name for an imported name gets a hint" `Quick
            (hints
               "leave `area` out of the list and write `Shape.area` where it \
                is used"
               "import Shape exposing (area as size)");
          test_case "another name for a name of a renamed module" `Quick
            (hints
               "leave `area` out of the list and write `S.area` where it is \
                used"
               "import Shape as S exposing (area as size)");
          test_case "one constructor of a type" `Quick
            (fails_with
               "1:30: a type comes with all of its constructors or with none"
               "import Shape exposing (Shape(Circle))");
          test_case "two modules in one import, as in Python" `Quick
            (fails_with "1:13: an `import` names one module"
               "import Shape, Palette\nmain = 1");
          test_case "two modules in one import get a hint" `Quick
            (hints
               "write one `import` for each module, each on a line of its own, \
                starting with `import Shape`"
               "import Shape, Palette\nmain = 1");
          test_case "a semicolon after an import" `Quick
            (fails_with "1:13: unexpected character `;`" "import Shape;");
          test_case "an import after a declaration" `Quick
            (fails_with
               "2:1: an `import` comes before the declarations of its file"
               "main = 1\nimport Shape");
          test_case "an import after a type" `Quick
            (fails_with
               "2:1: an `import` comes before the declarations of its file"
               "type T = T\nimport Shape\nmain = 1");
          test_case "an import after a declaration gets a hint" `Quick
            (hints
               "move it up: the imports of a file follow its header, if it has \
                one, and come before its first declaration"
               "main = 1\nimport Shape");
          test_case "an import inside an expression" `Quick
            (fails_with "1:8: expected an expression, but found `import`"
               "main = import Shape");
        ] );
      ( "qualified name errors",
        [
          test_case "spaces around the dot" `Quick
            (fails_with
               "1:14: a name from a module is written without spaces around \
                the dot"
               "main = Shape . area");
          test_case "spaces around the dot get a hint" `Quick
            (hints "write `Shape.area`" "main = Shape . area");
          test_case "a space before the dot" `Quick
            (fails_with
               "1:14: a name from a module is written without spaces around \
                the dot"
               "main = Shape .area");
          test_case "a space after the dot" `Quick
            (fails_with
               "1:13: a name from a module is written without spaces around \
                the dot"
               "main = Shape. area");
          test_case "a line break after the dot" `Quick
            (fails_with
               "1:13: a name from a module is written without spaces around \
                the dot"
               "main = Shape.\n  area");
          test_case "a space in a dotted module" `Quick
            (hints "write `Geometry.Shape.area`" "main = Geometry.Shape .area");
          test_case "nothing after the dot" `Quick
            (fails_with
               "1:14: expected a name after `Shape.`, but found the end of the \
                file"
               "main = Shape.");
          test_case "nothing after the dot gets a hint" `Quick
            (hints
               "a dot after a capitalised name joins a module to one of its \
                names, as in `Shape.name`"
               "main = Shape.");
          test_case "a number after the dot" `Quick
            (fails_with
               "1:14: expected a name after `Shape.`, but found the number `1`"
               "main = Shape.1");
          test_case "an underscore after the dot" `Quick
            (fails_with
               "1:14: expected a name after `Shape.`, but found the name `_`"
               "main = Shape._");
          test_case "a dot where no value is in front of it" `Quick
            (fails_with "1:8: unexpected character `.`" "main = .x");
          test_case "a dot after an operator" `Quick
            (fails_with "1:12: unexpected character `.`" "main = a + .x");
          test_case "two dots, with spaces" `Quick
            (misplaced_dots 10 "main = 1 .. 2");
          test_case "two dots after a module" `Quick
            (misplaced_dots 13 "main = Shape..area");
          test_case "a constructor with its argument beside it" `Quick
            (fails_with "1:21: the arguments of a constructor go in parentheses"
               "main = Shape.Circle 1.0");
          test_case "a constructor with its argument beside it gets a hint"
            `Quick
            (hints "write `Shape.Circle(1.0)`" "main = Shape.Circle 1.0");
          test_case "a function with a list beside it" `Quick
            (fails_with "1:18: the arguments of a function go in parentheses"
               "main = Shape.sum [1]");
          test_case "a function with a list beside it gets a hint" `Quick
            (hints "write `Shape.sum([…])`" "main = Shape.sum [1]");
          test_case "a value where a type belongs" `Quick
            (fails_with "1:11: type names start with an uppercase letter"
               "x : Shape.area = 1");
          test_case "a value where a type belongs gets a hint" `Quick
            (hints
               "`area` is a value or a function of `Shape`, and a type is \
                wanted here"
               "x : Shape.area = 1");
          test_case "a type with its argument beside it" `Quick
            (fails_with "1:18: the arguments of a type go in angle brackets"
               "x : Shape.Option a = 1");
          test_case "a type with its argument beside it gets a hint" `Quick
            (hints "write `Shape.Option<a>`" "x : Shape.Option a = 1");
          test_case "a type with empty angle brackets" `Quick
            (fails_with
               "1:5: `Shape.Shape<>` has nothing between its angle brackets"
               "x : Shape.Shape<> = 1");
          test_case "a type with its argument in parentheses" `Quick
            (hints "write `Shape.Option<a>`" "x : Shape.Option(a) = 1");
          test_case "a space in a type" `Quick
            (fails_with
               "1:11: a name from a module is written without spaces around \
                the dot"
               "x : Shape . Shape = 1");
          test_case "a value as a pattern" `Quick
            (fails_with
               "1:29: `Shape.circle` is not a constructor, so it cannot be a \
                pattern"
               "main = match s with | Shape.circle -> 1 end");
          test_case "a value as a pattern gets a hint" `Quick
            (hints
               "a pattern takes a value apart by its constructor, which starts \
                with an uppercase letter; to compare with a value, match a \
                name and compare the two in the branch"
               "main = match s with | Shape.circle -> 1 end");
          test_case "a pattern with its argument beside it" `Quick
            (fails_with "1:36: the arguments of a constructor go in parentheses"
               "main = match s with | Shape.Circle r -> 1 end");
          test_case "a pattern with its argument beside it gets a hint" `Quick
            (hints "write `Shape.Circle(r)`"
               "main = match s with | Shape.Circle r -> 1 end");
          test_case "a pattern with empty parentheses" `Quick
            (fails_with
               "1:23: a constructor without data is written without parentheses"
               "main = match s with | Shape.Circle() -> 1 end");
          test_case "a pattern with empty parentheses gets a hint" `Quick
            (hints "write `Shape.Circle`"
               "main = match s with | Shape.Circle() -> 1 end");
          test_case "a space in a pattern" `Quick
            (fails_with
               "1:29: a name from a module is written without spaces around \
                the dot"
               "main = match s with | Shape . Circle -> 1 end");
          test_case "nothing after the dot in a pattern" `Quick
            (fails_with "1:30: expected a name after `Shape.`, but found `->`"
               "main = match s with | Shape. -> 1 end");
        ] );
      ( "effect declarations and requirements",
        [
          test_case "a group after a value and two complete signatures" `Quick
            (program_parses_as
               "(effect Trace (enabled? () : Bool) (note (s : String, ~count : \
                Int) : Unit)) (x = 1) (y = note)"
               "x = 1 effect Trace = fun enabled?() : Bool fun note(s : \
                String, ~count : Int) : Unit end y = note");
          test_case "uses on exactly the arrow it follows" `Quick
            (program_parses_as
               "(fun f (x : (() uses e -> a)) uses e, File.Read : (() uses \
                Log, e -> a) = x)"
               "fun f(x : () uses e -> a) uses e, File.Read : () uses Log, e \
                -> a = x");
          test_case "an allowance without a return type" `Quick
            (program_parses_as "(fun f () uses Clock.Time = (call Clock.now))"
               "fun f() uses Clock.Time = Clock.now()");
          test_case "the two words remain names in expressions" `Quick
            (program_parses_as
               "(effect = 1) (fun uses (n) = n) (main = (call uses effect))"
               "effect = 1 fun uses(n) = n main = uses(effect)");
          test_case "a lowercase group" `Quick
            (fails_with
               "1:8: the name of an effect group starts with an uppercase \
                letter"
               "effect time = fun now() : Int end");
          test_case "a group inside a block" `Quick
            (fails_with
               "1:12: an effect group is declared at the top level of a file, \
                not inside a `let` block"
               "main = let effect Time = fun now() : Int end in 0");
          test_case "uses belongs before the result" `Quick
            (fails_with
               "1:16: `uses` goes after the parameters, not after the result"
               "fun go() : Int uses Time = now()");
          test_case "a qualified operation is not a group" `Quick
            (fails_with
               "1:21: the name of an effect group starts with an uppercase \
                letter"
               "fun go() uses Clock.now = 0");
          test_case "no operations" `Quick
            (fails_with
               "1:15: the effect group `Time` needs at least one operation"
               "effect Time = end");
          test_case "a parameter with no type" `Quick
            (fails_with
               "1:23: the parameter `n` of the operation `now` needs its type"
               "effect Time = fun now(n) : Int end");
          test_case "no result type" `Quick
            (fails_with
               "1:25: expected `:` and what the operation `now` returns, but \
                found `end`"
               "effect Time = fun now() end");
          test_case "no body" `Quick
            (fails_with "1:31: the operation `now` cannot have a body"
               "effect Time = fun now() : Int = 0 end");
          test_case "no allowance of its own" `Quick
            (fails_with "1:25: an operation has no `uses` of its own"
               "effect Time = fun now() uses Dice : Int end");
          test_case "an empty allowance" `Quick
            (fails_with
               "1:14: expected an effect group or an effect variable, but \
                found `:`"
               "fun f() uses : Int = 1");
        ] );
      ( "foreign functions",
        [
          test_case "a requirement supplied by the runtime" `Quick
            (program_parses_as
               "(foreign effect Run) (foreign start (job : (() uses e -> a)) \
                uses Run, e : a) (x = 1)"
               "x = 1 foreign effect Run foreign fun start(job : () uses e -> \
                a) uses Run, e : a");
          test_case "a foreign effect needs a name" `Quick
            (fails_with "1:15: expected the name of an effect group"
               "foreign effect");
          test_case "a foreign function" `Quick
            (program_parses_as "(foreign round (x : Float) : Int)"
               "foreign fun round(x : Float) : Int");
          test_case "several parameters" `Quick
            (program_parses_as
               "(foreign clamp (x : Int, low : Int, high : Int) : Int)"
               "foreign fun clamp(x : Int, low : Int, high : Int) : Int");
          test_case "no parameters" `Quick
            (program_parses_as "(foreign pi () : Float)"
               "foreign fun pi() : Float");
          test_case "a type variable" `Quick
            (program_parses_as "(foreign length (list : List<a>) : Int)"
               "foreign fun length(list : List<a>) : Int");
          test_case "a function type" `Quick
            (program_parses_as
               "(foreign map (list : List<a>, f : ((a) -> b)) : List<b>)"
               "foreign fun map(list : List<a>, f : (a) -> b) : List<b>");
          test_case "a where clause" `Quick
            (program_parses_as
               "(foreign same (a : t, b : t) : Bool where t : Eq)"
               "foreign fun same(a : t, b : t) : Bool where t : Eq");
          test_case "the next declaration starts after the type" `Quick
            (program_parses_as
               "(foreign round (x : Float) : Int) (foreign floor (x : Float) : \
                Int) (half = 1)"
               "foreign fun round(x : Float) : Int\n\
                foreign fun floor(x : Float) : Int\n\
                half = 1");
          test_case "a value after a type that takes no arguments" `Quick
            (program_parses_as
               "(foreign pi () : Float) (tau = (* (call pi) 2.))"
               "foreign fun pi() : Float\ntau = pi() * 2.0f64");
          test_case "a function after a function type" `Quick
            (program_parses_as
               "(foreign adder (n : Int) : ((Int) -> Int)) (fun twice (n) = n)"
               "foreign fun adder(n : Int) : (Int) -> Int\nfun twice(n) = n");
          test_case "among the other declarations" `Quick
            (program_parses_as
               "(module Float [round half]) (type T = T) (foreign round (x : \
                Float) : Int) (half = 1) (fun f () = 2)"
               "module Float exposing (round, half)\n\
                half = 1\n\
                foreign fun round(x : Float) : Int\n\
                type T = T\n\
                fun f() = 2");
          test_case "one after a value that ends in a constructor" `Quick
            (program_parses_as "(foreign pi () : Float) (nothing = None)"
               "nothing = None\nforeign fun pi() : Float");
          test_case "one after a function that ends in a constructor" `Quick
            (program_parses_as
               "(foreign as_int (text : String) : Int) (fun to_int (text) = \
                (if (call int? text) (call Some (call as_int text)) None))"
               "fun to_int(text) = if int?(text) then Some(as_int(text)) else \
                None\n\
                foreign fun as_int(text : String) : Int");
          test_case "one after a type that ends in a constructor without data"
            `Quick
            (program_parses_as
               "(type Colour = Red | Green) (foreign now () : Int)"
               "type Colour = Red | Green\nforeign fun now() : Int");
          test_case "one after a type whose one constructor has no data" `Quick
            (program_parses_as "(type Unit = Unit) (foreign unit () : Unit)"
               "type Unit = Unit\nforeign fun unit() : Unit");
          test_case "one after a type whose last constructor has data" `Quick
            (program_parses_as
               "(type Option<a> = None | Some(a)) (foreign now () : Int)"
               "type Option<a> = None | Some(a)\nforeign fun now() : Int");
          test_case "one with a doc comment after a type" `Quick
            (program_parses_as "(type Unit = Unit) (foreign unit () : Unit)"
               "type Unit = Unit\n## The one value.\nforeign fun unit() : Unit");
          test_case "a value named foreign after a type" `Quick
            (program_parses_as "(type Unit = Unit) (foreign = Unit)"
               "type Unit = Unit\nforeign = Unit");
          test_case "arguments beside a constructor stop at a foreign function"
            `Quick
            (hints "write `Some(1)`" "main = Some 1\nforeign fun now() : Int");
          test_case "foreign is a name anywhere else" `Quick
            (program_parses_as
               "(foreign = 1) (fun f (foreign) = foreign) (main = (call f \
                foreign))"
               "foreign = 1\nfun f(foreign) = foreign\nmain = f(foreign)");
          test_case "a value named foreign, annotated" `Quick
            (program_parses_as "(foreign : Int = 1)" "foreign : Int = 1");
          test_case "where a foreign function is" `Quick test_foreign_locations;
        ] );
      ( "foreign function errors",
        [
          test_case "no name" `Quick
            (fails_with
               "1:13: expected a function name after `foreign fun`, but found \
                `(`"
               "foreign fun (x : Float) : Int");
          test_case "a name in uppercase" `Quick
            (fails_with "1:13: function names start with a lowercase letter"
               "foreign fun Round(x : Float) : Int");
          test_case "no parameter list" `Quick
            (fails_with
               "1:19: expected `(` after the function name `round`, but found \
                `:`"
               "foreign fun round : Int");
          test_case "a parameter without its type" `Quick
            (fails_with
               "1:19: the parameter `x` of the foreign function `round` needs \
                its type"
               "foreign fun round(x) : Int");
          test_case "a parameter without its type gets a hint" `Quick
            (hints
               "a foreign function has no definition for a type to come from: \
                write `x : Type`"
               "foreign fun round(x) : Int");
          test_case "the second parameter without its type" `Quick
            (fails_with
               "1:27: the parameter `b` of the foreign function `same` needs \
                its type"
               "foreign fun same(a : Int, b) : Bool");
          test_case "no return type" `Quick
            (fails_with
               "2:1: expected `:` and what the foreign function `round` \
                returns, but found the name `x`"
               "foreign fun round(x : Float)\nx = 1");
          test_case "no return type at the end of the file" `Quick
            (fails_with
               "1:29: expected `:` and what the foreign function `round` \
                returns, but found the end of the file"
               "foreign fun round(x : Float)");
          test_case "no return type gets a hint" `Quick
            (hints
               "a foreign function has no definition for a type to come from: \
                write `foreign fun round(…) : Type`"
               "foreign fun round(x : Float)");
          test_case "a body" `Quick
            (fails_with "1:36: the foreign function `round` cannot have a body"
               "foreign fun round(x : Float) : Int = 1");
          test_case "a body gets a hint" `Quick
            (hints
               "each backend of the compiler supplies `round`: remove the `=` \
                and what follows it, or declare the function with `fun` alone"
               "foreign fun round(x : Float) : Int = 1");
          test_case "a body after a where clause" `Quick
            (fails_with "1:52: the foreign function `same` cannot have a body"
               "foreign fun same(a : t, b : t) : Bool where t : Eq = a == b");
          test_case "a body and no return type" `Quick
            (fails_with
               "1:30: expected `:` and what the foreign function `round` \
                returns, but found `=`"
               "foreign fun round(x : Float) = 1");
          test_case "foreign in front of a value" `Quick
            (fails_with
               "1:9: expected `=` after `foreign`, but found the name `pi`"
               "foreign pi : Float = 3.14");
          test_case "foreign fun inside a let block" `Quick
            (fails_with "1:12: expected `=` after `foreign`, but found `fun`"
               "main = let foreign fun f(x : Int) : Int in 1");
          test_case "external, as in OCaml" `Quick
            (fails_with
               "1:1: `external` is not a keyword in Midnite; a program cannot \
                declare a function that is defined somewhere else"
               "external fun round(x : Float) : Int\nmain = 1");
          test_case "external gets a hint" `Quick
            (hints
               "a function is defined in Midnite, with `fun name(…) = …`; one \
                that the compiler supplies is a `foreign fun`, which only the \
                standard library declares"
               "external fun round(x : Float) : Int\nmain = 1");
          test_case "external in front of a name" `Quick
            (fails_with
               "1:1: `external` is not a keyword in Midnite; a program cannot \
                declare a function that is defined somewhere else"
               "external round : Float -> Int\nmain = 1");
          test_case "extern, as in Rust" `Quick
            (fails_with
               "1:1: `extern` is not a keyword in Midnite; a program cannot \
                declare a function that is defined somewhere else"
               "extern fun round(x : Float) : Int\nmain = 1");
          test_case "external is a name of a value" `Quick
            (program_parses_as "(external = 1) (extern = 2)"
               "external = 1\nextern = 2");
        ] );
      ( "modules as other languages write them",
        [
          test_case "open, as in OCaml" `Quick
            (fails_with
               "1:1: `open` is not a keyword in Midnite; a module is imported \
                with `import`"
               "open Shape\nmain = 1");
          test_case "open gets a hint" `Quick
            (hints
               "write `import Shape` above the first declaration of the file, \
                and then `Shape.name` for a name of the module"
               "open Shape\nmain = 1");
          test_case "use, as in Rust" `Quick
            (fails_with
               "1:1: `use` is not a keyword in Midnite; a module is imported \
                with `import`"
               "use Shape\nmain = 1");
          test_case "using, as in C#" `Quick
            (fails_with
               "1:1: `using` is not a keyword in Midnite; a module is imported \
                with `import`"
               "using Shape\nmain = 1");
          test_case "require, as in Elixir" `Quick
            (fails_with
               "1:1: `require` is not a keyword in Midnite; a module is \
                imported with `import`"
               "require Shape\nmain = 1");
          test_case "include" `Quick
            (fails_with
               "1:1: `include` is not a keyword in Midnite; a module is \
                imported with `import`"
               "include Shape\nmain = 1");
          test_case "include gets a hint" `Quick
            (hints
               "a module exposes only what it declares; write `import Shape` \
                in each file that uses it"
               "include Shape\nmain = 1");
          test_case "from, as in Python" `Quick
            (fails_with
               "1:1: `from` is not a keyword in Midnite; a module is imported \
                with `import`"
               "from Shape import area\nmain = 1");
          test_case "from gets a hint" `Quick
            (hints "write `import Shape exposing (…)`"
               "from Shape import area\nmain = 1");
          test_case "defmodule, as in Elixir" `Quick
            (fails_with
               "1:1: `defmodule` is not a keyword in Midnite; a module is a \
                file"
               "defmodule Shape do\nend");
          test_case "defmodule gets a hint" `Quick
            (hints
               "the module `Shape` is the file `Shape.nite`, which starts with \
                `module Shape exposing (…)`"
               "defmodule Shape do\nend");
          test_case "pub, as in Rust" `Quick
            (fails_with
               "1:1: `pub` is not a keyword in Midnite; a module exposes the \
                names that its header lists"
               "pub fun f(x) = x");
          test_case "pub gets a hint" `Quick
            (hints
               "leave it out, and list the name in the header of the file: \
                `module Name exposing (…)`"
               "pub fun f(x) = x");
          test_case "public on a type" `Quick
            (fails_with
               "1:1: `public` is not a keyword in Midnite; a module exposes \
                the names that its header lists"
               "public type A = B");
          test_case "export on a value" `Quick
            (fails_with
               "1:1: `export` is not a keyword in Midnite; a module exposes \
                the names that its header lists"
               "export main = 1");
          test_case "private" `Quick
            (fails_with
               "1:1: `private` is not a keyword in Midnite; everything in a \
                module is private unless its header lists it"
               "private fun f(x) = x");
          test_case "private gets a hint" `Quick
            (hints "leave it out" "private fun f(x) = x");
          test_case "opaque type" `Quick
            (fails_with
               "1:1: `opaque` is not a keyword in Midnite; a type is opaque \
                when the header lists it without its constructors"
               "opaque type A = B");
          test_case "opaque type gets a hint" `Quick
            (hints
               "leave it out, and list the type alone in the header, as in \
                `exposing (Name)`; `Name(..)` would expose its constructors \
                too"
               "opaque type A = B");
          test_case "these words are still names" `Quick
            (program_parses_as
               "(open = 1) (use = 2) (include = 3) (from = 4) (pub = 5) \
                (private = 6) (opaque = 7) (export = 8) (foreign = 9)"
               "open = 1 use = 2 include = 3 from = 4 pub = 5 private = 6 \
                opaque = 7 export = 8 foreign = 9");
        ] );
      ( "doc comments",
        [
          test_case "everything that carries one" `Quick
            (documents
               [
                 ("module Shape", [ "Shapes." ]);
                 ("type Shape", [ "A shape."; ""; "It is round." ]);
                 ("foreign fun pi", [ "Nearly 3." ]);
                 ("fun area", [ "The area." ]);
                 ("unit", [ "The smallest one." ]);
               ]
               "## Shapes.\n\
                module Shape exposing (Shape, area, unit)\n\n\
                ## A shape.\n\
                ##\n\
                ## It is round.\n\
                type Shape = Circle(Float)\n\n\
                ## Nearly 3.\n\
                foreign fun pi() : Float\n\n\
                ## The area.\n\
                fun area(shape) = pi()\n\n\
                ## The smallest one.\n\
                unit = Circle(1.0)");
          test_case "a declaration without one" `Quick
            (documents
               [ ("fun inc", [ "One more." ]) ]
               "# Not a doc.\none = 1\n\n## One more.\nfun inc(n) = n + one");
          test_case "it changes nothing else" `Quick
            (program_parses_as
               "(module M [one]) (import Float [round]) (type T = A) (one = 1)"
               "## The module.\n\
                module M exposing (one)\n\
                import Float exposing (round)\n\
                ## The type.\n\
                type T = A\n\
                ## The value.\n\
                one = 1");
          test_case "in a file without a header" `Quick
            (documents
               [ ("main", [ "What this prints." ]) ]
               "## What this prints.\nmain = 1");
          test_case "main and a private name" `Quick
            (documents
               [ ("fun helper", [ "Private." ]); ("main", [ "Run." ]) ]
               "module M exposing (main)\n\
                ## Private.\n\
                fun helper() = 1\n\
                ## Run.\n\
                main = helper()");
          test_case "after any indentation" `Quick
            (documents [ ("one", [ "One." ]) ] "    ## One.\n  one = 1");
          test_case "the one after a type belongs to what follows" `Quick
            (documents
               [ ("one", [ "One." ]) ]
               "type T = A | B\n## One.\none = 1");
          test_case "the one after a value belongs to what follows" `Quick
            (documents
               [ ("fun two", [ "Two." ]) ]
               "one = 1 + 2\n## Two.\nfun two() = 2");
          test_case "a `#` comment above it" `Quick
            (documents
               [ ("one", [ "One." ]) ]
               "# For whoever reads the code.\n## One.\none = 1");
          test_case "lines that end with a carriage return" `Quick
            (documents
               [ ("one", [ "One."; ""; "More." ]) ]
               "## One.\r\n##\r\n## More.\r\none = 1");
          test_case "three hashes are a comment" `Quick
            (documents [] "### One.\n\none = 1");
          test_case "where it is" `Quick test_doc_locations;
          test_case "its text and its summary" `Quick test_doc_text;
          test_case "its tags are not part of the text" `Quick test_doc_tags;
          test_case "deprecation is independent of stability" `Quick
            test_doc_deprecation;
        ] );
      ( "what a doc comment holds",
        [
          test_case "prose alone" `Quick
            (has_parts [ "prose: One.||More." ] "## One.\n##\n## More.\none = 1");
          test_case "a code block" `Quick
            (has_parts
               [ "prose: One.|"; "code: one == 1|two == 2"; "prose: |More." ]
               "## One.\n\
                ##\n\
                ## ```\n\
                ## one == 1\n\
                ## two == 2\n\
                ## ```\n\
                ##\n\
                ## More.\n\
                one = 1");
          test_case "a block that says what it holds" `Quick
            (has_parts
               [ "prose: One."; "code midnite: fun f() = 1" ]
               "## One.\n## ```midnite\n## fun f() = 1\n## ```\none = 1");
          test_case "a longer fence, closed by one as long" `Quick
            (has_parts
               [ "prose: One."; "code: ```|inside|```" ]
               "## One.\n## ````\n## ```\n## inside\n## ```\n## ````\none = 1");
          test_case "a fence of tildes" `Quick
            (has_parts
               [ "prose: One."; "code text: ```" ]
               "## One.\n## ~~~text\n## ```\n## ~~~\none = 1");
          test_case "an indented fence" `Quick
            (has_parts
               [ "prose: - One:"; "code:     inside" ]
               "## - One:\n##   ```\n##     inside\n##   ```\none = 1");
          test_case "code between backticks on one line is prose" `Quick
            (has_parts
               [ "prose: One: ```x``` and|```y```" ]
               "## One: ```x``` and\n## ```y```\none = 1");
          test_case "a tag in a code block is code" `Quick
            (has_parts
               [ "prose: One."; "code elixir: @doc \"x\"" ]
               "## One.\n## ```elixir\n## @doc \"x\"\n## ```\none = 1");
          test_case "an `@` that starts no tag" `Quick
            (has_parts
               [ "prose: One.|@ the start|@Ada wrote it| @since is indented" ]
               "## One.\n\
                ## @ the start\n\
                ## @Ada wrote it\n\
                ##  @since is indented\n\
                one = 1");
        ] );
      ( "examples in a doc comment",
        [
          test_case "one to a line" `Quick
            (has_examples
               [ [ "one == 1" ]; [ "one + one == 2" ] ]
               "## One.\n\
                ##\n\
                ## ```\n\
                ## one == 1\n\
                ## one + one == 2\n\
                ## ```\n\
                one = 1");
          test_case "tags after the block leave the examples alone" `Quick
            (has_examples
               [ [ "one == 1" ]; [ "one"; "  < 2" ] ]
               "## One.\n\
                ## ```\n\
                ## one == 1\n\
                ## one\n\
                ##   < 2\n\
                ## ```\n\
                ##\n\
                ## @stability stable\n\
                ## @since 1.0.0\n\
                one = 1");
          test_case "a doc comment without any" `Quick
            (has_examples [] "## One, as in `one == 1`.\none = 1");
          test_case "a line that starts with a blank goes on" `Quick
            (has_examples
               [ [ "List.map(["; "  one,"; "\t]) == []" ]; [ "one == 1" ] ]
               "## One.\n\
                ## ```\n\
                ## List.map([\n\
                ##   one,\n\
                ## \t]) == []\n\
                ## one == 1\n\
                ## ```\n\
                one = 1");
          test_case "an empty line means nothing" `Quick
            (has_examples
               [ [ "one =="; "  1" ]; [ "one == 1" ] ]
               "## One.\n\
                ## ```\n\
                ##\n\
                ## one ==\n\
                ##\n\
                ##   1\n\
                ##\n\
                ## one == 1\n\
                ## ```\n\
                one = 1");
          test_case "a block that says what it holds has none" `Quick
            (has_examples [ [ "one == 1" ] ]
               "## One.\n\
                ## ```midnite\n\
                ## fun two() = 2\n\
                ## ```\n\
                ## ```text\n\
                ## 1\n\
                ## ```\n\
                ## ```\n\
                ## one == 1\n\
                ## ```\n\
                one = 1");
          test_case "every block of the doc comment" `Quick
            (has_examples
               [ [ "one == 1" ]; [ "one < 2" ] ]
               "## One.\n\
                ## ```\n\
                ## one == 1\n\
                ## ```\n\
                ## And then:\n\
                ## ~~~\n\
                ## one < 2\n\
                ## ~~~\n\
                one = 1");
          test_case "a block that is indented, as in a list" `Quick
            (has_examples
               [ [ "one == 1" ]; [ "one <"; "  2" ] ]
               "## - One:\n\
                ##   ```\n\
                ##   one == 1\n\
                ##   one <\n\
                ##     2\n\
                ##   ```\n\
                one = 1");
          test_case "less indented than its block" `Quick
            (has_examples [ [ "one == 1" ] ]
               "## - One:\n##   ```\n## one == 1\n##   ```\none = 1");
          test_case "where an example is" `Quick test_example_locations;
          test_case "a multiline string in an example" `Quick
            test_multiline_example;
          test_case "a line that goes on with nothing" `Quick
            (example_fails_with
               "4:4: this line goes on with an example, and no example is \
                above it"
               "## One.\n##\n## ```\n##   one == 1\n## ```\none = 1");
          test_case "a line that goes on with nothing gets a hint" `Quick
            (example_hints
               "an example starts at the start of its line, and a line that \
                starts with a blank goes on with the example above it; remove \
                the blanks in front of this one"
               "## One.\n##\n## ```\n##   one == 1\n## ```\none = 1");
          test_case "no example goes on from another block" `Quick
            (example_fails_with
               "6:4: this line goes on with an example, and no example is \
                above it"
               "## One.\n\
                ## ```\n\
                ## one == 1\n\
                ## ```\n\
                ## ```\n\
                ##   and one < 2\n\
                ## ```\n\
                one = 1");
          test_case "a mistake in an example is where it is written" `Quick
            (example_fails_with
               "4:10: `!=` is not an operator in Midnite; write `/=` instead"
               "## Two.\n##\n##   ```\n##   two != one\n##   ```\ntwo = 2");
          test_case "an example that ends too soon" `Quick
            (example_fails_with
               "4:13: expected `)` to close this `(`, but found the end of the \
                example"
               "## One.\n##\n## ```\n## one == (1\n## ```\none = 1");
          test_case "an example that goes on at the start of a line" `Quick
            (example_fails_with
               "4:16: expected an expression, but found the end of the example"
               "## One.\n\
                ##\n\
                ## ```\n\
                ## List.length(\n\
                ## [one]) == 1\n\
                ## ```\n\
                one = 1");
          test_case "two examples on a line" `Quick
            (example_fails_with
               "4:13: expected the end of the expression, but found the name \
                `one`"
               "## One.\n##\n## ```\n## one == 1 one == 1\n## ```\none = 1");
          test_case "a declaration is no example" `Quick
            (example_fails_with
               "4:8: expected the end of the expression, but found `=`"
               "## One.\n##\n## ```\n## two = 2\n## ```\none = 1");
        ] );
      ( "doc comment errors",
        [
          test_case "no space after the hashes" `Quick
            (fails_with
               "1:1: a space follows the `##` of a doc comment; write `## …`, \
                or `#` alone for a comment that is not one"
               "##One.\none = 1");
          test_case "the lexer's message has no hint" `Quick
            (has_no_hint "##One.\none = 1");
          test_case "after code on a line" `Quick
            (fails_with "1:9: a doc comment stands on lines of its own"
               "one = 1 ## one\ntwo = 2");
          test_case "after code on a line gets a hint" `Quick
            (hints
               "move it to the line above the declaration it documents, or \
                write one `#` for a comment after code"
               "one = 1 ## one\ntwo = 2");
          test_case "after code on the last line" `Quick
            (fails_with "1:9: a doc comment stands on lines of its own"
               "one = 1 ## one");
          test_case "at the end of a file" `Quick
            (fails_with
               "3:1: this doc comment documents nothing: the file ends after it"
               "one = 1\n\n## The end.\n");
          test_case "at the end of a file gets a hint" `Quick
            (hints
               "a doc comment stands directly above the declaration it \
                documents; a comment that is not a doc starts with one `#`"
               "one = 1\n\n## The end.\n");
          test_case "in a file with nothing else" `Quick
            (fails_with
               "1:1: this doc comment documents nothing: the file ends after it"
               "## All there is.");
          test_case "an empty line below it" `Quick
            (fails_with
               "1:1: this doc comment is not directly above a declaration"
               "## One.\n\none = 1");
          test_case "an empty line below it gets a hint" `Quick
            (hints
               "no empty line and no `#` comment comes between a doc comment \
                and what it documents; remove the line after this one, or \
                start its lines with one `#`"
               "## One.\n\none = 1");
          test_case "a `#` comment below it" `Quick
            (fails_with
               "1:1: this doc comment is not directly above a declaration"
               "## One.\n# A note.\none = 1");
          test_case "a declaration that was commented out" `Quick
            (fails_with
               "1:1: this doc comment is not directly above a declaration"
               "## Zero.\n# zero = 0\n\n## One.\none = 1");
          test_case "two above one declaration" `Quick
            (fails_with
               "1:1: this doc comment is not directly above a declaration"
               "## One.\n\n## Really.\none = 1");
          test_case "an empty line in the middle of one" `Quick
            (fails_with
               "2:1: this doc comment is not directly above a declaration"
               "one = 1\n## Two.\n\n## More.\ntwo = 2");
          test_case "an empty line above a header" `Quick
            (fails_with
               "1:1: this doc comment is not directly above a declaration"
               "## The module.\n\nmodule M exposing (one)\none = 1");
          test_case "above an import" `Quick
            (fails_with "1:1: an `import` has no doc comment"
               "## For rounding.\nimport Float exposing (round)\none = 1");
          test_case "above an import gets a hint" `Quick
            (hints
               "the doc comment of a module stands directly above its header, \
                `module … exposing (…)`; a comment about an import starts with \
                one `#`"
               "## For rounding.\nimport Float exposing (round)\none = 1");
          test_case "between a header and an import" `Quick
            (fails_with "2:1: an `import` has no doc comment"
               "module M exposing (one)\n\
                ## The module.\n\
                import Float exposing (round)\n\
                one = 1");
          test_case "above a value of a let" `Quick
            (fails_with "3:5: a declaration of a `let` block has no doc comment"
               "main =\n  let\n    ## One.\n    one = 1\n  in\n  one");
          test_case "above a value of a let gets a hint" `Quick
            (hints
               "a doc comment is for what a file declares at its top level; \
                start this one with one `#`"
               "main =\n  let\n    ## One.\n    one = 1\n  in\n  one");
          test_case "above a fun of a let" `Quick
            (fails_with "4:5: a declaration of a `let` block has no doc comment"
               "main =\n\
               \  let\n\
               \    one = 1\n\
               \    ## One more.\n\
               \    fun inc(n) = n + one\n\
               \  in\n\
               \  inc(1)");
          test_case "above a pattern of a let" `Quick
            (fails_with "3:5: a declaration of a `let` block has no doc comment"
               "main =\n\
               \  let\n\
               \    ## The two.\n\
               \    Pair(a, b) = Pair(1, 2)\n\
               \  in\n\
               \  a + b");
          test_case "above the `in` of a let" `Quick
            (fails_with "4:3: this doc comment is not above a declaration"
               "main =\n  let\n    one = 1\n  ## Now the body.\n  in\n  one");
          test_case "inside an expression" `Quick
            (fails_with "3:3: this doc comment is not above a declaration"
               "main =\n  1 +\n  ## two\n  2");
          test_case "inside an expression gets a hint" `Quick
            (hints
               "a doc comment documents a module, a type, a function or a \
                top-level value, and stands directly above it; a comment \
                anywhere else starts with one `#`"
               "main =\n  1 +\n  ## two\n  2");
          test_case "after the `=` of a declaration" `Quick
            (fails_with "2:3: this doc comment is not above a declaration"
               "main =\n  ## The answer.\n  42");
          test_case "above an argument" `Quick
            (fails_with "3:3: this doc comment is not above a declaration"
               "main = f(\n  1,\n  ## two\n  2)");
          test_case "above a parameter" `Quick
            (fails_with "2:3: this doc comment is not above a declaration"
               "fun f(\n  ## The number.\n  n) = n");
          test_case "above a branch" `Quick
            (fails_with "3:3: this doc comment is not above a declaration"
               "fun f(n) =\n\
               \  match n with\n\
               \  ## Nothing.\n\
               \  | 0 -> 0\n\
               \  | _ -> 1\n\
               \  end");
          test_case "above the first constructor" `Quick
            (fails_with "2:3: a constructor has no doc comment of its own yet"
               "type Shape =\n  ## A circle.\n  Circle(Float)");
          test_case "above a constructor gets a hint" `Quick
            (hints
               "say it in the doc comment of `type Shape`, or start this one \
                with one `#`"
               "type Shape =\n  ## A circle.\n  Circle(Float)");
          test_case "above the `|` of the first constructor" `Quick
            (fails_with "2:3: a constructor has no doc comment of its own yet"
               "type Shape =\n\
               \  ## A circle.\n\
               \  | Circle(Float)\n\
               \  | Square(Float)");
          test_case "above the `|` of a constructor" `Quick
            (fails_with "3:3: a constructor has no doc comment of its own yet"
               "type Shape =\n\
               \  Circle(Float)\n\
               \  ## A square.\n\
               \  | Square(Float)");
          test_case "between a `|` and its constructor" `Quick
            (fails_with "4:5: a constructor has no doc comment of its own yet"
               "type Shape =\n\
               \  Circle(Float)\n\
               \  |\n\
               \    ## A square.\n\
               \    Square(Float)");
          test_case "above a field" `Quick
            (fails_with "2:3: a field has no doc comment of its own yet"
               "type Point = Point(\n  ## Across.\n  x : Float,\n  y : Float)");
          test_case "above a field gets a hint" `Quick
            (hints
               "say it in the doc comment of `type Point`, or start this one \
                with one `#`"
               "type Point = Point(\n  ## Across.\n  x : Float,\n  y : Float)");
          test_case "above data without a name" `Quick
            (fails_with "3:3: a field has no doc comment of its own yet"
               "type Pair = Pair(\n  Int,\n  ## The other.\n  Int)");
          test_case "no text" `Quick
            (fails_with "1:1: this doc comment has no text" "##\none = 1");
          test_case "no text gets a hint" `Quick
            (hints
               "the first line of a doc comment is a sentence that sums up \
                what it documents"
               "##\none = 1");
          test_case "no text on several lines" `Quick
            (fails_with "1:1: this doc comment has no text" "##\n##  \none = 1");
          test_case "an empty first line" `Quick
            (fails_with
               "1:1: a doc comment starts with text, and the first line of \
                this one is empty"
               "##\n## One.\none = 1");
          test_case "an empty first line gets a hint" `Quick
            (hints
               "the first paragraph of a doc comment is its summary; remove \
                the empty line"
               "##\n## One.\none = 1");
          test_case "an empty last line" `Quick
            (fails_with
               "2:1: a doc comment ends with text, and the last line of this \
                one is empty"
               "## One.\n##\none = 1");
          test_case "an empty last line gets a hint" `Quick
            (hints "remove the empty line" "## One.\n##\none = 1");
          test_case "tags alone are not a doc comment" `Quick
            (fails_with "1:4: a doc comment needs text before its tags"
               "## @since 0.1.0\none = 1");
          test_case "text after a tag" `Quick
            (fails_with
               "3:4: only tags can follow the first tag of a doc comment"
               "## One.\n## @stability stable\n## More.\none = 1");
          test_case "a fence after a tag" `Quick
            (hints "move the tags below all the text and examples"
               "## One.\n## @since 0.1.0\n## ```\n## one == 1\n## ```\none = 1");
          test_case "two versions" `Quick
            (fails_with "4:4: this doc comment has two `@since` tags"
               "## One.\n\
                ## @since 1.0.0\n\
                ## @stability stable\n\
                ## @since 2.0.0\n\
                one = 1");
          test_case "a repeated stability points back to the first" `Quick
            (hints
               ~related:("test.nite:2:4", "the first `@stability` is here")
               "keep just one of them"
               "## One.\n## @stability stable\n## @stability stable\none = 1");
          test_case "a missing version" `Quick
            (fails_with "2:4: `@since` needs a version number"
               "## One.\n## @since\none = 1");
          test_case "a version has three decimal components" `Quick (fun () ->
              List.iter
                (fun value ->
                  fails_with "2:11: `@since` needs a version number"
                    ("## One.\n## @since " ^ value ^ "\none = 1")
                    ())
                [ "0.1"; "1.2.3.4"; "0..0"; "1.02.3"; "v1.2.3"; "1.2.3 more" ]);
          test_case "omitting stability is not an empty tag" `Quick
            (fails_with "2:4: `@stability` needs `stable` or `experimental`"
               "## One.\n## @stability\none = 1");
          test_case "unknown stability" `Quick
            (fails_with "2:15: `@stability` needs `stable` or `experimental`"
               "## One.\n## @stability beta\none = 1");
          test_case "a module can't declare stability" `Quick
            (fails_with
               "3:4: `@stability` belongs on a declaration, not a module"
               "## Numbers.\n\
                ## @since 0.1.0\n\
                ## @stability stable\n\
                module N exposing (one)\n\
                one = 1");
          test_case "where to put a module's stability tag" `Quick
            (hints
               "put this tag in the doc comment of each declaration it \
                describes"
               "## Numbers.\n\
                ## @stability experimental\n\
                module N exposing (one)\n\
                one = 1");
          test_case "only suggest tags allowed on a module" `Quick
            (hints
               "use `@since` or `@deprecated`; put backticks around a name \
                that is part of the text"
               "## Numbers.\n## @see one\nmodule N exposing (one)\none = 1");
          test_case "a missing deprecation version" `Quick
            (fails_with "2:4: `@deprecated` needs a version number"
               "## One.\n## @deprecated\none = 1");
          test_case "a malformed deprecation version" `Quick
            (fails_with "2:16: `@deprecated` needs a version number"
               "## One.\n## @deprecated 1.02.0 Use two.\none = 1");
          test_case "a deprecation needs advice" `Quick
            (hints "say what to use instead or why there is no replacement"
               "## One.\n## @deprecated 1.1.0\none = 1");
          test_case "a repeated deprecation points back to the first" `Quick
            (hints
               ~related:("test.nite:2:4", "the first `@deprecated` is here")
               "keep just one of them"
               "## One.\n\
                ## @deprecated 1.1.0 Use two.\n\
                ## @deprecated 1.2.0 Use three.\n\
                one = 1");
          test_case "deprecation cannot precede introduction" `Quick
            (hints
               ~related:("test.nite:3:4", "this is when the name was introduced")
               "give the same version as `@since` or a later one"
               "## One.\n\
                ## @deprecated 1.9.0 Use two.\n\
                ## @since 1.10.0\n\
                one = 1");
          test_case "migration advice is Markdown" `Quick
            (fails_with
               "2:26: the type `List<a>` in this doc comment is not between \
                backticks"
               "## One.\n## @deprecated 1.0.0 Use List<a>.\none = 1");
          test_case "a hint for unknown tags" `Quick
            (hints
               "use `@stability`, `@since` or `@deprecated`; put backticks \
                around a name that is part of the text"
               "## One.\n## @see two\none = 1");
          test_case "an unknown tag after a code block" `Quick
            (fails_with "5:4: `@see_also2` is not a doc comment tag"
               "## One.\n\
                ## ```\n\
                ## one == 1\n\
                ## ```\n\
                ## @see_also2 two\n\
                one = 1");
          test_case "a code block that is not closed" `Quick
            (fails_with
               "3:4: the code block that starts on this line is not closed"
               "## One.\n##\n## ```\n## one == 1\none = 1");
          test_case "a code block that is not closed gets a hint" `Quick
            (hints
               "a code block in a doc comment ends with a line of three \
                backticks"
               "## One.\n##\n## ```\n## one == 1\none = 1");
          test_case "a fence that is too short to close" `Quick
            (fails_with
               "2:4: the code block that starts on this line is not closed"
               "## One.\n## ````\n## one == 1\n## ```\none = 1");
          test_case "a fence of another kind does not close" `Quick
            (fails_with
               "2:4: the code block that starts on this line is not closed"
               "## One.\n## ```\n## one == 1\n## ~~~\none = 1");
          test_case "a type that is not between backticks" `Quick
            (fails_with
               "1:12: the type `List<a>` in this doc comment is not between \
                backticks"
               "## Gives a List<a>.\none = 1");
          test_case "a type that is not between backticks gets a hint" `Quick
            (hints
               "Markdown takes a `<` and what follows it for HTML, which a \
                page of the reference leaves out; put backticks around the \
                type"
               "## Gives a List<a>.\none = 1");
          test_case "a type with several arguments" `Quick
            (fails_with
               "2:6: the type `Map<String, List<(a) -> b>>` in this doc \
                comment is not between backticks"
               "## One.\n## A Map<String, List<(a) -> b>> of them.\none = 1");
          test_case "a type of another module" `Quick
            (fails_with
               "1:4: the type `Shape.Shape<a>` in this doc comment is not \
                between backticks"
               "## Shape.Shape<a>, as it is.\none = 1");
          test_case "a type after text that is not ASCII" `Quick
            (fails_with
               "1:7: the type `Option<Int>` in this doc comment is not between \
                backticks"
               "## é… Option<Int>\none = 1");
          test_case "a type after a code span" `Quick
            (fails_with
               "1:19: the type `List<b>` in this doc comment is not between \
                backticks"
               "## A `List<a>`, a List<b>.\none = 1");
          test_case "a type that is not closed" `Quick
            (fails_with
               "1:4: the type `List<a` in this doc comment is not between \
                backticks"
               "## List<a is open.\none = 1");
          test_case "a type between backticks" `Quick
            (documents
               [ ("one", [ "A `List<a>` and an ``Option<Int>``." ]) ]
               "## A `List<a>` and an ``Option<Int>``.\none = 1");
          test_case "a type between backticks on two lines" `Quick
            (documents
               [ ("one", [ "A `Pair<a,"; "b>` of them." ]) ]
               "## A `Pair<a,\n## b>` of them.\none = 1");
          test_case "a type in a code block" `Quick
            (documents
               [ ("one", [ "One."; ""; "```text"; "List<a>"; "```" ]) ]
               "## One.\n##\n## ```text\n## List<a>\n## ```\none = 1");
          test_case "a comparison in the text" `Quick
            (documents
               [ ("one", [ "Whether A < B, or `a<b`, or a<b, or A <b>." ]) ]
               "## Whether A < B, or `a<b`, or a<b, or A <b>.\none = 1");
          test_case "a capitalised name in front of a number" `Quick
            (documents
               [ ("one", [ "Holds when N<10 and N<=M." ]) ]
               "## Holds when N<10 and N<=M.\none = 1");
          test_case "the place comes before the text" `Quick
            (fails_with
               "1:1: this doc comment is not directly above a declaration"
               "##\n\none = 1");
          test_case "in an expression on its own" `Quick (fun () ->
              match
                Parser.parse_expression ~filename:"test.nite" "1 +\n## two\n2"
              with
              | Ok _ -> fail "a doc comment in an expression was accepted"
              | Error diagnostic ->
                  check string "message"
                    "this doc comment is not above a declaration"
                    diagnostic.message);
        ] );
      ( "locations",
        [
          test_case "spans cover the whole node" `Quick test_locations;
          test_case "identifier tokens exclude parentheses" `Quick
            test_name_locations;
          test_case "an fn runs to the end of its body" `Quick test_fn_location;
          test_case "a list covers its brackets and a string its quotes" `Quick
            test_list_and_string_locations;
        ] );
    ]
