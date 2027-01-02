type pattern =
  | Anything
  | Number of int64
  | Text of string
  | Character of Uchar.t
  | Prefix of string
  | Constructed of string * pattern list

type siblings = string -> (string * int) list

let empty_list = "[]"
let cons = "::"

(* The work is done on rows of patterns: a row matches a list of values when
   each pattern matches the value in its place. A match starts as one row of
   one pattern per branch, and taking a constructor apart replaces a value by
   its arguments, which makes the rows wider.

   Omit trailing wildcards in the rows already matched. An empty row then
   covers every remaining column: no need to try e.g. all combinations of
   a dozen Bools. Keep the full width of the pattern we are testing. *)
let prepend pattern rest =
  match (pattern, rest) with Anything, [] -> [] | _ -> pattern :: rest

let row pattern = prepend pattern []
let anything count = List.init count (fun _ -> Anything)

let first_of row =
  match row with
  | first :: rest -> (first, rest)
  | [] -> invalid_arg "Coverage: a row that is too short"

(* The rows that can still match when the first value is built with
   [constructor], which takes [arity] arguments. That value is replaced by its
   arguments. *)
let specialize constructor arity rows =
  List.filter_map
    (fun row ->
      match first_of row with
      | Constructed (name, arguments), rest ->
          if name = constructor then
            Some (List.fold_right prepend arguments rest)
          else None
      | Anything, rest -> Some (anything arity @ rest)
      | (Number _ | Text _ | Character _ | Prefix _), _ -> None)
    rows

(* The rows that can still match when the first value is the one that
   [literal] stands for, a [Number], a [Text] or a [Character], without that
   value. A [Text] is also matched by a [Prefix] that it starts with. *)
let specialize_literal literal rows =
  List.filter_map
    (fun row ->
      match (first_of row, literal) with
      | (Prefix start, rest), Text text ->
          if String.starts_with ~prefix:start text then Some rest else None
      | (Prefix _, _), _ -> None
      | (((Number _ | Text _ | Character _) as other), rest), _ ->
          if other = literal then Some rest else None
      | (Anything, rest), _ -> Some rest
      | (Constructed _, _), _ -> None)
    rows

(* The rows that match every [String] that starts with [start], without that
   value: the ones that take anything, and a [Prefix] that [start] starts
   with. Among the strings that start with [start], fewest rows match one that
   goes on with a character that no row names, and these are the rows that
   match that one. *)
let specialize_prefix start rows =
  List.filter_map
    (fun row ->
      match first_of row with
      | Prefix shorter, rest ->
          if String.starts_with ~prefix:shorter start then Some rest else None
      | Anything, rest -> Some rest
      | (Number _ | Text _ | Character _ | Constructed _), _ -> None)
    rows

(* The rows that match whatever the first value is, without that value. *)
let default rows =
  List.filter_map
    (fun row ->
      match first_of row with
      | Anything, rest -> Some rest
      | (Number _ | Text _ | Character _ | Prefix _ | Constructed _), _ -> None)
    rows

(* The constructors that the first patterns of [rows] name, and the numbers,
   strings, starts of strings and characters. *)
let named rows =
  List.fold_left
    (fun (constructors, literals) row ->
      match first_of row with
      | Constructed (name, _), _ ->
          ( (if List.mem name constructors then constructors
             else name :: constructors),
            literals )
      | ((Number _ | Text _ | Character _ | Prefix _) as literal), _ ->
          (constructors, literal :: literals)
      | Anything, _ -> (constructors, literals))
    ([], []) rows

(* Every constructor of the type that the first patterns of [rows] are about,
   and the one among them that no row names, if there is one. Without any
   constructor in the rows there is nothing to go by: the type is not known
   here, and it does not have to be, because every row takes any value. *)
let constructors ~(siblings : siblings) rows =
  match fst (named rows) with
  | [] -> None
  | one :: _ as used ->
      let all = siblings one in
      Some (all, List.find_opt (fun (name, _) -> not (List.mem name used)) all)

module Columns = Map.Make (Int)
module Names = Set.Make (String)

(* Flags(_, ..., On) covers the entire On case, independently of the
   preceding flags. Before branching, check whether rows like this already
   cover the query on a later argument. Scan only arguments [opened] since
   the last split. An empty query stands for all wildcards. *)
let covered_argument ~siblings ~opened rows query =
  let rec add i columns = function
    | Anything :: rest when i + 1 < opened -> add (i + 1) columns rest
    | [ Constructed (name, fields) ]
      when i > 0 && List.for_all (( = ) Anything) fields ->
        Columns.update i
          (function
            | None -> Some (Names.singleton name)
            | Some names -> Some (Names.add name names))
          columns
    | _ -> columns
  in
  let covered i names =
    match List.nth_opt query i with
    | Some (Constructed (name, _)) -> Names.mem name names
    | _ ->
        List.for_all
          (fun (name, _) -> Names.mem name names)
          (siblings (Names.choose names))
  in
  Columns.exists covered (List.fold_left (add 0) Columns.empty rows)

(* Taking apart the only constructor doesn't split the search, so later
   columns are still unscanned. After a real split, scan only new fields. *)
let opened_after ~remaining constructors arity =
  match constructors with [ _ ] -> arity + remaining | _ -> arity

(* Whether some list of values is matched by [row] and by none of [rows]. *)
let rec useful ~siblings ?(opened = 0) rows row =
  let remaining = max 0 (opened - 1) in
  match row with
  | [] -> rows = []
  | _ when List.exists List.is_empty rows -> false
  | Constructed (name, arguments) :: rest ->
      let arity = List.length arguments in
      useful ~siblings ~opened:(arity + remaining)
        (specialize name arity rows)
        (arguments @ rest)
  | ((Number _ | Text _ | Character _) as literal) :: rest ->
      useful ~siblings ~opened:remaining (specialize_literal literal rows) rest
  | Prefix start :: rest ->
      useful ~siblings ~opened:remaining (specialize_prefix start rows) rest
  | Anything :: rest -> (
      match constructors ~siblings rows with
      | Some (_ :: _ :: _, None)
        when opened > 1 && covered_argument ~siblings ~opened rows row ->
          false
      | Some (all, None) ->
          (* Every constructor is named, so a value that gets through has to
             get through for one of them. *)
          List.exists
            (fun (name, arity) ->
              useful ~siblings
                ~opened:(opened_after ~remaining all arity)
                (specialize name arity rows)
                (anything arity @ rest))
            all
      | Some (_, Some _) | None ->
          (* Some value starts with none of what the rows name: a constructor
             that is left out or, since no list of them is complete, another
             number, another string or another character. A string can start
             with none of what the rows say one starts with, too. Only the
             rows that take anything can stop it. *)
          useful ~siblings ~opened:remaining (default rows) rest)

(* A dense run of literals can rule out one candidate per branch. Don't
   search the whole column again for each candidate. *)
let unused literals make next first =
  let used = Hashtbl.create 16 in
  List.iter (fun literal -> Hashtbl.replace used literal ()) literals;
  let rec find candidate =
    let literal = make candidate in
    if Hashtbl.mem used literal then find (next candidate) else literal
  in
  find first

(* A list of [width] values that no row matches, as patterns. *)
let rec uncovered ~siblings ?(opened = 0) rows width =
  let remaining = max 0 (opened - 1) in
  if List.exists List.is_empty rows then None
  else if width = 0 then Some []
  else
    match constructors ~siblings rows with
    | Some (_ :: _ :: _, None)
      when opened > 1 && covered_argument ~siblings ~opened rows [] ->
        None
    | Some (all, None) ->
        List.find_map
          (fun (name, arity) ->
            Option.map
              (fun found ->
                let arguments =
                  List.filteri (fun index _ -> index < arity) found
                in
                let rest = List.filteri (fun index _ -> index >= arity) found in
                Constructed (name, arguments) :: rest)
              (uncovered ~siblings
                 ~opened:(opened_after ~remaining all arity)
                 (specialize name arity rows)
                 (arity + width - 1)))
          all
    | Some (_, Some (name, arity)) ->
        Option.map
          (fun rest -> Constructed (name, anything arity) :: rest)
          (uncovered ~siblings ~opened:remaining (default rows) (width - 1))
    | None ->
        let first =
          match snd (named rows) with
          | [] -> Anything
          | (Text _ | Prefix _) :: _ as texts ->
              (* The empty string, which starts with nothing that a row can
                 name, or else the shortest run of one letter that no row
                 names: the first letter from [a] on that no row has a string
                 start with. *)
              let start = function
                | Prefix s ->
                    Some (Uchar.utf_decode_uchar (String.get_utf_8_uchar s 0))
                | _ -> None
              in
              let letter = Buffer.create 4 in
              Buffer.add_utf_8_uchar letter
                (unused
                   (List.filter_map start texts)
                   Fun.id Uchar.succ (Uchar.of_char 'a'));
              let letter = Buffer.contents letter in
              unused texts (fun s -> Text s) (fun s -> s ^ letter) ""
          | Character _ :: _ as characters ->
              (* The first letter from [a] on that no row names. *)
              unused characters
                (fun c -> Character c)
                Uchar.succ (Uchar.of_char 'a')
          | numbers ->
              (* The smallest number from zero up that no row names. *)
              unused numbers (fun n -> Number n) Int64.succ 0L
        in
        Option.map
          (fun rest -> first :: rest)
          (uncovered ~siblings ~opened:remaining (default rows) (width - 1))

let missing ~siblings patterns =
  match uncovered ~siblings (List.map row patterns) 1 with
  | Some [ example ] -> Some example
  | Some _ -> invalid_arg "Coverage: an example of the wrong width"
  | None -> None

let unreachable ~siblings ~earlier pattern =
  not (useful ~siblings (List.map row earlier) [ pattern ])

type 'a shadow = Duplicate of 'a | Covered_by of 'a | Together
type 'a problem = Unreachable of 'a * 'a shadow | Missing of pattern

(* Only on failure do we need to find the first single branch that hides
   this one, if any. Keep source order even for overlapping string prefixes. *)
let shadow ~siblings earlier pattern =
  let hides (_, other) = unreachable ~siblings ~earlier:[ other ] pattern in
  match List.find_opt hides (List.rev earlier) with
  | Some (at, other) ->
      if unreachable ~siblings ~earlier:[ pattern ] other then Duplicate at
      else Covered_by at
  | None -> Together

(* Keep disjoint prefixes. Strings starting with [prefix] are consecutive
   in lexical order, so only the last prefix at or before [text] can match.
   A new, shorter prefix replaces all the longer ones it covers. Each can
   be removed only once. *)
module Prefixes = Set.Make (String)

let prefixed prefixes text =
  match
    Prefixes.find_last_opt
      (fun start -> String.compare start text <= 0)
      prefixes
  with
  | Some prefix -> String.starts_with ~prefix text
  | None -> false

let rec add_prefix prefixes prefix =
  match
    Prefixes.find_first_opt
      (fun start -> String.compare start prefix >= 0)
      prefixes
  with
  | Some start when String.starts_with ~prefix start ->
      add_prefix (Prefixes.remove start prefixes) prefix
  | _ -> Prefixes.add prefix prefixes

let check_match ~siblings branches =
  (* A top-level literal can only hide the same literal. A prefix can hide
     strings and longer prefixes. Neither can hide a catch-all. Nested
     literals must stay in the matrix with the rest of their row. *)
  let literals = lazy (Hashtbl.create 16) in
  let rec scan rows prefixes earlier = function
    | [] ->
        Option.map
          (fun p -> Missing p)
          (missing ~siblings (List.rev_map snd earlier))
    | ((at, pattern) as branch) :: rest -> (
        let hidden () =
          Some (Unreachable (at, shadow ~siblings earlier pattern))
        in
        let next rows prefixes = scan rows prefixes (branch :: earlier) rest in
        if rows <> [] && not (useful ~siblings rows [ pattern ]) then hidden ()
        else
          match pattern with
          | (Text text | Prefix text) when prefixed prefixes text -> hidden ()
          | Prefix start -> next rows (add_prefix prefixes start)
          | Number _ | Character _ | Text _ ->
              let literals = Lazy.force literals in
              if Hashtbl.mem literals pattern then hidden ()
              else (
                Hashtbl.add literals pattern ();
                next rows prefixes)
          | Anything when rest = [] -> None
          | Anything | Constructed _ -> next (row pattern :: rows) prefixes)
  in
  scan [] Prefixes.empty [] branches

(* The patterns for the elements at the front of the list that [pattern]
   matches, and the pattern for the list that is left after them. *)
let rec front found pattern =
  match pattern with
  | Constructed (name, [ first; rest ]) when name = cons ->
      front (first :: found) rest
  | _ -> (List.rev found, pattern)

let rec to_string pattern =
  match pattern with
  | Anything -> "_"
  | Number number -> Int64.to_string number
  | Text text -> Frontend.Token.string_literal text
  | Character character -> Frontend.Token.char_literal character
  | Prefix start ->
      Printf.sprintf "%s <> _" (Frontend.Token.string_literal start)
  | Constructed (name, [ _; _ ]) when name = cons -> (
      match front [] pattern with
      | elements, Constructed (name, []) when name = empty_list ->
          (* Every element is accounted for. *)
          Printf.sprintf "[%s]"
            (String.concat ", " (List.map to_string elements))
      | elements, rest ->
          (* [::] groups from the right, so only an element that is itself
             written with [::] needs parentheses. *)
          let element pattern =
            match front [] pattern with
            | _ :: _, rest when rest <> Constructed (empty_list, []) ->
                Printf.sprintf "(%s)" (to_string pattern)
            | _ -> to_string pattern
          in
          String.concat " :: " (List.map element elements @ [ to_string rest ]))
  | Constructed (name, []) -> name
  | Constructed (name, arguments) ->
      Printf.sprintf "%s(%s)" name
        (String.concat ", " (List.map to_string arguments))
