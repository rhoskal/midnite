type pattern =
  | Anything
  | Number of int64
  | Text of string
  | Character of Uchar.t
  | Constructed of string * pattern list

type siblings = string -> (string * int) list

let empty_list = "[]"
let cons = "::"

(* The work is done on rows of patterns: a row matches a list of values when
   each pattern matches the value in its place. A match starts as one row of
   one pattern per branch, and taking a constructor apart replaces a value by
   its arguments, which makes the rows wider. All the rows are as wide as the
   list of values. *)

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
          if name = constructor then Some (arguments @ rest) else None
      | Anything, rest -> Some (anything arity @ rest)
      | (Number _ | Text _ | Character _), _ -> None)
    rows

(* The rows that can still match when the first value is the one that
   [literal] stands for, a [Number], a [Text] or a [Character], without that
   value. *)
let specialize_literal literal rows =
  List.filter_map
    (fun row ->
      match first_of row with
      | ((Number _ | Text _ | Character _) as other), rest ->
          if other = literal then Some rest else None
      | Anything, rest -> Some rest
      | Constructed _, _ -> None)
    rows

(* The rows that match whatever the first value is, without that value. *)
let default rows =
  List.filter_map
    (fun row ->
      match first_of row with
      | Anything, rest -> Some rest
      | (Number _ | Text _ | Character _ | Constructed _), _ -> None)
    rows

(* The constructors that the first patterns of [rows] name, and the numbers,
   strings and characters. *)
let named rows =
  List.fold_left
    (fun (constructors, literals) row ->
      match first_of row with
      | Constructed (name, _), _ ->
          ( (if List.mem name constructors then constructors
             else name :: constructors),
            literals )
      | ((Number _ | Text _ | Character _) as literal), _ ->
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

(* Whether some list of values is matched by [row] and by none of [rows]. *)
let rec useful ~siblings rows row =
  match row with
  | [] -> rows = []
  | Constructed (name, arguments) :: rest ->
      useful ~siblings
        (specialize name (List.length arguments) rows)
        (arguments @ rest)
  | ((Number _ | Text _ | Character _) as literal) :: rest ->
      useful ~siblings (specialize_literal literal rows) rest
  | Anything :: rest -> (
      match constructors ~siblings rows with
      | Some (all, None) ->
          (* Every constructor is named, so a value that gets through has to
             get through for one of them. *)
          List.exists
            (fun (name, arity) ->
              useful ~siblings
                (specialize name arity rows)
                (anything arity @ rest))
            all
      | Some (_, Some _) | None ->
          (* Some value starts with none of what the rows name: a constructor
             that is left out or, since no list of them is complete, another
             number, another string or another character. Only the rows that
             take anything can stop it. *)
          useful ~siblings (default rows) rest)

(* A list of [width] values that no row matches, as patterns. *)
let rec uncovered ~siblings rows width =
  if width = 0 then if rows = [] then Some [] else None
  else
    match constructors ~siblings rows with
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
                 (specialize name arity rows)
                 (arity + width - 1)))
          all
    | Some (_, Some (name, arity)) ->
        Option.map
          (fun rest -> Constructed (name, anything arity) :: rest)
          (uncovered ~siblings (default rows) (width - 1))
    | None ->
        let first =
          match snd (named rows) with
          | [] -> Anything
          | Text _ :: _ as texts ->
              (* The empty string, or else the shortest run of the letter [a]
                 that no row names. *)
              let rec unused candidate =
                if List.mem (Text candidate) texts then unused (candidate ^ "a")
                else candidate
              in
              Text (unused "")
          | Character _ :: _ as characters ->
              (* The first letter from [a] on that no row names. *)
              let rec unused candidate =
                if List.mem (Character candidate) characters then
                  unused (Uchar.succ candidate)
                else candidate
              in
              Character (unused (Uchar.of_char 'a'))
          | numbers ->
              (* The smallest number from zero up that no row names. *)
              let rec unused candidate =
                if List.mem (Number candidate) numbers then
                  unused (Int64.succ candidate)
                else candidate
              in
              Number (unused 0L)
        in
        Option.map
          (fun rest -> first :: rest)
          (uncovered ~siblings (default rows) (width - 1))

let missing ~siblings patterns =
  match
    uncovered ~siblings (List.map (fun pattern -> [ pattern ]) patterns) 1
  with
  | Some [ example ] -> Some example
  | Some _ -> invalid_arg "Coverage: an example of the wrong width"
  | None -> None

let unreachable ~siblings ~earlier pattern =
  not
    (useful ~siblings
       (List.map (fun pattern -> [ pattern ]) earlier)
       [ pattern ])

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
