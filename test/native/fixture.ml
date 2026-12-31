open Frontend
open Semantics

let get = function
  | Ok value -> value
  | Error (d : Common.Diagnostics.t) -> failwith d.message

let definition ~path ~source name =
  let library = Standard_library.modules in
  let files =
    { Loader.read = (fun _ -> Error "missing"); list = (fun _ -> []) }
  in
  let files = get (Loader.load ~library ~path ~source ~files) in
  let program = get (Type_checker.check_program ~library files) in
  let entry = List.hd (List.rev program.modules) in
  let fn = List.find (fun d -> (Ast.decl_name d).node = name) entry.functions in
  Ordered.lower entry.core fn

type chain = Last | Sum | Rolling | Taper | Holes

let chain shape n =
  let name =
    match shape with
    | Last -> "last"
    | Sum -> "sum"
    | Rolling -> "rolling"
    | Taper -> "taper"
    | Holes -> "holes"
  in
  let text = Buffer.create (32 * n) in
  let print fmt = Printf.bprintf text fmt in
  let sum step =
    List.init n (fun i -> Printf.sprintf "x%d" (step * (i + 1)))
    |> String.concat " + "
  in
  print "fun %s(f : (Int) uses e -> Int, x0) = let\n" name;
  for i = 1 to if shape = Holes then 2 * n else n do
    print "  x%d = f(x%d" i (i - 1);
    if shape = Rolling && i >= 3 then print " + x%d" (i - 2);
    print ")\n"
  done;
  (match shape with
  | Last -> print "in x%d" n
  | Sum -> print "in %s" (sum 1)
  | Rolling -> print "in x%d + x%d" (n - 1) n
  | Taper ->
      print "  y0 = %s\n" (sum 1);
      for i = 1 to n do
        print "  y%d = f(y%d)\n" i (i - 1)
      done;
      print "in y%d" n
  | Holes ->
      (* Consume odd values one by one, keeping all the even ones. *)
      print "  y1 = f(x1)\n";
      for i = 2 to n do
        print "  y%d = f(x%d + y%d)\n" i ((2 * i) - 1) (i - 1)
      done;
      print "in %s + y%d" (sum 2) n);
  print "\nmain = 0\n";
  definition ~path:"main.nite" ~source:(Buffer.contents text) name
