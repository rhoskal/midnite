type t = { package : Package_id.t option; name : string }

let make ?package name = { package; name }
let name id = id.name

(* No module name contains a colon and no package component contains a dot. *)
let key id =
  match id.package with
  | None -> id.name
  | Some package -> Package_id.to_string package ^ ":" ^ id.name

let member id name = key id ^ "." ^ name
let dependency ~root id = Option.is_some id.package && id.package <> root
