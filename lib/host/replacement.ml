open Directory

external edit_at : Unix.file_descr -> string -> Unix.file_descr
  = "midnite_edit_at"

external same_attributes : Unix.file_descr -> Unix.file_descr -> bool
  = "midnite_same_attributes"

external replace_at :
  Unix.file_descr ->
  string ->
  Unix.file_descr ->
  string ->
  Unix.file_descr ->
  bool = "midnite_replace_at"

type source = {
  directory : string;
  parent : int * int;
  name : string;
  info : Unix.stats;
  text : string;
}

type staged = {
  original : source;
  temporary : string;
  held : Unix.file_descr;
  saved : Unix.stats;
  contents : string;
  live : bool ref;
}

exception Changed
exception Protected of string

let id (s : Unix.stats) = (s.st_dev, s.st_ino)
let identity source = id source.info
let contents source = source.text
let require ok = if not ok then raise Changed

let regular fd =
  let s = Unix.fstat fd in
  require (s.st_kind = S_REG && s.st_nlink = 1);
  s

let unchanged before fd =
  let now = regular fd in
  (* Reading can change atime. All the other fields must agree. *)
  require ({ now with st_atime = before.Unix.st_atime } = before)

let read path =
  let directory = Filename.dirname path and name = Filename.basename path in
  with_existing directory @@ fun dir ->
  let parent = id (Unix.fstat dir) in
  using (file_at dir name Read) @@ fun fd ->
  let info = regular fd in
  let text = read_all fd in
  unchanged info fd;
  { directory; parent; name; info; text }

let current source run =
  if source.info.st_perm land 0o200 = 0 then
    raise (Protected "the file is read-only");
  if
    source.info.st_uid <> Unix.geteuid ()
    || source.info.st_perm land 0o7000 <> 0
  then raise (Protected "the file has another owner or special permissions");
  with_existing source.directory @@ fun dir ->
  require (id (Unix.fstat dir) = source.parent);
  using (edit_at dir source.name) @@ fun fd ->
  unchanged source.info fd;
  require (read_all fd = source.text);
  unchanged source.info fd;
  run dir fd

let attributes original temporary =
  if not (same_attributes original temporary) then
    raise
      (Protected "cannot safely preserve access controls or extended attributes")

let random = lazy (Random.State.make_self_init ())

let rec fresh dir =
  let bits = Random.State.bits64 (Lazy.force random) in
  let name = Printf.sprintf ".midnite-fmt-%016Lx" bits in
  match file_at dir name Create with
  | fd -> (name, fd)
  | exception Unix.Unix_error (EEXIST, _, _) -> fresh dir

let with_staged original contents run =
  with_existing original.directory @@ fun dir ->
  require (id (Unix.fstat dir) = original.parent);
  let temporary, writer = fresh dir in
  (* Pin the identity with a separate reader. This lets us check close errors
     on the writing descriptor before publishing and clean up by identity. *)
  let held =
    try
      let made = regular writer in
      require (made.st_uid = original.info.st_uid && made.st_perm land 0o077 = 0);
      Unix.fchmod writer 0o600;
      let reader = file_at dir temporary Read in
      try
        require (id (regular reader) = id made);
        reader
      with exn ->
        Unix.close reader;
        raise exn
    with exn ->
      discard_at dir temporary writer;
      Unix.close writer;
      raise exn
  in
  using held @@ fun held ->
  let live = ref true in
  Fun.protect ~finally:(fun () ->
      if !live then discard_at dir temporary held;
      live := false)
  @@ fun () ->
  using writer (fun writer ->
      current original (fun _ fd -> attributes fd held);
      write_all writer contents;
      if (Unix.fstat writer).st_gid <> original.info.st_gid then
        Unix.fchown writer (-1) original.info.st_gid;
      Unix.fchmod writer original.info.st_perm;
      Unix.fsync writer);
  let saved = regular held in
  require
    (saved.st_uid = original.info.st_uid
    && saved.st_gid = original.info.st_gid
    && saved.st_perm = original.info.st_perm);
  run { original; temporary; held; saved; contents; live }

let recheck staged run =
  require !(staged.live);
  current staged.original @@ fun dir fd ->
  using (file_at dir staged.temporary Read) @@ fun reader ->
  unchanged staged.saved reader;
  require (read_all reader = staged.contents);
  unchanged staged.saved reader;
  attributes fd reader;
  unchanged staged.original.info fd;
  run dir fd

let check staged = recheck staged (fun _ _ -> ())

let publish staged =
  recheck staged @@ fun dir fd ->
  require (replace_at dir staged.original.name fd staged.temporary staged.held);
  staged.live := false
