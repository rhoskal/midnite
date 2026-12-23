module Blocking = struct
  type 'a t = 'a

  let return = Fun.id
  let raise = raise

  module O = struct
    let ( let* ) x f = f x
    let ( let+ ) x f = f x
  end
end

module Stream =
  Lsp.Io.Make
    (Blocking)
    (struct
      type input = in_channel * string option ref
      type output = out_channel

      let read_line (channel, _) = In_channel.input_line channel

      let read_exactly (channel, body) length =
        let text = In_channel.really_input_string channel length in
        body := text;
        text

      let write channel parts =
        List.iter (output_string channel) parts;
        flush channel
    end)

let write = Stream.write

(* Some clients send [params: null] for shutdown and exit. Jsonrpc requires
   an object, an array or no field at all. Keep just this frame so we can
   retry that case without changing or decoding normal messages twice. *)
let read channel =
  let body = ref None in
  try Stream.read (channel, body)
  with Jsonrpc.Json.Of_json (_, `Null) as exn -> (
    match Option.map Yojson.Safe.from_string !body with
    | Some (`Assoc fields) when List.assoc_opt "params" fields = Some `Null ->
        Some
          (Jsonrpc.Packet.t_of_yojson
             (`Assoc (List.remove_assoc "params" fields)))
    | _ -> raise exn)
