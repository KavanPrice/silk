let read_packet conn =
  try
    let r = conn.Transport.reader in
    let b = Eio.Buf_read.uint8 r in
    let pt = match Packet_type.packet_type_of_int ((b lsr 4) land 0xF) with
      | Ok pt -> pt
      | Error _ -> failwith "invalid packet type"
    in
    let flags = match Flags.parse_fixed_header_flags pt (b land 0xF) with
      | Ok f -> f
      | Error _ -> failwith "invalid flags"
    in
    let rl = Transport.read_remaining_length r in
    let fh = { Packet.packet_type = pt; flags; remaining_length = rl } in
    let body_str = Eio.Buf_read.take rl r in
    match Angstrom.parse_string ~consume:All (Parser.body fh) body_str with
    | Ok (vh, p) -> Ok { Packet.fixed_header = fh; variable_header = vh; payload = p }
    | Error e -> Error e
  with
  | Failure msg -> Error msg
  | End_of_file -> Error "connection closed"

let write_packet conn pkt =
  conn.Transport.write (Encoder.packet pkt)
