type t = {
  reader : Eio.Buf_read.t;
  write : string -> unit;
}

let read_remaining_length r =
  let rec loop acc mul =
    let b = Eio.Buf_read.uint8 r in
    let acc' = acc + (b land 0x7F) * mul in
    if b land 0x80 = 0 then acc'
    else loop acc' (mul * 128)
  in
  loop 0 1

let read_packet conn =
  try
    let r = conn.reader in
    let b = Eio.Buf_read.uint8 r in
    let pt = match Packet_type.packet_type_of_int ((b lsr 4) land 0xF) with
      | Ok pt -> pt
      | Error _ -> failwith "invalid packet type"
    in
    let flags = match Flags.parse_fixed_header_flags pt (b land 0xF) with
      | Ok f -> f
      | Error _ -> failwith "invalid flags"
    in
    let rl = read_remaining_length r in
    let fh = { Packet.packet_type = pt; flags; remaining_length = rl } in
    let body_str = Eio.Buf_read.take rl r in
    match Angstrom.parse_string ~consume:All (Parser.body fh) body_str with
    | Ok (vh, p) -> Ok { Packet.fixed_header = fh; variable_header = vh; payload = p }
    | Error e -> Error e
  with
  | Failure msg -> Error msg
  | End_of_file -> Error "connection closed"

let write_packet conn pkt =
  conn.write (Encoder.packet pkt)

let connect ~sw ?tls net host port =
  let addrs = Eio.Net.getaddrinfo_stream net host in
  match addrs with
  | [] -> failwith ("cannot resolve " ^ host)
  | addr :: _ ->
    let socket = Eio.Net.connect ~sw net addr in
    match tls with
    | Some true ->
      Mirage_crypto_rng_unix.use_default ();
      let authenticator =
        match Ca_certs.authenticator () with
        | Ok a -> a
        | Error (`Msg m) -> failwith ("TLS CA certs: " ^ m)
      in
      let host_sni =
        match Domain_name.of_string host with
        | Ok n -> (match Domain_name.host n with Ok h -> Some h | Error _ -> None)
        | Error _ -> None
      in
      let tls_config =
        match Tls.Config.client ~authenticator ?peer_name:host_sni () with
        | Ok c -> c
        | Error (`Msg m) -> failwith ("TLS config: " ^ m)
      in
      let flow = Tls_eio.client_of_flow tls_config ?host:host_sni socket in
      let reader = Eio.Buf_read.of_flow ~max_size:max_int flow in
      let write s = Eio.Flow.write flow [ Cstruct.of_string s ] in
      { reader; write }
    | _ ->
      let reader = Eio.Buf_read.of_flow ~max_size:max_int socket in
      let write s = Eio.Flow.write socket [ Cstruct.of_string s ] in
      { reader; write }
