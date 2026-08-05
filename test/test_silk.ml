let parse s = Angstrom.parse_string ~consume:Angstrom.Consume.All Silk.Parser.packet s

let () =
  (* PINGREQ: type=12, flags=0, remaining_length=0 *)
  (match parse "\xc0\x00" with
   | Ok p -> assert (p.Silk.Packet.fixed_header.packet_type = Silk.Packet_type.PINGREQ)
   | Error e -> failwith e);

  (* PUBLISH QoS0, topic="foo/bar", payload="test" *)
  (match parse "\x30\x0d\x00\x07foo/bartest" with
   | Ok p ->
     (match p.Silk.Packet.variable_header with
      | Silk.Packet.Publish_header h -> assert (h.topic = "foo/bar")
      | _ -> assert false);
     (match p.Silk.Packet.payload with
      | Silk.Payload.Publish_payload (Some s) -> assert (s = "test")
      | _ -> assert false)
   | Error e -> failwith e);

  (* CONNECT, no will/username/password, client_id="test", keepalive=60 *)
  (match parse "\x10\x10\x00\x04MQTT\x04\x00\x00\x3c\x00\x04test" with
   | Ok p ->
     assert (p.Silk.Packet.fixed_header.packet_type = Silk.Packet_type.CONNECT);
     (match p.Silk.Packet.payload with
      | Silk.Payload.Connect_payload cp ->
        assert (cp.client_id = "test");
        assert (cp.will = None);
        assert (cp.username = None)
      | _ -> assert false)
   | Error e -> failwith e);

  (* round-trip: encode then parse gives back the same packet *)
  (match parse "\x30\x0d\x00\x07foo/bartest" with
   | Ok p -> assert (parse (Silk.Encoder.packet p) = Ok p)
   | Error e -> failwith e)
