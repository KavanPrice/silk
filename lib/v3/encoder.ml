let uint8 buf b = Buffer.add_char buf (Char.chr b)

let uint16_be buf n =
  uint8 buf (n lsr 8);
  uint8 buf (n land 0xFF)

let mqtt_string buf s =
  uint16_be buf (String.length s);
  Buffer.add_string buf s

let remaining_length buf n =
  let rec loop n =
    let byte = n land 0x7F in
    let rest = n lsr 7 in
    if rest = 0 then uint8 buf byte
    else (uint8 buf (byte lor 0x80); loop rest)
  in
  loop n

let variable_header buf = function
  | Packet.Connack_header _ -> ()
  | Packet.Connect_header { keepalive; connect_flags } ->
    mqtt_string buf "MQTT";
    uint8 buf 4;
    uint8 buf connect_flags;
    uint16_be buf keepalive
  | Packet.Publish_header { topic; packet_id } ->
    mqtt_string buf topic;
    Option.iter (uint16_be buf) packet_id
  | Packet.Packet_id id -> uint16_be buf id
  | Packet.No_variable_header -> ()

let qos_byte = function Flags.QoS0 -> 0 | Flags.QoS1 -> 1 | Flags.QoS2 -> 2

let payload buf = function
  | Payload.Connect_payload cp ->
    mqtt_string buf cp.client_id;
    Option.iter
      (fun w ->
        mqtt_string buf w.Payload.topic;
        mqtt_string buf w.Payload.message)
      cp.will;
    Option.iter (mqtt_string buf) cp.username;
    Option.iter (mqtt_string buf) cp.password
  | Payload.Publish_payload p -> Option.iter (Buffer.add_string buf) p
  | Payload.Subscribe_payload filters ->
    List.iter
      (fun (topic, qos) -> mqtt_string buf topic; uint8 buf (qos_byte qos))
      filters
  | Payload.Suback_payload codes ->
    List.iter
      (fun code ->
        uint8 buf
          (match code with
          | Payload.Success q -> qos_byte q
          | Payload.Failure -> 0x80))
      codes
  | Payload.Unsubscribe_payload topics -> List.iter (mqtt_string buf) topics
  | Payload.No_payload -> ()

let packet pkt =
  let body = Buffer.create 64 in
  variable_header body pkt.Packet.variable_header;
  payload body pkt.Packet.payload;
  let buf = Buffer.create (2 + Buffer.length body) in
  let pt = pkt.Packet.fixed_header.packet_type in
  let type_bits = Packet_type.int_of_packet_type pt lsl 4 in
  let flag_bits = Flags.int_of_fixed_header_flags pt pkt.Packet.fixed_header.flags in
  uint8 buf (type_bits lor flag_bits);
  remaining_length buf (Buffer.length body);
  Buffer.add_buffer buf body;
  Buffer.contents buf
