open Angstrom

let lift = function Ok v -> return v | Error _ -> fail "parse error"

let uint16_be =
  any_uint8 >>= fun hi ->
  any_uint8 >>| fun lo ->
  (hi lsl 8) lor lo

let mqtt_string = uint16_be >>= fun len -> take len

let remaining_length =
  let rec loop acc mul =
    any_uint8 >>= fun b ->
    let acc' = acc + (b land 0x7F) * mul in
    if b land 0x80 = 0 then return acc'
    else if mul > 128 * 128 * 128 then fail "malformed remaining length"
    else loop acc' (mul * 128)
  in
  loop 0 1

let fixed_header =
  any_uint8 >>= fun b ->
  lift (Packet_type.packet_type_of_int ((b lsr 4) land 0xF)) >>= fun pt ->
  lift (Flags.parse_fixed_header_flags pt (b land 0xF)) >>= fun flags ->
  remaining_length >>| fun rl ->
  { Packet.packet_type = pt; flags; remaining_length = rl }

let variable_header (fh : Packet.fixed_header) =
  match fh.packet_type with
  | Packet_type.CONNECT ->
    mqtt_string >>= fun name ->
    (if name = "MQTT" then return () else fail "invalid protocol name") >>= fun () ->
    any_uint8 >>= fun level ->
    (if level = 5 then return () else fail "invalid protocol level") >>= fun () ->
    any_uint8 >>= fun connect_flags ->
    uint16_be >>= fun keepalive ->
    Properties.parser >>| fun properties ->
    Packet.Connect_header { keepalive; connect_flags; properties }
  | Packet_type.CONNACK ->
    any_uint8 >>= fun ack_flags ->
    any_uint8 >>= fun reason_code ->
    Properties.parser >>| fun properties ->
    Packet.Connack_header {
      session_present = ack_flags land 0x01 <> 0;
      reason_code;
      properties;
    }
  | Packet_type.PUBLISH ->
    let qos = match fh.flags with Flags.Publish pf -> pf.qos | Flags.Reserved -> Flags.QoS0 in
    mqtt_string >>= fun topic ->
    (match qos with
     | Flags.QoS0 -> return None
     | _ -> uint16_be >>| fun id -> Some id) >>= fun packet_id ->
    Properties.parser >>| fun properties ->
    Packet.Publish_header { topic; packet_id; properties }
  | Packet_type.PUBACK | Packet_type.PUBREC | Packet_type.PUBREL | Packet_type.PUBCOMP ->
    uint16_be >>= fun packet_id ->
    (* reason code and properties are optional when remaining_length = 2 *)
    (if fh.remaining_length = 2 then return (0, Properties.empty)
     else
       any_uint8 >>= fun reason_code ->
       Properties.parser >>| fun properties ->
       (reason_code, properties)) >>| fun (reason_code, properties) ->
    Packet.Ack_header { packet_id; reason_code; properties }
  | Packet_type.SUBSCRIBE | Packet_type.SUBACK
  | Packet_type.UNSUBSCRIBE | Packet_type.UNSUBACK ->
    uint16_be >>= fun packet_id ->
    Properties.parser >>| fun properties ->
    Packet.Packet_id_header { packet_id; properties }
  | Packet_type.DISCONNECT ->
    (* reason code and properties are optional when remaining_length = 0 *)
    (if fh.remaining_length = 0 then return (0, Properties.empty)
     else
       any_uint8 >>= fun reason_code ->
       Properties.parser >>| fun properties ->
       (reason_code, properties)) >>| fun (reason_code, properties) ->
    Packet.Disconnect_header { reason_code; properties }
  | Packet_type.AUTH ->
    any_uint8 >>= fun reason_code ->
    Properties.parser >>| fun properties ->
    Packet.Auth_header { reason_code; properties }
  | Packet_type.PINGREQ | Packet_type.PINGRESP | Packet_type.RESERVED ->
    return Packet.No_variable_header

let suback_reason_code =
  any_uint8 >>= function
  | 0x00 -> return Payload.Granted_qos0
  | 0x01 -> return Payload.Granted_qos1
  | 0x02 -> return Payload.Granted_qos2
  | 0x87 -> return Payload.Not_authorized
  | 0x8F -> return Payload.Topic_filter_invalid
  | 0xA1 -> return Payload.Subscription_ids_not_supported
  | _    -> return (Payload.Unspecified_failure : Payload.suback_reason_code)

let unsuback_reason_code =
  any_uint8 >>= function
  | 0x00 -> return Payload.Success
  | 0x11 -> return Payload.No_subscription_found
  | _    -> return Payload.Unspecified_failure

let payload (fh : Packet.fixed_header) (vh : Packet.variable_header) =
  match fh.packet_type with
  | Packet_type.CONNECT ->
    let cf = match vh with Packet.Connect_header h -> h.connect_flags | _ -> 0 in
    let has_will = cf land 0x04 <> 0 in
    let will_qos = match (cf lsr 3) land 0x03 with 1 -> Flags.QoS1 | 2 -> Flags.QoS2 | _ -> Flags.QoS0 in
    let will_retain = cf land 0x20 <> 0 in
    let has_username = cf land 0x80 <> 0 in
    let has_password = cf land 0x40 <> 0 in
    mqtt_string >>= fun client_id ->
    (if has_will then
       Properties.parser >>= fun properties ->
       mqtt_string >>= fun topic ->
       mqtt_string >>| fun message ->
       Some { Payload.topic; message; qos = will_qos; retain = will_retain; properties }
     else return None) >>= fun will ->
    (if has_username then mqtt_string >>| Option.some else return None) >>= fun username ->
    (if has_password then mqtt_string >>| Option.some else return None) >>| fun password ->
    Payload.Connect_payload { Payload.client_id; will; username; password }
  | Packet_type.PUBLISH ->
    let topic, packet_id, props_len =
      match vh with
      | Packet.Publish_header h ->
        let pl = Properties.encode h.properties |> String.length in
        h.topic, h.packet_id, pl
      | _ -> "", None, 1
    in
    let vhlen = 2 + String.length topic + (if packet_id = None then 0 else 2) + props_len in
    let plen = fh.remaining_length - vhlen in
    if plen <= 0 then return (Payload.Publish_payload None)
    else take plen >>| fun s -> Payload.Publish_payload (Some s)
  | Packet_type.SUBSCRIBE ->
    many
      (mqtt_string >>= fun topic ->
       any_uint8 >>| fun b ->
       (topic, Flags.parse_subscribe_options b))
    >>| fun filters -> Payload.Subscribe_payload filters
  | Packet_type.SUBACK -> many suback_reason_code >>| fun codes -> Payload.Suback_payload codes
  | Packet_type.UNSUBSCRIBE -> many mqtt_string >>| fun topics -> Payload.Unsubscribe_payload topics
  | Packet_type.UNSUBACK -> many unsuback_reason_code >>| fun codes -> Payload.Unsuback_payload codes
  | _ -> return Payload.No_payload

let body fh =
  variable_header fh >>= fun vh ->
  payload fh vh >>| fun p -> (vh, p)

let packet =
  fixed_header >>= fun fh ->
  variable_header fh >>= fun vh ->
  payload fh vh >>| fun p ->
  { Packet.fixed_header = fh; variable_header = vh; payload = p }
