type parse_error = Invalid_flags of string
type qos = QoS0 | QoS1 | QoS2
type publish_flags = { dup : bool; qos : qos; retain : bool }
type fixed_header_flags = Publish of publish_flags | Reserved

type retain_handling = Send_on_subscribe | Send_on_new_subscribe | Never_send

type subscribe_options = {
  qos : qos;
  no_local : bool;
  retain_as_published : bool;
  retain_handling : retain_handling;
}

let parse_fixed_header_flags packet_type flags =
  match packet_type with
  | Packet_type.PUBLISH -> (
      let dup = flags land 0b1000 <> 0 in
      let qos_bits = (flags land 0b0110) lsr 1 in
      let retain = flags land 0b0001 <> 0 in
      match qos_bits with
      | 0 -> Ok (Publish { dup; qos = QoS0; retain })
      | 1 -> Ok (Publish { dup; qos = QoS1; retain })
      | 2 -> Ok (Publish { dup; qos = QoS2; retain })
      | _ -> Error (Invalid_flags "QoS bits set to reserved value 0b11"))
  | Packet_type.PUBREL | Packet_type.SUBSCRIBE | Packet_type.UNSUBSCRIBE ->
      if flags = 0b0010 then Ok Reserved
      else
        Error
          (Invalid_flags (Printf.sprintf "expected flags 0b0010, got %d" flags))
  | Packet_type.CONNECT | Packet_type.CONNACK | Packet_type.PUBACK
  | Packet_type.PUBREC | Packet_type.PUBCOMP | Packet_type.SUBACK
  | Packet_type.UNSUBACK | Packet_type.PINGREQ | Packet_type.PINGRESP
  | Packet_type.DISCONNECT | Packet_type.AUTH ->
      if flags = 0b0000 then Ok Reserved
      else
        Error
          (Invalid_flags (Printf.sprintf "expected flags 0b0000, got %d" flags))
  | Packet_type.RESERVED ->
      Error (Invalid_flags "RESERVED is not a valid packet type")

let int_of_fixed_header_flags packet_type = function
  | Publish { dup; qos; retain } ->
    let dup_bit = if dup then 0b1000 else 0 in
    let qos_bits = (match qos with QoS0 -> 0 | QoS1 -> 1 | QoS2 -> 2) lsl 1 in
    let retain_bit = if retain then 0b0001 else 0 in
    dup_bit lor qos_bits lor retain_bit
  | Reserved -> (
    match packet_type with
    | Packet_type.PUBREL | Packet_type.SUBSCRIBE | Packet_type.UNSUBSCRIBE -> 0b0010
    | _ -> 0b0000)

let subscribe_options_byte opts =
  let qos_bits = match opts.qos with QoS0 -> 0 | QoS1 -> 1 | QoS2 -> 2 in
  let no_local_bit = if opts.no_local then 0b0100 else 0 in
  let rap_bit = if opts.retain_as_published then 0b1000 else 0 in
  let rh_bits = (match opts.retain_handling with
    | Send_on_subscribe -> 0 | Send_on_new_subscribe -> 1 | Never_send -> 2) lsl 4 in
  qos_bits lor no_local_bit lor rap_bit lor rh_bits

let parse_subscribe_options b =
  let qos = match b land 0x03 with 1 -> QoS1 | 2 -> QoS2 | _ -> QoS0 in
  let no_local = b land 0x04 <> 0 in
  let retain_as_published = b land 0x08 <> 0 in
  let retain_handling = match (b lsr 4) land 0x03 with
    | 1 -> Send_on_new_subscribe | 2 -> Never_send | _ -> Send_on_subscribe
  in
  { qos; no_local; retain_as_published; retain_handling }
