open Angstrom

type t = {
  payload_format_indicator : int option;
  message_expiry_interval : int32 option;
  content_type : string option;
  response_topic : string option;
  correlation_data : string option;
  subscription_identifiers : int list;
  session_expiry_interval : int32 option;
  assigned_client_identifier : string option;
  server_keep_alive : int option;
  authentication_method : string option;
  authentication_data : string option;
  request_problem_information : bool option;
  will_delay_interval : int32 option;
  request_response_information : bool option;
  response_information : string option;
  server_reference : string option;
  reason_string : string option;
  receive_maximum : int option;
  topic_alias_maximum : int option;
  topic_alias : int option;
  maximum_qos : int option;
  retain_available : bool option;
  user_properties : (string * string) list;
  maximum_packet_size : int32 option;
  wildcard_subscription_available : bool option;
  subscription_identifier_available : bool option;
  shared_subscription_available : bool option;
}

let empty = {
  payload_format_indicator = None;
  message_expiry_interval = None;
  content_type = None;
  response_topic = None;
  correlation_data = None;
  subscription_identifiers = [];
  session_expiry_interval = None;
  assigned_client_identifier = None;
  server_keep_alive = None;
  authentication_method = None;
  authentication_data = None;
  request_problem_information = None;
  will_delay_interval = None;
  request_response_information = None;
  response_information = None;
  server_reference = None;
  reason_string = None;
  receive_maximum = None;
  topic_alias_maximum = None;
  topic_alias = None;
  maximum_qos = None;
  retain_available = None;
  user_properties = [];
  maximum_packet_size = None;
  wildcard_subscription_available = None;
  subscription_identifier_available = None;
  shared_subscription_available = None;
}

(* --- Parser --- *)

let varint =
  let rec loop acc mul =
    any_uint8 >>= fun b ->
    let acc' = acc + (b land 0x7F) * mul in
    if b land 0x80 = 0 then return acc'
    else loop acc' (mul * 128)
  in
  loop 0 1

let utf8_string =
  any_uint8 >>= fun hi ->
  any_uint8 >>= fun lo ->
  take ((hi lsl 8) lor lo)

let binary_data = utf8_string

let uint16_be =
  any_uint8 >>= fun hi ->
  any_uint8 >>| fun lo ->
  (hi lsl 8) lor lo

let int32_be =
  any_uint8 >>= fun b3 ->
  any_uint8 >>= fun b2 ->
  any_uint8 >>= fun b1 ->
  any_uint8 >>| fun b0 ->
  Int32.(logor (logor (logor
    (shift_left (of_int b3) 24)
    (shift_left (of_int b2) 16))
    (shift_left (of_int b1) 8))
    (of_int b0))

let rec parse_one props =
  any_uint8 >>= function
  | 0x01 -> any_uint8 >>= fun v -> parse_one { props with payload_format_indicator = Some v }
  | 0x02 -> int32_be >>= fun v -> parse_one { props with message_expiry_interval = Some v }
  | 0x03 -> utf8_string >>= fun v -> parse_one { props with content_type = Some v }
  | 0x08 -> utf8_string >>= fun v -> parse_one { props with response_topic = Some v }
  | 0x09 -> binary_data >>= fun v -> parse_one { props with correlation_data = Some v }
  | 0x0B -> varint >>= fun v -> parse_one { props with subscription_identifiers = v :: props.subscription_identifiers }
  | 0x11 -> int32_be >>= fun v -> parse_one { props with session_expiry_interval = Some v }
  | 0x12 -> utf8_string >>= fun v -> parse_one { props with assigned_client_identifier = Some v }
  | 0x13 -> uint16_be >>= fun v -> parse_one { props with server_keep_alive = Some v }
  | 0x15 -> utf8_string >>= fun v -> parse_one { props with authentication_method = Some v }
  | 0x16 -> binary_data >>= fun v -> parse_one { props with authentication_data = Some v }
  | 0x17 -> any_uint8 >>= fun v -> parse_one { props with request_problem_information = Some (v <> 0) }
  | 0x18 -> int32_be >>= fun v -> parse_one { props with will_delay_interval = Some v }
  | 0x19 -> any_uint8 >>= fun v -> parse_one { props with request_response_information = Some (v <> 0) }
  | 0x1A -> utf8_string >>= fun v -> parse_one { props with response_information = Some v }
  | 0x1C -> utf8_string >>= fun v -> parse_one { props with server_reference = Some v }
  | 0x1F -> utf8_string >>= fun v -> parse_one { props with reason_string = Some v }
  | 0x21 -> uint16_be >>= fun v -> parse_one { props with receive_maximum = Some v }
  | 0x22 -> uint16_be >>= fun v -> parse_one { props with topic_alias_maximum = Some v }
  | 0x23 -> uint16_be >>= fun v -> parse_one { props with topic_alias = Some v }
  | 0x24 -> any_uint8 >>= fun v -> parse_one { props with maximum_qos = Some v }
  | 0x25 -> any_uint8 >>= fun v -> parse_one { props with retain_available = Some (v <> 0) }
  | 0x26 ->
    utf8_string >>= fun k ->
    utf8_string >>= fun v ->
    parse_one { props with user_properties = (k, v) :: props.user_properties }
  | 0x27 -> int32_be >>= fun v -> parse_one { props with maximum_packet_size = Some v }
  | 0x28 -> any_uint8 >>= fun v -> parse_one { props with wildcard_subscription_available = Some (v <> 0) }
  | 0x29 -> any_uint8 >>= fun v -> parse_one { props with subscription_identifier_available = Some (v <> 0) }
  | 0x2A -> any_uint8 >>= fun v -> parse_one { props with shared_subscription_available = Some (v <> 0) }
  | _ -> return props

let parser =
  varint >>= fun len ->
  if len = 0 then return empty
  else
    take len >>= fun bytes ->
    match Angstrom.parse_string ~consume:All (parse_one empty) bytes with
    | Ok props -> return props
    | Error e -> fail e

(* --- Encoder --- *)

let write_uint8 buf b = Buffer.add_char buf (Char.chr b)

let write_uint16_be buf n =
  write_uint8 buf (n lsr 8);
  write_uint8 buf (n land 0xFF)

let write_int32_be buf n =
  write_uint8 buf (Int32.to_int (Int32.shift_right_logical n 24) land 0xFF);
  write_uint8 buf (Int32.to_int (Int32.shift_right_logical n 16) land 0xFF);
  write_uint8 buf (Int32.to_int (Int32.shift_right_logical n 8) land 0xFF);
  write_uint8 buf (Int32.to_int n land 0xFF)

let write_varint buf n =
  let rec loop n =
    let b = n land 0x7F in
    let rest = n lsr 7 in
    if rest = 0 then write_uint8 buf b
    else (write_uint8 buf (b lor 0x80); loop rest)
  in
  loop n

let write_utf8_string buf s =
  write_uint16_be buf (String.length s);
  Buffer.add_string buf s

let encode props =
  let buf = Buffer.create 32 in
  Option.iter (fun v -> write_uint8 buf 0x01; write_uint8 buf v) props.payload_format_indicator;
  Option.iter (fun v -> write_uint8 buf 0x02; write_int32_be buf v) props.message_expiry_interval;
  Option.iter (fun v -> write_uint8 buf 0x03; write_utf8_string buf v) props.content_type;
  Option.iter (fun v -> write_uint8 buf 0x08; write_utf8_string buf v) props.response_topic;
  Option.iter (fun v -> write_uint8 buf 0x09; write_utf8_string buf v) props.correlation_data;
  List.iter (fun v -> write_uint8 buf 0x0B; write_varint buf v) props.subscription_identifiers;
  Option.iter (fun v -> write_uint8 buf 0x11; write_int32_be buf v) props.session_expiry_interval;
  Option.iter (fun v -> write_uint8 buf 0x12; write_utf8_string buf v) props.assigned_client_identifier;
  Option.iter (fun v -> write_uint8 buf 0x13; write_uint16_be buf v) props.server_keep_alive;
  Option.iter (fun v -> write_uint8 buf 0x15; write_utf8_string buf v) props.authentication_method;
  Option.iter (fun v -> write_uint8 buf 0x16; write_utf8_string buf v) props.authentication_data;
  Option.iter (fun v -> write_uint8 buf 0x17; write_uint8 buf (if v then 1 else 0)) props.request_problem_information;
  Option.iter (fun v -> write_uint8 buf 0x18; write_int32_be buf v) props.will_delay_interval;
  Option.iter (fun v -> write_uint8 buf 0x19; write_uint8 buf (if v then 1 else 0)) props.request_response_information;
  Option.iter (fun v -> write_uint8 buf 0x1A; write_utf8_string buf v) props.response_information;
  Option.iter (fun v -> write_uint8 buf 0x1C; write_utf8_string buf v) props.server_reference;
  Option.iter (fun v -> write_uint8 buf 0x1F; write_utf8_string buf v) props.reason_string;
  Option.iter (fun v -> write_uint8 buf 0x21; write_uint16_be buf v) props.receive_maximum;
  Option.iter (fun v -> write_uint8 buf 0x22; write_uint16_be buf v) props.topic_alias_maximum;
  Option.iter (fun v -> write_uint8 buf 0x23; write_uint16_be buf v) props.topic_alias;
  Option.iter (fun v -> write_uint8 buf 0x24; write_uint8 buf v) props.maximum_qos;
  Option.iter (fun v -> write_uint8 buf 0x25; write_uint8 buf (if v then 1 else 0)) props.retain_available;
  List.iter (fun (k, v) -> write_uint8 buf 0x26; write_utf8_string buf k; write_utf8_string buf v) props.user_properties;
  Option.iter (fun v -> write_uint8 buf 0x27; write_int32_be buf v) props.maximum_packet_size;
  Option.iter (fun v -> write_uint8 buf 0x28; write_uint8 buf (if v then 1 else 0)) props.wildcard_subscription_available;
  Option.iter (fun v -> write_uint8 buf 0x29; write_uint8 buf (if v then 1 else 0)) props.subscription_identifier_available;
  Option.iter (fun v -> write_uint8 buf 0x2A; write_uint8 buf (if v then 1 else 0)) props.shared_subscription_available;
  let bytes = Buffer.contents buf in
  let result = Buffer.create (String.length bytes + 4) in
  write_varint result (String.length bytes);
  Buffer.add_string result bytes;
  Buffer.contents result
