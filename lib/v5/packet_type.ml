type packet_type_parse_error =
  | Invalid_type_value_int of int
  | Invalid_type_value_string of string
  | Invalid_length of string

type parse_error = Type_error of packet_type_parse_error | Other of string

type packet_type =
  | RESERVED
  | CONNECT
  | CONNACK
  | PUBLISH
  | PUBACK
  | PUBREC
  | PUBREL
  | PUBCOMP
  | SUBSCRIBE
  | SUBACK
  | UNSUBSCRIBE
  | UNSUBACK
  | PINGREQ
  | PINGRESP
  | DISCONNECT
  | AUTH

let packet_type_of_int (type_val : int) =
  match type_val with
  | 0 -> Ok RESERVED
  | 1 -> Ok CONNECT
  | 2 -> Ok CONNACK
  | 3 -> Ok PUBLISH
  | 4 -> Ok PUBACK
  | 5 -> Ok PUBREC
  | 6 -> Ok PUBREL
  | 7 -> Ok PUBCOMP
  | 8 -> Ok SUBSCRIBE
  | 9 -> Ok SUBACK
  | 10 -> Ok UNSUBSCRIBE
  | 11 -> Ok UNSUBACK
  | 12 -> Ok PINGREQ
  | 13 -> Ok PINGRESP
  | 14 -> Ok DISCONNECT
  | 15 -> Ok AUTH
  | n -> Error (Type_error (Invalid_type_value_int n))

let int_of_packet_type (packet_type : packet_type) =
  match packet_type with
  | RESERVED -> 0
  | CONNECT -> 1
  | CONNACK -> 2
  | PUBLISH -> 3
  | PUBACK -> 4
  | PUBREC -> 5
  | PUBREL -> 6
  | PUBCOMP -> 7
  | SUBSCRIBE -> 8
  | SUBACK -> 9
  | UNSUBSCRIBE -> 10
  | UNSUBACK -> 11
  | PINGREQ -> 12
  | PINGRESP -> 13
  | DISCONNECT -> 14
  | AUTH -> 15
