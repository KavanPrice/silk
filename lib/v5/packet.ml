type fixed_header = {
  packet_type : Packet_type.packet_type;
  flags : Flags.fixed_header_flags;
  remaining_length : int;
}

type variable_header =
  | Connect_header of {
      keepalive : int;
      connect_flags : int;
      properties : Properties.t;
    }
  | Connack_header of {
      session_present : bool;
      reason_code : int;
      properties : Properties.t;
    }
  | Publish_header of {
      topic : string;
      packet_id : int option;
      properties : Properties.t;
    }
  | Ack_header of {
      packet_id : int;
      reason_code : int;
      properties : Properties.t;
    }
  | Packet_id_header of {
      packet_id : int;
      properties : Properties.t;
    }
  | Disconnect_header of {
      reason_code : int;
      properties : Properties.t;
    }
  | Auth_header of {
      reason_code : int;
      properties : Properties.t;
    }
  | No_variable_header

type packet = {
  fixed_header : fixed_header;
  variable_header : variable_header;
  payload : Payload.payload;
}
