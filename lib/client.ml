type t = {
  conn : Connection.t;
  mutable next_id : int;
}

let fresh_id t =
  let id = t.next_id in
  t.next_id <- (id mod 65535) + 1;
  id

let make_pkt packet_type flags variable_header payload =
  { Packet.fixed_header = { packet_type; flags; remaining_length = 0 };
    variable_header;
    payload }

let connect ~sw net host port client_id =
  let conn = Connection.connect ~sw net host port in
  let pkt =
    make_pkt Packet_type.CONNECT Flags.Reserved
      (Packet.Connect_header { keepalive = 60; connect_flags = 0x02 })
      (Payload.Connect_payload
         { Payload.client_id; will = None; username = None; password = None })
  in
  Connection.write_packet conn pkt;
  match Connection.read_packet conn with
  | Ok { Packet.fixed_header = { packet_type = Packet_type.CONNACK; _ }; _ } ->
    { conn; next_id = 1 }
  | Ok _ -> failwith "expected CONNACK"
  | Error e -> failwith e

let publish t ~topic payload =
  let pkt =
    make_pkt Packet_type.PUBLISH
      (Flags.Publish { dup = false; qos = Flags.QoS0; retain = false })
      (Packet.Publish_header { topic; packet_id = None })
      (Payload.Publish_payload (Some payload))
  in
  Connection.write_packet t.conn pkt

let subscribe t topics =
  let id = fresh_id t in
  let pkt =
    make_pkt Packet_type.SUBSCRIBE Flags.Reserved
      (Packet.Packet_id id)
      (Payload.Subscribe_payload (List.map (fun topic -> (topic, Flags.QoS0)) topics))
  in
  Connection.write_packet t.conn pkt;
  match Connection.read_packet t.conn with
  | Ok { Packet.fixed_header = { packet_type = Packet_type.SUBACK; _ };
         payload = Payload.Suback_payload codes; _ } ->
    codes
  | Ok _ -> failwith "expected SUBACK"
  | Error e -> failwith e

let next_message t =
  let rec loop () =
    match Connection.read_packet t.conn with
    | Ok { Packet.fixed_header = { packet_type = Packet_type.PUBLISH; _ };
           variable_header = Packet.Publish_header { topic; _ };
           payload = Payload.Publish_payload msg } ->
      (topic, msg)
    | Ok _ -> loop ()
    | Error e -> failwith e
  in
  loop ()

let disconnect t =
  let pkt =
    make_pkt Packet_type.DISCONNECT Flags.Reserved
      Packet.No_variable_header Payload.No_payload
  in
  Connection.write_packet t.conn pkt
