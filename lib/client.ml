type message = {
  topic : string;
  payload : string option;
  qos : Flags.qos;
  retain : bool;
}

type t = {
  conn : Connection.t;
  mutable next_id : int;
  publish_queue : message Eio.Stream.t;
  suback_queue : Payload.suback_return_code list Eio.Stream.t;
  unsuback_queue : unit Eio.Stream.t;
  pong : unit Eio.Stream.t;
  mutex : Eio.Mutex.t;
  sw : Eio.Switch.t;
  puback_waiters : (int, unit Eio.Promise.u) Hashtbl.t;
  pubrec_waiters : (int, unit Eio.Promise.u) Hashtbl.t;
  pubcomp_waiters : (int, unit Eio.Promise.u) Hashtbl.t;
  pubrel_waiters : (int, unit Eio.Promise.u) Hashtbl.t;
}

let fresh_id t =
  let id = t.next_id in
  t.next_id <- (id mod 65535) + 1;
  id

let make_pkt packet_type flags variable_header payload =
  { Packet.fixed_header = { packet_type; flags; remaining_length = 0 };
    variable_header;
    payload }

let write t pkt =
  Eio.Mutex.use_rw t.mutex (fun () -> Connection.write_packet t.conn pkt) ~protect:false

let resolve_waiter tbl id =
  match Hashtbl.find_opt tbl id with
  | Some resolve -> Hashtbl.remove tbl id; Eio.Promise.resolve resolve ()
  | None -> ()

let reader_loop t =
  let rec loop () =
    match Connection.read_packet t.conn with
    | Ok { Packet.fixed_header = { packet_type = Packet_type.PUBLISH;
                                    flags = Flags.Publish { qos = Flags.QoS1; retain; _ }; _ };
           variable_header = Packet.Publish_header { topic; packet_id = Some id };
           payload = Payload.Publish_payload payload } ->
      write t (make_pkt Packet_type.PUBACK Flags.Reserved
        (Packet.Packet_id id) Payload.No_payload);
      Eio.Stream.add t.publish_queue { topic; payload; qos = Flags.QoS1; retain };
      loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.PUBLISH;
                                    flags = Flags.Publish { qos = Flags.QoS2; retain; _ }; _ };
           variable_header = Packet.Publish_header { topic; packet_id = Some id };
           payload = Payload.Publish_payload payload } ->
      let promise, resolve = Eio.Promise.create () in
      Hashtbl.add t.pubrel_waiters id resolve;
      write t (make_pkt Packet_type.PUBREC Flags.Reserved
        (Packet.Packet_id id) Payload.No_payload);
      Eio.Fiber.fork ~sw:t.sw (fun () ->
        Eio.Promise.await promise;
        write t (make_pkt Packet_type.PUBCOMP Flags.Reserved
          (Packet.Packet_id id) Payload.No_payload);
        Eio.Stream.add t.publish_queue { topic; payload; qos = Flags.QoS2; retain });
      loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.PUBLISH;
                                    flags = Flags.Publish { retain; _ }; _ };
           variable_header = Packet.Publish_header { topic; _ };
           payload = Payload.Publish_payload payload } ->
      Eio.Stream.add t.publish_queue { topic; payload; qos = Flags.QoS0; retain };
      loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.PUBACK; _ };
           variable_header = Packet.Packet_id id; _ } ->
      resolve_waiter t.puback_waiters id; loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.PUBREC; _ };
           variable_header = Packet.Packet_id id; _ } ->
      resolve_waiter t.pubrec_waiters id; loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.PUBCOMP; _ };
           variable_header = Packet.Packet_id id; _ } ->
      resolve_waiter t.pubcomp_waiters id; loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.PUBREL; _ };
           variable_header = Packet.Packet_id id; _ } ->
      resolve_waiter t.pubrel_waiters id; loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.SUBACK; _ };
           payload = Payload.Suback_payload codes; _ } ->
      Eio.Stream.add t.suback_queue codes; loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.UNSUBACK; _ }; _ } ->
      Eio.Stream.add t.unsuback_queue (); loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.PINGRESP; _ }; _ } ->
      Eio.Stream.add t.pong (); loop ()
    | Ok _ -> loop ()
    | Error e -> failwith e
  in
  loop ()

let keepalive_loop t clock =
  let interval = 60.0 in
  let rec loop () =
    Eio.Time.sleep clock interval;
    write t (make_pkt Packet_type.PINGREQ Flags.Reserved
      Packet.No_variable_header Payload.No_payload);
    (match Eio.Fiber.first
       (fun () -> `Pong (Eio.Stream.take t.pong))
       (fun () -> Eio.Time.sleep clock (interval /. 2.0); `Timeout)
     with
     | `Pong () -> ()
     | `Timeout -> failwith "keepalive timeout");
    loop ()
  in
  loop ()

let make_connect_flags ~clean_session ~will ~username ~password =
  (if clean_session then 0x02 else 0)
  lor (match will with Some _ -> 0x04 | None -> 0)
  lor (match will with
       | Some w -> (match w.Payload.qos with
           | Flags.QoS0 -> 0 | Flags.QoS1 -> 0x08 | Flags.QoS2 -> 0x10)
       | None -> 0)
  lor (match will with Some w when w.Payload.retain -> 0x20 | _ -> 0)
  lor (match password with Some _ -> 0x40 | None -> 0)
  lor (match username with Some _ -> 0x80 | None -> 0)

let connect ~sw ~clock ?(clean_session = true) ?will ?username ?password ?(tls = false) net host port client_id =
  let conn = Connection.connect ~sw ~tls net host port in
  Connection.write_packet conn
    (make_pkt Packet_type.CONNECT Flags.Reserved
       (Packet.Connect_header {
         keepalive = 60;
         connect_flags = make_connect_flags ~clean_session ~will ~username ~password })
       (Payload.Connect_payload { Payload.client_id; will; username; password }));
  (match Connection.read_packet conn with
   | Ok { Packet.fixed_header = { packet_type = Packet_type.CONNACK; _ }; _ } -> ()
   | Ok _ -> failwith "expected CONNACK"
   | Error e -> failwith e);
  let t = {
    conn; next_id = 1; sw;
    publish_queue = Eio.Stream.create 128;
    suback_queue = Eio.Stream.create 4;
    unsuback_queue = Eio.Stream.create 4;
    pong = Eio.Stream.create 1;
    mutex = Eio.Mutex.create ();
    puback_waiters = Hashtbl.create 16;
    pubrec_waiters = Hashtbl.create 16;
    pubcomp_waiters = Hashtbl.create 16;
    pubrel_waiters = Hashtbl.create 16;
  } in
  Eio.Fiber.fork ~sw (fun () -> reader_loop t);
  Eio.Fiber.fork ~sw (fun () -> keepalive_loop t clock);
  t

let publish ?(qos = Flags.QoS0) ?(retain = false) t ~topic payload =
  let pkt qos dup id =
    make_pkt Packet_type.PUBLISH
      (Flags.Publish { dup; qos; retain })
      (Packet.Publish_header { topic; packet_id = id })
      (Payload.Publish_payload (Some payload))
  in
  match qos with
  | Flags.QoS0 -> write t (pkt Flags.QoS0 false None)
  | Flags.QoS1 ->
    let id = fresh_id t in
    let promise, resolve = Eio.Promise.create () in
    Hashtbl.add t.puback_waiters id resolve;
    write t (pkt Flags.QoS1 false (Some id));
    Eio.Promise.await promise
  | Flags.QoS2 ->
    let id = fresh_id t in
    let pubrec, res_pubrec = Eio.Promise.create () in
    Hashtbl.add t.pubrec_waiters id res_pubrec;
    write t (pkt Flags.QoS2 false (Some id));
    Eio.Promise.await pubrec;
    let pubcomp, res_pubcomp = Eio.Promise.create () in
    Hashtbl.add t.pubcomp_waiters id res_pubcomp;
    write t (make_pkt Packet_type.PUBREL Flags.Reserved
      (Packet.Packet_id id) Payload.No_payload);
    Eio.Promise.await pubcomp

let subscribe ?(qos = Flags.QoS0) t topics =
  let id = fresh_id t in
  write t
    (make_pkt Packet_type.SUBSCRIBE Flags.Reserved
       (Packet.Packet_id id)
       (Payload.Subscribe_payload (List.map (fun topic -> (topic, qos)) topics)));
  Eio.Stream.take t.suback_queue

let unsubscribe t topics =
  let id = fresh_id t in
  write t
    (make_pkt Packet_type.UNSUBSCRIBE Flags.Reserved
       (Packet.Packet_id id)
       (Payload.Unsubscribe_payload topics));
  Eio.Stream.take t.unsuback_queue

let next_message t = Eio.Stream.take t.publish_queue

let disconnect t =
  write t
    (make_pkt Packet_type.DISCONNECT Flags.Reserved
       Packet.No_variable_header Payload.No_payload)
