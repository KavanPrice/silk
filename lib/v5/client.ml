type message = {
  topic : string;
  payload : string option;
  qos : Flags.qos;
  retain : bool;
  properties : Properties.t;
}

type inflight = { topic : string; payload : string; retain : bool }

type t = {
  sw : Eio.Switch.t;
  sleep : float -> unit;
  conn_fn : sw:Eio.Switch.t -> Transport.t;
  connect_pkt : unit -> Packet.packet;
  mutable conn : Transport.t;
  mutable next_id : int;
  timeout_s : float;
  mutable keepalive : float;
  max_packet_size : int32 option;
  publish_queue : message Eio.Stream.t;
  suback_queue : Payload.suback_reason_code list Eio.Stream.t;
  unsuback_queue : Payload.unsuback_reason_code list Eio.Stream.t;
  pong : unit Eio.Stream.t;
  mutex : Eio.Mutex.t;
  mutable ready : unit Eio.Promise.t;
  mutable resolve_ready : unit Eio.Promise.u;
  inflight_sem : Eio.Semaphore.t;
  puback_waiters : (int, unit Eio.Promise.u) Hashtbl.t;
  pubrec_waiters : (int, unit Eio.Promise.u) Hashtbl.t;
  pubcomp_waiters : (int, unit Eio.Promise.u) Hashtbl.t;
  pubrel_waiters : (int, unit Eio.Promise.u) Hashtbl.t;
  inflight_qos1 : (int, inflight) Hashtbl.t;
  inflight_qos2 : (int, [ `Publish of inflight | `Pubrel ]) Hashtbl.t;
  inbound_qos2 : (int, unit) Hashtbl.t;
  subscriptions : (string * Flags.subscribe_options) list ref;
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
  Eio.Promise.await t.ready;
  Eio.Mutex.use_rw t.mutex (fun () ->
    let encoded = Encoder.packet pkt in
    Option.iter (fun max ->
      if Int32.compare (Int32.of_int (String.length encoded)) max > 0 then
        failwith (Printf.sprintf "packet exceeds broker maximum packet size (%ld bytes)" max)
    ) t.max_packet_size;
    t.conn.Transport.write encoded
  ) ~protect:false

let resolve_waiter tbl id =
  match Hashtbl.find_opt tbl id with
  | Some resolve -> Hashtbl.remove tbl id; Eio.Promise.resolve resolve ()
  | None -> ()

let reader_loop t =
  let rec loop () =
    match Connection.read_packet t.conn with
    | Ok { Packet.fixed_header = { packet_type = Packet_type.PUBLISH;
                                    flags = Flags.Publish { qos = Flags.QoS1; retain; _ }; _ };
           variable_header = Packet.Publish_header { topic; packet_id = Some id; properties };
           payload = Payload.Publish_payload payload } ->
      write t (make_pkt Packet_type.PUBACK Flags.Reserved
        (Packet.Ack_header { packet_id = id; reason_code = 0; properties = Properties.empty })
        Payload.No_payload);
      Eio.Stream.add t.publish_queue { topic; payload; qos = Flags.QoS1; retain; properties };
      loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.PUBLISH;
                                    flags = Flags.Publish { qos = Flags.QoS2; retain; _ }; _ };
           variable_header = Packet.Publish_header { topic; packet_id = Some id; properties };
           payload = Payload.Publish_payload payload } ->
      (if Hashtbl.mem t.inbound_qos2 id then
        write t (make_pkt Packet_type.PUBREC Flags.Reserved
          (Packet.Ack_header { packet_id = id; reason_code = 0; properties = Properties.empty })
          Payload.No_payload)
      else begin
        Hashtbl.add t.inbound_qos2 id ();
        let promise, resolve = Eio.Promise.create () in
        Hashtbl.add t.pubrel_waiters id resolve;
        write t (make_pkt Packet_type.PUBREC Flags.Reserved
          (Packet.Ack_header { packet_id = id; reason_code = 0; properties = Properties.empty })
          Payload.No_payload);
        Eio.Fiber.fork ~sw:t.sw (fun () ->
          Eio.Promise.await promise;
          Hashtbl.remove t.inbound_qos2 id;
          write t (make_pkt Packet_type.PUBCOMP Flags.Reserved
            (Packet.Ack_header { packet_id = id; reason_code = 0; properties = Properties.empty })
            Payload.No_payload);
          Eio.Stream.add t.publish_queue { topic; payload; qos = Flags.QoS2; retain; properties })
      end);
      loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.PUBLISH;
                                    flags = Flags.Publish { retain; _ }; _ };
           variable_header = Packet.Publish_header { topic; properties; _ };
           payload = Payload.Publish_payload payload } ->
      Eio.Stream.add t.publish_queue { topic; payload; qos = Flags.QoS0; retain; properties };
      loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.PUBACK; _ };
           variable_header = Packet.Ack_header { packet_id = id; _ }; _ } ->
      Hashtbl.remove t.inflight_qos1 id;
      resolve_waiter t.puback_waiters id; loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.PUBREC; _ };
           variable_header = Packet.Ack_header { packet_id = id; _ }; _ } ->
      Hashtbl.replace t.inflight_qos2 id `Pubrel;
      resolve_waiter t.pubrec_waiters id; loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.PUBCOMP; _ };
           variable_header = Packet.Ack_header { packet_id = id; _ }; _ } ->
      resolve_waiter t.pubcomp_waiters id; loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.PUBREL; _ };
           variable_header = Packet.Ack_header { packet_id = id; _ }; _ } ->
      resolve_waiter t.pubrel_waiters id; loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.SUBACK; _ };
           payload = Payload.Suback_payload codes; _ } ->
      Eio.Stream.add t.suback_queue codes; loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.UNSUBACK; _ };
           payload = Payload.Unsuback_payload codes; _ } ->
      Eio.Stream.add t.unsuback_queue codes; loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.PINGRESP; _ }; _ } ->
      Eio.Stream.add t.pong (); loop ()
    | Ok { Packet.fixed_header = { packet_type = Packet_type.DISCONNECT; _ };
           variable_header = Packet.Disconnect_header { reason_code; _ }; _ } ->
      failwith (Printf.sprintf "broker disconnected (code 0x%02X)" reason_code)
    | Ok _ -> loop ()
    | Error e -> failwith e
  in
  loop ()

let keepalive_loop t =
  let rec loop () =
    t.sleep t.keepalive;
    write t (make_pkt Packet_type.PINGREQ Flags.Reserved
      Packet.No_variable_header Payload.No_payload);
    (match Eio.Fiber.first
       (fun () -> `Pong (Eio.Stream.take t.pong))
       (fun () -> t.sleep (t.keepalive /. 2.0); `Timeout)
     with
     | `Pong () -> ()
     | `Timeout -> failwith "keepalive timeout");
    loop ()
  in
  loop ()

let connack_error = function
  | 0x80 -> "unspecified error"
  | 0x81 -> "malformed packet"
  | 0x82 -> "protocol error"
  | 0x83 -> "implementation specific error"
  | 0x84 -> "unsupported protocol version"
  | 0x85 -> "client identifier not valid"
  | 0x86 -> "bad username or password"
  | 0x87 -> "not authorized"
  | 0x88 -> "server unavailable"
  | 0x89 -> "server busy"
  | 0x8A -> "banned"
  | 0x8C -> "bad authentication method"
  | 0x90 -> "topic name invalid"
  | 0x95 -> "packet too large"
  | 0x97 -> "quota exceeded"
  | 0x99 -> "payload format invalid"
  | 0x9A -> "retain not supported"
  | 0x9B -> "QoS not supported"
  | 0x9C -> "use another server"
  | 0x9D -> "server moved"
  | 0x9F -> "connection rate exceeded"
  | n -> Printf.sprintf "connection refused (code 0x%02X)" n

let read_connack_timeout sleep timeout_s conn =
  match Eio.Fiber.first
    (fun () -> `Ok (Connection.read_packet conn))
    (fun () -> sleep timeout_s; `Timeout)
  with
  | `Ok v -> v
  | `Timeout -> Error "CONNACK timeout"

let check_connack = function
  | Ok { Packet.variable_header = Packet.Connack_header { reason_code = 0; properties; _ }; _ } ->
    properties
  | Ok { Packet.variable_header = Packet.Connack_header { reason_code; _ }; _ } ->
    failwith ("CONNACK: " ^ connack_error reason_code)
  | Ok _ -> failwith "expected CONNACK"
  | Error e -> failwith e

let reconnect_loop t =
  let rec attempt delay =
    t.sleep delay;
    (try
       let conn = t.conn_fn ~sw:t.sw in
       Connection.write_packet conn (t.connect_pkt ());
       let props = check_connack (read_connack_timeout t.sleep t.timeout_s conn) in
       Option.iter (fun v -> t.keepalive <- float_of_int v) props.Properties.server_keep_alive;
       t.conn <- conn;
       (match !(t.subscriptions) with
        | [] -> ()
        | subs ->
          let id = fresh_id t in
          Connection.write_packet conn
            (make_pkt Packet_type.SUBSCRIBE Flags.Reserved
               (Packet.Packet_id_header { packet_id = id; properties = Properties.empty })
               (Payload.Subscribe_payload subs));
          ignore (Connection.read_packet conn));
       Hashtbl.iter (fun id { topic; payload; retain } ->
         Connection.write_packet conn
           (make_pkt Packet_type.PUBLISH
              (Flags.Publish { dup = true; qos = Flags.QoS1; retain })
              (Packet.Publish_header { topic; packet_id = Some id; properties = Properties.empty })
              (Payload.Publish_payload (Some payload)))
       ) t.inflight_qos1;
       Hashtbl.iter (fun id state ->
         match state with
         | `Publish { topic; payload; retain } ->
           Connection.write_packet conn
             (make_pkt Packet_type.PUBLISH
                (Flags.Publish { dup = true; qos = Flags.QoS2; retain })
                (Packet.Publish_header { topic; packet_id = Some id; properties = Properties.empty })
                (Payload.Publish_payload (Some payload)))
         | `Pubrel ->
           Connection.write_packet conn
             (make_pkt Packet_type.PUBREL Flags.Reserved
                (Packet.Ack_header { packet_id = id; reason_code = 0; properties = Properties.empty })
                Payload.No_payload)
       ) t.inflight_qos2;
       Eio.Promise.resolve t.resolve_ready ()
     with Eio.Cancel.Cancelled _ as e -> raise e
        | _ -> attempt (min (delay *. 2.0) 60.0))
  in
  attempt 1.0

let connection_manager t =
  let rec loop () =
    (try
       Eio.Switch.run (fun conn_sw ->
         Eio.Fiber.fork ~sw:conn_sw (fun () -> reader_loop t);
         Eio.Fiber.fork ~sw:conn_sw (fun () -> keepalive_loop t))
     with Eio.Cancel.Cancelled _ as e -> raise e
        | _ ->
          let p, r = Eio.Promise.create () in
          t.ready <- p; t.resolve_ready <- r;
          reconnect_loop t);
    loop ()
  in
  loop ()

let make_connect_flags ~clean_start ~will ~username ~password =
  (if clean_start then 0x02 else 0)
  lor (match will with Some _ -> 0x04 | None -> 0)
  lor (match will with
       | Some w -> (match w.Payload.qos with
           | Flags.QoS0 -> 0 | Flags.QoS1 -> 0x08 | Flags.QoS2 -> 0x10)
       | None -> 0)
  lor (match will with Some w when w.Payload.retain -> 0x20 | _ -> 0)
  lor (match password with Some _ -> 0x40 | None -> 0)
  lor (match username with Some _ -> 0x80 | None -> 0)

let connect ~sw ~clock ?(clean_start = true) ?will ?username ?password ?(tls = false)
    ?(max_inflight = 65535) ?session_expiry ?(timeout = 30.0) net host port client_id =
  let connect_properties =
    { Properties.empty with session_expiry_interval = session_expiry }
  in
  let conn_fn ~sw = Transport.connect ~sw ~tls net host port in
  let connect_pkt () =
    make_pkt Packet_type.CONNECT Flags.Reserved
      (Packet.Connect_header {
        keepalive = 60;
        connect_flags = make_connect_flags ~clean_start ~will ~username ~password;
        properties = connect_properties })
      (Payload.Connect_payload { Payload.client_id; will; username; password })
  in
  let conn = conn_fn ~sw in
  Connection.write_packet conn (connect_pkt ());
  let connack_props = check_connack (read_connack_timeout (Eio.Time.sleep clock) timeout conn) in
  let keepalive = match connack_props.Properties.server_keep_alive with
    | Some v -> float_of_int v
    | None -> 60.0
  in
  let effective_max_inflight = match connack_props.Properties.receive_maximum with
    | Some v -> min max_inflight v
    | None -> max_inflight
  in
  let ready, resolve_ready = Eio.Promise.create () in
  Eio.Promise.resolve resolve_ready ();
  let t = {
    sw; sleep = (fun s -> Eio.Time.sleep clock s);
    conn_fn; connect_pkt; conn;
    next_id = 1; timeout_s = timeout;
    keepalive;
    max_packet_size = connack_props.Properties.maximum_packet_size;
    publish_queue = Eio.Stream.create 128;
    suback_queue = Eio.Stream.create 4;
    unsuback_queue = Eio.Stream.create 4;
    pong = Eio.Stream.create 1;
    mutex = Eio.Mutex.create ();
    ready; resolve_ready;
    inflight_sem = Eio.Semaphore.make effective_max_inflight;
    puback_waiters = Hashtbl.create 16;
    pubrec_waiters = Hashtbl.create 16;
    pubcomp_waiters = Hashtbl.create 16;
    pubrel_waiters = Hashtbl.create 16;
    inflight_qos1 = Hashtbl.create 16;
    inflight_qos2 = Hashtbl.create 16;
    inbound_qos2 = Hashtbl.create 16;
    subscriptions = ref [];
  } in
  Eio.Fiber.fork ~sw (fun () -> connection_manager t);
  t

let publish ?(qos = Flags.QoS0) ?(retain = false) ?(properties = Properties.empty) t ~topic payload =
  let pkt qos dup id =
    make_pkt Packet_type.PUBLISH
      (Flags.Publish { dup; qos; retain })
      (Packet.Publish_header { topic; packet_id = id; properties })
      (Payload.Publish_payload (Some payload))
  in
  match qos with
  | Flags.QoS0 -> write t (pkt Flags.QoS0 false None)
  | Flags.QoS1 ->
    Eio.Semaphore.acquire t.inflight_sem;
    let id = fresh_id t in
    let promise, resolve = Eio.Promise.create () in
    Hashtbl.add t.puback_waiters id resolve;
    Hashtbl.add t.inflight_qos1 id { topic; payload; retain };
    (try write t (pkt Flags.QoS1 false (Some id)) with _ -> ());
    Eio.Promise.await promise;
    Eio.Semaphore.release t.inflight_sem
  | Flags.QoS2 ->
    Eio.Semaphore.acquire t.inflight_sem;
    let id = fresh_id t in
    let pubrec, res_pubrec = Eio.Promise.create () in
    Hashtbl.add t.pubrec_waiters id res_pubrec;
    Hashtbl.add t.inflight_qos2 id (`Publish { topic; payload; retain });
    (try write t (pkt Flags.QoS2 false (Some id)) with _ -> ());
    Eio.Promise.await pubrec;
    let pubcomp, res_pubcomp = Eio.Promise.create () in
    Hashtbl.add t.pubcomp_waiters id res_pubcomp;
    write t (make_pkt Packet_type.PUBREL Flags.Reserved
      (Packet.Ack_header { packet_id = id; reason_code = 0; properties = Properties.empty })
      Payload.No_payload);
    Eio.Promise.await pubcomp;
    Hashtbl.remove t.inflight_qos2 id;
    Eio.Semaphore.release t.inflight_sem

let default_subscribe_options qos =
  { Flags.qos; no_local = false; retain_as_published = false;
    retain_handling = Flags.Send_on_subscribe }

let subscribe ?(qos = Flags.QoS0) ?options t topics =
  let opts = match options with Some o -> o | None -> default_subscribe_options qos in
  let id = fresh_id t in
  let filters = List.map (fun topic -> (topic, opts)) topics in
  t.subscriptions := filters @ !(t.subscriptions);
  write t
    (make_pkt Packet_type.SUBSCRIBE Flags.Reserved
       (Packet.Packet_id_header { packet_id = id; properties = Properties.empty })
       (Payload.Subscribe_payload filters));
  Eio.Stream.take t.suback_queue

let unsubscribe t topics =
  let id = fresh_id t in
  t.subscriptions := List.filter (fun (topic, _) -> not (List.mem topic topics)) !(t.subscriptions);
  write t
    (make_pkt Packet_type.UNSUBSCRIBE Flags.Reserved
       (Packet.Packet_id_header { packet_id = id; properties = Properties.empty })
       (Payload.Unsubscribe_payload topics));
  Eio.Stream.take t.unsuback_queue

let next_message t = Eio.Stream.take t.publish_queue

let disconnect ?(reason_code = 0) ?(properties = Properties.empty) t =
  write t
    (make_pkt Packet_type.DISCONNECT Flags.Reserved
       (Packet.Disconnect_header { reason_code; properties })
       Payload.No_payload)
