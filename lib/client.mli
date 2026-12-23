type t
(** An active MQTT 3.1.1 client connection. *)

val connect :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  _ Eio.Net.t ->
  string -> int -> string -> t
(** [connect ~sw ~clock net host port client_id] opens a TCP connection to the
    broker at [host]:[port] and completes the CONNECT/CONNACK handshake with a
    clean session. Two background fibers are started under [sw]: one that owns
    the read side of the connection and routes packets to their respective
    queues, and one that sends PINGREQ every 60 seconds and raises [Failure] if
    no PINGRESP arrives within 30 seconds.

    Raises [Failure] if the broker does not respond with CONNACK. *)

val publish : t -> topic:string -> string -> unit
(** [publish t ~topic payload] sends a QoS 0 PUBLISH to [topic]. QoS 0 is
    fire-and-forget: no acknowledgement is requested or expected from the
    broker. *)

val subscribe : t -> string list -> Payload.suback_return_code list
(** [subscribe t topics] sends a SUBSCRIBE for each topic in [topics] at QoS 0
    and blocks until the broker responds with SUBACK. Returns the granted
    return codes in the same order as [topics]. *)

val next_message : t -> string * string option
(** [next_message t] blocks until a PUBLISH packet arrives and returns
    [(topic, payload)]. Non-PUBLISH packets are handled by the background
    reader fiber and do not appear here. *)

val disconnect : t -> unit
(** [disconnect t] sends a DISCONNECT packet, signalling a clean shutdown to
    the broker. The underlying TCP connection is closed when the enclosing
    switch exits. *)
