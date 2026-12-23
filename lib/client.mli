type message = {
  topic : string;
  payload : string option;
  qos : Flags.qos;
  retain : bool;
}
(** A received PUBLISH message with its metadata. [retain] is [true] when the
    broker is delivering the last retained message for a topic on subscribe,
    rather than a live event. *)

type t
(** An active MQTT 3.1.1 client connection. *)

val connect :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  ?clean_session:bool ->
  ?will:Payload.connect_will ->
  ?username:string ->
  ?password:string ->
  ?tls:bool ->
  _ Eio.Net.t ->
  string -> int -> string -> t
(** [connect ~sw ~clock net host port client_id] opens a TCP connection to the
    broker at [host]:[port] and completes the CONNECT/CONNACK handshake.

    - [clean_session] (default [true]) — when [false] the broker persists
      subscriptions and queued messages across reconnections.
    - [will] — a Last Will message the broker publishes if the client
      disconnects ungracefully.
    - [username] and [password] — broker authentication credentials.
    - [tls] (default [false]) — when [true] the connection is wrapped with TLS
      using the system root CAs for certificate verification.

    Two background fibers are started under [sw]: one that owns the read side
    of the connection and routes packets to their respective queues, and one
    that sends PINGREQ every 60 seconds and raises [Failure] if no PINGRESP
    arrives within 30 seconds.

    Raises [Failure] if the broker does not respond with CONNACK. *)

val publish : ?qos:Flags.qos -> ?retain:bool -> t -> topic:string -> string -> unit
(** [publish ~qos ~retain t ~topic payload] publishes [payload] to [topic].

    At [QoS0] (default) the message is fire-and-forget. At [QoS1] the call
    blocks until the broker acknowledges with PUBACK. At [QoS2] the call
    blocks through the full PUBREC/PUBREL/PUBCOMP handshake.

    When [retain] is [true] (default [false]) the broker stores the message as
    the last known value for [topic] and delivers it to future subscribers
    immediately on subscribe. *)

val unsubscribe : t -> string list -> unit
(** [unsubscribe t topics] sends an UNSUBSCRIBE for each topic in [topics] and
    blocks until the broker confirms with UNSUBACK. *)

val subscribe : ?qos:Flags.qos -> t -> string list -> Payload.suback_return_code list
(** [subscribe ~qos t topics] sends a SUBSCRIBE for each topic in [topics] at
    [qos] (default [QoS0]) and blocks until the broker responds with SUBACK.
    Returns the granted return codes in the same order as [topics]. *)

val next_message : t -> message
(** [next_message t] blocks until a PUBLISH packet arrives and returns the
    message with its metadata. QoS 1 messages are acknowledged automatically;
    QoS 2 messages complete the full handshake before being returned.
    Non-PUBLISH packets are handled by the background reader fiber and do not
    appear here.

    If the connection drops the background reader fiber raises [Failure], which
    cancels the enclosing switch and propagates to all callers blocked on this
    client. *)

val disconnect : t -> unit
(** [disconnect t] sends a DISCONNECT packet, signalling a clean shutdown to
    the broker. The underlying TCP connection is closed when the enclosing
    switch exits. *)
