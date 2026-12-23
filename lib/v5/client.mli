type message = {
  topic : string;
  payload : string option;
  qos : Flags.qos;
  retain : bool;
  properties : Properties.t;
}
(** A received PUBLISH message with its metadata. [properties] carries
    any v5 properties the broker attached (message expiry, response topic, etc.). *)

type t
(** An active MQTT 5.0 client. The client reconnects automatically on
    disconnect: writes block while reconnecting, QoS 1 in-flight messages are
    retried with [DUP=true], and confirmed subscriptions are re-issued. *)

val connect :
  sw:Eio.Switch.t ->
  clock:_ Eio.Time.clock ->
  ?clean_start:bool ->
  ?will:Payload.connect_will ->
  ?username:string ->
  ?password:string ->
  ?tls:bool ->
  ?max_inflight:int ->
  ?session_expiry:int32 ->
  ?timeout:float ->
  _ Eio.Net.t ->
  string -> int -> string -> t
(** [connect ~sw ~clock net host port client_id] opens a TCP connection to the
    broker at [host]:[port] and completes the CONNECT/CONNACK handshake.

    - [clean_start] (default [true]) — when [false] the broker resumes any
      persisted session matching [client_id].
    - [will] — a Last Will message published if the client disconnects
      ungracefully.
    - [tls] (default [false]) — wrap the connection with TLS using system CAs.
    - [max_inflight] (default [65535]) — cap on unacknowledged QoS 1/2 messages;
      further capped by the broker's [Receive Maximum].
    - [session_expiry] — session expiry interval in seconds; [0l] means the
      session ends on disconnect; absent means broker default.

    Raises [Failure] if the initial connection or CONNACK fails. *)

val publish :
  ?qos:Flags.qos ->
  ?retain:bool ->
  ?properties:Properties.t ->
  t -> topic:string -> string -> unit
(** [publish ~qos ~retain ~properties t ~topic payload] publishes [payload]
    to [topic]. [properties] may carry message expiry interval, response topic,
    correlation data, content type, and user properties. *)

val subscribe :
  ?qos:Flags.qos ->
  ?options:Flags.subscribe_options ->
  t -> string list -> Payload.suback_reason_code list
(** [subscribe ~qos ~options t topics] subscribes to [topics].
    [options] overrides [qos] when provided, allowing per-subscription control
    of [no_local], [retain_as_published], and [retain_handling]. *)

val unsubscribe : t -> string list -> Payload.unsuback_reason_code list
(** [unsubscribe t topics] unsubscribes from [topics] and blocks until UNSUBACK.
    Returns the per-topic reason codes in the same order as [topics]. *)

val next_message : t -> message
(** [next_message t] blocks until a PUBLISH arrives and returns it.
    QoS 1 is acknowledged and QoS 2 completes the full handshake before
    the message is returned. *)

val disconnect : ?reason_code:int -> ?properties:Properties.t -> t -> unit
(** [disconnect t] sends DISCONNECT and signals a clean shutdown. *)
