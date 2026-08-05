type t
(** An active MQTT 3.1.1 client connection. *)

val connect :
  sw:Eio.Switch.t -> _ Eio.Net.t -> string -> int -> string -> t
(** [connect ~sw net host port client_id] opens a TCP connection to the broker
    at [host]:[port] and completes the CONNECT/CONNACK handshake with a clean
    session. The connection is tied to [sw] and closed when the switch exits.

    Raises [Failure] if the broker does not respond with CONNACK. *)

val publish : t -> topic:string -> string -> unit
(** [publish t ~topic payload] sends a QoS 0 PUBLISH to [topic]. QoS 0 is
    fire-and-forget: no acknowledgement is requested or expected from the
    broker. *)

val subscribe : t -> string list -> Payload.suback_return_code list
(** [subscribe t topics] sends a SUBSCRIBE for each topic in [topics] at QoS 0
    and returns the broker's granted return codes in the same order.

    Raises [Failure] if the broker does not respond with SUBACK. *)

val next_message : t -> string * string option
(** [next_message t] blocks until a PUBLISH packet arrives and returns
    [(topic, payload)]. Any non-PUBLISH packets received while waiting are
    silently discarded. *)

val disconnect : t -> unit
(** [disconnect t] sends a DISCONNECT packet, signalling a clean shutdown to
    the broker. The underlying TCP connection is closed when the enclosing
    switch exits. *)
