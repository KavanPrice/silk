# Silk

An MQTT client library for OCaml, supporting MQTT 3.1.1 and 5.0. Built on [Eio](https://github.com/ocaml-multicore/eio) for structured concurrency.

## Features

- MQTT 3.1.1 (`Silk.V3`) and MQTT 5.0 (`Silk.V5`)
- QoS 0, 1, and 2 — including correct retry across reconnections
- Automatic reconnection with exponential backoff
- TLS via system CA certificates
- MQTT 5.0: properties, subscription options, session expiry, Receive Maximum negotiation

## Installation

```sh
opam install silk
```

## Usage

### MQTT 3.1.1

```ocaml
let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let client =
    Silk.V3.Client.connect
      ~sw ~clock:(Eio.Stdenv.clock env)
      (Eio.Stdenv.net env)
      "broker.example.com" 1883 "my-client-id"
  in
  ignore (Silk.V3.Client.subscribe client ["sensors/#"]);
  let msg = Silk.V3.Client.next_message client in
  Printf.printf "%s: %s\n"
    msg.topic
    (Option.value msg.payload ~default:"")
```

### Publish at QoS 1

```ocaml
Silk.V3.Client.publish ~qos:Silk.V3.Flags.QoS1 client
  ~topic:"sensors/temp" "42.0"
```

### MQTT 5.0

```ocaml
let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let client =
    Silk.V5.Client.connect
      ~sw ~clock:(Eio.Stdenv.clock env)
      ~session_expiry:3600l
      (Eio.Stdenv.net env)
      "broker.example.com" 1883 "my-client-id"
  in
  Silk.V5.Client.publish client
    ~topic:"sensors/temp"
    ~properties:{ Silk.V5.Properties.empty with
      message_expiry_interval = Some 60l }
    "42.0"
```

### TLS

```ocaml
Silk.V3.Client.connect
  ~sw ~clock ~tls:true
  net "broker.example.com" 8883 "my-client-id"
```

### Last Will

```ocaml
let will = {
  Silk.V3.Payload.topic = "clients/my-client/status";
  message = "offline";
  qos = Silk.V3.Flags.QoS1;
  retain = true;
} in
Silk.V3.Client.connect ~sw ~clock ~will net host port "my-client-id"
```

## Reconnection

The client reconnects automatically on disconnect. Writes block transparently while reconnecting. QoS 1 and QoS 2 in-flight messages are retried on the new connection; active subscriptions are re-issued.

## Limitations

- MQTT 5.0 enhanced authentication (AUTH packet) is not yet implemented.
- Session persistence across process restarts requires application-level storage.

## License

MIT
