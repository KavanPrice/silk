(lang dune 3.23)

(name silk)

(generate_opam_files true)

(source
 (github KavanPrice/silk))

(authors "Kavan Price <kavanprice@gmail.com>")

(maintainers "Kavan Price <kavanprice@gmail.com>")

(license MIT)

(documentation https://ocaml.org/p/silk)

(package
 (name silk)
 (synopsis "An MQTT client for OCaml.")
 (description "Silk is a feature-complete MQTT client library built on Eio, OCaml's structured concurrency library. It supports MQTT 3.1.1 and 5.0, QoS 0/1/2 with correct reconnect semantics, TLS, and MQTT 5.0 properties, and subscription options.")
 (depends
  (ocaml (>= 5.0.0))
  (angstrom (>= 0.16))
  (eio (>= 1.0))
  (tls-eio (>= 2.0))
  (ca-certs (>= 1.0))
  (mirage-crypto-rng (>= 2.0))
  (domain-name (>= 0.4)))
 (tags
  (mqtt network protocol eio iot)))

