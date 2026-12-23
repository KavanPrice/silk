(lang dune 3.23)

(name silk)

(generate_opam_files true)

(source
 (github username/reponame))

(authors "Author Name <author@example.com>")

(maintainers "Maintainer Name <maintainer@example.com>")

(license LICENSE)

(documentation https://url/to/documentation)

(package
 (name silk)
 (synopsis "A short synopsis")
 (description "A longer description")
 (depends ocaml angstrom eio eio_main tls-eio ca-certs mirage-crypto-rng domain-name)
 (tags
  ("add topics" "to describe" your project)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
