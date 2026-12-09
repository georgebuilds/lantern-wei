(lang dune 3.17)

(name lantern-wei)

(generate_opam_files true)

; A package may only use the libraries that it lists, so the package boundary
; rules cannot be bypassed through a transitive dependency.

(implicit_transitive_deps false)

(license MIT)

(authors "George Fernandez and contributors")

(maintainers "opensource@georgebuilds.com")

(source
 (github georgebuilds/lantern-wei))

(package
 (name wei)
 (synopsis "Pure Ethereum core for OCaml")
 (description
  "Ethereum primitives, ABI, transactions, and signing for OCaml, without IO.")
 (tags
  ("ethereum" "evm" "abi" "web3"))
 (depends
  (ocaml
   (>= 5.2.0))
  (digestif
   (>= 1.3.0))
  (zarith
   (>= 1.13))
  (secp256k1
   (and
    (>= 0.5.0)
    (< 0.6.0)))
  (yojson
   (>= 2.0.0))
  (alcotest
   (and
    :with-test
    (>= 1.7.0)))
  (qcheck-core
   (and
    :with-test
    (>= 0.25.0)))))

(package
 (name wei_eio)
 (synopsis "Eio provider for wei")
 (description
  "Eio-native JSON-RPC transports and provider for wei.")
 (tags
  ("ethereum" "evm" "eio" "json-rpc"))
 (depends
  (ocaml
   (>= 5.2.0))
  (wei
   (= :version))
  (zarith
   (>= 1.13))
  (eio
   (>= 1.6))
  (cohttp-eio
   (>= 6.0.0))
  (http
   (>= 6.0.0))
  (tls
   (>= 2.0.0))
  (tls-eio
   (>= 2.0.0))
  (ca-certs
   (>= 1.0.0))
  (domain-name
   (>= 0.4.0))
  (mirage-crypto-rng
   (>= 1.2.0))
  (uri
   (>= 4.0.0))
  (yojson
   (>= 2.0.0))
  (alcotest
   (and
    :with-test
    (>= 1.7.0)))
  (eio_main
   :with-test)))

(package
 (name wei_ppx)
 (synopsis "Typed contract bindings for wei")
 (description
  "Generates typed OCaml contract bindings from ABI JSON or solc artifacts. This package is a planning-stage placeholder and does not contain an implementation yet.")
 (tags
  ("ethereum" "evm" "abi" "ppx"))
 (depends
  (ocaml
   (>= 5.2.0))
  (wei
   (= :version))))
