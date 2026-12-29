(lang dune 3.16)

(name figgie)

(generate_opam_files true)

(license MIT)

(authors "Prosper Okah")

(maintainers "Prosper Okah <prosperoluwadamilare@gmail.com>")

(source
 (github Dami99-b/figgie))

(package
 (name figgie)
 (synopsis "The card game Figgie: rules engine, card-counting bots and a server")
 (depends
  (ocaml
   (>= 5.1))
  (core
   (>= v0.17))
  (core_unix
   (>= v0.17))
  (async
   (>= v0.17))
  (ppx_jane
   (>= v0.17))))
