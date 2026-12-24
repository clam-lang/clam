(lang dune 3.16)

(name c6)

(package
 (name c6)
 (allow_empty)
 (synopsis "A successor to C23 with an OCaml-style module system")
 (depends
  (ocaml
   (>= 5.2))
  dune
  cmdliner
  grace
  (ppx_expect :with-test)))
