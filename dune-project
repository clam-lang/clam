(lang dune 3.16)

(name c6)

(package
 (name c6)
 (synopsis "A successor to C23 with an OCaml-style module system")
 (depends
  (ocaml
   (>= 5.2))
  dune
  cmdliner
  grace
  zarith
  (ppx_expect :with-test)))
