(lang dune 3.16)

(using ctypes 0.3)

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
  linol
  logs
  (yojson :with-test)
  ctypes
  ctypes-foreign
  (ppx_expect :with-test)))
