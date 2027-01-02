(lang dune 3.16)

(using ctypes 0.3)

(name clam)

(package
 (name clam)
 (synopsis "A successor to C23 with an OCaml-style module system")
 (depends
  (ocaml
   (>= 5.2))
  dune
  cmdliner
  grace
  zarith
  (trace
   (>= 0.12))
  (trace-tef
   (>= 0.12))
  otoml
  linol
  dune-glob
  eio
  eio_main
  logs
  (yojson :with-test)
  (bechamel :with-test)
  ctypes
  ctypes-foreign
  (ocaml-protoc
   (and
    :build
    (>= 4.1)))
  (pbrt
   (>= 4.1))
  (ppx_expect :with-test)))
