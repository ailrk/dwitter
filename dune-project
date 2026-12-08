(lang dune 3.14)
(name dwitter)
(generate_opam_files true)

(authors "Ailrk")
(maintainers "jimmy123good@gmail.com")
(license "BSD-3-Clause")

(package
 (name dwitter)
 (synopsis "A twitter for docs")
 (depends
  (ocaml          (>= 5.0))
  (eio            (>= 1.0))
  (eio_main       (>= 1.0))
  (yojson         (>= 2.1))
  (ppx_deriving_yojson (>= 3.7))
  (base64         (>= 3.5))
  (sqlite3        (>= 5.1))
  (ssl            (>= 0.7))
  (digestif       (>= 1.0))
  (cstruct        (>= 6.0))
  (ppx_deriving   (>= 5.2))
  (alcotest       (and :with-test (>= 1.7)))))
