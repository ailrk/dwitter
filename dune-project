(lang dune 3.14)
(name dwitter)
(version 0.1.0)
(generate_opam_files true)
(source (github ailrk/dwitter))

(authors "Ailrk")
(maintainers "jimmy123good@gmail.com")
(license "GPL-3.0-only")

(package
 (name dwitter)
 (synopsis "A twitter for docs")
 (depends
  (ocaml          (>= 5.0))
  (eio            (>= 1.0))
  (eio_main       (>= 1.0))
  (yojson         (>= 2.1))
  (base64         (>= 3.5))
  (sqlite3        (>= 5.1))
  (ssl            (>= 0.7))
  (digestif       (>= 1.0))
  (cstruct        (>= 6.0))
  (alcotest       (and :with-test (>= 1.7)))))
