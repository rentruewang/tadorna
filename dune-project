(lang dune 3.25)

(name tadorna)

(generate_opam_files true)

(source
 (github rentruewang/tadorna))

(authors "RenChu Wang <patrick1031wang@gmail.com>")

(license LicenseRef-Proprietary)

(package
 (name tadorna)
 (synopsis "A pattern analysis library")
 (depends
  (ocaml
   (>= 5.3))
  (yojson
   (>= 3.0))
  (alcotest
   (and
    :with-test
    (>= 1.10)))))
