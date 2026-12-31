(lang dune 3.25)

(name tadorna)

(generate_opam_files true)

(source
 (github rentruewang/tadorna))

(authors "RenChu Wang <patrick1031wang@gmail.com>")

(license MIT)

(package
 (name tadorna)
 (synopsis "A pattern analysis library")
 (depends
  ocaml
  (alcotest :with-test)))
