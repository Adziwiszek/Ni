(lang dune 3.25)

(name ni)

(generate_opam_files true)

(source
 (github Adziwiszek/Ni))

(license LICENSE)

(package
 (name ni)
 (synopsis "Compiler for the Ńi language. UWr Compiler Construction course 2026")
 (depends ocaml))

(using menhir 2.1)
