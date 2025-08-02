(lang dune 3.14)

(name brainfuckCompiler)

(generate_opam_files true)

(source
 (github username/reponame))

(authors "Author Name")

(maintainers "Maintainer Name")

(license LICENSE)

(documentation https://url/to/documentation)

(package
 (name brainfuckCompiler)
 (synopsis "A short synopsis")
 (description "A longer description")
 (depends 
  ocaml 
  dune
  (qcheck-core (>= 0.26))
  (qcheck-alcotest (>= 0.26))
  (alcotest (>= 1.7.0))
  )
 (tags
  (topics "to describe" your project)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/dune-files.html#dune-project
