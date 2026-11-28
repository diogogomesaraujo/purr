(lang dune 3.22)
(using menhir 2.1)

(name purr)

(generate_opam_files true)

(source
 (github username/reponame))

(authors "Diogo Araújo <contact@diogoaraujo.com>")

(maintainers "Diogo Araújo <contact@diogoaraujo.com>")

(license LICENSE)

(documentation https://url/to/documentation)

(package
 (name purr)
 (synopsis "A *purr*ely functional programming language.")
 (description "This repository contains a compiler and interpreter for a lazy-evaluated programming language, such as Haskell, but with the charm of OCaml's syntax.")
 (depends ocaml)
 (tags
  ("compiler" "programming language" "functional" "lazy-evaluation")))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
