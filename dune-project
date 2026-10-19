(lang dune 3.20)

(name lusmith)

(generate_opam_files true)

(source
 (github username/reponame))

(authors "Fabien Siron <fabien.siron@epita.fr>")

(maintainers "Fabien Siron <fabien.siron@epita.fr>")

(license LICENSE)

(documentation https://url/to/documentation)

(package
 (name lusmith)
 (synopsis "A simple random Lustre generator for fuzzing")
 (description "A simple random Lustre generator for fuzzing")
 (depends ocaml)
 (tags
  ("add topics" "to describe" your project)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
