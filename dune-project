(lang dune 3.16)

(name hackgammon)

(generate_opam_files true)

(source
 (github jdsee/hackgammon))

(authors "Joscha Seelig")

(maintainers)

(license LICENSE)

(documentation https://example.com)

(package
 (name hackgammon)
 (synopsis "A short synopsis")
 (description "A longer description")
 (depends
   core
   dune
   fmt
   ocaml
   (minttea (>= 0.0.3))
   terminal)
 (tags
  (topics "to describe" your project)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
