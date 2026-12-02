(lang dune 3.16)

(name hackgammon)

(generate_opam_files true)

(source
 (github jdsee/hackgammon))

(authors "Joscha Seelig")

(license MIT)

(documentation https://example.com)

(package
 (name hackgammon)
 (synopsis "A short synopsis")
 (description "A longer description")
 (depends
   alcotest
   base
   dune
   fmt
   logs
   (minttea (= 0.0.2))
   ocaml
   ppx_deriving
   ppx_jane
   ppx_string
   spices
   terminal)
 (tags
  (topics "to describe" your project)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
