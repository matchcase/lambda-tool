(lang dune 3.0)
(using menhir 2.1)
(name lambda_tool)
(version 0.1.0)
(license LGPL-3.0-or-later)
(authors "Sarthak Shah")
(homepage "https://github.com/matchcase/lambda-tool")
(source (github matchcase/lambda-tool))

(generate_opam_files true)

(package
 (name lambda_tool)
 (synopsis "A prescriptive type system for safe LLM tool composition")
 (description "λ-Tool: Type-safe composition of LLM tools with row types, linear types, and mandatory error handling")
 (depends
  (ocaml (>= 5.0))
  dune
  menhir
  (ppx_deriving (>= 5.0))
  (qcheck (and (>= 0.21) :with-test))
  (qcheck-alcotest (and (>= 0.21) :with-test))
  (alcotest (and (>= 1.7) :with-test))
  (yojson (>= 2.0))))
