(lang dune 3.14)

(name dgm)

(generate_opam_files true)

(source
 (github sentinelle28/DependancyGraphMaker))

(authors "sentinelle28")

(maintainers "sentinelle28")

(license CC BY-NC)

(documentation "documentation in readme")

(package
 (name dgm)
 (synopsis "A package to build dependacy graph")
 (description "This aims at showing a project graph and its dependacy")
 (depends ocaml dune)
 )

