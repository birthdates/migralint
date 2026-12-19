(lang dune 3.16)
(name migralint)
(generate_opam_files true)

(source (github birthdates/migralint))
(license GPL-3.0-only)
(authors "birthdates")
(maintainers "birthdates")
(homepage "https://github.com/birthdates/migralint")
(bug_reports "https://github.com/birthdates/migralint/issues")

(package
 (name migralint)
 (synopsis "Zero-downtime SQL migration linter, schema tracker, and interactive dashboard")
 (description "Static analysis engine written in OCaml 5 that parses SQL migrations, tracks evolving schema state, detects table-locking and breaking changes, and serves a live web dashboard.")
 (depends (ocaml (>= 5.0))))
