# migralint

[![CI](https://github.com/birthdates/migralint/actions/workflows/ci.yml/badge.svg)](https://github.com/birthdates/migralint/actions/workflows/ci.yml)
![OCaml](https://img.shields.io/badge/OCaml-5.x-ec6813?logo=ocaml&logoColor=white)
![License: GPL-3.0](https://img.shields.io/badge/License-GPLv3-blue.svg)

**Zero-downtime SQL migration linter, schema state tracker, and interactive web dashboard** built with a pure **OCaml 5** core engine and zero external opam dependencies.

Catch table-locking `ALTER TABLE` statements, missing `CONCURRENTLY` indexes, non-nullable columns without defaults, destructive drops, and rolling-deploy hazards **before** they hit production.

![migralint Dashboard Preview](docs/preview-dashboard.svg)

---

## Features

- **Pure OCaml 5 Static Analysis Engine** — Custom SQL lexer, recursive-descent DDL/DML parser, span tracking, and deterministic JSON serializer using only the OCaml standard library (`unix`, `str`).
- **12 Built-in Zero-Downtime Safety Rules (`ML001`–`ML012`)** — Flags lock levels (`ACCESS EXCLUSIVE`, `SHARE`, `SHARE ROW EXCLUSIVE`, `ROW EXCLUSIVE`) and gives actionable remediation tips.
- **Chronological Schema Evolution Tracker** — Folds migrations in order to maintain live table, column, and index state.
- **Built-in Web Dashboard (`migralint serve`)** — Zero-Node, zero-bundler interactive UI served directly by the OCaml binary with file filtering, schema inspection, rule reference, and a live SQL check sandbox.
- **CI-Ready CLI** — Supports `--format text|json` and `--fail-on error|warning|none`.

---

## Quick Start

Requires **OCaml >= 5.0** and **Dune >= 3.16**.

```bash
# Build and run the demo scan on bundled sample migrations
make demo

# Run the test suite
make test

# Launch the interactive web dashboard at http://127.0.0.1:8080
make serve
```

### CLI Usage

```bash
# Scan a directory or single SQL file
_build/default/bin/main.exe scan path/to/migrations/

# Output structured JSON for CI pipelines
_build/default/bin/main.exe scan path/to/migrations/ --format json --fail-on warning

# List all built-in lint rules
_build/default/bin/main.exe rules

# Start the live dashboard for your own migrations
_build/default/bin/main.exe serve --port 8080 --dir path/to/migrations/
```

---

## Built-in Rules

| Code | Severity | Lock Level | Description |
| :--- | :--- | :--- | :--- |
| `ML001` | `ERROR` | `ACCESS EXCLUSIVE` | Destructive `DROP TABLE` |
| `ML002` | `ERROR` | `ACCESS EXCLUSIVE` | `ADD COLUMN ... NOT NULL` without `DEFAULT` |
| `ML003` | `WARN` | `SHARE` | `CREATE INDEX` without `CONCURRENTLY` |
| `ML004` | `WARN` | `ACCESS EXCLUSIVE` | `DROP INDEX` without `CONCURRENTLY` |
| `ML005` | `WARN` | `ACCESS EXCLUSIVE` | `RENAME COLUMN` breaks rolling deploys |
| `ML006` | `WARN` | `ACCESS EXCLUSIVE` | `RENAME TABLE` breaks rolling deploys |
| `ML007` | `ERROR` | `ACCESS EXCLUSIVE` | Destructive `DROP COLUMN` |
| `ML008` | `WARN` | `ACCESS EXCLUSIVE` | `ALTER COLUMN ... TYPE` may rewrite table |
| `ML009` | `INFO` | `NONE` | `CREATE TABLE` missing `PRIMARY KEY` |
| `ML010` | `WARN` | `ROW EXCLUSIVE` | Unbounded `UPDATE` / `DELETE` without `WHERE` |
| `ML011` | `INFO` | `NONE` | Legacy `SERIAL` column type (prefer `IDENTITY`) |
| `ML012` | `WARN` | `SHARE ROW EXCLUSIVE` | `ADD CONSTRAINT ... FOREIGN KEY` without `NOT VALID` |

---

## Project Structure

```
migralint/
├── lib/
│   ├── lexer.ml        # SQL tokenizer with line/column spans
│   ├── ast.ml          # Typed DDL/DML AST
│   ├── parser.ml       # Recursive-descent SQL statement parser
│   ├── schema.ml       # Chronological schema state folder
│   ├── rules.ml        # ML001-ML012 safety & lock analysis rules
│   ├── json.ml         # Zero-dependency JSON serializer
│   └── report.ml       # ANSI terminal & JSON report formatter
├── bin/
│   └── main.ml         # CLI & built-in OCaml HTTP dashboard server
├── web/
│   └── index.html      # Interactive dark-mode web dashboard
├── samples/migrations/ # Bundled realistic PostgreSQL demo migrations
├── test/
│   └── test_migralint.ml
├── docs/
│   └── preview-dashboard.svg
├── .github/workflows/ci.yml
├── Makefile
└── LICENSE             # GPL-3.0
```

---

## License

Licensed under the **GNU General Public License v3.0** — see [LICENSE](LICENSE) for details.
