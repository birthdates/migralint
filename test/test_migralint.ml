open Migralint

let assert_true msg cond =
  if not cond then begin
    Printf.eprintf "FAIL: %s\n" msg;
    exit 1
  end

let has_rule rule (rep : Report.report) =
  List.exists (fun (d : Rules.diagnostic) -> d.rule = rule) rep.diagnostics

let test_lexer () =
  let toks = Lexer.tokenize "-- comment\nCREATE TABLE users (id INT);" in
  assert_true "lexer produces tokens" (List.length toks >= 7);
  match toks with
  | t :: _ -> assert_true "lexer tracks line after comment" (t.span.line = 2)
  | [] -> assert_true "lexer non-empty" false

let test_clean_migration () =
  let sql =
    {|
    CREATE TABLE accounts (
      id BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
      email TEXT NOT NULL,
      created_at TIMESTAMPTZ NOT NULL DEFAULT now()
    );
    CREATE INDEX CONCURRENTLY idx_accounts_email ON accounts (email);
    |}
  in
  let rep = Report.analyze_string ~name:"clean.sql" sql in
  assert_true "clean migration has 0 errors" (rep.total_errors = 0);
  assert_true "clean migration has 0 warnings" (rep.total_warnings = 0);
  assert_true "clean migration has 0 infos" (rep.total_infos = 0);
  assert_true "schema tracks accounts table" (List.length rep.tables = 1)

let test_all_hazard_rules () =
  let sql =
    {|
    CREATE TABLE events (id SERIAL PRIMARY KEY, payload TEXT);
    CREATE TABLE audit_log (payload TEXT);
    DROP TABLE old_sessions;
    ALTER TABLE events ADD COLUMN tenant_id INT NOT NULL;
    ALTER TABLE events DROP COLUMN payload;
    ALTER TABLE events RENAME COLUMN tenant_id TO org_id;
    ALTER TABLE events RENAME TO app_events;
    ALTER TABLE app_events ALTER COLUMN org_id TYPE BIGINT;
    ALTER TABLE app_events ADD CONSTRAINT fk_org FOREIGN KEY (org_id) REFERENCES orgs(id);
    CREATE INDEX idx_events_org ON app_events (org_id);
    DROP INDEX idx_events_legacy;
    DELETE FROM audit_log;
    |}
  in
  let rep = Report.analyze_string ~name:"hazards.sql" sql in
  List.iter
    (fun rule -> assert_true ("detected " ^ rule) (has_rule rule rep))
    [
      "ML001";
      "ML002";
      "ML003";
      "ML004";
      "ML005";
      "ML006";
      "ML007";
      "ML008";
      "ML009";
      "ML010";
      "ML011";
      "ML012";
    ]

let test_schema_evolution () =
  let sql =
    {|
    CREATE TABLE users (id BIGINT PRIMARY KEY, name TEXT);
    ALTER TABLE users ADD COLUMN email TEXT;
    ALTER TABLE users RENAME COLUMN name TO full_name;
    ALTER TABLE users DROP COLUMN email;
    CREATE INDEX CONCURRENTLY idx_users_name ON users (full_name);
    |}
  in
  let rep = Report.analyze_string ~name:"evo.sql" sql in
  match rep.tables with
  | [ tbl ] ->
      assert_true "table name is users" (tbl.name = "users");
      assert_true "2 columns remain" (List.length tbl.columns = 2);
      assert_true "column renamed to full_name"
        (List.exists (fun c -> c.Ast.col_name = "full_name") tbl.columns);
      assert_true "index recorded" (List.mem "idx_users_name" tbl.indexes)
  | _ -> assert_true "expected exactly 1 table" false

let test_json_escaping () =
  let escaped = Json.escape_string "hello \"world\"\nline2" in
  assert_true "json escapes quotes and newlines"
    (escaped = "hello \\\"world\\\"\\nline2")

let () =
  test_lexer ();
  test_clean_migration ();
  test_all_hazard_rules ();
  test_schema_evolution ();
  test_json_escaping ();
  print_endline "All migralint tests passed!"
