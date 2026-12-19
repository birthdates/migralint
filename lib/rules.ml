open Ast

type severity = Error | Warning | Info

let severity_to_string = function
  | Error -> "error"
  | Warning -> "warning"
  | Info -> "info"

type rule_meta = {
  code : string;
  title : string;
  severity : severity;
  lock_level : string;
  description : string;
  remediation : string;
}

type diagnostic = {
  rule : string;
  severity : severity;
  lock_level : string;
  file : string;
  line : int;
  col : int;
  message : string;
  remediation : string;
  snippet : string;
}

let all_rules : rule_meta list =
  [
    {
      code = "ML001";
      title = "Destructive DROP TABLE";
      severity = Error;
      lock_level = "ACCESS EXCLUSIVE";
      description = "Dropping a table permanently deletes data and breaks active queries.";
      remediation = "Deprecate reads/writes first, archive data, and use DROP TABLE IF EXISTS in a separate cleanup migration.";
    };
    {
      code = "ML002";
      title = "NOT NULL column without DEFAULT";
      severity = Error;
      lock_level = "ACCESS EXCLUSIVE";
      description = "Adding a NOT NULL column without a DEFAULT fails on non-empty tables and forces a lock.";
      remediation = "Add the column as nullable, backfill in batches, then add a NOT NULL constraint.";
    };
    {
      code = "ML003";
      title = "CREATE INDEX without CONCURRENTLY";
      severity = Warning;
      lock_level = "SHARE";
      description = "Non-concurrent index creation blocks all writes on the table until completion.";
      remediation = "Use CREATE INDEX CONCURRENTLY outside a transaction block.";
    };
    {
      code = "ML004";
      title = "DROP INDEX without CONCURRENTLY";
      severity = Warning;
      lock_level = "ACCESS EXCLUSIVE";
      description = "Dropping an index without CONCURRENTLY blocks reads and writes.";
      remediation = "Use DROP INDEX CONCURRENTLY IF EXISTS to avoid blocking live traffic.";
    };
    {
      code = "ML005";
      title = "RENAME COLUMN breaks rolling deploys";
      severity = Warning;
      lock_level = "ACCESS EXCLUSIVE";
      description = "Renaming a column immediately breaks running application instances referencing the old name.";
      remediation = "Use expand-contract: add a new column, dual-write, backfill, switch reads, then drop the old column.";
    };
    {
      code = "ML006";
      title = "RENAME TABLE breaks rolling deploys";
      severity = Warning;
      lock_level = "ACCESS EXCLUSIVE";
      description = "Renaming a table causes immediate errors for older application pods.";
      remediation = "Create the new table or use a compatibility view while migrating traffic.";
    };
    {
      code = "ML007";
      title = "Destructive DROP COLUMN";
      severity = Error;
      lock_level = "ACCESS EXCLUSIVE";
      description = "Dropping a column permanently removes data and can break SELECT * or ORM queries.";
      remediation = "Stop referencing the column in application code first, then drop it in a follow-up release.";
    };
    {
      code = "ML008";
      title = "ALTER COLUMN TYPE may rewrite table";
      severity = Warning;
      lock_level = "ACCESS EXCLUSIVE";
      description = "Changing a column type often rewrites the entire table while holding an exclusive lock.";
      remediation = "Create a new column with the target type, backfill asynchronously, and swap.";
    };
    {
      code = "ML009";
      title = "CREATE TABLE without PRIMARY KEY";
      severity = Info;
      lock_level = "NONE";
      description = "Tables without a primary key complicate replication, indexing, and row-level updates.";
      remediation = "Define an explicit PRIMARY KEY (e.g., BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY).";
    };
    {
      code = "ML010";
      title = "Unbounded UPDATE/DELETE without WHERE";
      severity = Warning;
      lock_level = "ROW EXCLUSIVE";
      description = "Mutating or deleting all rows without a WHERE clause can lock large tables and wipe data.";
      remediation = "Add a selective WHERE clause or run batched updates/deletes.";
    };
    {
      code = "ML011";
      title = "Legacy SERIAL column type";
      severity = Info;
      lock_level = "NONE";
      description = "SERIAL defaults to 32-bit INT which risks exhaustion on high-volume tables.";
      remediation = "Prefer BIGINT GENERATED ALWAYS AS IDENTITY for new tables.";
    };
    {
      code = "ML012";
      title = "ADD FOREIGN KEY without NOT VALID";
      severity = Warning;
      lock_level = "SHARE ROW EXCLUSIVE";
      description = "Adding a foreign key validates all existing rows while holding a lock on both tables.";
      remediation = "Add with NOT VALID, then run ALTER TABLE ... VALIDATE CONSTRAINT separately.";
    };
  ]

let find_rule code = List.find (fun r -> r.code = code) all_rules

let make_diag ~rule ~file ~(stmt : statement) ~message : diagnostic =
  let meta = find_rule rule in
  let snippet =
    let s = stmt.raw in
    if String.length s > 120 then String.sub s 0 117 ^ "..." else s
  in
  {
    rule = meta.code;
    severity = meta.severity;
    lock_level = meta.lock_level;
    file;
    line = stmt.span.line;
    col = stmt.span.col;
    message;
    remediation = meta.remediation;
    snippet;
  }

let check_statement ~(file : string) (stmt : statement) : diagnostic list =
  match stmt.kind with
  | Drop_table { table; _ } ->
      [
        make_diag ~rule:"ML001" ~file ~stmt
          ~message:(Printf.sprintf "DROP TABLE '%s' is destructive and acquires an ACCESS EXCLUSIVE lock" table);
      ]
  | Create_table { table; columns; has_primary_key; _ } ->
      let pk_diags =
        if not has_primary_key then
          [
            make_diag ~rule:"ML009" ~file ~stmt
              ~message:(Printf.sprintf "Table '%s' has no PRIMARY KEY defined" table);
          ]
        else []
      in
      let serial_diags =
        List.filter_map
          (fun c ->
            if c.is_serial then
              Some
                (make_diag ~rule:"ML011" ~file ~stmt
                   ~message:
                     (Printf.sprintf "Column '%s.%s' uses %s instead of IDENTITY"
                        table c.col_name c.col_type))
            else None)
          columns
      in
      pk_diags @ serial_diags
  | Alter_table { table; actions } ->
      List.concat_map
        (function
          | Add_column c ->
              if c.not_null && not c.has_default then
                [
                  make_diag ~rule:"ML002" ~file ~stmt
                    ~message:
                      (Printf.sprintf
                         "Adding NOT NULL column '%s.%s' without DEFAULT"
                         table c.col_name);
                ]
              else []
          | Drop_column col ->
              [
                make_diag ~rule:"ML007" ~file ~stmt
                  ~message:
                    (Printf.sprintf
                       "Dropping column '%s.%s' is destructive during rolling deploys"
                       table col);
              ]
          | Rename_column (old_c, new_c) ->
              [
                make_diag ~rule:"ML005" ~file ~stmt
                  ~message:
                    (Printf.sprintf
                       "Renaming column '%s.%s' to '%s' can break active queries"
                       table old_c new_c);
              ]
          | Rename_table new_tbl ->
              [
                make_diag ~rule:"ML006" ~file ~stmt
                  ~message:
                    (Printf.sprintf
                       "Renaming table '%s' to '%s' breaks running app instances"
                       table new_tbl);
              ]
          | Alter_column_type (col, new_ty) ->
              [
                make_diag ~rule:"ML008" ~file ~stmt
                  ~message:
                    (Printf.sprintf
                       "Changing type of '%s.%s' to %s may rewrite the table"
                       table col new_ty);
              ]
          | Add_foreign_key { not_valid = false; constraint_name } ->
              let label = Option.value ~default:"unnamed" constraint_name in
              [
                make_diag ~rule:"ML012" ~file ~stmt
                  ~message:
                    (Printf.sprintf
                       "Foreign key '%s' on '%s' added without NOT VALID"
                       label table);
              ]
          | _ -> [])
        actions
  | Create_index { index_name; table; concurrently = false; _ } ->
      let idx = Option.value ~default:"<anonymous>" index_name in
      let tbl = Option.value ~default:"<unknown>" table in
      [
        make_diag ~rule:"ML003" ~file ~stmt
          ~message:
            (Printf.sprintf
               "Index '%s' on '%s' created without CONCURRENTLY" idx tbl);
      ]
  | Drop_index { index_name; concurrently = false; _ } ->
      [
        make_diag ~rule:"ML004" ~file ~stmt
          ~message:
            (Printf.sprintf
               "Index '%s' dropped without CONCURRENTLY" index_name);
      ]
  | Update_stmt { table; has_where = false } ->
      [
        make_diag ~rule:"ML010" ~file ~stmt
          ~message:
            (Printf.sprintf
               "UPDATE on '%s' has no WHERE clause" table);
      ]
  | Delete_stmt { table; has_where = false } ->
      [
        make_diag ~rule:"ML010" ~file ~stmt
          ~message:
            (Printf.sprintf
               "DELETE FROM '%s' has no WHERE clause" table);
      ]
  | _ -> []
