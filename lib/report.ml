open Rules

type file_summary = {
  file : string;
  statements : int;
  errors : int;
  warnings : int;
  infos : int;
  risk_score : int;
}

type report = {
  files : file_summary list;
  diagnostics : diagnostic list;
  tables : Schema.table_info list;
  total_errors : int;
  total_warnings : int;
  total_infos : int;
  risk_score : int;
}

let read_file path =
  let ic = open_in path in
  let len = in_channel_length ic in
  let content = really_input_string ic len in
  close_in ic;
  content

let severity_weight = function Error -> 25 | Warning -> 10 | Info -> 2

let analyze_files (paths : string list) : report =
  let sorted = List.sort String.compare paths in
  let schema_state = ref Schema.empty in
  let all_diags = ref [] in
  let summaries = ref [] in
  let total_err = ref 0 in
  let total_warn = ref 0 in
  let total_info = ref 0 in

  List.iter
    (fun path ->
      let content = read_file path in
      let stmts = Parser.parse_sql content in
      let file_err = ref 0 in
      let file_warn = ref 0 in
      let file_info = ref 0 in
      let file_score = ref 0 in
      let base = Filename.basename path in

      List.iter
        (fun stmt ->
          schema_state := Schema.apply_stmt !schema_state stmt;
          let diags = Rules.check_statement ~file:base stmt in
          List.iter
            (fun d ->
              file_score := !file_score + severity_weight d.severity;
              (match d.severity with
              | Error ->
                  incr file_err;
                  incr total_err
              | Warning ->
                  incr file_warn;
                  incr total_warn
              | Info ->
                  incr file_info;
                  incr total_info);
              all_diags := d :: !all_diags)
            diags)
        stmts;

      summaries :=
        {
          file = base;
          statements = List.length stmts;
          errors = !file_err;
          warnings = !file_warn;
          infos = !file_info;
          risk_score = min 100 !file_score;
        }
        :: !summaries)
    sorted;

  let raw_score = (!total_err * 25) + (!total_warn * 10) + (!total_info * 2) in
  {
    files = List.rev !summaries;
    diagnostics = List.rev !all_diags;
    tables = Schema.tables !schema_state;
    total_errors = !total_err;
    total_warnings = !total_warn;
    total_infos = !total_info;
    risk_score = min 100 raw_score;
  }

let analyze_string ~(name : string) (sql : string) : report =
  let stmts = Parser.parse_sql sql in
  let schema_state = ref Schema.empty in
  let diags = ref [] in
  let errs = ref 0 in
  let warns = ref 0 in
  let infos = ref 0 in
  List.iter
    (fun stmt ->
      schema_state := Schema.apply_stmt !schema_state stmt;
      List.iter
        (fun d ->
          (match d.severity with
          | Error -> incr errs
          | Warning -> incr warns
          | Info -> incr infos);
          diags := d :: !diags)
        (Rules.check_statement ~file:name stmt))
    stmts;
  let score = min 100 ((!errs * 25) + (!warns * 10) + (!infos * 2)) in
  {
    files =
      [
        {
          file = name;
          statements = List.length stmts;
          errors = !errs;
          warnings = !warns;
          infos = !infos;
          risk_score = score;
        };
      ];
    diagnostics = List.rev !diags;
    tables = Schema.tables !schema_state;
    total_errors = !errs;
    total_warnings = !warns;
    total_infos = !infos;
    risk_score = score;
  }

let to_json (r : report) : string =
  let files_json =
    r.files
    |> List.map (fun f ->
           Json.obj
             [
               ("file", Json.str f.file);
               ("statements", Json.int f.statements);
               ("errors", Json.int f.errors);
               ("warnings", Json.int f.warnings);
               ("infos", Json.int f.infos);
               ("risk_score", Json.int f.risk_score);
             ])
    |> Json.array
  in
  let diags_json =
    r.diagnostics
    |> List.map (fun d ->
           Json.obj
             [
               ("rule", Json.str d.rule);
               ("severity", Json.str (severity_to_string d.severity));
               ("lock_level", Json.str d.lock_level);
               ("file", Json.str d.file);
               ("line", Json.int d.line);
               ("col", Json.int d.col);
               ("message", Json.str d.message);
               ("remediation", Json.str d.remediation);
               ("snippet", Json.str d.snippet);
             ])
    |> Json.array
  in
  let tables_json =
    r.tables
    |> List.map (fun t ->
           let cols =
             t.Schema.columns
             |> List.map (fun c ->
                    Json.obj
                      [
                        ("name", Json.str c.Ast.col_name);
                        ("type", Json.str c.Ast.col_type);
                        ("not_null", Json.bool c.Ast.not_null);
                        ("has_default", Json.bool c.Ast.has_default);
                        ("primary_key", Json.bool c.Ast.is_primary_key);
                      ])
             |> Json.array
           in
           Json.obj
             [
               ("name", Json.str t.Schema.name);
               ("has_primary_key", Json.bool t.Schema.has_primary_key);
               ("indexes", Json.array (List.map Json.str t.Schema.indexes));
               ("columns", cols);
             ])
    |> Json.array
  in
  let rules_json =
    Rules.all_rules
    |> List.map (fun rm ->
           Json.obj
             [
               ("code", Json.str rm.code);
               ("title", Json.str rm.title);
               ("severity", Json.str (severity_to_string rm.severity));
               ("lock_level", Json.str rm.lock_level);
               ("description", Json.str rm.description);
               ("remediation", Json.str rm.remediation);
             ])
    |> Json.array
  in
  Json.obj
    [
      ( "summary",
        Json.obj
          [
            ("files", Json.int (List.length r.files));
            ("errors", Json.int r.total_errors);
            ("warnings", Json.int r.total_warnings);
            ("infos", Json.int r.total_infos);
            ("tables", Json.int (List.length r.tables));
            ("risk_score", Json.int r.risk_score);
          ] );
      ("files", files_json);
      ("diagnostics", diags_json);
      ("tables", tables_json);
      ("rules", rules_json);
    ]

let ansi color s = Printf.sprintf "\027[%sm%s\027[0m" color s

let format_text (r : report) : string =
  let buf = Buffer.create 1024 in
  Buffer.add_string buf
    (Printf.sprintf "\n%s  %s\n"
       (ansi "1;36" "migralint")
       (ansi "90" "Zero-Downtime SQL Migration Analyzer"));
  Buffer.add_string buf
    (Printf.sprintf "────────────────────────────────────────────────────────────\n");
  List.iter
    (fun d ->
      let badge =
        match d.severity with
        | Error -> ansi "1;31" "ERROR  "
        | Warning -> ansi "1;33" "WARN   "
        | Info -> ansi "1;34" "INFO   "
      in
      Buffer.add_string buf
        (Printf.sprintf "%s %s %s:%d:%d  %s\n"
           badge
           (ansi "1" d.rule)
           d.file d.line d.col d.message);
      Buffer.add_string buf
        (Printf.sprintf "        %s %s  %s\n"
           (ansi "90" "lock:")
           d.lock_level
           (ansi "90" ("→ " ^ d.remediation))))
    r.diagnostics;
  Buffer.add_string buf
    (Printf.sprintf "────────────────────────────────────────────────────────────\n");
  Buffer.add_string buf
    (Printf.sprintf
       "Scanned %d files | %d tables | %s %d | %s %d | %s %d | Risk Score: %d/100\n\n"
       (List.length r.files)
       (List.length r.tables)
       (ansi "31" "errors:")
       r.total_errors
       (ansi "33" "warnings:")
       r.total_warnings
       (ansi "34" "info:")
       r.total_infos
       r.risk_score);
  Buffer.contents buf
