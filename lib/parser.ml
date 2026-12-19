open Ast
open Lexer

let upper = String.uppercase_ascii

let is_kw (tok : Lexer.token) kw =
  match tok.kind with
  | Lexer.Ident s -> upper s = kw
  | _ -> false

let split_statements (tokens : token list) : token list list =
  let rec go cur acc = function
    | [] | [ { kind = Eof; _ } ] ->
        let acc = if cur = [] then acc else List.rev cur :: acc in
        List.rev acc
    | { kind = Semicolon; _ } :: rest ->
        let acc = if cur = [] then acc else List.rev cur :: acc in
        go [] acc rest
    | t :: rest -> go (t :: cur) acc rest
  in
  go [] [] tokens

let rec skip_parens depth = function
  | [] -> []
  | { kind = LParen; _ } :: rest -> skip_parens (depth + 1) rest
  | { kind = RParen; _ } :: rest ->
      if depth <= 1 then rest else skip_parens (depth - 1) rest
  | _ :: rest -> skip_parens depth rest

let take_qualified_name = function
  | { kind = Ident a; _ } :: { kind = Dot; _ } :: { kind = Ident b; _ } :: rest ->
      (Some (a ^ "." ^ b), rest)
  | { kind = Ident a; _ } :: rest -> (Some a, rest)
  | rest -> (None, rest)

let has_kw_in tokens kw = List.exists (fun t -> is_kw t kw) tokens

let raw_of_tokens tokens =
  tokens
  |> List.map (fun t -> t.text)
  |> String.concat " "
  |> String.trim

let split_top_level_commas (tokens : token list) : token list list =
  let rec go depth cur acc = function
    | [] ->
        let acc = if cur = [] then acc else List.rev cur :: acc in
        List.rev acc
    | ({ kind = LParen; _ } as t) :: rest -> go (depth + 1) (t :: cur) acc rest
    | ({ kind = RParen; _ } as t) :: rest ->
        go (max 0 (depth - 1)) (t :: cur) acc rest
    | { kind = Comma; _ } :: rest when depth = 0 ->
        let acc = if cur = [] then acc else List.rev cur :: acc in
        go 0 [] acc rest
    | t :: rest -> go depth (t :: cur) acc rest
  in
  go 0 [] [] tokens

let extract_paren_body (tokens : token list) : token list option =
  let rec find_open = function
    | [] -> None
    | { kind = LParen; _ } :: rest -> Some rest
    | _ :: rest -> find_open rest
  in
  match find_open tokens with
  | None -> None
  | Some after_open ->
      let rec collect depth acc = function
        | [] -> Some (List.rev acc)
        | ({ kind = LParen; _ } as t) :: rest ->
            collect (depth + 1) (t :: acc) rest
        | { kind = RParen; _ } :: _ when depth = 0 -> Some (List.rev acc)
        | ({ kind = RParen; _ } as t) :: rest ->
            collect (depth - 1) (t :: acc) rest
        | t :: rest -> collect depth (t :: acc) rest
      in
      collect 0 [] after_open

let contains_seq tokens seq =
  let rec match_prefix toks kws =
    match (toks, kws) with
    | _, [] -> true
    | t :: ts, k :: ks when is_kw t k -> match_prefix ts ks
    | _ -> false
  in
  let rec scan = function
    | [] -> false
    | (_ :: rest) as toks -> match_prefix toks seq || scan rest
  in
  scan tokens

let parse_column_def (tokens : token list) : column_def option =
  match tokens with
  | { kind = Ident name; _ } :: rest ->
      let kw = upper name in
      if
        List.mem kw
          [ "CONSTRAINT"; "PRIMARY"; "UNIQUE"; "FOREIGN"; "CHECK"; "EXCLUDE" ]
      then None
      else
        let col_type =
          match rest with
          | { kind = Ident ty; _ } :: _ -> upper ty
          | _ -> "UNKNOWN"
        in
        let not_null = contains_seq rest [ "NOT"; "NULL" ] in
        let has_default = has_kw_in rest "DEFAULT" in
        let is_primary_key = contains_seq rest [ "PRIMARY"; "KEY" ] in
        let is_serial =
          List.mem col_type [ "SERIAL"; "BIGSERIAL"; "SMALLSERIAL" ]
        in
        Some
          {
            col_name = name;
            col_type;
            not_null;
            has_default;
            is_primary_key;
            is_serial;
          }
  | _ -> None

let parse_alter_action (tokens : token list) : alter_action =
  match tokens with
  | t1 :: t2 :: rest when is_kw t1 "ADD" && is_kw t2 "COLUMN" -> (
      let rest =
        match rest with
        | a :: b :: c :: r
          when is_kw a "IF" && is_kw b "NOT" && is_kw c "EXISTS" -> r
        | r -> r
      in
      match parse_column_def rest with
      | Some c -> Add_column c
      | None -> Other_alter (raw_of_tokens tokens))
  | t1 :: rest when is_kw t1 "ADD" ->
      if contains_seq rest [ "FOREIGN"; "KEY" ] then
        let cname =
          match rest with
          | c :: { kind = Ident n; _ } :: _ when is_kw c "CONSTRAINT" -> Some n
          | _ -> None
        in
        let not_valid = contains_seq rest [ "NOT"; "VALID" ] in
        Add_foreign_key { constraint_name = cname; not_valid }
      else (
        match rest with
        | c :: _ when is_kw c "CONSTRAINT" -> Other_alter (raw_of_tokens tokens)
        | _ -> (
            match parse_column_def rest with
            | Some c -> Add_column c
            | None -> Other_alter (raw_of_tokens tokens)))
  | t1 :: t2 :: rest when is_kw t1 "DROP" && is_kw t2 "COLUMN" -> (
      let rest =
        match rest with
        | a :: b :: r when is_kw a "IF" && is_kw b "EXISTS" -> r
        | r -> r
      in
      match rest with
      | { kind = Ident col; _ } :: _ -> Drop_column col
      | _ -> Other_alter (raw_of_tokens tokens))
  | t1 :: t2 :: { kind = Ident old_c; _ } :: t4 :: { kind = Ident new_c; _ } :: _
    when is_kw t1 "RENAME" && is_kw t2 "COLUMN" && is_kw t4 "TO" ->
      Rename_column (old_c, new_c)
  | t1 :: t2 :: rest when is_kw t1 "RENAME" && is_kw t2 "TO" -> (
      match take_qualified_name rest with
      | Some new_tbl, _ -> Rename_table new_tbl
      | None, _ -> Other_alter (raw_of_tokens tokens))
  | t1 :: t2 :: { kind = Ident col; _ } :: rest
    when is_kw t1 "ALTER" && is_kw t2 "COLUMN" ->
      if has_kw_in rest "TYPE" then
        let new_ty =
          let rec find_ty = function
            | [] -> "UNKNOWN"
            | t :: { kind = Ident ty; _ } :: _ when is_kw t "TYPE" -> upper ty
            | _ :: r -> find_ty r
          in
          find_ty rest
        in
        Alter_column_type (col, new_ty)
      else Other_alter (raw_of_tokens tokens)
  | _ -> Other_alter (raw_of_tokens tokens)

let parse_statement (tokens : token list) : statement option =
  match tokens with
  | [] -> None
  | first :: _ ->
      let sp = first.span in
      let raw = raw_of_tokens tokens in
      let kind =
        match tokens with
        | t1 :: t2 :: rest when is_kw t1 "CREATE" && is_kw t2 "TABLE" ->
            let ine, rest =
              match rest with
              | a :: b :: c :: r
                when is_kw a "IF" && is_kw b "NOT" && is_kw c "EXISTS" ->
                  (true, r)
              | r -> (false, r)
            in
            let table =
              match take_qualified_name rest with Some n, _ -> n | None, _ -> "unknown"
            in
            let body_items =
              match extract_paren_body rest with
              | Some b -> split_top_level_commas b
              | None -> []
            in
            let columns = List.filter_map parse_column_def body_items in
            let has_pk =
              List.exists (fun c -> c.is_primary_key) columns
              || List.exists
                   (fun item -> contains_seq item [ "PRIMARY"; "KEY" ])
                   body_items
            in
            Create_table { table; if_not_exists = ine; columns; has_primary_key = has_pk }
        | t1 :: t2 :: rest when is_kw t1 "DROP" && is_kw t2 "TABLE" ->
            let ie, rest =
              match rest with
              | a :: b :: r when is_kw a "IF" && is_kw b "EXISTS" -> (true, r)
              | r -> (false, r)
            in
            let table =
              match take_qualified_name rest with Some n, _ -> n | None, _ -> "unknown"
            in
            Drop_table { table; if_exists = ie }
        | t1 :: t2 :: rest when is_kw t1 "ALTER" && is_kw t2 "TABLE" ->
            let rest =
              match rest with
              | a :: b :: r when is_kw a "IF" && is_kw b "EXISTS" -> r
              | r -> r
            in
            let rest =
              match rest with
              | a :: r when is_kw a "ONLY" -> r
              | r -> r
            in
            let table, rest =
              match take_qualified_name rest with
              | Some n, r -> (n, r)
              | None, r -> ("unknown", r)
            in
            let action_groups = split_top_level_commas rest in
            let actions = List.map parse_alter_action action_groups in
            Alter_table { table; actions }
        | t1 :: rest
          when is_kw t1 "CREATE"
               && (match rest with
                  | a :: _ when is_kw a "INDEX" -> true
                  | a :: b :: _ when is_kw a "UNIQUE" && is_kw b "INDEX" -> true
                  | _ -> false) ->
            let rest =
              match rest with
              | a :: b :: r when is_kw a "UNIQUE" && is_kw b "INDEX" -> r
              | a :: r when is_kw a "INDEX" -> r
              | r -> r
            in
            let concurrently, rest =
              match rest with
              | a :: r when is_kw a "CONCURRENTLY" -> (true, r)
              | r -> (false, r)
            in
            let ine, rest =
              match rest with
              | a :: b :: c :: r
                when is_kw a "IF" && is_kw b "NOT" && is_kw c "EXISTS" ->
                  (true, r)
              | r -> (false, r)
            in
            let index_name, rest =
              match rest with
              | a :: _ when is_kw a "ON" -> (None, rest)
              | { kind = Ident n; _ } :: r -> (Some n, r)
              | r -> (None, r)
            in
            let table =
              let rec find_on = function
                | [] -> None
                | a :: r when is_kw a "ON" -> fst (take_qualified_name r)
                | _ :: r -> find_on r
              in
              find_on rest
            in
            Create_index
              { index_name; table; concurrently; if_not_exists = ine }
        | t1 :: t2 :: rest when is_kw t1 "DROP" && is_kw t2 "INDEX" ->
            let concurrently, rest =
              match rest with
              | a :: r when is_kw a "CONCURRENTLY" -> (true, r)
              | r -> (false, r)
            in
            let ie, rest =
              match rest with
              | a :: b :: r when is_kw a "IF" && is_kw b "EXISTS" -> (true, r)
              | r -> (false, r)
            in
            let index_name =
              match take_qualified_name rest with
              | Some n, _ -> n
              | None, _ -> "unknown"
            in
            Drop_index { index_name; concurrently; if_exists = ie }
        | t1 :: rest when is_kw t1 "UPDATE" ->
            let table, rest =
              match take_qualified_name rest with
              | Some n, r -> (n, r)
              | None, r -> ("unknown", r)
            in
            Update_stmt { table; has_where = has_kw_in rest "WHERE" }
        | t1 :: t2 :: rest when is_kw t1 "DELETE" && is_kw t2 "FROM" ->
            let table, rest =
              match take_qualified_name rest with
              | Some n, r -> (n, r)
              | None, r -> ("unknown", r)
            in
            Delete_stmt { table; has_where = has_kw_in rest "WHERE" }
        | _ -> Other_stmt raw
      in
      Some { kind; span = sp; raw }

let parse_sql (input : string) : statement list =
  let tokens = Lexer.tokenize input in
  split_statements tokens |> List.filter_map parse_statement
