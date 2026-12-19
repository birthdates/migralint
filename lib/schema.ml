open Ast

type table_info = {
  name : string;
  columns : column_def list;
  indexes : string list;
  has_primary_key : bool;
}

module StringMap = Map.Make (String)

type t = table_info StringMap.t

let empty : t = StringMap.empty

let norm_name s = String.lowercase_ascii s

let apply_stmt (state : t) (stmt : statement) : t =
  match stmt.kind with
  | Create_table { table; columns; has_primary_key; _ } ->
      let key = norm_name table in
      StringMap.add key
        { name = table; columns; indexes = []; has_primary_key }
        state
  | Drop_table { table; _ } -> StringMap.remove (norm_name table) state
  | Alter_table { table; actions } ->
      let key = norm_name table in
      let existing =
        match StringMap.find_opt key state with
        | Some t -> t
        | None ->
            { name = table; columns = []; indexes = []; has_primary_key = false }
      in
      let updated, final_key =
        List.fold_left
          (fun (tbl, k) act ->
            match act with
            | Add_column c ->
                ({ tbl with columns = tbl.columns @ [ c ] }, k)
            | Drop_column col ->
                let cols =
                  List.filter
                    (fun c -> norm_name c.col_name <> norm_name col)
                    tbl.columns
                in
                ({ tbl with columns = cols }, k)
            | Rename_column (old_c, new_c) ->
                let cols =
                  List.map
                    (fun c ->
                      if norm_name c.col_name = norm_name old_c then
                        { c with col_name = new_c }
                      else c)
                    tbl.columns
                in
                ({ tbl with columns = cols }, k)
            | Rename_table new_name ->
                ({ tbl with name = new_name }, norm_name new_name)
            | Alter_column_type (col, new_ty) ->
                let cols =
                  List.map
                    (fun c ->
                      if norm_name c.col_name = norm_name col then
                        { c with col_type = new_ty }
                      else c)
                    tbl.columns
                in
                ({ tbl with columns = cols }, k)
            | Add_foreign_key _ | Other_alter _ -> (tbl, k))
          (existing, key) actions
      in
      let state =
        if final_key <> key then StringMap.remove key state else state
      in
      StringMap.add final_key updated state
  | Create_index { index_name = Some idx; table = Some tbl; _ } ->
      let key = norm_name tbl in
      (match StringMap.find_opt key state with
      | Some info ->
          StringMap.add key { info with indexes = info.indexes @ [ idx ] } state
      | None -> state)
  | _ -> state

let tables (state : t) : table_info list =
  StringMap.bindings state |> List.map snd
