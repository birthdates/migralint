type column_def = {
  col_name : string;
  col_type : string;
  not_null : bool;
  has_default : bool;
  is_primary_key : bool;
  is_serial : bool;
}

type alter_action =
  | Add_column of column_def
  | Drop_column of string
  | Rename_column of string * string
  | Rename_table of string
  | Alter_column_type of string * string
  | Add_foreign_key of { constraint_name : string option; not_valid : bool }
  | Other_alter of string

type stmt_kind =
  | Create_table of {
      table : string;
      if_not_exists : bool;
      columns : column_def list;
      has_primary_key : bool;
    }
  | Drop_table of {
      table : string;
      if_exists : bool;
    }
  | Alter_table of {
      table : string;
      actions : alter_action list;
    }
  | Create_index of {
      index_name : string option;
      table : string option;
      concurrently : bool;
      if_not_exists : bool;
    }
  | Drop_index of {
      index_name : string;
      concurrently : bool;
      if_exists : bool;
    }
  | Update_stmt of {
      table : string;
      has_where : bool;
    }
  | Delete_stmt of {
      table : string;
      has_where : bool;
    }
  | Other_stmt of string

type statement = {
  kind : stmt_kind;
  span : Lexer.span;
  raw : string;
}
