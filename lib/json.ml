let escape_string (s : string) : string =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (function
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\b' -> Buffer.add_string buf "\\b"
      | '\012' -> Buffer.add_string buf "\\f"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 0x20 ->
          Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let str s = "\"" ^ escape_string s ^ "\""
let int i = string_of_int i
let bool b = if b then "true" else "false"
let array items = "[" ^ String.concat "," items ^ "]"

let obj fields =
  fields
  |> List.map (fun (k, v) -> str k ^ ":" ^ v)
  |> String.concat ","
  |> fun s -> "{" ^ s ^ "}"
