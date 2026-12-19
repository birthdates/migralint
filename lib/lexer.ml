type span = {
  line : int;
  col : int;
  offset : int;
}

type token_kind =
  | Ident of string
  | String of string
  | Number of string
  | LParen
  | RParen
  | Comma
  | Semicolon
  | Dot
  | Eq
  | Other of char
  | Eof

type token = {
  kind : token_kind;
  text : string;
  span : span;
}

let is_ident_start = function
  | 'a' .. 'z' | 'A' .. 'Z' | '_' -> true
  | _ -> false

let is_ident_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '$' -> true
  | _ -> false

let is_digit = function
  | '0' .. '9' -> true
  | _ -> false

let tokenize (input : string) : token list =
  let len = String.length input in
  let pos = ref 0 in
  let line = ref 1 in
  let col = ref 1 in
  let acc = ref [] in

  let cur_span () = { line = !line; col = !col; offset = !pos } in
  let advance () =
    if !pos < len then begin
      if input.[!pos] = '\n' then begin
        incr line;
        col := 1
      end else
        incr col;
      incr pos
    end
  in
  let peek offset =
    let i = !pos + offset in
    if i >= 0 && i < len then Some input.[i] else None
  in

  let emit kind text span = acc := { kind; text; span } :: !acc in

  while !pos < len do
    match input.[!pos] with
    | ' ' | '\t' | '\r' | '\n' -> advance ()
    | '-' when peek 1 = Some '-' ->
        while !pos < len && input.[!pos] <> '\n' do
          advance ()
        done
    | '/' when peek 1 = Some '*' ->
        advance ();
        advance ();
        let closed = ref false in
        while !pos < len && not !closed do
          if input.[!pos] = '*' && peek 1 = Some '/' then begin
            advance ();
            advance ();
            closed := true
          end else
            advance ()
        done
    | '\'' ->
        let sp = cur_span () in
        let buf = Buffer.create 16 in
        advance ();
        let done_str = ref false in
        while !pos < len && not !done_str do
          let c = input.[!pos] in
          if c = '\'' then begin
            if peek 1 = Some '\'' then begin
              Buffer.add_char buf '\'';
              advance ();
              advance ()
            end else begin
              advance ();
              done_str := true
            end
          end else begin
            Buffer.add_char buf c;
            advance ()
          end
        done;
        let s = Buffer.contents buf in
        emit (String s) ("'" ^ s ^ "'") sp
    | '"' ->
        let sp = cur_span () in
        let buf = Buffer.create 16 in
        advance ();
        let done_id = ref false in
        while !pos < len && not !done_id do
          let c = input.[!pos] in
          if c = '"' then begin
            advance ();
            done_id := true
          end else begin
            Buffer.add_char buf c;
            advance ()
          end
        done;
        let s = Buffer.contents buf in
        emit (Ident s) s sp
    | '(' ->
        let sp = cur_span () in
        advance ();
        emit LParen "(" sp
    | ')' ->
        let sp = cur_span () in
        advance ();
        emit RParen ")" sp
    | ',' ->
        let sp = cur_span () in
        advance ();
        emit Comma "," sp
    | ';' ->
        let sp = cur_span () in
        advance ();
        emit Semicolon ";" sp
    | '.' ->
        let sp = cur_span () in
        advance ();
        emit Dot "." sp
    | '=' ->
        let sp = cur_span () in
        advance ();
        emit Eq "=" sp
    | c when is_ident_start c ->
        let sp = cur_span () in
        let start = !pos in
        while !pos < len && is_ident_char input.[!pos] do
          advance ()
        done;
        let s = String.sub input start (!pos - start) in
        emit (Ident s) s sp
    | c when is_digit c ->
        let sp = cur_span () in
        let start = !pos in
        while !pos < len && (is_digit input.[!pos] || input.[!pos] = '.') do
          advance ()
        done;
        let s = String.sub input start (!pos - start) in
        emit (Number s) s sp
    | c ->
        let sp = cur_span () in
        advance ();
        emit (Other c) (String.make 1 c) sp
  done;
  emit Eof "" (cur_span ());
  List.rev !acc
