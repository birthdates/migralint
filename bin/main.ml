open Migralint

let is_sql_file name =
  let lower = String.lowercase_ascii name in
  Filename.check_suffix lower ".sql"

let collect_sql_files (path : string) : string list =
  if not (Sys.file_exists path) then begin
    Printf.eprintf "Error: path not found: %s\n" path;
    exit 2
  end;
  if Sys.is_directory path then
    Sys.readdir path
    |> Array.to_list
    |> List.filter is_sql_file
    |> List.map (fun f -> Filename.concat path f)
    |> List.sort String.compare
  else [ path ]

let read_all_file path =
  let ic = open_in path in
  let len = in_channel_length ic in
  let s = really_input_string ic len in
  close_in ic;
  s

let send_http_response oc status content_type body =
  let header =
    Printf.sprintf
      "HTTP/1.1 %s\r\nContent-Type: %s\r\nContent-Length: %d\r\nAccess-Control-Allow-Origin: *\r\nConnection: close\r\n\r\n"
      status content_type (String.length body)
  in
  output_string oc header;
  output_string oc body;
  flush oc

let serve ~port ~dir =
  let web_index =
    if Sys.file_exists "web/index.html" then "web/index.html"
    else Filename.concat (Filename.dirname Sys.executable_name) "../web/index.html"
  in
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  Unix.listen sock 16;
  Printf.printf "migralint dashboard running at http://127.0.0.1:%d\n%!" port;
  Printf.printf "Analyzing migrations in: %s\n%!" dir;
  Printf.printf "Press Ctrl+C to stop.\n%!";
  while true do
    let client, _ = Unix.accept sock in
    (try
       let ic = Unix.in_channel_of_descr client in
       let oc = Unix.out_channel_of_descr client in
       let request_line = try input_line ic with End_of_file -> "" in
       let headers = ref [] in
       let content_length = ref 0 in
       (try
          while true do
            let line = input_line ic in
            let line =
              if String.length line > 0 && line.[String.length line - 1] = '\r'
              then String.sub line 0 (String.length line - 1)
              else line
            in
            if line = "" then raise Exit;
            headers := line :: !headers;
            let lower = String.lowercase_ascii line in
            if
              String.length lower > 16
              && String.sub lower 0 16 = "content-length: "
            then
              content_length :=
                (try
                   int_of_string
                     (String.trim (String.sub line 16 (String.length line - 16)))
                 with _ -> 0)
          done
        with Exit | End_of_file -> ());
       let parts = String.split_on_char ' ' request_line in
       let meth, path =
         match parts with
         | m :: p :: _ -> (m, p)
         | _ -> ("GET", "/")
       in
       if meth = "OPTIONS" then
         send_http_response oc "204 No Content" "text/plain" ""
       else if meth = "GET" && (path = "/" || path = "/index.html") then
         let html =
           if Sys.file_exists web_index then read_all_file web_index
           else "<h1>migralint</h1><p>web/index.html not found.</p>"
         in
         send_http_response oc "200 OK" "text/html; charset=utf-8" html
       else if meth = "GET" && path = "/api/report" then begin
         let files = collect_sql_files dir in
         let rep = Report.analyze_files files in
         send_http_response oc "200 OK" "application/json; charset=utf-8"
           (Report.to_json rep)
       end else if meth = "POST" && path = "/api/analyze" then begin
         let body =
           if !content_length > 0 then really_input_string ic !content_length
           else ""
         in
         let rep = Report.analyze_string ~name:"scratch.sql" body in
         send_http_response oc "200 OK" "application/json; charset=utf-8"
           (Report.to_json rep)
       end else
         send_http_response oc "404 Not Found" "application/json"
           "{\"error\":\"not found\"}";
       close_out oc
     with _ -> (try Unix.close client with _ -> ()))
  done

let print_rules () =
  Printf.printf "\nmigralint rules (%d built-in)\n" (List.length Rules.all_rules);
  Printf.printf "────────────────────────────────────────────────────────────\n";
  List.iter
    (fun (r : Rules.rule_meta) ->
      Printf.printf "%-6s  %-7s  %-22s  %s\n"
        r.code
        (String.uppercase_ascii (Rules.severity_to_string r.severity))
        r.lock_level r.title)
    Rules.all_rules;
  print_newline ()

let print_usage () =
  print_endline "migralint — Zero-Downtime SQL Migration Analyzer (OCaml 5)";
  print_endline "";
  print_endline "Usage:";
  print_endline "  migralint scan <dir-or-file> [--format text|json] [--fail-on error|warning|none]";
  print_endline "  migralint demo [--format text|json]";
  print_endline "  migralint rules";
  print_endline "  migralint serve [--port 8080] [--dir samples/migrations]"

let () =
  let args = Array.to_list Sys.argv |> List.tl in
  let rec parse_flags fmt fail_on port dir rest =
    match rest with
    | "--format" :: v :: xs -> parse_flags v fail_on port dir xs
    | "--fail-on" :: v :: xs -> parse_flags fmt v port dir xs
    | "--port" :: v :: xs ->
        let p = try int_of_string v with _ -> 8080 in
        parse_flags fmt fail_on p dir xs
    | "--dir" :: v :: xs -> parse_flags fmt fail_on port v xs
    | _ -> (fmt, fail_on, port, dir)
  in
  let run_scan target rest =
    let fmt, fail_on, _, _ =
      parse_flags "text" "error" 8080 target rest
    in
    let files = collect_sql_files target in
    let rep = Report.analyze_files files in
    if fmt = "json" then print_endline (Report.to_json rep)
    else print_string (Report.format_text rep);
    match fail_on with
    | "error" when rep.total_errors > 0 -> exit 1
    | "warning" when rep.total_errors > 0 || rep.total_warnings > 0 -> exit 1
    | _ -> exit 0
  in
  match args with
  | "scan" :: target :: rest -> run_scan target rest
  | "demo" :: rest -> run_scan "samples/migrations" rest
  | "rules" :: _ -> print_rules ()
  | "serve" :: rest ->
      let _, _, port, dir =
        parse_flags "text" "none" 8080 "samples/migrations" rest
      in
      serve ~port ~dir
  | "-h" :: _ | "--help" :: _ | [] -> print_usage ()
  | cmd :: _ ->
      Printf.eprintf "Unknown command: %s\n\n" cmd;
      print_usage ();
      exit 2
