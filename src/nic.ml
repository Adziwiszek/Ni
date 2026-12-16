let parse_file fname =
  let chan =
    try open_in fname with
    | Sys_error msg ->
      Printf.eprintf "Error: %s\n" msg;
      exit 1
  in
  let lexbuf = Lexing.from_channel chan in
  lexbuf.lex_curr_p <- { lexbuf.lex_curr_p with pos_fname = fname };
  try
    let program = Parsing.Main.parse_prog Parsing.Lexer.token lexbuf in
    close_in chan;
    program
  with
  | Parsing.Parser.Error ->
    Utils.report_error_pp
      lexbuf.lex_start_p
      lexbuf.lex_curr_p
      "unexpected token `%s'"
      (Lexing.lexeme lexbuf)

let pipeline fname =
  let _ = parse_file fname in
  ()

let _ =
  if Array.length Sys.argv <> 2 then
    Printf.eprintf "Usage: %s FILE\n" Sys.argv.(0)
  else
    try pipeline Sys.argv.(1) with
    | Utils.Fatal_error -> exit 1
