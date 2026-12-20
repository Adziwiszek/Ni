(** Lexer *)

{

open Parser

}

let whitespace = ['\011' '\012' '\r' '\t' ' ']

let id_start = ['a'-'z' 'A'-'Z' '_']
let id_char = ['a'-'z' 'A'-'Z' '0'-'9' '_']

let ident = id_start id_char*
let num   = ['-' '+']? ['0'-'9']+

rule token = parse
  | whitespace+ { token lexbuf }
  | "#" { line_comment lexbuf }  
  | "{#" (['!'-'|' '~']* as comment_name) {
    multiline_comment lexbuf comment_name 
  }
  | "\n" { Lexing.new_line lexbuf; token lexbuf }
  | "//" [^ '\n']* { token lexbuf }
  | "("     { BR_OPN    }
  | ")"     { BR_CLS    }
  | "{"     { CBR_OPN   }
  | "}"     { CBR_CLS   }
  | "->"    { ARROW     }
  | "*"     { ASTER     }
  | "|"     { BAR       }
  | "^"     { CARET     }
  | ":"     { COLON     }
  | ","     { COMMA     }
  | "="     { EQ        }
  | ">="    { GE        }
  | ">"     { GT        }
  | "<="    { LE        }
  | "<"     { LT        }
  | "-"     { MINUS     }
  | "<>"    { NEQ       }
  | "+"     { PLUS      }
  | ";"     { SEMICOLON }
  | "/"     { SLASH     }
  | "else" { KW_ELSE }
  | "false" { KW_FALSE }
  | "fun" { KW_FUN }
  | "method" { KW_METHOD }
  | "setter" { KW_SETTER }
  | "if" { KW_IF }
  | "match" { KW_MATCH }
  | "let" { KW_LET }
  | "true" { KW_TRUE }
  | "var" { KW_VAR }
  | "while" { KW_WHILE }
  | "module" { KW_MODULE }
  | "private" { KW_PRIVATE }
  | "return" { KW_RETURN }
  | "abstract" { KW_ABSTRACT }
  | "extern" { KW_EXTERN }
  | "global" { KW_GLOBAL }
  | "local" { KW_LOCAL }
  | "import" { KW_IMPORT }
  | "break" { KW_BREAK }
  | "continue" { KW_CONTINUE }
  | "open" { KW_OPEN }
  | "type" { KW_TYPE }
  | ident as x { IDENT x }
  | num as x   { NUM (int_of_string x) }
  | eof  { EOF }
  | _ as c {
      Utils.report_error_pp
        lexbuf.lex_start_p
        lexbuf.lex_curr_p
        "Unexpected character: '%s'"
        (Char.escaped c)
    }

and line_comment = parse
  | "\n" { Lexing.new_line lexbuf; token lexbuf }
  | eof { EOF }
  | _ { line_comment lexbuf }

and multiline_comment comment_name = parse
  | "\n" { Lexing.new_line lexbuf; multiline_comment comment_name lexbuf }
  | "{#" (['!'-'|' '~']* as comment_name) {
    multiline_comment lexbuf comment_name
  }
  | (['!'-'|' '~']* as comment_end) "#}" {
    if comment_end = comment_name then 
      () 
    else 
      multiline_comment comment_end lexbuf 
  }
  | _ as c { multiline_comment comment_name lexbuf }
