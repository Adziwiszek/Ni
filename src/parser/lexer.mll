(** Lexer *)


{

open Parser

}

let whitespace = ['\011'-'\r' '\t' ' ']

let id_start = ['a'-'z' 'A'-'Z' '_']
let id_char = ['a'-'z' 'A'-'Z' '0'-'9' '_']

let ident = id_start id_char*
let num   = ['-' '+']? ['0'-'9']+

rule token = parse
  | whitespace+ { token lexbuf }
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
  | "bool"  { KW_BOOL   }
  | "case"  { KW_CASE   }
  | "else"  { KW_ELSE   }
  | "false" { KW_FALSE  }
  | "fix"   { KW_FIX    }
  | "fst"   { KW_FST    }
  | "fun"   { KW_FUN    }
  | "if"    { KW_IF     }
  | "in"    { KW_IN     }
  | "inl"   { KW_INL    }
  | "inr"   { KW_INR    }
  | "int"   { KW_INT    }
  | "let"   { KW_LET    }
  | "of"    { KW_OF     }
  | "rec"   { KW_REC    }
  | "snd"   { KW_SND    }
  | "then"  { KW_THEN   }
  | "true"  { KW_TRUE   }
  | "type"  { KW_TYPE   }
  | "unit"  { KW_UNIT   }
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

