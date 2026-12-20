%token <string> IDENT
%token <string> TYPE_IDENT
%token <int> NUM
%token BR_OPN BR_CLS CBR_OPN CBR_CLS
%token ARROW ASTER BAR CARET COLON COMMA EQ GE GT LE LT MINUS  NEQ PLUS
%token SLASH SEMICOLON

%token KW_ELSE KW_FALSE KW_FUN KW_METHOD KW_SETTER KW_IF KW_MATCH
%token KW_LET KW_TRUE KW_VAR KW_WHILE KW_MODULE KW_PRIVATE KW_RETURN
%token KW_ABSTRACT KW_EXTERN KW_GLOBAL KW_LOCAL KW_IMPORT KW_BREAK KW_CONTINUE
%token KW_OPEN KW_TYPE
%token EOF

%start <Surface.program> program

%right ARROW KW_IN KW_ELSE SEMICOLON
%left COLON
%right COMMA
%nonassoc EQ NEQ GT GE LT LE
%right TSUM
%left  PLUS MINUS
%right TPAIR
%left  ASTER SLASH

%{

open Surface

type arg =
  | ArgVar   of var
  | ArgAnnot of var * type_expr
  | ArgType  of var

type def_data =
  | DLet    of var * arg node list * type_expr option * expr
  | DLetRec of var * arg node list * type_expr option * expr
  | DType   of var * type_expr

let desugar_fun =
  List.fold_right (fun arg body ->
    { start_pos = arg.start_pos;
      end_pos   = body.end_pos;
      data      =
        match arg.data with
        | ArgVar x        -> EFun(x, None, body)
        | ArgAnnot(x, tp) -> EFun(x, Some tp, body)
        | ArgType x       -> ETFun(x, body)
    })

let desugar_fix f args body =
  match args with
  | [] -> assert false
  | ({ data = ArgType _; _ } as arg) :: _ ->
    Utils.report_error_pp arg.start_pos arg.end_pos
      "Type argument cannot be the first argument of a recursive function."
  | { data = ArgVar x; start_pos; _ } :: args ->
    { start_pos = start_pos;
      end_pos   = body.end_pos;
      data      = EFix(f, x, None, desugar_fun args body)
    }
  | { data = ArgAnnot(x, tp); start_pos; _ } :: args ->
    { start_pos = start_pos;
      end_pos   = body.end_pos;
      data      = EFix(f, x, Some tp, desugar_fun args body)
    }

let desugar_fun_annot tp_opt body =
  match tp_opt with
  | None    -> body
  | Some tp ->
    { data = EAnnot(body, tp);
      start_pos = body.start_pos;
      end_pos   = body.end_pos;
    }

let rec extract_type_annot e =
  match e.data with
  | EAnnot(_, tp) -> Some tp
  | EFun(_, Some tp1, body) | EFix(_, _, Some tp1, body) ->
    extract_type_annot body |>
    Option.map (fun tp2 ->
      { data      = TArrow(tp1, tp2);
        start_pos = tp1.start_pos;
        end_pos   = tp2.end_pos;
      })
  | ETFun(x, body) ->
    extract_type_annot body |>
    Option.map (fun tp ->
      { data      = TForall(x, tp);
        start_pos = e.start_pos;
        end_pos   = tp.end_pos;
      })
  | _ -> None

let add_fix_annot e =
  match extract_type_annot e with
  | None    -> e
  | Some tp -> { e with data = EAnnot(e, tp) }

let desugar_defs =
  List.fold_right (fun def rest ->
    { start_pos = def.start_pos;
      end_pos   = rest.end_pos;
      data      =
        match def.data with
        | DLet(x, args, tp_opt, body) ->
          ELet(x, desugar_fun args (desugar_fun_annot tp_opt body), rest)
        | DLetRec(f, args, tp_opt, body) ->
          ELet(f,
            add_fix_annot (desugar_fix f args
              (desugar_fun_annot tp_opt body)),
            rest)
        | DType(x, tp) -> EType(x, tp, rest)
    })

%}

%%

%inline
node(data):
  | data=data {
      { data      = data;
        start_pos = $startpos;
        end_pos   = $endpos;
      }
    }
  ;


(*
program:
  | defs=list(node(def)) u=node(eof) { desugar_defs defs u }
  ;

eof:
  | EOF { EUnit }
  ;

def:
  | KW_LET x=IDENT args=list(node(arg)) tp_opt=option(type_annot) EQ
    body=expr {
      DLet(x, args, tp_opt, body)
    }
  | KW_LET KW_REC x=IDENT args=nonempty_list(node(arg))
    tp_opt=option(type_annot) EQ body=expr {
      DLetRec(x, args, tp_opt, body)
    }
  | KW_TYPE x=IDENT EQ tp=type_expr {
      DType(x, tp)
    }
  ;

type_expr:
  | tp=node(type_expr_data) { tp }
  ;

type_expr_data:
  | BR_OPN tp=type_expr_data BR_CLS { tp }
  | KW_UNIT { TUnit }
  | KW_BOOL { TBool }
  | KW_INT  { TInt }
  | x=IDENT { TVar x }
  | tp1=type_expr ARROW tp2=type_expr { TArrow(tp1, tp2) }
  | tp1=type_expr ASTER tp2=type_expr %prec TPAIR { TPair(tp1, tp2) }
  | tp1=type_expr PLUS  tp2=type_expr %prec TSUM  { TSum(tp1, tp2) }
  | CBR_OPN x=IDENT CBR_CLS ARROW tp=type_expr    { TForall(x, tp) }
  ;

type_annot:
  | COLON tp=type_expr { tp }
  ;

arg:
  | x=IDENT                             { ArgVar x }
  | BR_OPN x=IDENT tp=type_annot BR_CLS { ArgAnnot(x, tp) }
  | CBR_OPN x=IDENT CBR_CLS             { ArgType x }
  ;

expr: e=node(expr_data) { e }

expr_data:
  | e=expr_app_data { e }
  | defs=nonempty_list(node(def)) KW_IN body=expr
    { (desugar_defs defs body).data }
  | KW_FUN args=nonempty_list(node(arg)) ARROW body=expr
    { (desugar_fun args body).data }
  | KW_FIX f=IDENT args=nonempty_list(node(arg)) ARROW body=expr
    { (desugar_fix f args body).data }
  | e1=expr COMMA e2=expr { EPair(e1, e2) }
  | KW_CASE e1=expr KW_OF option(BAR)
    KW_INL x1=IDENT ARROW e2=expr BAR
    KW_INR x2=IDENT ARROW e3=expr
    { ECase(e1, (x1, e2), (x2, e3)) }
  | KW_IF e1=expr KW_THEN e2=expr KW_ELSE e3=expr
    { EIf(e1, e2, e3) }
  | e1=expr SEMICOLON e2=expr { ESeq(e1, e2) }
  | e=expr COLON tp=type_expr { EAnnot(e, tp) }
  | e1=expr op=node(op) e2=expr {
      EApp(
        { start_pos = e1.start_pos;
          end_pos   = op.end_pos;
          data      = EApp(op, e1)
        },
        e2)
    }
  ;

expr_app: e=node(expr_app_data) { e }
expr_app_data:
  | e=expr_simple_data { e }
  | e1=expr_app e2=expr_simple { EApp(e1, e2) }
  | KW_FST e=expr_simple { EFst e }
  | KW_SND e=expr_simple { ESnd e }
  | KW_INL e=expr_simple { EInl e }
  | KW_INR e=expr_simple { EInr e }
  | e1=expr_app CBR_OPN tp=type_expr CBR_CLS { ETApp(e1, tp) }
  ;

expr_simple: e=node(expr_simple_data) { e }

expr_simple_data:
  | BR_OPN e=expr_data BR_CLS { e }
  | BR_OPN BR_CLS { EUnit }
  | KW_TRUE       { EBool true }
  | KW_FALSE      { EBool false }
  | n=NUM         { ENum n }
  | x=IDENT       { EVar x }
  | x=IDENT CARET { EUnroll x }
  ;

%inline
op:
  | PLUS  { EVar "+"  }
  | MINUS { EVar "-"  }
  | ASTER { EVar "*"  }
  | SLASH { EVar "/"  }
  | EQ    { EVar "="  }
  | NEQ   { EVar "<>" }
  | GT    { EVar ">"  }
  | GE    { EVar ">=" }
  | LT    { EVar "<"  }
  | LE    { EVar "<=" }
  ;
*)

