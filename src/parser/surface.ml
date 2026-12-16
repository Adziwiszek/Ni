(** Abstract syntax tree of a parsed program *)

(** Node of AST, that contains additional information about the location. *)
type 'a node = {
  data      : 'a;
  start_pos : Lexing.position;
  end_pos   : Lexing.position
}

(** Variables are represented as strings *)
type var = string

(** Type expressions. Each node stores additional information about the location
 * in the source, just to be able to produce better error messages. *)
type type_expr = type_expr_data node
and type_expr_data =
  | TUnit
  | TBool
  | TInt
  | TVar    of var
  | TArrow  of type_expr * type_expr
  | TPair   of type_expr * type_expr
  | TSum    of type_expr * type_expr
  | TForall of var * type_expr

(** Expressions. Each node stores additional information about the location
 * in the source, just to be able to produce better error messages. *)
type expr = expr_data node
and expr_data =
  | EUnit
  | EBool   of bool
  | ENum    of int
  | EVar    of var
  | ELet    of var * expr * expr
  | EFun    of var * type_expr option * expr
  | EFix    of var * var * type_expr option * expr
  | EApp    of expr * expr
  | EPair   of expr * expr
  | EFst    of expr
  | ESnd    of expr
  | EInl    of expr
  | EInr    of expr
  | ECase   of expr * clause * clause
  | EIf     of expr * expr * expr
  | ESeq    of expr * expr
  | EType   of var  * type_expr * expr
  | EUnroll of var
  | ETFun   of var  * expr
  | ETApp   of expr * type_expr
  | EAnnot  of expr * type_expr

and clause = var * expr

(** Complete programs. They are just expressions in our case *)
type program = expr

