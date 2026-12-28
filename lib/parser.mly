/* SPDX-License-Identifier: MPL-2.0 */
/* Copyright (c) 2026 Jonathan D.A. Jewell */

%{
open Ast

let loc = Location.of_lexing

(* A braced block: its statements and optional final value *)
type block = { stmts : stmt list; value : expr option; block_loc : Location.t }

let block_expr b = mk_expr b.block_loc (EBlock (b.stmts, b.value))
let block_stmt b = mk_stmt b.block_loc (SExpr (block_expr b))

(* One [if] with its branches.  A missing [else] is an empty block. *)
type if_node = { cond : expr; then_b : block; else_b : block; if_loc : Location.t }

let if_expr i =
  mk_expr i.if_loc (EIf (i.cond, block_expr i.then_b, block_expr i.else_b))

let if_has_value i = Option.is_some i.then_b.value || Option.is_some i.else_b.value

let if_stmt i =
  mk_stmt i.if_loc
    (if if_has_value i then SExpr (if_expr i)
     else SIf (i.cond, i.then_b.stmts, i.else_b.stmts))

(* An [if] or block that ends the enclosing block is that block's value, when
   it has one; anywhere else it is a statement. *)
let cons_if i = function
  | ([], None) when if_has_value i -> ([], Some (if_expr i))
  | (stmts, value) -> (if_stmt i :: stmts, value)

let cons_block b = function
  | ([], None) when Option.is_some b.value -> ([], Some (block_expr b))
  | (stmts, value) -> (block_stmt b :: stmts, value)
%}

/* Tokens */

/* Keywords */
%token KW_LET KW_MUT KW_IF KW_ELSE KW_FOR KW_IN KW_FN KW_RETURN KW_MATCH
%token KW_TRUE KW_FALSE KW_STRUCT KW_CONST

/* Reversibility primitives */
%token KW_SWAP KW_INCR KW_DECR

/* Trace operations */
%token KW_TRACE KW_CHECKPOINT KW_ASSERT_INVARIANT

/* Echo residues (structured, non-total loss) */
%token KW_ECHO KW_ECHO_VISIBLE KW_ECHO_WITNESS

/* Type keywords */
%token KW_I32 KW_I64 KW_U32 KW_U64 KW_BOOL

/* Operators */
%token PLUS MINUS STAR SLASH PERCENT
%token EQ NEQ LT LE GT GE
%token AND OR NOT
%token BIT_AND BIT_OR BIT_XOR BIT_NOT
%token ASSIGN XOR_ASSIGN
%token ARROW FAT_ARROW DOT_DOT

/* Delimiters */
%token LPAREN RPAREN LBRACE RBRACE LBRACK RBRACK
%token COMMA COLON SEMICOLON DOT

/* Literals and identifiers */
%token <int64> INT
%token <string> IDENT
%token <string> STRING

%token EOF

/* Operator precedence and associativity */
%left OR
%left AND
%left BIT_OR
%left BIT_XOR
%left BIT_AND
%left EQ NEQ
%left LT LE GT GE
%left PLUS MINUS
%left STAR SLASH PERCENT
%nonassoc NOT BIT_NOT
%nonassoc UMINUS
%nonassoc DOT LBRACK

/* Start symbol */
%start <Ast.program> program

%%

/* ========== PROGRAM ========== */

program:
  | decls = list(decl) EOF { { module_name = None; declarations = decls } }
  ;

decl:
  | func = function_decl { func }
  | st = struct_decl { st }
  | c = const_decl { c }
  ;

/* ========== FUNCTION DECLARATION ========== */

function_decl:
  | KW_FN name = IDENT LPAREN params = separated_list(COMMA, param) RPAREN
    ARROW ret = typ body = block
    {
      mk_decl (loc $loc) (DFunction {
        name;
        params;
        return_type = ret;
        body;
      })
    }
  ;

param:
  | name = IDENT COLON t = typ { (name, t) }
  ;

/* ========== STRUCT DECLARATION ========== */

struct_decl:
  | KW_STRUCT name = IDENT LBRACE fields = separated_list(COMMA, field) RBRACE
    {
      mk_decl (loc $loc) (DStruct {
        name;
        fields;
      })
    }
  ;

field:
  | name = IDENT COLON t = typ { (name, t) }
  ;

/* ========== CONST DECLARATION ========== */

const_decl:
  | KW_CONST name = IDENT COLON t = typ ASSIGN e = expr SEMICOLON
    {
      mk_decl (loc $loc) (DConst {
        name;
        typ = t;
        value = e;
      })
    }
  ;

/* ========== TYPES ========== */

typ:
  | KW_I32 { TPrim TI32 }
  | KW_I64 { TPrim TI64 }
  | KW_U32 { TPrim TU32 }
  | KW_U64 { TPrim TU64 }
  | KW_BOOL { TPrim TBool }
  | LPAREN RPAREN { TPrim TUnit }
  | LBRACK t = typ RBRACK { TArray (t, None) }
  | LBRACK t = typ SEMICOLON n = INT RBRACK { TArray (t, Some (Int64.to_int n)) }
  | KW_ECHO LBRACK src = typ COMMA base = typ RBRACK { TEcho (src, base) }
  | name = IDENT { TStruct name }
  ;

/* ========== STATEMENTS ========== */

block:
  | LBRACE stmts = list(stmt) RBRACE { stmts }
  ;

stmt:
  | s = plain_stmt { s }
  | i = if_node { if_stmt i }
  | i = if_node SEMICOLON { if_stmt i }
  | b = value_block { block_stmt b }
  | b = value_block SEMICOLON { block_stmt b }
  ;

/* Statements that cannot be mistaken for the final value of a block */
plain_stmt:
  | s = simple_stmt SEMICOLON { s }
  | s = for_stmt { s }
  | s = reversible_stmt SEMICOLON { s }
  | s = trace_stmt SEMICOLON { s }
  ;

/* A block that may end in a value.  Written right-recursively, so an expression
   is read before deciding whether it is a statement or the final value. */
value_block:
  | LBRACE b = value_block_rest
    { let (stmts, value) = b in { stmts; value; block_loc = loc $loc } }
  ;

value_block_rest:
  | RBRACE { ([], None) }
  | e = stmt_expr RBRACE { ([], Some e) }
  | s = plain_stmt rest = value_block_rest
    { let (stmts, value) = rest in (s :: stmts, value) }
  | i = if_node rest = value_block_rest { cons_if i rest }
  | i = if_node SEMICOLON rest = value_block_rest
    { let (stmts, value) = rest in (if_stmt i :: stmts, value) }
  | b = value_block rest = value_block_rest { cons_block b rest }
  | b = value_block SEMICOLON rest = value_block_rest
    { let (stmts, value) = rest in
      (block_stmt b :: stmts, value) }
  ;

if_node:
  | KW_IF cond = cond_expr then_b = value_block
    { let if_loc = loc $loc in
      { cond; then_b; else_b = { stmts = []; value = None; block_loc = if_loc }; if_loc } }
  | KW_IF cond = cond_expr then_b = value_block KW_ELSE else_b = value_block
    { { cond; then_b; else_b; if_loc = loc $loc } }
  | KW_IF cond = cond_expr then_b = value_block KW_ELSE i = if_node
    { let (stmts, value) = cons_if i ([], None) in
      { cond; then_b; else_b = { stmts; value; block_loc = i.if_loc }; if_loc = loc $loc } }
  ;

simple_stmt:
  | KW_LET name = IDENT t = option(type_annotation) ASSIGN e = expr
    { mk_stmt (loc $loc) (SLet (name, t, e)) }
  | KW_LET KW_MUT name = IDENT t = option(type_annotation) ASSIGN e = expr
    { mk_stmt (loc $loc) (SLetMut (name, t, e)) }
  | name = IDENT ASSIGN e = expr
    { mk_stmt (loc $loc) (SAssign (name, e)) }
  | KW_RETURN e = option(expr)
    { mk_stmt (loc $loc) (SReturn e) }
  | e = stmt_expr
    { mk_stmt (loc $loc) (SExpr e) }
  ;

type_annotation:
  | COLON t = typ { t }
  ;

for_stmt:
  | KW_FOR var = IDENT KW_IN start = INT DOT_DOT end_ = INT body = block
    { mk_stmt (loc $loc) (SForRange (var, start, end_, body)) }
  ;

reversible_stmt:
  | KW_SWAP LPAREN a = IDENT COMMA b = IDENT RPAREN
    { mk_stmt (loc $loc) (SSwap (a, b)) }
  | KW_INCR LPAREN x = IDENT COMMA delta = expr RPAREN
    { mk_stmt (loc $loc) (SIncr (x, delta)) }
  | KW_DECR LPAREN x = IDENT COMMA delta = expr RPAREN
    { mk_stmt (loc $loc) (SDecr (x, delta)) }
  | x = IDENT XOR_ASSIGN e = expr
    { mk_stmt (loc $loc) (SXorAssign (x, e)) }
  ;

trace_stmt:
  | KW_TRACE LPAREN event = STRING args = preceded(COMMA, expr)* RPAREN
    { mk_stmt (loc $loc) (STrace (event, args)) }
  | KW_CHECKPOINT LPAREN label = STRING RPAREN
    { mk_stmt (loc $loc) (SCheckpoint label) }
  | KW_ASSERT_INVARIANT LPAREN cond = expr COMMA msg = STRING RPAREN
    { mk_stmt (loc $loc) (SAssertInvariant (cond, msg)) }
  ;

/* ========== EXPRESSIONS ========== */

/* The three kinds of expression differ only in what they may contain without
   parentheses:

     expr       anything
     stmt_expr  does not start with an [if] or block, which would be a
                statement of its own; later operands may be anything
     cond_expr  no [if], block or struct literal anywhere, so in
                [if c { ... }] the brace opens the branch

   [first] is what may start the expression, [rest] what may start its other
   operands. */
expr:
  | e = gen_expr(any_atom, any_atom) { e }
  ;

stmt_expr:
  | e = gen_expr(struct_atom, any_atom) { e }
  ;

cond_expr:
  | e = gen_expr(paren_atom, paren_atom) { e }
  ;

paren_atom:
  | LPAREN e = expr RPAREN { e }
  ;

struct_atom:
  | e = paren_atom { e }
  | name = IDENT LBRACE fields = separated_list(COMMA, struct_field) RBRACE
    { mk_expr (loc $loc) (EStruct (name, fields)) }
  ;

any_atom:
  | e = struct_atom { e }
  | i = if_node { if_expr i }
  | b = value_block { block_expr b }
  ;

gen_expr(first, rest):
  | e = first { e }
  | n = INT { mk_expr (loc $loc) (ELiteral (LInt n)) }
  | KW_TRUE { mk_expr (loc $loc) (ELiteral (LBool true)) }
  | KW_FALSE { mk_expr (loc $loc) (ELiteral (LBool false)) }
  | LPAREN RPAREN { mk_expr (loc $loc) (ELiteral LUnit) }
  | name = IDENT { mk_expr (loc $loc) (EVar name) }
  | name = IDENT LPAREN args = separated_list(COMMA, expr) RPAREN
    { mk_expr (loc $loc) (ECall (name, args)) }
  | e = gen_expr(first, rest) LBRACK idx = expr RBRACK
    { mk_expr (loc $loc) (EIndex (e, idx)) }
  | e = gen_expr(first, rest) DOT field = IDENT
    { mk_expr (loc $loc) (EField (e, field)) }
  | KW_ECHO LPAREN src = expr COMMA base = expr RPAREN
    { mk_expr (loc $loc) (EEcho (src, base)) }
  | KW_ECHO_VISIBLE LPAREN e = expr RPAREN
    { mk_expr (loc $loc) (EEchoVisible e) }
  | KW_ECHO_WITNESS LPAREN e = expr RPAREN
    { mk_expr (loc $loc) (EEchoWitness e) }
  | e1 = gen_expr(first, rest) PLUS e2 = gen_expr(rest, rest) { mk_expr (loc $loc) (EBinop (Add, e1, e2)) }
  | e1 = gen_expr(first, rest) MINUS e2 = gen_expr(rest, rest) { mk_expr (loc $loc) (EBinop (Sub, e1, e2)) }
  | e1 = gen_expr(first, rest) STAR e2 = gen_expr(rest, rest) { mk_expr (loc $loc) (EBinop (Mul, e1, e2)) }
  | e1 = gen_expr(first, rest) SLASH e2 = gen_expr(rest, rest) { mk_expr (loc $loc) (EBinop (Div, e1, e2)) }
  | e1 = gen_expr(first, rest) PERCENT e2 = gen_expr(rest, rest) { mk_expr (loc $loc) (EBinop (Mod, e1, e2)) }
  | e1 = gen_expr(first, rest) EQ e2 = gen_expr(rest, rest) { mk_expr (loc $loc) (EBinop (Eq, e1, e2)) }
  | e1 = gen_expr(first, rest) NEQ e2 = gen_expr(rest, rest) { mk_expr (loc $loc) (EBinop (Neq, e1, e2)) }
  | e1 = gen_expr(first, rest) LT e2 = gen_expr(rest, rest) { mk_expr (loc $loc) (EBinop (Lt, e1, e2)) }
  | e1 = gen_expr(first, rest) LE e2 = gen_expr(rest, rest) { mk_expr (loc $loc) (EBinop (Le, e1, e2)) }
  | e1 = gen_expr(first, rest) GT e2 = gen_expr(rest, rest) { mk_expr (loc $loc) (EBinop (Gt, e1, e2)) }
  | e1 = gen_expr(first, rest) GE e2 = gen_expr(rest, rest) { mk_expr (loc $loc) (EBinop (Ge, e1, e2)) }
  | e1 = gen_expr(first, rest) AND e2 = gen_expr(rest, rest) { mk_expr (loc $loc) (EBinop (And, e1, e2)) }
  | e1 = gen_expr(first, rest) OR e2 = gen_expr(rest, rest) { mk_expr (loc $loc) (EBinop (Or, e1, e2)) }
  | e1 = gen_expr(first, rest) BIT_AND e2 = gen_expr(rest, rest) { mk_expr (loc $loc) (EBinop (BitAnd, e1, e2)) }
  | e1 = gen_expr(first, rest) BIT_OR e2 = gen_expr(rest, rest) { mk_expr (loc $loc) (EBinop (BitOr, e1, e2)) }
  | e1 = gen_expr(first, rest) BIT_XOR e2 = gen_expr(rest, rest) { mk_expr (loc $loc) (EBinop (BitXor, e1, e2)) }
  | MINUS e = gen_expr(rest, rest) %prec UMINUS { mk_expr (loc $loc) (EUnop (Neg, e)) }
  | NOT e = gen_expr(rest, rest) { mk_expr (loc $loc) (EUnop (Not, e)) }
  | BIT_NOT e = gen_expr(rest, rest) { mk_expr (loc $loc) (EUnop (BitNot, e)) }
  ;

struct_field:
  | name = IDENT COLON e = expr { (name, e) }
  ;
