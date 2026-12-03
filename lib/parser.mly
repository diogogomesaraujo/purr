%{
open Common
open Ast
%}

%token <id> VAR
%token <int> INT
%token <float> FLOAT
%token LET REC IN
%token IF THEN ELSE
%token TRUE FALSE
%token ARROW
%token POINT POINTS
%token ASSIGN
%token PLUS MINUS MULT DIV
%token LPAR RPAR LPARRECT RPARRECT
%token COMMA
%token LAMBDA
%token GT GTEQ LT LTEQ
%token NEQ EQ AND OR
%token EOF

%start <Term.t> prog

%%

prog:
  | e = expr; EOF { e }
  ;
