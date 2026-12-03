{
  open Parser
  open Lexing
}

let var   = ['_' 'a'-'z'] ['_' 'a'-'z' '0'-'9' ''']*
let digit = ['0'-'9']
let int   = '-'? digit+
let float = '-'? digit+ ('.' digit+?)

rule token = parse
    "--" [^'\n']* '\n' { Lexing.new_line lexbuf; token lexbuf }
  | '\n'               { Lexing.new_line lexbuf; token lexbuf }
  | [' ' '\t']         { token lexbuf }
  | int                { INT (int_of_string(lexeme lexbuf)) }
  | float              { FLOAT (float_of_string(lexeme lexbuf)) }
  | "let"              { LET }
  | "rec"              { REC }
  | "in"               { IN }
  | "if"               { IF }
  | "then"             { THEN }
  | "else"             { ELSE }
  | "true"             { TRUE }
  | "false"            { FALSE }
  | "->"               { ARROW }
  | "="                { ASSIGN }
  | ":"                { POINTS }
  | "+"                { PLUS }
  | "-"                { MINUS }
  | "*"                { MULT }
  | "/"                { DIV }
  | "("                { LPAR }
  | ")"                { RPAR }
  | ">"                { GT }
  | ">="               { GTEQ }
  | "<"                { LT }
  | "<="               { LTEQ }
  | "=="               { EQ }
  | "!="               { NEQ }
  | "&&"               { AND }
  | "||"               { OR }
  | "["                { LPARRECT }
  | "]"                { RPARRECT }
  | ","                { COMMA }
  | "."                { POINT }
  | "\\"               { LAMBDA }
  | var                { VAR (lexeme lexbuf) }
  | eof                { EOF }

{
}
