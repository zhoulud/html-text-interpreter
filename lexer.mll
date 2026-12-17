{
open Parser
}

let whitespace = [' ' '\t']
let newline = '\n' | '\r' | "\r\n"
let word = [^ '*' '#' '\\' '[' ']' '(' ')' '{' '}' ' ' '\n' '\t'] (* Mise à jour: ajout de { et } *)
let empty = newline (whitespace* newline)+ whitespace*

rule main = parse
    | "\\begindocument" whitespace* word+ {failwith "new line after \\begindocument"}
    | "\\begindocument" newline { BEGINDOC }
    | "\\enddocument" { ENDDOC }
    | "\\define{" { DEFINE }
    | '\\' ['a'-'z''A'-'Z']+ as id { IDENT (String.sub id 1 (String.length id - 1)) }
    | whitespace+     { WORD " "}     
    | "#" whitespace* { HASH1 }
    | "##" whitespace* { HASH2 }
    | word+ { WORD (Lexing.lexeme lexbuf) }
    | "\\item" whitespace* (word* whitespace*)* "\\item" { failwith "two items in the same line" }
    | newline whitespace* "\\item" whitespace* { ITEM }
    | "\\item" whitespace* { ITEM }
    | "\\color{" { COLOR_BEGIN }  
    | "}{" { COLOR_MID }
    | "}" newline {RBRACE}
    | "{" { LBRACE }     
    | "}" { RBRACE }       
    | newline { WORD " "} 
    | empty { NEWLINE }
    | "*" { STAR1 }
    | "**" { STAR2 }
    | "[" { LBRACKET }
    | "]" { RBRACKET }
    | "(" { LPAREN }
    | ")" { RPAREN }
    | eof { EOF } 
    | _ { failwith "unexpected character" }