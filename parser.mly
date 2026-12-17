%{
open Ast
%}

(* Différents tokens *)
%token HASH1 HASH2 ITEM NEWLINE STAR1 STAR2 
%token LBRACKET RBRACKET LPAREN RPAREN COLOR_BEGIN COLOR_MID RBRACE LBRACE EOF
%token BEGINDOC ENDDOC DEFINE
%token<string> WORD IDENT


(* Point d'entrée et type de retour *)
%start<Ast.document * (string * Ast.text) list> document

%%

(* Grammaires *)

document:
  | h=header BEGINDOC c=corps ENDDOC bin EOF { (c, h) }

bin:
  | all bin {()}
  | {()}

all:
  | HASH1 { () } | HASH2 { () } | ITEM { () } | NEWLINE { () }
  | STAR1 { () } | STAR2 { () }
  | LBRACKET { () } | RBRACKET { () }
  | LPAREN { () } | RPAREN { () }
  | COLOR_BEGIN { () } | COLOR_MID { () } | RBRACE { () } | LBRACE { () }
  | BEGINDOC { () } | ENDDOC { () } | DEFINE { () }
  | WORD { () } | IDENT { () }

header:
  | m=macro_def h=header {
      let (id, t) = m in
      if List.exists (fun (id', _) -> id = id') h then
        failwith ("Erreur : macro \\" ^ id ^ " deja definie.")
      else
        (id, t) :: h
    }
  | { [] }

macro_def:
  | DEFINE id=IDENT COLOR_MID t=texte RBRACE { (id, t) }

corps:
  | e=element NEWLINE c=corps {e :: c}
  | e=element { [e] }
  ;

element:
  | HASH1 t=texte { Title t }
  | HASH2 t=texte { Subtitle t }
  | t=texte { Paragraph t }
  | l=list_items { List l }
  

list_items:
  | ITEM LBRACE c=corps RBRACE r=list_item_r { ComplexItem c :: r }
  | ITEM t=texte r=list_item_r { SimpleItem t :: r }
  ;

list_item_r:
  | ITEM LBRACE c=corps RBRACE r=list_item_r { ComplexItem c :: r }
  | ITEM t=texte r=list_item_r { SimpleItem t :: r }
  | { [] }
  ;

texte:
  | e=element_de_texte t=texte { e :: t }
  | { [] }
  ;

element_de_texte:
  | w=WORD { Normal w }
  | i=italic { i }
  | b=bold { b }
  | l=link { l }
  | c=color { c }
  | id=IDENT { Macro id }
  ;

italic:
  | STAR1 ic=italic_content STAR1 { Italic ic }
  ;

italic_content:
  | e=element_no_italic t=italic_content { e :: t }
  | { [] }
  ;

element_no_italic:
  | w=WORD { Normal w }
  | b=bold { b }
  | l=link { l }
  | c=color { c }
  ;

bold:
  | STAR2 bc=bold_content STAR2 { Bold bc }
  ;

bold_content:
  | e=element_no_bold t=bold_content { e :: t }
  | { [] }
  ;

element_no_bold:
  | w=WORD      { Normal w }
  | i=italic    { i }
  | l=link      { l }
  | c=color     { c }
  ;

link:
  | LBRACKET l=link_content RBRACKET LPAREN u=WORD RPAREN { Link(l, u) }
  ;

link_content:
  | e=element_no_link t=link_content { e :: t }
  | { [] }
  ;

element_no_link:
  | w=WORD { Normal w }
  | i=italic { i }
  | b=bold   { b }
  | c=color  { c }
  ;

color:
  | COLOR_BEGIN c=WORD COLOR_MID cc=color_content RBRACE { Color(c, cc) }
  | COLOR_BEGIN c=IDENT COLOR_MID t=texte RBRACE { Color(c, t) }
  ;

color_content:
  | e=element_no_color t=color_content { e :: t }
  | { [] }
  ;

element_no_color:
  | w=WORD { Normal w }
  | i=italic { i }
  | b=bold   { b }
  | l=link   { l }
  ;