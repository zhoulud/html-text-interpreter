(* Pour le type du texte (si c'est un texte en gras, italique, normal, etc...)*)
type text_type =
  | Normal of string
  | Italic of text
  | Bold of text
  | Link of text * string
  | Color of string * text  
  | Macro of string 
(* Liste de composante d'un texte *)
and text = text_type list

type item =
  | SimpleItem of text
  | ComplexItem of document_part list

(* Les différentes parties du document *)
and document_part =
  | Title of text
  | Subtitle of text
  | Paragraph of text
  | List of item list

(* Document entier *)
type document = document_part list