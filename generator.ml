open Ast

let html_echappement s =
  let buffer = Buffer.create (String.length s) in
  String.iter (fun c ->
    match c with
    | '<' -> Buffer.add_string buffer "&lt;"
    | '>' -> Buffer.add_string buffer "&gt;"
    | '&' -> Buffer.add_string buffer "&amp;"
    | '"' -> Buffer.add_string buffer "&quot;"
    | '\'' -> Buffer.add_string buffer "&#39;"
    | _ -> Buffer.add_char buffer c
  ) s;
  Buffer.contents buffer

let rec string_of_text = function
  | [] -> ""
  | Normal s :: t -> s ^ string_of_text t
  | Italic t1 :: t -> string_of_text t1 ^ string_of_text t
  | Bold t1 :: t -> string_of_text t1 ^ string_of_text t
  | Link (t1, _) :: t -> string_of_text t1 ^ string_of_text t
  | Color (_, t1) :: t -> string_of_text t1 ^ string_of_text t
  | Macro name :: t -> "\\" ^ name ^ string_of_text t

(* Expansion des macros dans le texte *)
let rec expand_text macros text =
  List.flatten (List.map (expand_text_type macros) text)

and expand_text_type macros = function
  | Macro name ->
      (try List.assoc name macros with Not_found -> failwith ("Macro non definie: " ^ name))
  | Italic t -> [Italic (expand_text macros t)]
  | Bold t -> [Bold (expand_text macros t)]
  | Link (t, url) -> [Link (expand_text macros t, url)]
  | Color (c, t) ->
      let is_hex_color s =
        String.length s = 6 &&
        String.for_all (fun ch ->
          ('0' <= ch && ch <= '9') ||
          ('A' <= ch && ch <= 'F') ||
          ('a' <= ch && ch <= 'f')
        ) s
      in
      let macro_name =
        if String.length c > 0 && c.[0] = '\\' then
          String.sub c 1 (String.length c - 1)
        else
          c
      in
      let c_expanded =
        match List.assoc_opt macro_name macros with
        | Some value -> string_of_text value
        | None ->
            if is_hex_color c then c
            else failwith ("Couleur ou macro couleur non reconnue : " ^ c)
      in
      [Color (c_expanded, expand_text macros t)]
  | Normal s -> [Normal s]

let rec expand_document_part macros = function
  | Title t -> Title (expand_text macros t)
  | Subtitle t -> Subtitle (expand_text macros t)
  | Paragraph t -> Paragraph (expand_text macros t)
  | List items -> List (List.map (expand_item macros) items)

and expand_item macros = function
  | SimpleItem t -> SimpleItem (expand_text macros t)
  | ComplexItem parts -> ComplexItem (List.map (expand_document_part macros) parts)

(* Conversion récursive des éléments de texte en HTML *)
let rec html_of_text_type = function
  | Normal s -> html_echappement s
  | Italic elements -> "<em>" ^ html_of_text elements ^ "</em>"
  | Bold elements -> "<strong>" ^ html_of_text elements ^ "</strong>"
  | Link (text, url) -> "<a href=\"" ^  html_echappement url ^ "\">" ^ html_of_text text ^ "</a>"
  | Color (color_code, text) ->
      "<span style=\"color:#" ^ html_echappement color_code ^ "\">" ^
      html_of_text text ^
      "</span>"
  | Macro name -> failwith ("Macro non expandee lors de la génération HTML : " ^ name)

and html_of_text elements =
  String.concat "" (List.map html_of_text_type elements)

and html_of_item = function
  | SimpleItem text ->
      "<li>" ^ html_of_text text ^ "</li>"
  | ComplexItem parts ->
      let parts_html = String.concat "\n" (List.map html_of_document_part parts) in
      "<li>" ^ parts_html ^ "</li>"

and html_of_document_part = function
  | Title text ->
      "<h1>" ^ html_of_text text ^ "</h1>"
  | Subtitle text ->
      "<h2>" ^ html_of_text text ^ "</h2>"
  | Paragraph text ->
      "<p>" ^ html_of_text text ^ "</p>"
  | List items ->
      "<ul>\n" ^
      String.concat "\n" (List.map html_of_item items) ^
      "\n</ul>"

let html_of_document_with_macros macros doc =
  let doc_expanded = List.map (expand_document_part macros) doc in
  let html_body = String.concat "\n" (List.map html_of_document_part doc_expanded) in
  "<!DOCTYPE html>\n\
   <html>\n\
   <head>\n\
   <meta charset=\"UTF-8\">\n\
   <title>SimpleText Document To HTML</title>\n\
   <style>\n\
   a { color: blue; text-decoration: none; }\n\
   em { font-style: italic; }\n\
   strong { font-weight: bold; }\n\
   </style>\n\
   </head>\n\
   <body>\n" ^
   html_body ^
   "\n</body>\n\
   </html>"

let write_html_file filename macros doc =
  let html = html_of_document_with_macros macros doc in
  let out_channel = open_out filename in
  output_string out_channel html;
  close_out out_channel
