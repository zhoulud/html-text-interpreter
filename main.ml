let () =
  if Array.length Sys.argv < 2 then
    Printf.printf "Usage: %s <fichier.stxt>\n" Sys.argv.(0)
  else
    let input_file = Sys.argv.(1) in
    let output_file = 
      let base = Filename.chop_extension input_file in
      base ^ ".html" 
    in
    
    try
      let ic = open_in input_file in
      let lexbuf = Lexing.from_channel ic in
      let ast, macros = Parser.document Lexer.main lexbuf in
      close_in ic;
      Generator.write_html_file output_file macros ast;
      Printf.printf "Document HTML généré avec succès : %s\n" output_file
    with
    | Sys.Break -> exit 1
    | e ->
        Printf.eprintf "Erreur: %s\n" (Printexc.to_string e);
        exit 1