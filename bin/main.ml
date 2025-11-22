open Lambda

let rec repl () =
  print_string "\027[0;35mlambda> \027[0m";
  flush stdout;
  let src = read_line () in
  let tokens = Lexer.tokenize (Lexer.explode src) in
  let term, _ = Parser.parse_term tokens in
  let res = Ast.eval term in
  print_endline (Ast.string_of_term res);
  repl ()
  
let () = repl ()
