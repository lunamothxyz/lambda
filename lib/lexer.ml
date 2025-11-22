type token =
  | Lambda
  | Dot
  | LParen
  | RParen
  | Identifier of string

let explode s = List.of_seq (String.to_seq s)

let is_alpha c =
  let code = Char.code c in
  (code >= Char.code 'a' && code <= Char.code 'z') ||
  (code >= Char.code 'A' && code <= Char.code 'Z')

let is_digit c =
  let code = Char.code c in
  code >= Char.code '0' && code <= Char.code '9'

let is_ident_char c = is_alpha c || is_digit c || c = '\''

let string_of_chars chars =
  String.of_seq (List.to_seq chars)  

let rec tokenize (chars : char list) : token list =
  match chars with
  | [] -> []
  | ' ' :: rest | '\t' :: rest | '\n' :: rest -> tokenize rest
  | '(' :: rest -> LParen :: tokenize rest
  | ')' :: rest -> RParen :: tokenize rest
  | '.' :: rest -> Dot :: tokenize rest
  | '\\' :: rest -> Lambda :: tokenize rest
  | '\206' :: '\187' :: rest -> Lambda :: tokenize rest
  | c :: rest when is_alpha c ->
    let (ident_chars, remaining) = span is_ident_char (c :: rest) in
    Identifier (string_of_chars ident_chars) :: tokenize remaining
  | c :: _ -> failwith (Printf.sprintf "Unexpected character '%c'" c)

and span predicate list =
  let rec loop acc = function
    | x :: xs when predicate x -> loop (x :: acc) xs
    | xs -> (List.rev acc, xs)
  in loop [] list
