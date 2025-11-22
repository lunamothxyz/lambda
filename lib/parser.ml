open Ast
open Lexer

let rec parse_atom (tokens : token list) : (term * token list) =
  match tokens with
  | Identifier name :: rest ->
      (Variable name, rest)
  | LParen :: rest ->
    let (t, remaining) = parse_term rest in
    (match remaining with
     | RParen :: final_rest -> (t, final_rest)
     | _ -> failwith "Expected closing parenthesis")
  | _ -> failwith "Expected a variable or parenthesized expression)"

and parse_application (tokens : token list) : (term * token list) =
  let (left, rest) = parse_atom tokens in
  let rec loop acc current_tokens =
    match current_tokens with
    | Identifier _ :: _ | LParen :: _ ->
        let (arg, next_tokens) = parse_atom current_tokens in
        loop (Application (acc, arg)) next_tokens
    | _ -> (acc, current_tokens)    
  in
  loop left rest

and parse_term (tokens : token list) : term * token list =
  match tokens with
  | Lambda :: Identifier param :: Dot :: rest ->
    let (body, remaining) = parse_term rest in
    (Abstraction (param, body), remaining)
  | Lambda :: _ -> failwith "Expected identifier after lambda"
  | _ -> parse_application tokens
