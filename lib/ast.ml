type term =
  | Variable of string
  | Abstraction of string * term
  | Application of term * term

let rec free_vars (t : term) : string list =
  match t with
  | Variable v -> [v]
  | Application (t1, t2) -> (free_vars t1) @ (free_vars t2)
  | Abstraction (param, body) ->
    List.filter (fun x -> x <> param) (free_vars body)

let rec subst (arg : term) (var_name : string) (t : term) : term =
  match t with
  | Variable v ->
      if v = var_name then arg else t
  | Application (t1, t2) ->
      Application (subst arg var_name t1, subst arg var_name t2)
  | Abstraction (param, body) ->
      if param = var_name then
        t
      else
        if List.exists (fun x -> x = param) (free_vars arg)
          then let new_param = param ^ "'" in
          let new_body = subst (Variable new_param) param body in
          Abstraction (new_param, subst arg var_name new_body)
        else Abstraction(param, subst arg var_name body)

let rec eval (t : term) : term =
  match t with
  | Variable _ -> t
  | Abstraction _ -> t
  | Application (t1, t2) ->
    let func = eval t1 in
    let arg = eval t2 in
    match func with
    | Abstraction (param, body) ->
        eval (subst arg param body)
    | _ ->
      Application (func, arg) 

let rec string_of_term (t: term) : string =
  match t with
  | Variable v -> v
  | Abstraction (param, body) -> "λ" ^ param ^ "." ^ string_of_term body
  | Application (t1, t2) ->
    "(" ^ string_of_term t1 ^ " " ^ string_of_term t2 ^ ")"
