type ast =
    | Var of string
    | Abs of string * ast
    | App of ast * ast
    | Let of string * ast * ast
    | Math of string * ast * ast
    | Num of int

type 'a parser = string -> ('a * string) list

let return x = fun s -> [(x, s)]

let (>>=) (p: 'a parser)(f: 'a -> 'b parser): 'b parser =
    fun s ->
    let rec apply = function
        | [] -> []
        | (x, rest) :: xs -> f x rest @ apply xs
    in
    apply (p s)

let (let*) = (>>=)

let (<|>) p1 p2 =
    fun s -> p1 s @ p2 s

let rec many p =
    fun s -> (many1 p <|> return []) s
and many1 p =
    let* x = p in
    let* xs = many p in
    return (x::xs)

let string_prefix s l = String.sub s 0 l
let string_pop s k = String.sub s k (String.length s - k)

let char_parser (c: char): char parser =
    fun s -> if (String.length s > 0 && s.[0] = c) then
        [(c, string_pop s 1)]
    else
        []

let string_parser (s': string): string parser =
    let len = String.length s'
    in
    fun s -> if (String.length s >= len  && String.sub s 0 len = s') then
        [(s', string_pop s len )]
    else
        []

let pred_parser (pred: char -> bool): char parser =
    fun s -> if (String.length s > 0 && pred s.[0]) then
        [(s.[0], string_pop s 1)]
    else
        []

let alpha = pred_parser (function 'a'..'z' | 'A'..'Z' -> true | _ -> false)
let num = pred_parser (function '0'..'9' -> true | _ -> false)
let arith = pred_parser (function '+' | '-' | '*' | '/'  -> true | _ -> false)
let alphanum = alpha <|> num
let whitespace = pred_parser (function ' ' | '\t' | '\r' | '\n' -> true | _ -> false)
let whitespaces = many whitespace

let whitespace_parser p =
    let* p1 = p in
    let* _ = whitespaces in
    return p1

let var_inner_parser =
    let* first = alpha in
    let* rest = many(num) in
    return (String.of_seq (List.to_seq(first::rest)))

let num_parser =
    let* v = many1(num) in
    return (Num (int_of_string (String.of_seq (List.to_seq v))))

let expr_parser = ref (fun _ -> [])
let math_expr_parser = ref (fun _ -> [])

let var_parser =
    let* x = whitespace_parser (var_inner_parser) in
    return (Var x)

let par_parser =
    let* _ = whitespace_parser (char_parser '(') in
    let* e = !expr_parser in
    let* _ = whitespace_parser (char_parser ')') in
    return e

let par_math_parser =
    let* _ = whitespace_parser (char_parser '(') in
    let* e = !math_expr_parser in
    let* _ = whitespace_parser (char_parser ')') in
    return e

let abs_parser =
    let* _ = whitespace_parser (char_parser '\\') in
    let* v = whitespace_parser (var_inner_parser) in
    let* _ = whitespace_parser (char_parser '.') in
    let* e = !expr_parser in
    return (Abs(v, e))


let math_parser =
    let* e1 = whitespace_parser(var_parser <|> par_math_parser <|> num_parser) in
    let* op = whitespace_parser arith in
    let* e2 = !math_expr_parser in
    return (Math(String.make 1 op, e1, e2))

let dummy = Var "1"

let let_parser =
    let* _ = whitespace_parser (string_parser "let") in
    let* v = whitespace_parser (var_inner_parser) in
    let* _ = whitespace_parser (char_parser '=') in
    let* e1 = !expr_parser in
    let* _ = whitespace in
    let* _ = whitespace_parser (string_parser "in") in
    let* e2 = !expr_parser in
    return (Let(v, e1, e2))

let atom_parser =
    (let_parser <|> var_parser <|> par_parser <|> abs_parser <|> num_parser)

let big_math_parser = (math_parser <|> var_parser <|> num_parser)

let copy_map_concat lst f =
  lst @ (List.concat_map f lst)

let app_parser =
    let* first = atom_parser in
    let* expr = !expr_parser in
    return (App(first, expr))


let big_parser = let_parser <|> abs_parser <|> math_parser <|> app_parser <|> var_parser <|> par_parser <|> num_parser

let () = expr_parser := big_parser
let () = math_expr_parser := big_math_parser

let filter_empty_list pairs =
  List.filter (fun (_, second) -> second = "") pairs

let run_parser =
    let* _ = whitespaces in
    big_parser

let rec ast_to_string(tree: ast) =
    match tree with
        | Var(v)-> v
        | Num(v) -> string_of_int v
        | Abs(v, t) -> "\\" ^ v ^ "." ^ ast_to_string t
        | App(t1, t2) ->
            let s1 = match t1 with
                | Abs _  -> "(" ^ ast_to_string t1 ^ ")"
                | _ -> ast_to_string t1
            in
            let s2 = match t2 with
                | Var _ -> ast_to_string t2
                | _ -> "(" ^ ast_to_string t2 ^ ")"
            in
            s1 ^ s2
        | Let(v, t1, t2) -> "let " ^ v ^ " = " ^ ast_to_string t1 ^ " in " ^ ast_to_string t2
        | Math(op, t1, t2) ->
            let s1 = match t1 with
                | Var _ | Num _ -> ast_to_string t1
                | _ -> ast_to_string t1
            in
            let s2 = match t2 with
                | Var _ | Num _ -> ast_to_string t2
                | _ -> ast_to_string t2
            in
            s1 ^ op ^ s2

let print_result ast rest =
    Printf.printf "Parsed: %s\n Not Parsed: %s\n \n" (ast_to_string ast) rest

let debug run=
    match filter_empty_list (let_parser "let x = yx in let z = x in z" ) with
       | [] -> print_endline "dupa"
       | (ast, rest)::[] -> print_result ast rest
       | xs -> List.iter(fun (ast, rest) -> print_result ast rest) xs

let test_cases = [
        "a123";
        "\\x. f x";
        "\\f.(\\x.f(x x))(\\x.f(xx))";
        "( \\y.yy )(\\x.xx)";
        "let    x    =      yx  in       let   z    =     x  in      z";
        "\\x.3 + 3 + 7";
        ]
let () =
   List.iter(fun input ->
        match filter_empty_list (run_parser input) with
        | [] -> print_endline "nie dziala"
        | (ast, rest)::_ -> print_result ast rest
    ) test_cases

