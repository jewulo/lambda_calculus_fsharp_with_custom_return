// For more information see https://aka.ms/fsharp-console-apps
// https://www.youtube.com/playlist?list=PLfzJKXh_D71QOtpol6UIguWDUj4JiYWoj

// https://www.youtube.com/watch?v=x0UIKtFo5g8&list=PLfzJKXh_D71QOtpol6UIguWDUj4JiYWoj&index=8

(*
    Examples:

    \x.x                            => \x.x

    x                               => error!!!!

    (\x.x \y.y)                     => \y.y

    ((\x.\y.x  \a.(a a))  \b.b)    => \a.(a a)
*)

// Define the alphabet of valid variable characters
let alphabet = ['a'..'z']

type Token =
    | LParen
    | RParen
    | Lambda
    | Dot
    | Variable of char

let rec tokenize (text: char list) =
    match text with
        | [] -> []
        | '('::rest -> LParen::tokenize rest
        | ')'::rest -> RParen::tokenize rest
        | '.'::rest -> Dot::tokenize rest
        | '\\'::rest -> Lambda::tokenize rest
        | c::rest ->
            (if List.contains c alphabet
            then [Variable c]
            else []) @ tokenize rest

type Term = 
    | VariableTerm of char
    | LambdaTerm of (char * Term)
    | ClosureTerm of (char * Term * Env)
    | ApplicationTerm of (Term * Term)

and Env = (char * Term) list

type Error =
    | ExpectedRightParenInApplication
    | UnexpectedTokensWhenParsing of Token list
    | ExtraUnexpectedTokensAfterExpression of Token list
    | NameNotFoundInEnvironment of char
    | ExpectedClosureGot of Term
    | ExpectedTokensGotNone

type Result<'a> =
    | Ok of 'a
    | Err of Error

let map f myOpt =
    match myOpt with
        | Ok v -> Ok (f v)
        | Err error -> Err error

let bind f myOpt =
    match myOpt with
        | Ok v -> f v
        | Err error -> Err error

let fromOption errorCase opt =
    match opt with
        | Some v -> Ok v
        | None -> Err errorCase
 
let rec parseSingle (tokens: Token list): (Term * Token list) Result =
    match tokens with
        | (Variable name::rest) -> Ok (VariableTerm name, rest)
        | (Lambda::Variable arg::Dot::bodyCode) ->
            let perhapsValue = parseSingle bodyCode

            map (fun (body, rest) -> LambdaTerm (arg, body), rest) perhapsValue

        | LParen::code ->
            let perhapsFirst = parseSingle code
            let perhapsSecond = bind (fun (_, afterFirst) -> parseSingle afterFirst) perhapsFirst

            match perhapsFirst, perhapsSecond with
                | Ok(fn, _), Ok (value, RParen::rest) -> Ok (ApplicationTerm (fn, value), rest)
                | Ok(fn, _), Ok (value, _::rest) -> Err ExpectedRightParenInApplication
                | firstError, Ok _ -> firstError
                | _, secondError -> secondError
        | [] -> Err <| ExpectedTokensGotNone
        | _ -> Err <| UnexpectedTokensWhenParsing tokens

let parse (tokens: Token list) : Term Result =
    match parseSingle tokens with
        | Ok (term, []) -> Ok term
        | Ok (term, extra) -> Err <| ExtraUnexpectedTokensAfterExpression extra
        | error -> map fst error

let rec evalInEnvironment (env: Env) (term: Term): Term Result =
    match term with
        | VariableTerm name ->
            env
                |> List.tryFind (fun (aName, term) -> aName = name)
                |> fromOption (NameNotFoundInEnvironment name)
                |> map snd
        | LambdaTerm (arg, body) ->
            Ok (ClosureTerm (arg, body, env))
        | ApplicationTerm (fn, value) ->
            match evalInEnvironment env fn with
                | Ok (ClosureTerm (arg, body, closedEnv)) ->
                    value
                        |> evalInEnvironment env
                        |> bind (fun evaluatedValue ->
                            let newEnv = (arg, evaluatedValue)::closedEnv @ env

                            evalInEnvironment newEnv body
                    ) 
                | Ok term ->
                    Err <| ExpectedClosureGot term
                | Err err -> Err err
        | closure -> Ok closure

let eval (term: Term): Term Result =
    evalInEnvironment [] term

let rec pretty (term: Term): char list =
    match term with
        | VariableTerm name -> [name]
        | LambdaTerm (arg, body) -> '\\' :: arg :: '.' :: (pretty body)
        | ApplicationTerm (fn, value) -> 
            '(' :: (pretty fn) @ [' '] @(pretty value) @ [')']
        | ClosureTerm (arg, body, _) -> 
            // For pretty printing, treat ClosureTerm as LambdaTerm
            '\\' :: arg :: '.' :: (pretty body)

let interp: char list -> (char list) Result =
     tokenize
        >> parse
        >> bind eval
        >> map pretty

(* you can define interp without the parameter characters *)
(*
let interp2 char list -> char list =
    tokenize
        >> parse
        >> eval
        >> pretty
*)

let interpString: string -> string Result =
    List.ofSeq
        >> interp
        >> map (List.map string)
        >> map (String.concat "")

[<EntryPoint>]
let main argv =    
    let result = interpString "" // "Unexpected tokens while parsing"
    printfn "%A" result

    (* x => None *)
    let result = interpString "x" // "Couldn't find a term by name"
    printfn "%A" result

    let result = interpString ")("
    printfn "%A" result

    (* \x.x => \x.x *)
    let result = interpString "\\x.x" 
    printfn "%A" result

    (* (\x.x \y.y) => \y.y *)
    let result = interpString "(\\x.x \\y.y)"
    printfn "%A" result

    (*((\x.\y.x  \a.(a a))  \b.b) => \a.(a a)*)
    let result = interpString "((\\x.\\y.x  \\a.(a a))  \\b.b)"
    printfn "%A" result

    0

