module Interpreter
    open Parsec
    open Typedefinitions
    open FSharp.Core
    open System
    #nowarn "40"
    
    let parseExpr = 
        let rec parseAtom =
            Parser {
                return! [yield! ['a'..'z'] ;'_'] |> Seq.toList |> anyOf |> many 1 
            } <?> "Term" |>> (toString >> Term)
        and parseApp = 
            Parser {
                let pParens p = between (expect '(') p (expect ')') None
                let parseInside = parseExpression .>> pSpaces .>>. parseExpression
                return! pParens parseInside 
            } <?> "Applicative" |>> Applicative
        and parseLambda = 
            Parser {
                let pLmbda = anyOf [ '\\'; 'λ']; 
                let pDot = expect '.'
                let! lmbda = pLmbda >>. parseAtom .>> pDot .>>. parseExpression 
                return lmbda
            } <?> "Lambda" |>> fun (param,body) -> Lambda (param ,body)
        and parseExpression  = 
            Parser {
                let! expr = 
                    choice [    
                        parseAtom     
                        parseApp        
                        parseLambda 
                    ] 
                return expr
            } <?> "Expression" 
        parseExpression
    
    let evalExpr= 
        let convert input =
            let mutable counter = 0
            let rec loop expr dict = 
                match expr with 
                | Term id -> 
                    match Map.tryFind id dict with 
                    | Some v -> Term v
                    | None -> expr
                | Lambda (Term(id), body) -> 
                    let newId = sprintf "%s_%d" id counter
                    counter <- counter + 1
                    Lambda(Term(newId), loop body (Map.add id newId dict))
                | Applicative(lhs, rhs) ->
                    Applicative(loop lhs dict, loop rhs dict)
            loop input Map.empty 

        let rec substitute expr arg value = 
            match expr with 
            | Term id when id = arg -> value
            | Lambda (Term id, body) when id <> arg -> 
                Lambda(Term id, substitute body arg value)
            | Applicative(lhs, rhs) -> 
                Applicative(substitute lhs arg value, substitute rhs arg value)
            | _ -> expr

        let rec isNormalForm expr = 
            match expr with 
            | Term _ -> true
            | Lambda (_, body) -> isNormalForm body
            | Applicative(lhs, rhs) ->
                match lhs with 
                | Lambda _ -> false
                | _ -> isNormalForm lhs && isNormalForm rhs

        let rec reduce expr =
            if isNormalForm expr then expr
            else 
                match  expr with 
                | Term _ -> expr
                | Lambda (arg, body) ->
                    Lambda (arg, reduce body) 
                | Applicative(lhs, rhs) ->
                    match lhs with 
                    | Lambda (Term(id), body) ->
                        reduce (substitute body id rhs)
                    | _ ->
                        reduce (Applicative (reduce lhs, reduce rhs))  

        convert >> reduce

    let toString expr = 
        let rec toString' term = 
            match term with 
            | Lambda(arg,body) -> 
                match arg with 
                | Term(name) -> sprintf "λ%s.%s" name (toString' body)
                | _ -> failwith "invalid Lambda parameter"
            | Term(v) -> sprintf "%s" v
            | Applicative(lhs,rhs) -> sprintf "(%s %s)" (toString' lhs) (toString' rhs)
        toString' expr
    let parse txt = (fromStr txt, parseExpr .>> eof) ||> run 
    let interpret (code: Expression) = code |> evalExpr
