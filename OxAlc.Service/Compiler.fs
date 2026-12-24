module OxalcCompiler

    open Interpreter
    open Typechecker
    open Typedefinitions
    open Parsec
    open OxalcParser
    open System
    open System.IO
    open System.Text.RegularExpressions

    /// `include [...]` resolves module files from disk by default. A host with
    /// no real filesystem (the browser, under Fable) can install its own lookup
    /// here instead - e.g. resolving against a set of in-memory, editor-open files.
    let mutable includeResolver : (string -> string option) option = None

    let private readIncludeFile (path: string) : string =
        match includeResolver with
        | Some resolve ->
            match resolve path with
            | Some content -> content
            | None -> failwithf "`include` could not find file '%s'" path
        | None ->
#if FABLE_COMPILER
            failwithf "`include` cannot read '%s': there is no filesystem in this environment" path
#else
            File.ReadAllText path
#endif

    /// One entry in a compilation "why" trace: a single OxAlc construct, the
    /// lambda-calculus term it was turned into, and the encoding rule that explains it.
    type TraceStep =
        { Depth: int
          Source: string
          Output: string
          Rule: string }

    let private opSymbol = function
        | Add -> "+" | Subs -> "-" | Mult -> "*" | Div -> "/" | Exp -> "^"
        | Or -> "|" | And -> "&" | Eq -> "=" | Neq -> "#" | Lt -> "<" | Gt -> ">"
        | Not -> "~" | Xor -> "!" | YComb -> "Y" | Dot -> "." | Cons -> "@"
        | Custom token -> token

    /// Best-effort pretty-printer from the parsed AST back to OxAlc-like source,
    /// used only to label trace steps - it is not guaranteed to round-trip exactly.
    let rec private showStatement (s: Statement) : string =
        match s with
        | Identifier name -> name
        | Value (Bool b) -> string b
        | Value (Variable n) -> string n
        | Value (String cs) -> cs |> List.map string |> String.concat "" |> sprintf "\"%s\""
        | Value (List xs) -> xs |> List.map showStatement |> String.concat ", " |> sprintf "[%s]"
        | Value (Tuple xs) -> xs |> List.map showStatement |> String.concat ", " |> sprintf "(%s)"
        | Value (TypeDefinition t) -> t.ToString()
        | Value (Record fields) ->
            fields
            |> List.map (fun (n, t, v) -> sprintf "%s : %s = %s" (showStatement n) (t.ToString()) (showStatement v))
            |> String.concat "; "
            |> sprintf "{ %s }"
        | Function(ps, body) ->
            let ps' = ps |> List.map (fun (n, t) -> sprintf "%s:%s" (showStatement n) (t.ToString())) |> String.concat ", "
            sprintf "(%s) => %s" ps' (showStatement body)
        | Application(f, args) ->
            sprintf "%s(%s)" (showStatement f) (args |> List.map showStatement |> String.concat ", ")
        | Bind(name, t, expr, value) ->
            sprintf "let %s : %s = %s in %s" (showStatement name) (t.ToString()) (showStatement expr) (showStatement value)
        | Unary(op, rhs) -> sprintf "%s%s" (opSymbol op) (showStatement rhs)
        | Binary(lhs, op, rhs) -> sprintf "%s %s %s" (showStatement lhs) (opSymbol op) (showStatement rhs)
        | Branch(c, t, f) -> sprintf "if %s then %s else %s" (showStatement c) (showStatement t) (showStatement f)
        | Compound(expr, binds) ->
            let bindsStr =
                binds
                |> List.map (fun ((n, t), v) -> sprintf "%s : %s = %s" (showStatement n) (t.ToString()) (showStatement v))
                |> String.concat " and "
            sprintf "%s where %s" (showStatement expr) bindsStr
        | Context(files, program) ->
            let names = files |> List.map showStatement |> String.concat ", "
            sprintf "include [%s] for %s" names (showStatement program)

    let private toSyntaxTreeExpr raw =
        match Interpreter.parse raw with
        | Ok (code, _) -> code
        | Error err -> failwithf "%A" err

    /// Re-runs the same LCR encoding rules as `transpile`'s LCR branch, but instead
    /// of only producing the final `Expression`, also records a flat, pre-order
    /// trace of every AST node visited: what it was, what it compiled to, and why
    /// that encoding is used. This is a read-only, parallel implementation kept
    /// entirely separate from `transpile` so tracing can never change normal
    /// compile behaviour. Callers should only invoke this after `transpile` has
    /// already succeeded on the same input.
    let explain (input: string) : TraceStep list =
        let input =
            match input with
            | Comment(comments) ->
                let rec removeComments (str: string) (comments: Match list) =
                    match comments with
                    | [] -> str
                    | h :: t -> removeComments (str.Remove(h.Index, h.Length)) t
                removeComments input comments
            | _ -> input
        let parseExp arg = (fromStr arg, parseExpr) ||> run
        match parseExp input with
        | Error err -> failwithf "%A" err
        | Ok (program, _) ->

        let steps = ResizeArray<int * TraceStep>()
        let mutable counter = 0
        let nextOrder () =
            let o = counter
            counter <- counter + 1
            o
        let record depth order source rule (output: Expression) =
            steps.Add(order, { Depth = depth; Source = source; Output = Interpreter.toString output; Rule = rule })

        let rec curry = function
            | Function ([_], _) as f -> f
            | Function ((h :: t), body) -> Function ([h], curry <| Function (t, body))
            | _ -> failwith "Expression cannot be curried"

        let rec injectFields fields p =
            match fields with
            | (fd_id, fd_t, fd_body) :: t -> Bind(fd_id, fd_t, fd_body, injectFields t p)
            | _ -> p

        let resolveFile (path: string) =
            match parseExp (readIncludeFile (sprintf "%s.oxalc" path)) with
            | Ok (ast, _) -> ast
            | Error err -> failwithf "%A" err

        let filesContentsOf idents =
            idents
            |> List.map (function
                | Identifier path -> resolveFile path
                | _ -> failwith "Invalid include entry")

        let rec wrapFiles filesAst program =
            match filesAst with
            | [] -> program
            | Bind(_, _, Context(dependencies, Value(Record fields)), _) :: t ->
                let wrapped = wrapFiles (filesContentsOf dependencies) (injectFields fields program)
                wrapFiles t wrapped
            | Bind(_, _, Value(Record fields), _) :: t ->
                wrapFiles t (injectFields fields program)
            | _ -> failwith "Import Error: Invalid file structure"

        let rec go depth node : Expression =
            let order = nextOrder ()
            match node with
            | Context([], prog) ->
                // `include []` - nothing is actually pulled in (this is what every
                // top-level program looks like before it names a real file) - so
                // there is nothing here worth a trace step of its own.
                go depth prog
            | Context(files, prog) ->
                let merged = wrapFiles (filesContentsOf files) prog
                let result = go (depth + 1) merged
                let names = files |> List.map (function Identifier n -> n | _ -> "?") |> String.concat ", "
                record depth order
                    (sprintf "include [%s] for ..." names)
                    "`include` is resolved before anything is compiled: every listed file's top-level fields are spliced in as nested let-bindings wrapped around the body (see the `let ... = ...` steps that follow), so by the time encoding happens an include is indistinguishable from the body having been written with those extra bindings already in scope."
                    result
                result
            | Bind(name, _, expr, value) when value = name ->
                // `let NAME := EXPR end NAME` - a binding whose entire continuation
                // just hands the bound name straight back. Every program is wrapped
                // in one of these at the top level (it's what makes `include` and a
                // trailing name mandatory), so it never carries any information
                // beyond "whatever EXPR compiles to" - skip straight through it.
                go depth expr
            | Bind(name, _, expr, value) ->
                match expr with
                | Value (TypeDefinition _) ->
                    // Type aliases are erased: only the body is compiled, the binding
                    // itself leaves no trace in the lambda calculus output.
                    go depth value
                | _ ->
                    let paramExpr = go (depth + 1) name
                    let bodyExpr = go (depth + 1) value
                    let argExpr = go (depth + 1) expr
                    let result = Applicative(Lambda(paramExpr, bodyExpr), argExpr)
                    record depth order (showStatement node)
                        (sprintf "`let %s := ... in ...` has no primitive in the lambda calculus, so it is encoded as an immediate application: a lambda abstracting over `%s` is applied right away to the bound value. That application is exactly one beta-reduction away from substituting the value for every occurrence of `%s` in the body - which is precisely what a `let` means."
                            (showStatement name) (showStatement name) (showStatement name))
                        result
                    result
            | Compound(expr, binds) ->
                let rec emitBinds bindsRemaining =
                    match bindsRemaining with
                    | [] -> go (depth + 1) expr
                    | ((var, _), value) :: rest ->
                        Applicative(Lambda(go (depth + 1) var, emitBinds rest), go (depth + 1) value)
                let result = emitBinds binds
                record depth order (showStatement node)
                    "A `where`-bound group of fields compiles to one immediate-application chain per field, nested in order - structurally identical to a sequence of `let`s, so each field is just a name bound around the rest."
                    result
                result
            | Function _ as f ->
                let curried = curry f
                let result =
                    match curried with
                    | Function ([(n, _)], body) -> Lambda(go (depth + 1) n, go (depth + 1) body)
                    | _ -> failwith "unexpected shape after currying"
                record depth order (showStatement node)
                    "Multi-argument functions are curried into nested single-argument lambdas before compiling: the untyped lambda calculus only has unary abstraction, so `(a, b) => body` becomes `a => (b => body)` - applying one argument at a time until none are left."
                    result
                result
            | Application(expr, args) ->
                let operation = go (depth + 1) expr
                let result = args |> List.fold (fun op a -> Applicative(op, go (depth + 1) a)) operation
                record depth order (showStatement node)
                    "Function application `f(a, b, ...)` becomes a left-associated chain of binary applications `((f a) b) ...` - the calculus can only apply one argument to one function at a time, so multi-argument calls are just repeated single application."
                    result
                result
            | Identifier name ->
                let result = Term name
                record depth order name
                    "A bare identifier compiles straight to a free variable reference of the same name. It carries no meaning on its own - it only resolves once an enclosing `let` or function application whose parameter has that name is actually applied, substituting the value in."
                    result
                result
            | Unary(Not, rhs) ->
                let r = go (depth + 1) rhs
                let f = go (depth + 1) (Value (Bool false))
                let t = go (depth + 1) (Value (Bool true))
                let result = Applicative(Applicative(r, f), t)
                record depth order (showStatement node)
                    "A Church boolean is a 2-argument selector function. Negation applies it to (false, true) instead of (true, false): if the operand is `true` it would normally pick its first argument, but that slot now holds `false`, and vice versa - so the result is always the opposite boolean, with no actual branching instruction involved."
                    result
                result
            | Unary(YComb, rhs) ->
                let y = toSyntaxTreeExpr "\\_g.(\\_y.(_g (_y _y)) \\_y.(_g (_y _y)))"
                let r = go (depth + 1) rhs
                let result = Applicative(y, r)
                record depth order (showStatement node)
                    "`Y f` wraps f in the fixed-point (Y) combinator so it can recurse without ever being bound to a name: Y is built so that `Y f` always reduces to `f (Y f)` - meaning f receives 'the rest of its own recursion' as an ordinary argument, which is the only way the untyped lambda calculus can express recursion."
                    result
                result
            | Unary(_, _) -> failwith "Unary operator not supported"
            | Branch(cond, t, f) ->
                let c = go (depth + 1) cond
                let tb = go (depth + 1) t
                let fb = go (depth + 1) f
                let result = Applicative(Applicative(c, tb), fb)
                record depth order (showStatement node)
                    "`if cond then t else f` compiles to the compiled condition applied directly to the two branches: `((cond t) f)`. Since the condition is a Church boolean - itself a 2-argument selector - `true` always returns its first argument (t) and `false` always returns its second (f). The boolean doesn't describe a branch, it IS the branch."
                    result
                result
            | Binary(lhs, Add, rhs) ->
                let l = go (depth + 1) lhs
                let r = go (depth + 1) rhs
                let result = Lambda(Term "_g", Lambda(Term "_v", Applicative(Applicative(l, Term "_g"), Applicative(Applicative(r, Term "_g"), Term "_v"))))
                record depth order (showStatement node)
                    "Numbers are Church-encoded: numeral n means 'apply a function f to a seed x, n times'. `lhs + rhs` builds a fresh numeral that, given (g, v), first lets rhs apply g to v (g applied rhs times), then lets lhs apply g to that result (g applied lhs more times) - g ends up applied (lhs+rhs) times total, which is the numeral for the sum."
                    result
                result
            | Binary(lhs, Mult, rhs) ->
                let l = go (depth + 1) lhs
                let r = go (depth + 1) rhs
                let result = Lambda(Term "_g", Lambda(Term "_v", Applicative(Applicative(l, Applicative(r, Term "_g")), Term "_v")))
                record depth order (showStatement node)
                    "Multiplication composes instead of chaining: `rhs` first turns `g` into 'g applied rhs times' as a single new function, then `lhs` applies that composed function lhs times to v - so `g` ends up applied lhs*rhs times total, which is the numeral for the product."
                    result
                result
            | Binary(lhs, Exp, rhs) ->
                let l = go (depth + 1) lhs
                let r = go (depth + 1) rhs
                let result = Applicative(r, l)
                record depth order (showStatement node)
                    "`lhs ^ rhs` is literally 'apply the numeral rhs to the numeral lhs'. A Church numeral already IS a function that applies its argument n times to a seed - normally that argument is an ordinary function, but nothing stops it from being another numeral, which is exactly what exponentiation needs."
                    result
                result
            | Binary(lhs, Subs, rhs) ->
                let l = go (depth + 1) lhs
                let r = go (depth + 1) rhs
                let predecessor = toSyntaxTreeExpr "\\_n.\\_f.\\_x.(((_n \\_g.\\_h.(_h (_g _f))) \\_u._x) \\_u._u)"
                let result = Applicative(Applicative(r, predecessor), l)
                record depth order (showStatement node)
                    "`lhs - rhs` applies the predecessor combinator to lhs, rhs times in a row (the numeral rhs supplies the repeat count). Predecessor saturates at zero - the predecessor of (Church) zero is zero again - so this subtraction never goes negative, it just stops decreasing once it hits zero."
                    result
                result
            | Binary(lhs, And, rhs) ->
                let l = go (depth + 1) lhs
                let r = go (depth + 1) rhs
                let fls = go (depth + 1) (Value (Bool false))
                let result = Applicative(Applicative(r, l), fls)
                record depth order (showStatement node)
                    "Booleans select between two arguments, so `lhs & rhs` applies rhs to (lhs, false): if rhs is true it picks its first argument and defers to lhs; if rhs is false it picks false outright without even looking at lhs. That's short-circuiting AND for free, straight from the selector shape."
                    result
                result
            | Binary(lhs, Or, rhs) ->
                let l = go (depth + 1) lhs
                let r = go (depth + 1) rhs
                let fls = go (depth + 1) (Value (Bool false))
                let result = Applicative(Applicative(r, fls), l)
                record depth order (showStatement node)
                    "`lhs | rhs` applies rhs to (false, lhs): rhs again plays the selector role, choosing between the literal `false` and `lhs` depending on its own truth value - the same selector trick as AND, with the operands' roles swapped."
                    result
                result
            | Binary(lhs, Lt, rhs) ->
                let diff = go (depth + 1) (Binary(lhs, Subs, rhs))
                let fls = go (depth + 1) (Value (Bool false))
                let tru = go (depth + 1) (Value (Bool true))
                let result = Applicative(Applicative(diff, Lambda(Term "_w", fls)), tru)
                record depth order (showStatement node)
                    "`lhs < rhs` is tested as isZero(lhs - rhs): a numeral n applied to (a function that always returns false, and a seed of true) returns the seed untouched when n is zero, or false as soon as it's applied even once. Since the subtraction above saturates at zero, this is true exactly when lhs <= rhs - note that saturation means it does not distinguish `<` from `=`, only `<=` from `>`."
                    result
                result
            | Binary(lhs, Gt, rhs) ->
                let result = go (depth + 1) (Binary(rhs, Lt, lhs))
                record depth order (showStatement node)
                    "`lhs > rhs` is simply defined as `rhs < lhs`, reusing the `<` encoding with the operands swapped instead of having its own rule."
                    result
                result
            | Binary(lhs, Eq, rhs) ->
                let result = go (depth + 1) (Binary(Binary(lhs, Lt, rhs), And, Binary(lhs, Gt, rhs)))
                record depth order (showStatement node)
                    "`lhs = rhs` composes `(lhs < rhs) & (lhs > rhs)` from the rules above. Individually `<` and `>` here only mean `<=` and `>=` (both saturate), but ANDing them together is only true when both hold at once, i.e. lhs <= rhs AND lhs >= rhs - which forces lhs = rhs. The impreciseness of each half cancels out once they're combined."
                    result
                result
            | Binary(lhs, Xor, rhs) ->
                let notLhs = go (depth + 1) (Unary(Not, lhs))
                let l = go (depth + 1) lhs
                let r = go (depth + 1) rhs
                let result = Applicative(Applicative(r, notLhs), l)
                record depth order (showStatement node)
                    "`lhs ! rhs` applies rhs to (not lhs, lhs): rhs selects between the flipped and unflipped value of lhs, so the result equals lhs flipped exactly when rhs is true - which is XOR."
                    result
                result
            | Binary(lhs, Custom token, rhs) ->
                let result = go (depth + 1) (Application(Identifier token, [lhs; rhs]))
                record depth order (showStatement node)
                    (sprintf "A custom infix operator desugars to an ordinary call before compiling: `lhs \`%s\` rhs` becomes `%s(lhs, rhs)`, so it's compiled by the same rule as any other function application - `%s` must already be a bound identifier." token token token)
                    result
                result
            | Binary(lhs, Cons, rhs) ->
                let result = go (depth + 1) (Value (List [lhs; rhs]))
                record depth order (showStatement node)
                    "`lhs @ rhs` (cons) desugars to the two-element list literal `[lhs, rhs]` and is compiled by the list encoding below rather than having a rule of its own."
                    result
                result
            | Binary(_, (Div | Not | YComb | Neq | Dot), _) ->
                failwith "Not Implemented"
            | Value (List elems) ->
                let cons = Lambda(Term "_h", Lambda(Term "_t", Lambda(Term "_s", Applicative(Applicative(Term "_s", Term "_h"), Term "_t"))))
                let nil = Lambda(Term "_l", Applicative(Term "_l", go (depth + 1) (Value (Bool true))))
                let compiled = elems |> List.map (go (depth + 1))
                let rec emitList = function
                    | [] -> nil
                    | h :: t -> Applicative(Applicative(cons, h), emitList t)
                let result = emitList compiled
                record depth order (showStatement node)
                    "Lists get a Scott-style encoding: `nil` is a value that, when handed a handler, calls it with Church `true` ('I'm empty'); `cons h t` is a value that calls the handler with (h, t) directly. There is no separate list data type - a list IS the function that knows how to reveal its own head/tail, or announce it has none, whenever something asks."
                    result
                result
            | Value (Bool b) ->
                let result =
                    if b then Lambda(Term "_a", Lambda(Term "_b", Term "_a"))
                    else Lambda(Term "_a", Lambda(Term "_b", Term "_b"))
                record depth order (string b)
                    (if b then
                        "Church `true` is the 2-argument function that always returns its first argument. It is defined purely by that selecting behaviour - which is exactly what lets it double as the branch-picker for `if` and the short-circuit logic in `&`/`|`."
                     else
                        "Church `false` is the mirror image of `true`: the 2-argument function that always returns its second argument. Together, `true` and `false` ARE the boolean type - there is no other representation underneath.")
                    result
                result
            | Value (Variable n) ->
                let funcn, varn = "_a", "_b"
                let rec loop k = if k = 0 then Term varn else Applicative(Term funcn, loop (k - 1))
                let result = Lambda(Term funcn, Lambda(Term varn, loop n))
                record depth order (string n)
                    (sprintf "The Church numeral for %d: a function of (f, x) that applies f to x exactly %d time%s. There is no stored number anywhere - the count IS how many times `_a` (f) is nested around `_b` (x) in the body, so arithmetic on numerals means building a new term with a different nesting depth."
                        n n (if n = 1 then "" else "s"))
                    result
                result
            | Value other ->
                failwithf "%A is not supported by Lambda-Calculus" other
            | _ ->
                failwith "Not Implemented or Not Compilable"

        go 0 program |> ignore
        steps |> Seq.sortBy fst |> Seq.map snd |> List.ofSeq

    let transpile backend rawInput  =
        let input = 
            match rawInput with 
            | Comment(comments) ->
                let rec removeComments (str:string) (comments: Match list) =
                    match comments with
                    | [] -> str
                    | h::t -> removeComments (str.Remove(h.Index, h.Length)) t
                removeComments rawInput comments
            | _ -> rawInput
        let rec curry =
            function 
            | Function ([_] , _ ) as input -> input
            | Function ((h::t),body) -> Function ([h], curry <| Function(t, body))
            | _ -> failwith "Expression cannot be curried"
        let parseExp arg = (fromStr arg, parseExpr) ||> run 
        let Result = parseExp input

        let getTypeOf name ctx = 
            let symbolType = Map.find name ctx.Symbols
            match symbolType with 
            | Atom id when Map.containsKey id ctx.Types
                ->  let typeOfType = Map.find id ctx.Types 
                    if typeOfType = Atom "type" then Atom id else typeOfType
            |_ -> symbolType


        printfn "%A" Result

        let rec injectFields fields p = 
            match fields with 
            | (fd_id, fd_t, fd_body)::t -> 
                Bind(fd_id, fd_t, fd_body, injectFields t p)
            | _ -> p

        match backend, Result with 
        | LCR, Ok (program,r)-> 
            let toSyntaxTree raw =
                match Interpreter.parse raw with
                | Ok (code, _) -> code
                | Error err -> failwithf "%A" err
            let rec emitLambda ctx = function
                | Context(files, program) ->
                    let program = 
                        match files with
                        | [] -> Ok program
                        | _  ->  
                            let filesContents = List.map ( function Identifier(path) -> path, path |> ((sprintf "%s.oxalc") >> readIncludeFile >> parseExp))
                            let all = 
                                let folder = fun state (file, next) -> 
                                    match (state, next) with 
                                    | (Ok ys, Ok (n, _)) -> ys @ [n] |> Ok
                                    | Error errAcc, Error errNew  -> Error (errNew::errAcc)
                                    | Error _ as error, _ -> error 
                                    | _, Error err  -> Error [err]
                                Seq.fold folder (Ok []) 

                            let rec wrapFiles filesAst program = 
                                match filesAst with 
                                | []   -> Ok program
                                | Bind(_, _ , Context(dependencies, Value(Record(fields))), _)::t ->
                                    let dependenciesContent = all (filesContents dependencies)
                                    match dependenciesContent with
                                    | Ok ds -> 
                                        match wrapFiles ds (injectFields fields program) with
                                        | Ok result -> wrapFiles t result
                                        | Error err -> Error err
                                    | Error msg -> Error msg
                                | Bind(_, _ , Value(Record(fields)), _)::t ->
                                    wrapFiles t (injectFields fields program)
                                | _ -> Error [("Import Error","Invalid file structure", None)]
                            match all (filesContents files) with
                            | Ok (Asts)-> wrapFiles (Asts) program 
                            | Error err -> Error err
                    match program with
                    | Ok program -> 
                        let typeResult = TypeOf program TypingContext.Empty
                        match typeResult with
                        | Ok(expr_type), ctx -> 
                            printf "val it : %s = " (expr_type.ToString())
                            emitLambda (Some ctx) program 
                        | Error msg, _ -> failwith msg
                    | Error msgs -> 
                        let rec msgAcc msgs = 
                            match msgs with
                            | [(label, msg, _)] -> sprintf "%s: %s" label msg
                            | (label, msg, _)::errs -> 
                                sprintf "%s: %s \n%s" label msg (msgAcc errs)
                        failwith (msgAcc msgs)
                | Bind(name,_,  expr, value) ->
                    match expr with 
                    | Value(TypeDefinition(type_instance)) -> emitLambda ctx value
                    | _ -> Applicative(Lambda(emitLambda ctx name, emitLambda ctx value), emitLambda ctx expr)
                | Compound(expr, binds) as e -> 
                    let rec emitBinds ctx binds = 
                        match binds with 
                        | [] -> emitLambda ctx expr
                        | ((var, _), value) ::binds ->
                            Applicative(Lambda(emitLambda ctx var, emitBinds ctx binds), emitLambda ctx value)
                    emitBinds ctx binds
                | Function _ as f->
                    let emitFunction (Function([param], body)) =
                        match param with
                        | (n, t) -> Lambda(emitLambda ctx n, emitLambda ctx body)
                    f |> curry |> emitFunction
                | Application(expr, args) as a ->
                    let operation = emitLambda ctx expr
                    let rec wrap op = function
                        | [] -> op
                        | h::t -> wrap (Applicative(op, (emitLambda ctx h))) t
                    wrap operation args
                | Identifier(name) -> Term name
                | Unary(Op, rhs) -> 
                    match Op with 
                    | Not -> Applicative(Applicative(emitLambda ctx rhs, emitLambda ctx (Value (Bool false))), emitLambda ctx (Value (Bool true)))
                    | YComb ->
                        let Y = "\\_g.(\\_y.(_g (_y _y)) \\_y.(_g (_y _y)))" |> toSyntaxTree
                        Applicative(Y, (emitLambda ctx rhs))
                    | _ -> failwith "Unary operator not supported" 
                | Branch(cond,tClause, fClause) as (t: Statement) -> 
                    Applicative (Applicative(emitLambda ctx cond, emitLambda ctx tClause), emitLambda ctx fClause)
                | Binary(lhs, op, rhs) ->
                    let isZero arg = Applicative(Applicative(arg,Lambda(Term "_w", emitLambda ctx (Value (Bool false)))), emitLambda ctx (Value (Bool true)))
                    let predec = "\\_n.\\_f.\\_x.(((_n \\_g.\\_h.(_h (_g _f))) \\_u._x) \\_u._u)" |> toSyntaxTree
                    match op  with 
                    | Add -> Lambda(Term "_g", Lambda(Term "_v", Applicative(Applicative(emitLambda ctx lhs, Term "_g"), Applicative(Applicative(emitLambda ctx rhs, Term "_g"), Term "_v"))))
                    | Mult-> Lambda(Term "_g", Lambda(Term "_v", Applicative(Applicative(emitLambda ctx lhs, Applicative(emitLambda ctx rhs, Term "_g")), Term "_v")))
                    | Exp -> Applicative(emitLambda ctx rhs, emitLambda ctx lhs)
                    | And -> Applicative(Applicative(emitLambda ctx rhs, emitLambda ctx lhs), emitLambda ctx (Value (Bool false)))
                    | Or  -> Applicative(Applicative(emitLambda ctx rhs, emitLambda ctx (Value (Bool false))), emitLambda ctx lhs)
                    | Subs-> Applicative(Applicative(emitLambda ctx rhs, predec), emitLambda ctx lhs)
                    | Lt  -> isZero (emitLambda ctx (Binary(lhs, Subs, rhs))) | Gt  -> emitLambda ctx (Binary(rhs, Lt, lhs))
                    | Eq  -> emitLambda ctx (Binary(Binary(lhs, Lt, rhs), And, Binary(lhs, Gt, rhs)))
                    | Xor -> Applicative(Applicative(emitLambda ctx rhs, emitLambda ctx (Unary(Not, lhs))), emitLambda ctx lhs)
                    | Custom(token) -> emitLambda ctx (Application(Identifier token, [lhs; rhs]))
                    | Cons -> emitLambda ctx (Value (List [lhs; rhs]))
                    | Div | Not | YComb -> failwith "Not Implemented"
                | Value(var) -> 
                    match var with 
                    | List(elems) -> 
                        let cons = Lambda(Term "_h", Lambda(Term "_t", Lambda(Term "_s", Applicative(Applicative(Term "_s", Term "_h"), Term "_t"))))
                        let empty= Lambda(Term "_l", Applicative(Term "_l", Lambda(Term "_h", Lambda(Term "_t", emitLambda ctx (Value (Bool false))))))
                        let nil  = Lambda(Term "_l", Applicative(Term "_l", emitLambda ctx (Value (Bool true))))
                        let rec emitList = function 
                            | []   -> nil
                            | h::t -> Applicative(Applicative(cons, emitLambda ctx h), emitList t)
                        emitList elems
                    | Bool booleanExpr -> 
                        if booleanExpr = true 
                        then Lambda(Term "_a", Lambda(Term "_b", Term "_a"))
                        else Lambda(Term "_a", Lambda(Term "_b", Term "_b"))
                    | Variable(var) ->
                        let funcn, varn = "_a", "_b"
                        let rec loop n = 
                            match n with 
                            | 0 -> Term varn
                            | _ -> Applicative(Term funcn, (loop (n - 1)))
                        Lambda(Term funcn, Lambda(Term varn, loop var))
                    | _ as v -> failwithf "%A is not supported by Lambda-Calculus" v 
                | _  -> failwith "Not Implemented or Not Compilable"
            Ok (LCRR(emitLambda None program), ``initial State``)
        | JS, Ok (program,r) -> 
            let rec emitJavascript ctx = function
                | Context(files, program) ->
                    let program = 
                        match files with
                        | [] -> Ok program
                        | _  ->  
                            let filesContents = List.map ( function Identifier(path) -> path, path |> ((sprintf "%s.oxalc") >> readIncludeFile >> parseExp))
                            let all = 
                                let folder = fun state (file, next) -> 
                                    match (state, next) with 
                                    | (Ok ys, Ok (n, _)) -> ys @ [n] |> Ok
                                    | Error errAcc, Error errNew  -> Error (errNew::errAcc)
                                    | Error _ as error, _ -> error 
                                    | _, Error err  -> Error [err]
                                Seq.fold folder (Ok []) 

                            let rec wrapFiles filesAst program = 
                                match filesAst with 
                                | []   -> Ok program
                                | Bind(_, _ , Context(dependencies, Value(Record(fields))), _)::t ->
                                    match all (filesContents dependencies) with
                                    | Ok ds -> 
                                        match wrapFiles ds (injectFields fields program) with
                                        | Ok result -> wrapFiles t result
                                        | Error err -> Error err
                                    | Error msg -> Error msg
                                | Bind(_, _ , Value(Record(fields)), _)::t ->
                                    wrapFiles t (injectFields fields program)
                                | _ -> Error [("Import Error","Invalid file structure", None)]
                            match all (filesContents files) with
                            | Ok (Asts)-> wrapFiles (Asts) program 
                            | Error err -> Error err
                    match program with
                    | Ok program -> 
                        let typeResult = TypeOf program TypingContext.Empty
                        match typeResult with
                        | Ok typeName, ctx -> 
                            printfn "%A" ctx
                            printf "var it = " 
                            emitJavascript (Some ctx) program 
                        | Error msg, _ -> failwith msg
                    | Error msgs -> 
                        let rec msgAcc msgs = 
                            match msgs with
                            | [(label, msg, _)] -> sprintf "%s: %s" label msg
                            | (label, msg, _)::errs -> 
                                sprintf "%s: %s \n%s" label msg (msgAcc errs)
                        failwith (msgAcc msgs)
                | Bind(Identifier(id) as name,_,  expr, value) ->
                    match expr, ctx with 
                    | Value(TypeDefinition(type_instance)), _ -> emitJavascript ctx value
                    | Binary _, Some ctx_inner when (Map.find id ctx_inner.Symbols) = Atom "type" -> emitJavascript ctx value
                    | _ -> 
                        if name = value then 
                            sprintf "%s" (emitJavascript ctx expr)
                        else 
                            sprintf "((%s) => %s)(%s)" (emitJavascript ctx name) (emitJavascript ctx value) (emitJavascript ctx expr)
                | Compound(expr, binds) as e -> 
                    let rec hoistBinds binds =
                        match binds with 
                        | [((name, t), body)] -> Bind(name, t, body, expr)
                        | ((name, typ), body)::t -> Bind(name, typ, body, hoistBinds t)
                    sprintf "%s" (emitJavascript ctx <| hoistBinds binds) 
                | Function _ as f->
                    match curry f with
                    | Function([(arg, _)], body) -> 
                        let (ftype, _) = TypeOf f ctx.Value
                        match ftype with 
                        | Ok ftype_r -> sprintf "({ value:(%s) => %s, type:\"%s\" })" (emitJavascript ctx arg) (emitJavascript ctx body) (ftype_r.ToString()) 
                | Application(expr, args) as a ->
                    let isIdentity = 
                        match expr with 
                        | Function([(iden, _)], body) -> iden = body
                        | _ -> false
                    if isIdentity then 
                        sprintf "%s" (emitJavascript ctx (List.head args))
                    else
                        let rec prepareArgs ctx params = 
                            params 
                            |> List.map (fun p -> sprintf "(%s)" (emitJavascript ctx p))
                            |> List.fold (fun acc p -> sprintf "%s %s" acc p) ""
                        sprintf "(%s).value%s" (emitJavascript ctx expr) (prepareArgs ctx args)
                | Identifier(name) ->
                    let replaceSpecialCharacters c = 
                        match c with 
                        | '!' -> "not"
                        | '#' -> "diz"
                        | '$' -> "dol"
                        | '%' -> "mod"
                        | '&' -> "and"
                        | '*' -> "mul"
                        | '+' -> "add"
                        | '-' -> "sub"
                        | '.' -> "dot"
                        | '/' -> "div"
                        | '<' -> "grt"
                        | '=' -> "eql"
                        | '>' -> "let"
                        | '?' -> "qst"
                        | '\\'-> "dsh"
                        | '^' -> "hat"
                        | '|' -> "ord"
                        | '~' -> "tld"
                        | c    -> c.ToString()
                    let updateName = 
                        name
                        |> Seq.map replaceSpecialCharacters
                        |> Seq.fold (fun acc c -> acc + c) ""
                    sprintf "%s" updateName
                | Unary(Op, rhs) ->
                    let opToString op =
                        match op with
                        | Not -> "!"
                        | Subs -> "-"
                        | _ -> failwith "Not Implemented"
                    sprintf "%s%s" (opToString Op) (emitJavascript ctx rhs)
                | Branch(cond,tClause, fClause) as (t: Statement) -> 
                    sprintf "((%s.value) ? (() => %s) : (() => %s))()" (emitJavascript ctx cond) (emitJavascript ctx tClause) (emitJavascript ctx fClause)
                | Binary(lhs, Op, rhs) as binop->
                    let (btype, _) = TypeOf binop ctx.Value
                    let isFieldLens = 
                        match rhs with 
                        | Identifier _ -> true
                        | _ -> false

                    let opToString op = 
                        match op with 
                        | Add  -> "+"
                        | Subs -> "-"
                        | Mult -> "*"
                        | Div  -> "/"
                        | Eq   -> "=="
                        | Neq  -> "!="
                        | Lt   -> "<"
                        | Gt   -> ">"
                        | And  -> "&&"
                        | Or   -> "||"
                        | _ -> String.Empty
                    match Op, btype with
                    | Dot, _ when isFieldLens -> sprintf "%s.value.%s" (emitJavascript ctx lhs) (emitJavascript ctx rhs)
                    | Dot, _  -> sprintf "%s.value[%s]" (emitJavascript ctx lhs) (emitJavascript ctx rhs)
                    | Custom op, _ -> sprintf "%s.value(%s)(%s)" (emitJavascript ctx (Identifier op)) (emitJavascript ctx lhs) (emitJavascript ctx rhs)
                    | _, Ok(btype_r)  -> sprintf "({ value:(%s.value %s %s.value), type: \"%s\"})" (emitJavascript ctx lhs) (opToString Op) (emitJavascript ctx rhs) (btype_r.ToString())
                | Value(var) as variable-> 
                    let (vtype, _) = TypeOf variable ctx.Value
                    let varToString =
                        match var with
                        | Variable(n) ->
                            sprintf "({ value:%s, type:\"%s\" })" (n.ToString()) ("number")
                        | Bool(b) ->
                            sprintf "({ value:%s, type:\"%s\" })" (b.ToString().ToLower()) ("bool")
                        | String(str) ->
                            sprintf "({ value:%s, type:\"%s\" })" (sprintf "\"%s\"" (toString str)) ("word")
                        | Tuple(values) | List(values) ->
                            let value = sprintf "[%s]" (String.concat "," (List.map (emitJavascript ctx) values))
                            match vtype with
                            | Ok vtype_r -> sprintf "({ value:%s, type:\"%s\" })" (value) (vtype_r.ToString())
                        | Record(fields) ->
                            let rec fieldsToString fields =
                                match fields with
                                | [] -> System.String.Empty
                                | ((name, _, value)::t) -> sprintf "\t%s: %s,\n%s" (emitJavascript ctx name) (emitJavascript ctx value) (fieldsToString t)
                            let value = sprintf "{\n%s}" (fieldsToString fields)
                            match vtype with
                            | Ok vtype_r -> sprintf "({ value:%s, type:\"%s\" })" (value) (vtype_r.ToString())
                    sprintf "%s" varToString
                | _  -> failwith "Not Implemented or Not Compilable"
            Ok (JSR(emitJavascript None program), ``initial State``)
        | target, Ok _ -> Error("Backend not supported", sprintf "%A is not supported" target, None)
        | _, Error err-> Error err

// type fullname = { lastname:word; firstname:word; } in type student = { name:fullname; age:number; } in let ayman_obj := { name:= { lastname:= "ayman"; firstname:= "bouchareb" }; age:=23 } in ayman_obj