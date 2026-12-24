module OxAlc.Web.Compile

open System
open Typedefinitions
open Interpreter
open OxalcCompiler

/// Mirrors what OxAlc.Console's Terminal mode does to every line typed at the
/// "λ >" prompt: the user supplies only the body of a program, and it gets
/// wrapped into a top-level, include-free `let program := ... end program`.
/// Nothing is pulled in implicitly - to reach another file, write an explicit
/// `include [name]` yourself (with auto-wrap off), exactly as a real .oxalc
/// file would.
let wrapAsExpression (source: string) =
    "let program := include [] for " + source + " end program"

/// The identifier a file is reachable by from `include [...]`: its base name
/// (last path segment) without the ".oxalc" extension - folders are purely a
/// navigational grouping and play no part in the identifier.
let private includeNameOf (path: string) =
    let baseName = path.Split('/') |> Array.last
    if baseName.EndsWith(".oxalc") then baseName.Substring(0, baseName.Length - ".oxalc".Length)
    else baseName

/// One compile result for the playground UI to render.
type Output =
    { Kind: string
      // "empty" | "lambda" | "js" | "error"
      Primary: string
      // reduced λ-term for "lambda", generated source for "js", message for "error"
      Secondary: string option
      // the λ-term as emitted, before β-reduction (only for "lambda")
      Breakdown: TraceStep list option }
      // a node-by-node "what compiles to what and why" trace (only for "lambda")

let emptyOutput = { Kind = "empty"; Primary = ""; Secondary = None; Breakdown = None }

let private errorOutput message =
    { Kind = "error"; Primary = message; Secondary = None; Breakdown = None }

/// Compiles and (for the Lambda backend) runs the active file out of a small
/// in-memory project (`files`: full path -> content, folders excluded).
/// `include [...]` resolves by matching a file's base name anywhere in that
/// tree (see `includeResolver`) - nothing is pulled in unless the source
/// explicitly names it.
/// Never throws: every failure mode of the underlying compiler/parser/interpreter
/// (parse errors, type errors, unimplemented backend branches, a missing include)
/// is caught and turned into an Output of Kind "error" instead.
let compile (backend: Backend) (autoWrap: bool) (files: Map<string, string>) (activeFile: string) : Output =
    match Map.tryFind activeFile files with
    | None -> errorOutput (sprintf "No open file named '%s'" activeFile)
    | Some source when String.IsNullOrWhiteSpace source -> emptyOutput
    | Some source ->
        includeResolver <-
            Some (fun requested ->
                files |> Map.tryPick (fun path content ->
                    if includeNameOf path + ".oxalc" = requested then Some content else None))
        let input = if autoWrap then wrapAsExpression source else source
        try
            match transpile backend input with
            | Ok (LCRR code, _) ->
                let raw = Interpreter.toString code
                let reduced =
                    try code |> Interpreter.interpret |> Interpreter.toString
                    with ex -> sprintf "(could not reduce to normal form: %s)" ex.Message
                // Best-effort: the breakdown is a display extra, so a trace failure
                // (e.g. a construct the tracer doesn't mirror yet) must not blank out
                // the reduced/raw terms that `transpile` already produced successfully.
                let breakdown = try Some (explain input) with _ -> None
                { Kind = "lambda"; Primary = reduced; Secondary = Some raw; Breakdown = breakdown }
            | Ok (JSR code, _) ->
                { Kind = "js"; Primary = code; Secondary = None; Breakdown = None }
            | Ok _ ->
                errorOutput "This backend is declared by the compiler but has no emitter implemented yet."
            | Error err ->
                errorOutput (toResult (Error err))
        with
        | Failure msg ->
            errorOutput msg
        | ex ->
            errorOutput ex.Message
