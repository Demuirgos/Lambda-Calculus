open System
open System.IO
open System.Text
open FSharp.Core
open Typedefinitions
open Interpreter
open OxalcParser
open OxalcCompiler

let parseArguments args = 
    let rec setDefaults defaults map = 
        match defaults with 
        | [] -> map
        | (k, v)::t -> 
            setDefaults t (if not (Map.containsKey k map) then Map.add k v map else map)
    let rec loop args map = 
        match args with 
        | [] -> map
        | key::value::t -> loop t (Map.add key value map)
        | _ -> map
    loop args Map.empty |> setDefaults [("--mode", "Terminal"); ("--back", "LCR")]

type Mode = File of string | Terminal
    with static member fromString str = 
                        match str with 
                        | "Terminal" -> Terminal
                        | _ -> File str

[<EntryPoint>]
let main argv =
    let parsedArgs = parseArguments (Array.toList argv)
    let mode = Mode.fromString (Map.find "--mode" parsedArgs)
    let back = Backend.Parse (Map.find "--back" parsedArgs)

    let execute mode backend = 
        Console.OutputEncoding <- Encoding.Unicode
        let prefix = "λ >"
        let read = function
            | File path -> fun () -> File.ReadAllText(path)
            | Terminal   -> fun () -> "let program := include [] for " + Console.ReadLine() + " end program"

        let eval result =
            match result with
            | Ok (codeResult, _) ->
                match codeResult with
                | LCRR code -> Ok (code |> Interpreter.interpret |> Interpreter.toString)
                | JSR code  -> Ok code
                | _ -> Error "Invalid program result"
            | Error err -> Error (sprintf "%A" err)

        let printOutput = function
            | Ok s -> printfn "%s" s
            | Error e -> printfn "Error: %s" e

        let rec loop state =
            printf "%s " prefix
            let input = (read state) ()
            let transpiled = transpile back input
            transpiled |> eval |> printOutput
            match state with
            | File _ -> ()     // file mode: run once
            | Terminal -> loop Terminal

        loop mode

    execute mode back
    0