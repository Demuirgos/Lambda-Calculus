module OxAlc.Web.App

open Elmish
open Elmish.React
open Feliz
open Typedefinitions
open OxAlc.Web.Compile

/// name, source, and an optional forced auto-wrap setting (some examples only
/// make sense with auto-wrap off, since they write the full program themselves).
let examples =
    [ "Arithmetic", "let x : number = 2 in let y : number = 3 in x + y", None
      "Boolean logic", "let x : bool = true in let y : bool = false in x & y", None
      "Branching", "if 1 = 1 then 10 else 20", None
      "Function application", "let inc : number->number = (n:number) => n + 1 in inc(41)", None
      "Higher-order functions",
      "let inc : number->number = (n:number) => n + 1 in let twice : number->number = (n:number) => inc(inc(n)) in twice(5)",
      None
      "List literal", "[1, 2, 3]", None
      "Explicit include (see lib/functions.oxalc)",
      "let program := include [functions] for incr(41) end program",
      Some false ]

let private functionsFile =
    "let functions := {\n\
    \    cond  := (b:bool, n:number, m:number) => if b then n else m;\n\
    \    incr  := (n:number) => n + 1;\n\
    \    decr  := (n:number) => n - 1;\n\
    \    check := (pred:number->bool, n:number) => cond(pred(n), 1, 0);\n\
    \    apply := (f:number->number, n:number) => f(n);\n\
    }\n\
    end functions"

/// A path-keyed virtual filesystem. Folders are purely a navigational
/// grouping - the compiler only ever sees file contents (see `Compile.compile`).
type FsEntry =
    | VFile of content: string
    | VFolder

let private defaultEntries =
    Map.ofList [ "main.oxalc", VFile(let (_, src, _) = examples.Head in src)
                 "lib", VFolder
                 "lib/functions.oxalc", VFile functionsFile ]

let private joinPath (parent: string) (name: string) =
    if parent = "" then name else parent + "/" + name

let private parentOf (path: string) =
    match path.LastIndexOf('/') with
    | -1 -> ""
    | i -> path.Substring(0, i)

let private nameOf (path: string) =
    match path.LastIndexOf('/') with
    | -1 -> path
    | i -> path.Substring(i + 1)

let private withOxalcExt (name: string) =
    if name.EndsWith(".oxalc") then name else name + ".oxalc"

type Model =
    { Entries: Map<string, FsEntry>
      Expanded: Set<string>
      ActiveFile: string option
      Renaming: (string * string) option
      Creating: (string * bool) option // parent folder, isFolder
      CreatingDraft: string
      Backend: Backend
      AutoWrap: bool
      Output: Output }

type Msg =
    | SetActiveContent of string
    | SetBackend of Backend
    | SetAutoWrap of bool
    | LoadExample of string * bool option
    | OpenFile of string
    | ToggleFolder of string
    | BeginCreate of parent: string * isFolder: bool
    | UpdateCreateDraft of string
    | CommitCreate
    | CancelCreate
    | BeginRename of string
    | UpdateRenameDraft of string
    | CommitRename
    | CancelRename
    | DeleteEntry of string

let private filesOnly (entries: Map<string, FsEntry>) =
    entries
    |> Map.toList
    |> List.choose (fun (p, e) -> match e with VFile c -> Some(p, c) | VFolder -> None)
    |> Map.ofList

let recompute (model: Model) =
    match model.ActiveFile with
    | Some active -> { model with Output = compile model.Backend model.AutoWrap (filesOnly model.Entries) active }
    | None -> { model with Output = emptyOutput }

let init () =
    recompute
        { Entries = defaultEntries
          Expanded = Set.ofList [ "lib" ]
          ActiveFile = Some "main.oxalc"
          Renaming = None
          Creating = None
          CreatingDraft = ""
          Backend = LCR
          AutoWrap = true
          Output = emptyOutput }

/// Does `candidate` sit at or below `path` in the tree?
let private isAtOrBelow (path: string) (candidate: string) =
    candidate = path || candidate.StartsWith(path + "/")

let private hasAnyFile (entries: Map<string, FsEntry>) =
    entries |> Map.exists (fun _ e -> match e with VFile _ -> true | VFolder -> false)

let update (msg: Msg) (model: Model) =
    match msg with
    | SetActiveContent content ->
        match model.ActiveFile with
        | Some active -> recompute { model with Entries = Map.add active (VFile content) model.Entries }
        | None -> model
    | SetBackend b -> recompute { model with Backend = b }
    | SetAutoWrap w -> recompute { model with AutoWrap = w }
    | LoadExample(src, forcedAutoWrap) ->
        match model.ActiveFile with
        | Some active ->
            let model = { model with Entries = Map.add active (VFile src) model.Entries }
            recompute (match forcedAutoWrap with Some w -> { model with AutoWrap = w } | None -> model)
        | None -> model
    | OpenFile path -> recompute { model with ActiveFile = Some path }
    | ToggleFolder path ->
        let expanded =
            if Set.contains path model.Expanded then Set.remove path model.Expanded
            else Set.add path model.Expanded
        { model with Expanded = expanded }
    | BeginCreate(parent, isFolder) ->
        { model with Creating = Some(parent, isFolder); CreatingDraft = "" }
    | UpdateCreateDraft draft -> { model with CreatingDraft = draft }
    | CancelCreate -> { model with Creating = None; CreatingDraft = "" }
    | CommitCreate ->
        match model.Creating with
        | None -> model
        | Some(parent, isFolder) ->
            let raw = model.CreatingDraft.Trim()
            if raw = "" then
                { model with Creating = None; CreatingDraft = "" }
            else
                let name = if isFolder then raw else withOxalcExt raw
                let path = joinPath parent name
                if Map.containsKey path model.Entries then
                    { model with Creating = None; CreatingDraft = "" }
                else
                    let entries = Map.add path (if isFolder then VFolder else VFile "") model.Entries
                    let expanded = if isFolder then Set.add path model.Expanded else model.Expanded
                    let activeFile = if isFolder then model.ActiveFile else Some path
                    recompute
                        { model with
                            Entries = entries
                            Expanded = expanded
                            ActiveFile = activeFile
                            Creating = None
                            CreatingDraft = "" }
    | BeginRename path -> { model with Renaming = Some(path, nameOf path) }
    | UpdateRenameDraft draft ->
        match model.Renaming with
        | Some(orig, _) -> { model with Renaming = Some(orig, draft) }
        | None -> model
    | CancelRename -> { model with Renaming = None }
    | CommitRename ->
        match model.Renaming with
        | None -> model
        | Some(orig, draft) ->
            let isFolder = match Map.tryFind orig model.Entries with Some VFolder -> true | _ -> false
            let raw = draft.Trim()
            if raw = "" then
                { model with Renaming = None }
            else
                let newName = if isFolder then raw else withOxalcExt raw
                let target = joinPath (parentOf orig) newName
                if target = orig then
                    { model with Renaming = None }
                elif Map.containsKey target model.Entries then
                    { model with Renaming = None }
                else
                    let movePath (p: string) =
                        if p = orig then target
                        elif isFolder && p.StartsWith(orig + "/") then target + p.Substring(orig.Length)
                        else p
                    let entries = model.Entries |> Map.toList |> List.map (fun (p, e) -> movePath p, e) |> Map.ofList
                    let activeFile = model.ActiveFile |> Option.map movePath
                    let expanded = model.Expanded |> Set.map movePath
                    recompute
                        { model with
                            Entries = entries
                            ActiveFile = activeFile
                            Expanded = expanded
                            Renaming = None }
    | DeleteEntry path ->
        let isFolder = match Map.tryFind path model.Entries with Some VFolder -> true | _ -> false
        let survivors = model.Entries |> Map.filter (fun p _ -> not (isAtOrBelow path p))
        if not (hasAnyFile survivors) then
            model // always keep at least one file
        else
            let activeFile =
                match model.ActiveFile with
                | Some a when isAtOrBelow path a ->
                    survivors |> Map.toList |> List.tryPick (fun (p, e) -> match e with VFile _ -> Some p | VFolder -> None)
                | other -> other
            recompute { model with Entries = survivors; ActiveFile = activeFile }

let backendOptions =
    [ LCR, "Lambda Calculus (LCR)"
      JS, "JavaScript" ]

let resultBlock (title: string) (body: string) =
    Html.div [
        prop.className "result"
        prop.children [
            Html.div [ prop.className "result-title"; prop.text title ]
            Html.pre [ prop.text body ]
        ]
    ]

/// One row of the "why" breakdown: the OxAlc construct, the λ-term it became,
/// and the encoding rule that explains the jump between the two - indented by
/// how deeply that construct sits inside the program.
let private breakdownRow (step: OxalcCompiler.TraceStep) =
    Html.div [
        prop.className "trace-row"
        prop.style [ style.paddingLeft (length.rem (0.9 * float step.Depth)) ]
        prop.children [
            Html.div [ prop.className "trace-source"; prop.text step.Source ]
            Html.div [
                prop.className "trace-output"
                prop.children [
                    Html.span [ prop.className "trace-arrow"; prop.text "compiles to " ]
                    Html.code [ prop.text step.Output ]
                ]
            ]
            Html.div [ prop.className "trace-rule"; prop.text step.Rule ]
        ]
    ]

let private breakdownBlock (steps: OxalcCompiler.TraceStep list) =
    Html.details [
        prop.className "result breakdown"
        prop.isOpen true
        prop.children [
            Html.summary [
                prop.className "result-title"
                prop.text (sprintf "Compilation breakdown (%d steps) - what compiles to what, and why" (List.length steps))
            ]
            Html.div [ prop.className "trace-list"; prop.children [ for s in steps -> breakdownRow s ] ]
        ]
    ]

let private inlineNameInput (draft: string) (onChange: string -> Msg) (onCommit: Msg) (onCancel: Msg) (dispatch: Msg -> unit) =
    Html.input [
        prop.className "tree-input"
        prop.autoFocus true
        prop.value draft
        prop.onChange (fun (v: string) -> dispatch (onChange v))
        prop.onBlur (fun _ -> dispatch onCommit)
        prop.onKeyDown (fun e ->
            if e.key = "Enter" then dispatch onCommit
            elif e.key = "Escape" then dispatch onCancel)
    ]

let rec private renderEntries (model: Model) (dispatch: Msg -> unit) (parent: string) (depth: int) : ReactElement list =
    let indent = prop.style [ style.paddingLeft (length.rem (0.9 * float depth + 0.5)) ]
    let children =
        model.Entries
        |> Map.toList
        |> List.filter (fun (p, _) -> parentOf p = parent)
        |> List.sortBy (fun (p, e) -> (match e with VFolder -> 0 | VFile _ -> 1), nameOf p)

    let rows =
        [ for path, entry in children do
            match entry with
            | VFolder ->
                let expanded = Set.contains path model.Expanded
                yield
                    Html.div [
                        prop.key path
                        prop.className "tree-row folder"
                        indent
                        prop.children [
                            match model.Renaming with
                            | Some(orig, draft) when orig = path ->
                                yield inlineNameInput draft UpdateRenameDraft CommitRename CancelRename dispatch
                            | _ ->
                                yield
                                    Html.span [
                                        prop.className "tree-label"
                                        prop.onClick (fun _ -> dispatch (ToggleFolder path))
                                        prop.onDoubleClick (fun _ -> dispatch (BeginRename path))
                                        prop.children [
                                            Html.span [ prop.className "tree-chevron"; prop.text (if expanded then "\u25be" else "\u25b8") ]
                                            Html.span [ prop.className "tree-icon"; prop.text "\ud83d\udcc1" ]
                                            Html.span [ prop.text (nameOf path) ]
                                        ]
                                    ]
                                yield
                                    Html.span [
                                        prop.className "tree-actions"
                                        prop.children [
                                            Html.button [
                                                prop.title "New File"
                                                prop.text "+\ud83d\udcc4"
                                                prop.onClick (fun e -> e.stopPropagation (); dispatch (BeginCreate(path, false)))
                                            ]
                                            Html.button [
                                                prop.title "New Folder"
                                                prop.text "+\ud83d\udcc1"
                                                prop.onClick (fun e -> e.stopPropagation (); dispatch (BeginCreate(path, true)))
                                            ]
                                            Html.button [
                                                prop.className "tree-delete"
                                                prop.title "Delete"
                                                prop.text "\u00d7"
                                                prop.onClick (fun e -> e.stopPropagation (); dispatch (DeleteEntry path))
                                            ]
                                        ]
                                    ]
                        ]
                    ]
                if expanded then
                    match model.Creating with
                    | Some(creatingParent, isFolder) when creatingParent = path ->
                        yield
                            Html.div [
                                prop.className "tree-row creating"
                                prop.style [ style.paddingLeft (length.rem (0.9 * float (depth + 1) + 0.5)) ]
                                prop.children [
                                    Html.span [ prop.className "tree-icon"; prop.text (if isFolder then "\ud83d\udcc1" else "\ud83d\udcc4") ]
                                    inlineNameInput
                                        model.CreatingDraft
                                        UpdateCreateDraft
                                        CommitCreate
                                        CancelCreate
                                        dispatch
                                ]
                            ]
                    | _ -> ()
                    yield! renderEntries model dispatch path (depth + 1)
            | VFile _ ->
                yield
                    Html.div [
                        prop.key path
                        prop.className (if Some path = model.ActiveFile then "tree-row file active" else "tree-row file")
                        indent
                        prop.children [
                            match model.Renaming with
                            | Some(orig, draft) when orig = path ->
                                yield inlineNameInput draft UpdateRenameDraft CommitRename CancelRename dispatch
                            | _ ->
                                yield
                                    Html.span [
                                        prop.className "tree-label"
                                        prop.onClick (fun _ -> dispatch (OpenFile path))
                                        prop.onDoubleClick (fun _ -> dispatch (BeginRename path))
                                        prop.children [
                                            Html.span [ prop.className "tree-icon"; prop.text "\ud83d\udcc4" ]
                                            Html.span [ prop.text (nameOf path) ]
                                        ]
                                    ]
                                yield
                                    Html.span [
                                        prop.className "tree-actions"
                                        prop.children [
                                            Html.button [
                                                prop.className "tree-delete"
                                                prop.title "Delete"
                                                prop.text "\u00d7"
                                                prop.onClick (fun e -> e.stopPropagation (); dispatch (DeleteEntry path))
                                            ]
                                        ]
                                    ]
                        ]
                    ] ]

    if parent = "" then
        match model.Creating with
        | Some(creatingParent, isFolder) when creatingParent = "" ->
            rows
            @ [ Html.div [
                    prop.className "tree-row creating"
                    prop.style [ style.paddingLeft (length.rem 0.5) ]
                    prop.children [
                        Html.span [ prop.className "tree-icon"; prop.text (if isFolder then "\ud83d\udcc1" else "\ud83d\udcc4") ]
                        inlineNameInput model.CreatingDraft UpdateCreateDraft CommitCreate CancelCreate dispatch
                    ]
                ] ]
        | _ -> rows
    else
        rows

let private explorer (model: Model) (dispatch: Msg -> unit) =
    Html.div [
        prop.className "explorer"
        prop.children [
            Html.div [
                prop.className "explorer-header"
                prop.children [
                    Html.span [ prop.className "explorer-title"; prop.text "EXPLORER" ]
                    Html.div [
                        prop.className "explorer-actions"
                        prop.children [
                            Html.button [
                                prop.title "New File"
                                prop.text "+\ud83d\udcc4"
                                prop.onClick (fun _ -> dispatch (BeginCreate("", false)))
                            ]
                            Html.button [
                                prop.title "New Folder"
                                prop.text "+\ud83d\udcc1"
                                prop.onClick (fun _ -> dispatch (BeginCreate("", true)))
                            ]
                        ]
                    ]
                ]
            ]
            Html.div [ prop.className "explorer-tree"; prop.children (renderEntries model dispatch "" 0) ]
        ]
    ]

let view (model: Model) (dispatch: Msg -> unit) =
    Html.div [
        prop.className "app"
        prop.children [
            Html.div [
                prop.className "toolbar"
                prop.children [
                    Html.div [
                        prop.className "brand"
                        prop.children [
                            Html.h1 "OxAlc Playground"
                            Html.span [ prop.className "tagline"; prop.text "write OxAlc, see the reduced λ-term or the generated JS" ]
                        ]
                    ]
                    Html.div [
                        prop.className "controls"
                        prop.children [
                            Html.label [
                                prop.className "control"
                                prop.children [
                                    Html.span "Backend"
                                    Html.select [
                                        prop.value (string model.Backend)
                                        prop.onChange (fun (v: string) -> dispatch (SetBackend(Backend.Parse v)))
                                        prop.children [
                                            for b, label in backendOptions ->
                                                Html.option [ prop.value (string b); prop.text label ]
                                        ]
                                    ]
                                ]
                            ]
                            Html.label [
                                prop.className "control"
                                prop.children [
                                    Html.span "Example"
                                    Html.select [
                                        prop.onChange (fun (v: string) ->
                                            let picked = examples |> List.tryFind (fun (_, src, _) -> src = v)
                                            match picked with
                                            | Some(_, src, forcedAutoWrap) -> dispatch (LoadExample(src, forcedAutoWrap))
                                            | None -> ())
                                        prop.children [
                                            yield Html.option [ prop.value ""; prop.text "Load an example..." ]
                                            for name, src, _ in examples do
                                                yield Html.option [ prop.value src; prop.text name ]
                                        ]
                                    ]
                                ]
                            ]
                            Html.label [
                                prop.className "control checkbox"
                                prop.children [
                                    Html.input [
                                        prop.type' "checkbox"
                                        prop.isChecked model.AutoWrap
                                        prop.onCheckedChange (fun v -> dispatch (SetAutoWrap v))
                                    ]
                                    Html.span "Auto-wrap as program"
                                ]
                            ]
                        ]
                    ]
                ]
            ]
            Html.div [
                prop.className "workspace"
                prop.children [
                    explorer model dispatch
                    Html.div [
                        prop.className "pane editor-pane"
                        prop.children [
                            Html.div [
                                prop.className "pane-header"
                                prop.children [
                                    Html.span (model.ActiveFile |> Option.defaultValue "No file open")
                                    Html.span [ prop.className "hint"; prop.text "OxAlc" ]
                                ]
                            ]
                            Html.textarea [
                                prop.className "editor"
                                prop.value (model.ActiveFile |> Option.bind (fun f -> Map.tryFind f model.Entries) |> Option.bind (function VFile c -> Some c | VFolder -> None) |> Option.defaultValue "")
                                prop.onChange (fun (v: string) -> dispatch (SetActiveContent v))
                            ]
                        ]
                    ]
                    Html.div [
                        prop.className "pane output-pane"
                        prop.children [
                            Html.div [ prop.className "pane-header"; prop.children [ Html.span "Output"; Html.span [ prop.className "hint"; prop.text model.Output.Kind ] ] ]
                            Html.div [
                                prop.className "output-body"
                                prop.children [
                                    match model.Output.Kind with
                                    | "empty" ->
                                        Html.div [ prop.className "result empty"; prop.text "Type some OxAlc code to see the result." ]
                                    | "error" ->
                                        resultBlock "Error" model.Output.Primary
                                    | "js" ->
                                        resultBlock "Generated JavaScript" model.Output.Primary
                                    | "lambda" ->
                                        resultBlock "Reduced λ-term (normal form)" model.Output.Primary
                                        match model.Output.Secondary with
                                        | Some raw -> resultBlock "Raw λ-term (before reduction)" raw
                                        | None -> ()
                                        match model.Output.Breakdown with
                                        | Some steps when not (List.isEmpty steps) -> breakdownBlock steps
                                        | _ -> ()
                                    | _ ->
                                        resultBlock "Output" model.Output.Primary
                                ]
                            ]
                        ]
                    ]
                ]
            ]
            Html.div [
                prop.className "footer"
                prop.text "OxAlc compiles to Lambda Calculus or JavaScript, entirely in your browser via Fable. Nothing is pulled in implicitly: write an explicit `include [name]` (with auto-wrap off) to reach another file in the project."
            ]
        ]
    ]

Program.mkSimple init update view
|> Program.withReactSynchronous "main"
|> Program.run
