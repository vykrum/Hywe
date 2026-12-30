module PageHelpers

open System
open Elmish
open Microsoft.JSInterop
open Hywe.Web
open ModelTypes
open Hywe.Core
open Hywe.Core.Coxel
open Hywe.Core.Lexel
open PageElements

// --- Logic ---

let toMarker lvl = if lvl = 0 then "L0" else sprintf "L%d" lvl

let handleSetActivePanel (js: Microsoft.JSInterop.IJSRuntime) (model: Model) (panel: ActivePanel) : Model * Cmd<Message> =
    let isLeavingBoundaryWithChanges = model.ActivePanel = BoundaryPanel && panel <> BoundaryPanel && model.NeedsHyweave
    let isLeavingBoundary = model.ActivePanel = BoundaryPanel && panel <> BoundaryPanel
    let currentEditor = match model.PolygonEditor with Stable m | FreshlyImported m -> m

    // Synchronously capture live map viewport before any panel switch hides the container
    if isLeavingBoundary && currentEditor.UseMapBase then
        try
            match box js with
            | :? Microsoft.JSInterop.IJSInProcessRuntime as inProc ->
                inProc.InvokeVoid("Hymap.saveView")
            | _ -> ()
        with _ -> ()

    let saveMapCmd =
        if isLeavingBoundary && currentEditor.UseMapBase then
            Cmd.OfAsync.perform (fun () -> async {
                do! js.InvokeVoidAsync("Hymap.saveView").AsTask() |> Async.AwaitTask
            }) () (fun _ -> NoOp)
        else
            Cmd.none

    let baseModel, baseCmd =
        match panel with
        | HomePanel ->
            { model with ActivePanel = HomePanel; DescribeError = None; BotReply = None; IsWorkspaceCollapsed = true }, Cmd.none
        | TreePanel ->
            { model with ActivePanel = TreePanel; IsWorkspaceCollapsed = true }, Cmd.none
        | BatchPanel ->
            let normalizeBatchKey (s: string) =
                System.Text.RegularExpressions.Regex.Replace(s, @"Q=[^/)]+", "Q=*")
            let isStale =
                model.BatchProgress < 24 ||
                match model.LastBatchSrc with
                | Some last -> normalizeBatchKey model.SrcOfTrth <> normalizeBatchKey last
                | None -> true
            match isStale with
            | true -> 
                let cts = new System.Threading.CancellationTokenSource()
                let markers = model.Tree.Levels.Keys |> Seq.map toMarker |> Seq.toList
                let model' = 
                    { model with 
                        ActivePanel = panel
                        IsHyweaving = true
                        IsCancelling = false 
                        CancelToken = Some cts
                        BatchProgress = 0
                        LayoutCache = Cache.init markers
                        IsWorkspaceCollapsed = true
                    }
                model', Cmd.ofMsg (GenerateNextBatchItem 0)
            | false -> 
                { model with ActivePanel = panel; IsWorkspaceCollapsed = true }, Cmd.none
        | BoundaryPanel ->
            let baseModel =
                if model.EditorMode = Syntax then
                    let inner = match model.PolygonEditor with Stable m | FreshlyImported m -> m
                    let newState = FileManager.importFromHyw model.SrcOfTrth inner
                    let finalPoly = match newState with Stable m | FreshlyImported m -> m
                    let newExport = syncPolygonState finalPoly
                    { model with PolygonEditor = newState; PolygonExport = newExport }
                else
                    model
            let editor = match baseModel.PolygonEditor with Stable m | FreshlyImported m -> m
            let mapCmd =
                if editor.UseMapBase then
                    Cmd.OfAsync.perform (fun () -> async {
                        do! js.InvokeVoidAsync("Hymap.ensurePositionCheck").AsTask() |> Async.AwaitTask
                    }) () (fun _ -> NoOp)
                else
                    Cmd.none
            { baseModel with 
                ActivePanel = BoundaryPanel
                IsWorkspaceCollapsed = true 
            }, mapCmd
        | LayoutPanel | AnalyzePanel | ViewPanel | TeachPanel | ReportPanel ->
            { model with ActivePanel = panel; IsWorkspaceCollapsed = true }, Cmd.none

    let hyweaveCmd =
        if isLeavingBoundaryWithChanges then
            Cmd.ofMsg StartHyweave
        else
            Cmd.none

    baseModel, Cmd.batch [ baseCmd; saveMapCmd; hyweaveCmd ]

let syncSyntaxToModel (code: string) (model: Model) : Model =
    let maybeSubModel =
        code
        |> Serialization.preprocessCode
        |> fun processed ->
            try 
                let tree = Serialization.initModel processed
                if tree.Levels.IsEmpty then None else Some tree
            with _ -> None

    match maybeSubModel with
    | Some subModel ->
        let inner = match model.PolygonEditor with Stable m | FreshlyImported m -> m
        let polyState = FileManager.importFromHyw code inner
        let finalPoly = match polyState with Stable m | FreshlyImported m -> m
        let newExport = syncPolygonState finalPoly
        let newSqns = extractSequences code
        let mergedSqns =
            newSqns |> Map.fold (fun acc k v -> Map.add k v acc) model.Sequences
        let newOutput =
            Serialization.getOutput
                subModel
                mergedSqns
                newExport.Width
                newExport.Height
                newExport.AbsStr
                newExport.BaseStr
                newExport.OuterStr
                newExport.IslandsStr

        { model with
            Tree = subModel
            LastValidTree = subModel
            PolygonEditor = polyState
            PolygonExport = newExport
            Sequences = mergedSqns
            SrcOfTrth = newOutput
            ParseError = false
        }
    | None ->
        { model with ParseError = true }

let handleToggleEditorMode (model: Model) : Model * Cmd<Message> =
    match model.EditorMode with
    | Syntax ->
        let synced = syncSyntaxToModel model.SrcOfTrth model
        match synced.ParseError with
        | false -> { synced with EditorMode = Interactive }, Cmd.none
        | true -> { model with Tree = model.LastValidTree; ParseError = true }, Cmd.none

    | Interactive ->
        let newOutput =
            Serialization.getOutput
                model.Tree
                model.Sequences
                model.PolygonExport.Width
                model.PolygonExport.Height
                model.PolygonExport.AbsStr
                model.PolygonExport.BaseStr
                model.PolygonExport.OuterStr
                model.PolygonExport.IslandsStr

        { model with
            SrcOfTrth = newOutput
            LastValidTree = model.Tree
            EditorMode = Syntax
            ParseError = false
        }, Cmd.none

    | Describe ->
        { model with EditorMode = Interactive; DescribeError = None; BotReply = None }, Cmd.none

let handleSetEditorMode (targetMode: EditorMode) (model: Model) : Model * Cmd<Message> =
    if model.EditorMode = targetMode then
        model, Cmd.none
    else
        match model.EditorMode, targetMode with
        | Syntax, _ ->
            let synced = syncSyntaxToModel model.SrcOfTrth model
            match synced.ParseError with
            | false -> { synced with EditorMode = targetMode; DescribeError = None; BotReply = None }, Cmd.none
            | true -> { model with Tree = model.LastValidTree; ParseError = true }, Cmd.none
        | Interactive, (Syntax | Describe) ->
            let newOutput =
                Serialization.getOutput
                    model.Tree
                    model.Sequences
                    model.PolygonExport.Width
                    model.PolygonExport.Height
                    model.PolygonExport.AbsStr
                    model.PolygonExport.BaseStr
                    model.PolygonExport.OuterStr
                    model.PolygonExport.IslandsStr
            { model with
                SrcOfTrth = newOutput
                LastValidTree = model.Tree
                EditorMode = targetMode
                ParseError = false
                DescribeError = None
                BotReply = None
            }, Cmd.none
        | Describe, (Interactive | Syntax) ->
            { model with EditorMode = targetMode; DescribeError = None; BotReply = None }, Cmd.none
        | _ ->
            { model with EditorMode = targetMode }, Cmd.none

let handleExportPdfRequested (model: Model) : Model * Cmd<Message> =
    { model with IsHyweaving = true; BatchProgress = 0; LayoutCache = Map.empty; ReportBatch = Map.empty }, 
    Cmd.ofMsg (GenerateNextBatchItem 0)

let handleFileImported (model: Model) (content: string) (js: IJSRuntime) : Model * Cmd<Message> =
    match System.String.IsNullOrWhiteSpace content with
    | true -> model, Cmd.none
    | false ->
        let clean = content.Trim()
        let newTree = 
            clean 
            |> Serialization.preprocessCode 
            |> fun processed ->
                try Serialization.initModel processed
                with _ -> model.Tree 

        let inner = match model.PolygonEditor with Stable m | FreshlyImported m -> m
        let newState = FileManager.importFromHyw clean inner
        let finalPoly = match newState with Stable m | FreshlyImported m -> m
        let newExport = syncPolygonState finalPoly
        let newSqns = extractSequences clean

        js.InvokeVoidAsync("localStorage.removeItem", "hywe_title") |> ignore
        js.InvokeVoidAsync("localStorage.removeItem", "hywe_community_author") |> ignore
        { model with 
            SrcOfTrth = clean
            Tree = newTree
            LastValidTree = newTree
            Derived = Cache.deriveFromSource clean newSqns newExport model.Tree.ActiveLevel
            PolygonEditor = newState 
            PolygonExport = newExport
            ParseError = false
            LastBatchSrc = None
            Sequences = newSqns
            EditsCount = 0
            PendingConfirm = None
            LoadedCommunityAuthor = None
            HasAppendedModSuffix = false
            TeachMetadata = { model.TeachMetadata with ExplorationDescription = "" }
            ReportOptions = { model.ReportOptions with ProjectTitle = "" }
            UserDescription = ""
        }, 
        Cmd.batch [
            Cmd.ofMsg (PolygonEditorUpdated finalPoly)
            Cmd.ofMsg StartHyweave
        ]

let update (js: IJSRuntime) (msg: Message) (model: Model) : (Model * Cmd<Message>) option =
    match msg with
    | SetActivePanel panel ->
        if model.ActivePanel <> panel then
            Haptics.trigger js HapticPattern.Tick
        Some (handleSetActivePanel js model panel)
    
    | ToggleEditorMode ->
        Haptics.trigger js HapticPattern.Tick
        Some (handleToggleEditorMode model)

    | SetEditorMode targetMode ->
        Haptics.trigger js HapticPattern.Tick
        Some (handleSetEditorMode targetMode model)
    
    | SetSrcOfTrth src -> Some ({ model with SrcOfTrth = src; SelectedPreset = None }, Cmd.none)
    
    | SelectPreset name ->
        Haptics.trigger js HapticPattern.Select
        let content = 
            match name with 
            | "Simple" -> beeyond 
            | "Branched" -> beedroom 
            | "Stacked" -> stacked 
            | _ -> ""
        let presetTitle =
            match name with
            | "Simple" -> "Simple Layout"
            | "Branched" -> "Branched Hierarchy"
            | "Stacked" -> "Stacked Multilevel"
            | "Nest" -> "Nested Circulation"
            | other -> other
        let (nextModel, cmd) = handleFileImported model content js
        js.InvokeVoidAsync("localStorage.setItem", "hywe_title", presetTitle) |> ignore
        js.InvokeVoidAsync("localStorage.removeItem", "hywe_community_author") |> ignore
        let updatedModel =
            { nextModel with 
                SelectedPreset = Some name
                EditsCount = 0
                LoadedCommunityAuthor = None
                HasAppendedModSuffix = false
                TeachMetadata = { nextModel.TeachMetadata with ExplorationDescription = presetTitle }
                ReportOptions = { nextModel.ReportOptions with ProjectTitle = presetTitle }
            }
        Some (updatedModel, cmd)
    
    | FileImported content -> Some (handleFileImported model content js)
    
    | Message.ToggleBoundary ->
        match model.ActivePanel with
        | BoundaryPanel -> 
            Some ({ model with ActivePanel = LayoutPanel }, Cmd.none)
        | _ -> 
            let inner = match model.PolygonEditor with Stable m | FreshlyImported m -> m
            let newState = FileManager.importFromHyw model.SrcOfTrth inner
            let finalPoly = match newState with Stable m | FreshlyImported m -> m
            let newM = { model with ActivePanel = BoundaryPanel; PolygonEditor = newState }
            Some (newM, Cmd.ofMsg (PolygonEditorUpdated finalPoly))
    
    | ToggleViewLock ->
        let isLocking = not model.ViewLocked
        let newModel = { model with ViewLocked = isLocking; Captured3DImage = if isLocking then model.Captured3DImage else None }
        let cmd = 
            if isLocking then
                Cmd.OfAsync.perform (fun () -> js.InvokeAsync<string>("captureCanvasSVG", "hywe-extruded-polygon").AsTask() |> Async.AwaitTask) () ViewCaptured
            else Cmd.none
        Some (newModel, cmd)
    
    | Download3DPng ->
        let datePart = System.DateTime.Now.ToString("yyMMddmm")
        let fileName = "Hywe3D_" + datePart + ".png"
        let lvlStr = match model.Tree.ActiveLevel with 0 -> "L0" | lvl -> sprintf "L%d" lvl
        let meta = ExportHelpers.createExportMetadata model lvlStr
        let metaJson = ExportHelpers.toJson meta
        let downloadCmd = 
            Cmd.OfAsync.perform (fun () -> 
                js.InvokeVoidAsync("download3DView", "hywe-extruded-polygon", fileName, "png", metaJson).AsTask() |> Async.AwaitTask
            ) () (fun _ -> NoOp)
        Some (model, downloadCmd)
    
    | DownloadCoordCsv ->
        let sqnStr = model.Sequences |> Map.tryFind model.Tree.ActiveLevel |> Option.defaultValue allSqns.[11]
        let activeIndex = allSqns |> List.tryFindIndex ((=) sqnStr) |> Option.defaultValue 11
        let baseLevel = match model.Tree.ActiveNest with | Some n -> (Map.find n model.Tree.Nests).Level | None -> model.Tree.ActiveLevel
        match Cache.get (toMarker baseLevel) activeIndex model.LayoutCache with
        | Some c -> 
            let activeConfig = TreeFilter.filterBatchConfig true model.Tree c
            let level = model.Tree.ActiveLevel
            let levelIdx = 
                activeConfig.cxCxl1 
                |> Array.indexed 
                |> Array.filter (fun (_, (c: Cxl)) -> let (_, _, z) = Hexel.hxlCrd c.Base in z = level)
                |> Array.map fst
            let cxls = levelIdx |> Array.map (fun i -> activeConfig.cxCxl1.[i])
            let csv = FileManager.generateCoordinatesCsv [| (sqnStr, level, cxls) |]
            let fileName = "Hywe_Coords_" + DateTime.Now.ToString("yyMMddHHmm") + ".csv"
            Some (model, Cmd.OfAsync.perform (fun () -> js.InvokeVoidAsync("downloadFile", fileName, csv, "text/csv").AsTask() |> Async.AwaitTask) () (fun _ -> NoOp))
        | None -> Some (model, Cmd.none)
        
    | DownloadMetricsCsv ->
        let sqnStr = model.Sequences |> Map.tryFind model.Tree.ActiveLevel |> Option.defaultValue allSqns.[11]
        let activeIndex = allSqns |> List.tryFindIndex ((=) sqnStr) |> Option.defaultValue 11
        let baseLevel = match model.Tree.ActiveNest with | Some n -> (Map.find n model.Tree.Nests).Level | None -> model.Tree.ActiveLevel
        match Cache.get (toMarker baseLevel) activeIndex model.LayoutCache with
        | Some c -> 
            let activeConfig = TreeFilter.filterBatchConfig true model.Tree c
            let activeCxls = activeConfig.cxCxl1 |> Array.filter (fun (c: Cxl) -> let (_, _, z) = Hexel.hxlCrd c.Base in z = model.Tree.ActiveLevel)
            let csv = FileManager.generateAreaMetricsCsv [| (sqnStr, model.Tree.ActiveLevel, activeCxls) |]
            let fileName = "Hywe_Metrics_" + DateTime.Now.ToString("yyMMddHHmm") + ".csv"
            Some (model, Cmd.OfAsync.perform (fun () -> js.InvokeVoidAsync("downloadFile", fileName, csv, "text/csv").AsTask() |> Async.AwaitTask) () (fun _ -> NoOp))
        | None -> Some (model, Cmd.none)
        
    | DownloadAdjCsv ->
        let sqnStr = model.Sequences |> Map.tryFind model.Tree.ActiveLevel |> Option.defaultValue allSqns.[11]
        let activeIndex = allSqns |> List.tryFindIndex ((=) sqnStr) |> Option.defaultValue 11
        let baseLevel = match model.Tree.ActiveNest with | Some n -> (Map.find n model.Tree.Nests).Level | None -> model.Tree.ActiveLevel
        match Cache.get (toMarker baseLevel) activeIndex model.LayoutCache with
        | Some c -> 
            let activeConfig = TreeFilter.filterBatchConfig true model.Tree c
            let csv = FileManager.generateAdjacencyCsv [| (sqnStr, model.Tree.ActiveLevel, activeConfig.cxAdj1) |]
            let fileName = "Hywe_Adjacency_" + DateTime.Now.ToString("yyMMddHHmm") + ".csv"
            Some (model, Cmd.OfAsync.perform (fun () -> js.InvokeVoidAsync("downloadFile", fileName, csv, "text/csv").AsTask() |> Async.AwaitTask) () (fun _ -> NoOp))
        | None -> Some (model, Cmd.none)
    
    | DownloadBatchCoordCsv ->
        let rawResults = Cache.getAllVariations (toMarker model.Tree.ActiveLevel) model.LayoutCache
        let results = rawResults |> Array.map (TreeFilter.filterBatchConfig true model.Tree)
            
        match results with
        | [||] -> Some (model, Cmd.none)
        | _ ->
            let batchData = results |> Array.collect (fun r -> 
                r.cxCxl1 
                |> Array.indexed
                |> Array.groupBy (fun (_, (c: Cxl)) -> let (_, _, z) = Hexel.hxlCrd c.Base in z) 
                |> Array.map (fun (z, indexedCxls) -> 
                    let cxls = indexedCxls |> Array.map (snd)
                    (r.sqnName, z, cxls))
            )
            let csv = FileManager.generateCoordinatesCsv batchData
            let fileName = "Hywe_Batch_Coords_" + DateTime.Now.ToString("yyMMddHHmm") + ".csv"
            Some (model, Cmd.OfAsync.perform (fun () -> js.InvokeVoidAsync("downloadFile", fileName, csv, "text/csv").AsTask() |> Async.AwaitTask) () (fun _ -> NoOp))
    
    | DownloadBatchMetricsCsv ->
        let rawResults = Cache.getAllVariations (toMarker model.Tree.ActiveLevel) model.LayoutCache
        let results = rawResults |> Array.map (TreeFilter.filterBatchConfig true model.Tree)

        match results with
        | [||] -> Some (model, Cmd.none)
        | _ ->
            let batchData = results |> Array.collect (fun r -> 
                r.cxCxl1 
                |> Array.groupBy (fun (c: Cxl) -> let (_, _, z) = Hexel.hxlCrd c.Base in z) 
                |> Array.map (fun (z, cxls) -> (r.sqnName, z, cxls))
            )
            let csv = FileManager.generateAreaMetricsCsv batchData
            let fileName = "Hywe_Batch_Metrics_" + DateTime.Now.ToString("yyMMddHHmm") + ".csv"
            Some (model, Cmd.OfAsync.perform (fun () -> js.InvokeVoidAsync("downloadFile", fileName, csv, "text/csv").AsTask() |> Async.AwaitTask) () (fun _ -> NoOp))
    
    | DownloadBatchAdjCsv ->
        let rawResults = Cache.getAllVariations (toMarker model.Tree.ActiveLevel) model.LayoutCache
        let results = rawResults |> Array.map (TreeFilter.filterBatchConfig true model.Tree)

        match results with
        | [||] -> Some (model, Cmd.none)
        | _ ->
            let batchData = results |> Array.map (fun r -> 
                (r.sqnName, 0, r.cxAdj1) // Using 0 as a placeholder level for batch adjacency
            )
            let csv = FileManager.generateAdjacencyCsv batchData
            let fileName = "Hywe_Batch_Adjacency_" + DateTime.Now.ToString("yyMMddHHmm") + ".csv"
            Some (model, Cmd.OfAsync.perform (fun () -> js.InvokeVoidAsync("downloadFile", fileName, csv, "text/csv").AsTask() |> Async.AwaitTask) () (fun _ -> NoOp))

    | Download3DSvg ->
        let datePart = System.DateTime.Now.ToString("yyMMddmm")
        let fileName = "Hywe3D_" + datePart + ".svg"
        let lvlStr = match model.Tree.ActiveLevel with 0 -> "L0" | lvl -> sprintf "L%d" lvl
        let meta = ExportHelpers.createExportMetadata model lvlStr
        let metaJson = ExportHelpers.toJson meta
        let downloadCmd = 
            Cmd.OfAsync.perform (fun () -> 
                js.InvokeVoidAsync("download3DView", "hywe-extruded-polygon", fileName, "svg", metaJson).AsTask() |> Async.AwaitTask
            ) () (fun _ -> NoOp)
        Some (model, downloadCmd)
    
    | DownloadBatchSvg ->
        let datePart = DateTime.Now.ToString("yyMMddHHmm")
        let fileName = "HywVariations_" + datePart + ".svg"
        let lvlStr = match model.Tree.ActiveLevel with 0 -> "L0" | lvl -> sprintf "L%d" lvl
        let meta = ExportHelpers.createExportMetadata model lvlStr
        let metaJson = ExportHelpers.toJson meta
        Some (model, Cmd.OfAsync.perform (fun () -> js.InvokeVoidAsync("downloadSvgFile", "variation-svg-output", fileName, metaJson).AsTask() |> Async.AwaitTask) () (fun _ -> NoOp))
    
    | DownloadBatchPng ->
        let datePart = DateTime.Now.ToString("yyMMddHHmm")
        let fileName = "HywVariations_" + datePart + ".png"
        let lvlStr = match model.Tree.ActiveLevel with 0 -> "L0" | lvl -> sprintf "L%d" lvl
        let meta = ExportHelpers.createExportMetadata model lvlStr
        let metaJson = ExportHelpers.toJson meta
        Some (model, Cmd.OfAsync.perform (fun () -> js.InvokeVoidAsync("downloadSvgElementAsPng", "variation-svg-output", fileName, metaJson).AsTask() |> Async.AwaitTask) () (fun _ -> NoOp))

    | DownloadTreeSvg ->
        let currentTree = NodeTree.getCurrentTree model.Tree
        let marker = 
            match model.Tree.ActiveNest with
            | Some nId -> sprintf "N%d" nId
            | None -> toMarker model.Tree.ActiveLevel
        let meta = ExportHelpers.createExportMetadata model marker
        let metaJson = ExportHelpers.toJson meta
        let colorMap =
            if Array.length model.Derived.cxCxl1 = Array.length model.Derived.cxClr1 then
                Array.zip model.Derived.cxCxl1 model.Derived.cxClr1
                |> Array.collect (fun (c, clr) ->
                    [| Hywe.Core.Coxel.prpVlu c.Name, clr
                       Hywe.Core.Coxel.prpVlu c.Rfid, clr |])
                |> Map.ofArray
            else
                Map.empty
        let rawSvg = Visualization.renderSvgToString currentTree colorMap None None
        let finalSvg = Titleblock.apply rawSvg meta
        let datePart = DateTime.Now.ToString("yyMMddmm")
        let fileName = "HyweTree_" + datePart + ".svg"
        let xmlHeader = "<?xml version=\"1.0\" standalone=\"no\"?>\r\n"
        let downloadCmd = 
            Cmd.OfAsync.perform (fun () -> 
                js.InvokeVoidAsync("downloadFile", fileName, xmlHeader + finalSvg, "image/svg+xml;charset=utf-8").AsTask() |> Async.AwaitTask
            ) () (fun _ -> NoOp)
        Some (model, downloadCmd)

    | DownloadTreePng ->
        let currentTree = NodeTree.getCurrentTree model.Tree
        let marker = 
            match model.Tree.ActiveNest with
            | Some nId -> sprintf "N%d" nId
            | None -> toMarker model.Tree.ActiveLevel
        let meta = ExportHelpers.createExportMetadata model marker
        let metaJson = ExportHelpers.toJson meta
        let colorMap =
            if Array.length model.Derived.cxCxl1 = Array.length model.Derived.cxClr1 then
                Array.zip model.Derived.cxCxl1 model.Derived.cxClr1
                |> Array.collect (fun (c, clr) ->
                    [| Hywe.Core.Coxel.prpVlu c.Name, clr
                       Hywe.Core.Coxel.prpVlu c.Rfid, clr |])
                |> Map.ofArray
            else
                Map.empty
        let rawSvg = Visualization.renderSvgToString currentTree colorMap None None
        let finalSvg = Titleblock.apply rawSvg meta
        let datePart = DateTime.Now.ToString("yyMMddmm")
        let fileName = "HyweTree_" + datePart + ".png"
        let downloadCmd = 
            Cmd.OfAsync.perform (fun () -> 
                js.InvokeVoidAsync("downloadSvgAsPng", fileName, finalSvg, metaJson).AsTask() |> Async.AwaitTask
            ) () (fun _ -> NoOp)
        Some (model, downloadCmd)

    | DownloadLayoutSvg ->
        let datePart = System.DateTime.Now.ToString("yyMMddmm")
        let fileName = "HyweLayout_" + datePart + ".svg"
        let elv = model.Tree.ActiveLevel
        let baseSqn = model.Sequences |> Map.tryFind 0 |> Option.defaultValue allSqns.[11]
        let currentSqn = model.Sequences |> Map.tryFind model.Tree.ActiveLevel |> Option.defaultValue baseSqn
        let currentSqnIdx = sqnToIndex currentSqn
        let marker = toMarker elv
        let meta = ExportHelpers.createExportMetadata model marker
        let metaJson = ExportHelpers.toJson meta
        let activeAsxel =
            Hywe.Core.Asxel.tryFindStrategy model.AsxelStrategyId
            |> Option.defaultValue Hywe.Core.Asxel.perimeterLoops
        let cmd = 
            Cmd.OfAsync.perform (fun () -> async {
                match Cache.get marker currentSqnIdx model.LayoutCache with
                | Some cfg ->
                    let rawSvg = Layout.generateSvgFromBatchConfig activeAsxel elv cfg 20.0
                    let finalSvg = Titleblock.apply rawSvg meta
                    let xmlHeader = "<?xml version=\"1.0\" standalone=\"no\"?>\r\n"
                    do! js.InvokeVoidAsync("downloadFile", fileName, xmlHeader + finalSvg, "image/svg+xml;charset=utf-8").AsTask() |> Async.AwaitTask
                | None ->
                    do! js.InvokeVoidAsync("downloadSvgFile", "layout-svg-output", fileName, metaJson).AsTask() |> Async.AwaitTask
            }) () (fun _ -> NoOp)
        Some (model, cmd)

    | DownloadLayoutPng ->
        let datePart = System.DateTime.Now.ToString("yyMMddmm")
        let fileName = "HyweLayout_" + datePart + ".png"
        let elv = model.Tree.ActiveLevel
        let baseSqn = model.Sequences |> Map.tryFind 0 |> Option.defaultValue allSqns.[11]
        let currentSqn = model.Sequences |> Map.tryFind model.Tree.ActiveLevel |> Option.defaultValue baseSqn
        let currentSqnIdx = sqnToIndex currentSqn
        let marker = toMarker elv
        let meta = ExportHelpers.createExportMetadata model marker
        let metaJson = ExportHelpers.toJson meta
        let activeAsxel =
            Hywe.Core.Asxel.tryFindStrategy model.AsxelStrategyId
            |> Option.defaultValue Hywe.Core.Asxel.perimeterLoops
        let cmd =
            Cmd.OfAsync.perform (fun () -> async {
                match Cache.get marker currentSqnIdx model.LayoutCache with
                | Some cfg ->
                    let rawSvg = Layout.generateSvgFromBatchConfig activeAsxel elv cfg 20.0
                    let finalSvg = Titleblock.apply rawSvg meta
                    do! js.InvokeVoidAsync("downloadSvgAsPng", fileName, finalSvg, metaJson).AsTask() |> Async.AwaitTask
                | None ->
                    do! js.InvokeVoidAsync("downloadSvgElementAsPng", "layout-svg-output", fileName, metaJson).AsTask() |> Async.AwaitTask 
            }) () (fun _ -> NoOp)
        Some (model, cmd)

    | DownloadMapImage ->
        FileManager.exportMapImage js
        Some (model, Cmd.none)

    | DownloadTerrainGrid ->
        let poly = match model.PolygonEditor with Stable m | FreshlyImported m -> m
        match poly.TopographyData with
        | Some topoData -> FileManager.exportMapData js topoData "terrain"
        | None -> ()
        Some (model, Cmd.none)

    | UpdateReportOptions updateFn ->
        Some ({ model with ReportOptions = updateFn model.ReportOptions }, Cmd.none)
    
    | GenerateReport ->
        let currentSrc =
            match model.EditorMode with
            | Interactive ->
                Serialization.getOutput
                    model.Tree
                    model.Sequences
                    model.PolygonExport.Width
                    model.PolygonExport.Height
                    model.PolygonExport.AbsStr
                    model.PolygonExport.BaseStr
                    model.PolygonExport.OuterStr
                    model.PolygonExport.IslandsStr
            | Syntax | Describe -> model.SrcOfTrth
            
        Some ({ model with IsGeneratingReport = true; SrcOfTrth = currentSrc },
              Cmd.OfAsync.perform (fun () -> async {
                  do! Async.Sleep 50
                  
                  let levelMarkers = model.Tree.Levels.Keys |> Seq.map (fun lvl -> if lvl = 0 then "L0" else sprintf "L%d" lvl) |> Seq.toList
                  let nestMarkers = model.Tree.Nests.Keys |> Seq.map (sprintf "N%d") |> Seq.toList
                  let allMarkers = levelMarkers @ nestMarkers
                  
                  let rec processMarkers markers cache batches =
                      async {
                          match markers with
                          | [] -> return cache, batches
                          | marker :: rest ->
                              printfn "Hywe: Processing %s" marker
                              let section = 
                                  match Map.tryFind marker model.ReportOptions.LevelSections with
                                  | Some s -> s
                                  | None -> { FlowChart = true; BatchOverview = true; Variations = true; SelectedVariations = Set.ofList [0..23]; IsFilterExpanded = false }
                              
                              if section.BatchOverview || section.Variations || section.FlowChart then
                                  printfn "Hywe: Generating layout data for %s..." marker
                                  let range = if section.BatchOverview || section.Variations then [0..23] else [11] // Use index 11 as default for coloring
                                  
                                  let baseLevel = 
                                      match marker.[0] with
                                      | 'N' ->
                                          let nestId = match System.Int32.TryParse(marker.Substring(1)) with true, v -> v | _ -> 1
                                          match model.Tree.Nests |> Map.tryFind nestId with
                                          | Some n -> n.Level
                                          | None -> 0
                                      | _ ->
                                          match System.Int32.TryParse(marker.Substring(1)) with true, v -> v | _ -> 0

                                  let rec processRange rangeList c acc =
                                      match rangeList with
                                      | [] -> c, List.rev acc |> List.toArray
                                      | i :: restRange ->
                                          try
                                              let (config, nextCache) = 
                                                  match Cache.get (toMarker baseLevel) i c with
                                                  | Some cfg -> cfg, c
                                                  | None -> 
                                                      let srcForBatch = ensureCategory currentSrc i
                                                      let fullData = Cache.computeFullLayout srcForBatch Hexel.sqnArray.[i] model.PolygonExport baseLevel
                                                      let updatedCache = 
                                                          model.Tree.Levels.Keys
                                                          |> Seq.fold (fun cacheAcc l -> 
                                                              let cfg = Cache.fromFullLayout fullData Hexel.sqnArray.[i] l model.PolygonExport
                                                              Cache.update (toMarker l) i cfg cacheAcc
                                                          ) c
                                                      let cfg = Cache.fromFullLayout fullData Hexel.sqnArray.[i] baseLevel model.PolygonExport
                                                      cfg, updatedCache

                                              let filteredConfig = TreeFilter.filterBatchConfigForMarker true model.Tree marker config
                                              processRange restRange nextCache (filteredConfig :: acc)
                                          with _ ->
                                              processRange restRange c acc

                                  let nextCache, levelBatches = processRange range cache []
                                  let nextBatches = Map.add marker levelBatches batches
                                  return! processMarkers rest nextCache nextBatches
                              else
                                  let nextBatches = Map.add marker [||] batches
                                  return! processMarkers rest cache nextBatches
                      }
                      
                  let! currentCache, allBatches = processMarkers allMarkers model.LayoutCache Map.empty
                      
                  printfn "Hywe: Compiling final HTML report..."
                  let rawDate = DateTime.Now.ToString("dd MMM yyyy", System.Globalization.CultureInfo.InvariantCulture)
                  let! localizedOpts, localizedDate =
                      async {
                          if model.Language = "en" then
                              return { model.ReportOptions with Captured3DImage = model.Captured3DImage }, rawDate
                          else
                              let items =
                                  [ "date", rawDate
                                    if not (String.IsNullOrWhiteSpace model.ReportOptions.ProjectTitle) then "title", model.ReportOptions.ProjectTitle
                                    if not (String.IsNullOrWhiteSpace model.ReportOptions.Author) then "author", model.ReportOptions.Author ]
                                  |> Map.ofList
                              let! tr = I18n.translateDynamicMapAsync js model.Language items
                              let trTitle = tr |> Map.tryFind "title" |> Option.defaultValue model.ReportOptions.ProjectTitle
                              let trAuthor = tr |> Map.tryFind "author" |> Option.defaultValue model.ReportOptions.Author
                              let trDate = tr |> Map.tryFind "date" |> Option.defaultValue rawDate
                              return { model.ReportOptions with Captured3DImage = model.Captured3DImage; ProjectTitle = trTitle; Author = trAuthor }, trDate
                      }
                  let html = Report.generateReportHtml localizedOpts model.Tree allBatches model.SortBatchByScore localizedDate
                  printfn "Hywe: Report compiled. HTML size: %d bytes" html.Length
                  return html, currentCache
              }) () (fun (html, cache) -> ReportGenerated (html, cache)))
    
    | ReportGenerated (html, cache) ->
        Some ({ model with IsGeneratingReport = false; LayoutCache = cache },
              Cmd.OfAsync.perform (fun () -> js.InvokeVoidAsync("openReport", html).AsTask() |> Async.AwaitTask) () (fun _ -> NoOp))
    
    | ToggleCoords -> Some ({ model with IsCoordsVisible = not model.IsCoordsVisible }, Cmd.none)
    | SetAsxelStrategy id ->
        let resolvedId =
            Hywe.Core.Asxel.tryFindStrategy id
            |> Option.map (fun s -> s.Id)
            |> Option.defaultValue Hywe.Core.Asxel.perimeterLoops.Id
        Some ({ model with AsxelStrategyId = resolvedId; ShowAsxelDropdown = false }, Cmd.none)
    | ToggleAsxelDropdown ->
        Some ({ model with ShowAsxelDropdown = not model.ShowAsxelDropdown }, Cmd.none)
    
    | _ -> None
