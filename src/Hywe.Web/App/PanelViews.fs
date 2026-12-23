/// <summary>
/// Active workspace panel views (Tree, Boundary, Layout, Analyze, 3D View, Batch, Teach, Report).
/// </summary>
module PanelViews

open System
open Microsoft.JSInterop
open Layout
open PageElements
open ModelTypes
open Bolero.Html
open Hywe.Core
open Hywe.Web
open Tutorial
open ModelHelpers

let viewHywePanels (model: Model) (dispatch: Message -> unit) (js: IJSRuntime) =
    let baseSqn = model.Sequences |> Map.tryFind 0 |> Option.defaultValue allSqns.[11]
    let currentSqn = model.Sequences |> Map.tryFind model.Tree.ActiveLevel |> Option.defaultValue baseSqn
    let minIdx, maxIdx =
        match model.Tree.ActiveLevel, baseSqn.StartsWith "V" with
        | 0, _ -> 0, 23
        | _, true -> 0, 11
        | _, false -> 12, 23

    let getFilteredGeometries () =
        let rec getIds (marker: string) (prefix: string) (node: TreeNode) =
            seq {
                yield $"{marker}.{prefix}"
                yield! node.Children |> List.indexed |> Seq.collect (fun (i, child) -> getIds marker $"{prefix}.{i + 1}" child)
            }
        let validIds =
            match model.Tree.ActiveNest with
            | Some nestId ->
                match model.Tree.Nests |> Map.tryFind nestId with
                | Some nestNode -> getIds $"N{nestId}" "1" nestNode |> Set.ofSeq
                | None -> Set.empty
            | None ->
                match model.Tree.Levels |> Map.tryFind model.Tree.ActiveLevel with
                | Some levelNode ->
                    let marker = match model.Tree.ActiveLevel with | 0 -> "L0" | lvl -> $"L{lvl}"
                    getIds marker "1" levelNode |> Set.ofSeq
                | None -> Set.empty

        let indexed =
            model.Derived.cxCxl1
            |> Array.indexed
            |> Array.filter (fun (_, c) -> validIds.Contains(Hywe.Core.Coxel.prpVlu c.Rfid))

        let cxls = indexed |> Array.map (fun (i, _) -> model.Derived.cxCxl1.[i])
        let clrs = indexed |> Array.map (fun (i, _) -> model.Derived.cxClr1.[i])
        let avls = indexed |> Array.map (fun (i, _) -> model.Derived.cxlAvl.[i])

        let bgCxl =
            match model.Tree.ActiveNest with
            | Some nestId ->
                match model.Tree.Nests |> Map.tryFind nestId with
                | Some nestNode ->
                    let isParentCxl (rfid: string) =
                        match nestNode.Base with
                        | Some targetId -> rfid = targetId || rfid.EndsWith("." + targetId)
                        | None -> false
                    model.Derived.cxCxl1 |> Array.tryFind (fun c -> isParentCxl (Hywe.Core.Coxel.prpVlu c.Rfid))
                | None -> None
            | None -> None

        let wtmkCxls =
            match model.Tree.ActiveNest with
            | Some _ ->
                match model.Tree.Levels |> Map.tryFind model.Tree.ActiveLevel with
                | Some levelNode ->
                    let marker = match model.Tree.ActiveLevel with | 0 -> "L0" | lvl -> $"L{lvl}"
                    let levelIds = getIds marker "1" levelNode |> Set.ofSeq
                    let bgCxlId = bgCxl |> Option.map (fun c -> Hywe.Core.Coxel.prpVlu c.Rfid)
                    model.Derived.cxCxl1
                    |> Array.filter (fun c ->
                        let id = Hywe.Core.Coxel.prpVlu c.Rfid
                        levelIds.Contains(id) && (Some id <> bgCxlId))
                | None -> [||]
            | None -> [||]

        cxls, clrs, avls, bgCxl, wtmkCxls

    let isSliderTutorialHl =
        match model.TutorialStep with
        | Some step -> (Tutorial.getStepDef model.TutorialLevel step).Badge = BadgeSlider
        | None -> false

    let sliderRanksOpt =
        let activeLvl = model.Tree.ActiveLevel
        let marker = if activeLvl = 0 then "L0" else sprintf "L%d" activeLvl
        let rawResults = Cache.getAllVariations marker model.LayoutCache
        if rawResults.Length = 24 && model.BatchProgress = 24 then
            let scored =
                rawResults
                |> Array.mapi (fun i cfg ->
                    let filtered = TreeFilter.filterBatchConfig false model.Tree cfg
                    let m = Mexel.analyzeLayout filtered.cxCxl1 filtered.cxlAvl activeLvl
                    let s = Mexel.scoreLayout Mexel.defaultScoringWeights m filtered.cxCxl1
                    i, s.Total)
            let rankMap =
                scored
                |> Array.sortByDescending snd
                |> Array.mapi (fun rIdx (i, sc) -> i, (rIdx + 1, sc))
                |> Map.ofArray
            Some (Array.init 24 (fun i -> rankMap |> Map.tryFind i |> Option.defaultValue (i + 1, 0.0)))
        else
            None

    let viewSliderRankBar () =
        match sliderRanksOpt with
        | Some _ -> empty()
        | None ->
            if model.IsHyweaving && model.BatchProgress > 0 && model.BatchProgress < 24 then
                div {
                    attr.style "display: flex; justify-content: center; margin-top: 4px; font-size: 10px; color: #94a3b8;"
                    text (sprintf "Computing ranks… (%d/24)" model.BatchProgress)
                }
            else
                div {
                    attr.style "display: flex; justify-content: center; margin-top: 4px;"
                    button {
                        attr.``class`` "hywe-btn"
                        attr.style "padding: 2px 9px; font-size: 10px; border-radius: 10px; color: #64748b;"
                        attr.title "Generate all 24 variations to show ranks below each slider marker"
                        on.click (fun _ -> dispatch ComputeBatchRanks)
                        text (I18n.t I18n.K.Batch.RankBtn)
                    }
                }

    div {
        attr.style "padding: 10px; min-height: 400px;"

        let currentInner = match model.PolygonEditor with Stable m | FreshlyImported m -> m
        let canUndo = model.UndoStack <> []
        let canRedo = model.RedoStack <> []
        div {
            attr.key "hywe-polygon-editor-panel"
            attr.id "hywe-polygon-editor"
            attr.style (match model.ActivePanel = BoundaryPanel with true -> "display: block;" | false -> "display: none;")
            Boundary.view currentInner (PolygonEditorMsg >> dispatch) js canUndo canRedo (viewBoundaryWeaveButton model dispatch)
        }

        match model.ActivePanel with
        | TreePanel ->
            div {
                attr.id "hywe-tree-panel"
                attr.style "display: flex; flex-direction: column; align-items: center; width: 100%; gap: 10px; position: relative;"

                div {
                    attr.id "tree-mode-toolbar"
                    attr.style "position: absolute; top: 36px; right: 14px; z-index: 25; display: flex; flex-direction: column; align-items: center; gap: 6px;"

                    button {
                        attr.id "tree-floating-mode-btn"
                        attr.``class`` (if model.EditorMode = Syntax then "hywe-btn active" else "hywe-btn")
                        attr.style "padding: 4px;"
                        attr.title (match model.EditorMode with Syntax | Describe -> "Switch to Interactive Node Graph" | Interactive -> "Switch to DSL Code Editor")
                        on.click (fun _ -> dispatch ToggleEditorMode)
                        iconSwitchNode model
                    }

                    button {
                        attr.id "tree-floating-describe-btn"
                        attr.``class`` (if model.EditorMode = Describe then "hywe-btn active" else "hywe-btn")
                        attr.style "padding: 4px;"
                        attr.title (if model.EditorMode = Describe then "Back to Interactive Node Graph" else "AI Describe Layout (Voice or Text)")
                        on.click (fun _ ->
                            let nextMode = if model.EditorMode = Describe then Interactive else Describe
                            dispatch (SetEditorMode nextMode))
                        iconDescribeBtn
                    }

                    if model.EditorMode = Interactive || model.EditorMode = Describe then
                        let isVoiceActive =
                            match model.EditorMode with
                            | Describe -> model.IsDescribeRecording
                            | _ -> model.IsTreeVoiceRecording
                        let isVoiceDisabled =
                            match model.EditorMode with
                            | Describe -> model.IsGeneratingSyntax || model.IsDescribeRecording
                            | _ -> model.IsTreeVoiceRecording
                        let voiceTitle =
                            match model.EditorMode with
                            | Describe -> "Dictate layout description using microphone"
                            | _ -> "Voice Edit Tree (e.g. 'add bedroom 15', 'move kitchen to living', 'elevate study', 'nest bath')"
                        button {
                            attr.id "tree-floating-voice-btn"
                            attr.``class`` (if isVoiceActive then "hywe-btn active-recording" else "hywe-btn")
                            attr.style "padding: 4px;"
                            attr.title voiceTitle
                            attr.disabled isVoiceDisabled
                            on.click (fun _ ->
                                match model.EditorMode with
                                | Describe -> dispatch StartDescribeVoiceCapture
                                | _ -> dispatch StartTreeVoiceCommand)
                            iconMicBtn
                        }
                    else empty()
                }

                viewEditorPanel model dispatch
                if model.EditorMode = Interactive then
                    match model.TreeVoiceStatus with
                    | Some status ->
                        div {
                            attr.id "tree-voice-status"
                            attr.style "font-size: 0.78rem; color: #555; padding: 2px 10px; opacity: 0.9;"
                            text status
                        }
                    | None -> empty()
                else empty()
                if model.EditorMode = Describe then
                    viewGenerateButton model dispatch
                else
                    viewHyweButton model dispatch
            }

        | BoundaryPanel -> empty()

        | LayoutPanel ->
            div {
                attr.id "hywe-layout-panel"
                attr.style "display: flex; flex-direction: column; align-items: center; gap: 15px; position: relative; width: 100%;"

                NodeTree.viewLevelNav model.Tree (TreeMsg >> dispatch)

                div {
                    attr.id "hywe-sequence-selector"
                    attr.``class`` (if isSliderTutorialHl then "tutorial-hl-slider" else "")
                    attr.style "width: 100%;"
                    sequenceSliderWithRanks currentSqn minIdx maxIdx sliderRanksOpt (fun i -> SetSqnIndex i |> dispatch)
                    viewSliderRankBar ()
                }

                let filteredCxls, filteredClrs, _, bgCxl, wtmkCxls = getFilteredGeometries ()

                let bdrToPass =
                    match bgCxl with
                    | Some bg ->
                        let (_, _, z) = Hywe.Core.Hexel.hxlCrd bg.Base
                        [| Hywe.Core.Coxel.cxlPrm bg z |> Hywe.Core.Goxel.cleanPolygon bg.Seqn |]
                    | None -> model.Derived.cxOuIl

                div {
                    attr.id "hywe-svg-wrapper"
                    attr.key (model.SrcOfTrth.GetHashCode().ToString() + "_" + currentSqn.ToString())
                    attr.style "width: 100%;"
                    svgCoxels filteredCxls bdrToPass wtmkCxls model.Tree.ActiveLevel filteredClrs 20 (Some "layout-svg-output") (Some js)
                }

                let legendItems =
                    if Array.length filteredCxls = Array.length filteredClrs then
                        Array.zip filteredCxls filteredClrs
                        |> Array.map (fun (c, clr) -> I18n.tLabel (Hywe.Core.Coxel.prpVlu c.Name), clr)
                    else
                        [||]

                Graphics.viewLegend legendItems
            }

        | AnalyzePanel ->
            let elv = model.Tree.ActiveLevel
            let currentSqnIdx = sqnToIndex currentSqn
            let toMarker lvl = match lvl with 0 -> "L0" | _ -> sprintf "L%d" lvl

            let hasMixedLevelSqns = (model.Sequences |> Map.values |> Seq.distinct |> Seq.length) > 1
            let fCxls, fClrs, fAvls, fAdj, fSol =
                match (if not model.PolygonExport.AutoCourts && hasMixedLevelSqns then None else Cache.get (toMarker elv) currentSqnIdx model.LayoutCache) with
                | Some cfg ->
                    let filtered = TreeFilter.filterBatchConfig true model.Tree cfg
                    filtered.cxCxl1, filtered.cxClr1, filtered.cxlAvl, filtered.cxAdj1, filtered.cxSol1
                | None ->
                    let fCxls, fClrs, fAvls, _, _ = getFilteredGeometries ()
                    fCxls, fClrs, fAvls, Coxel.cxlAdj fCxls, model.Derived.cxSol1

            div {
                attr.id "hywe-analyze-panel"
                attr.style "display: flex; flex-direction: column; align-items: center; gap: 15px; position: relative; width: 100%;"
                NodeTree.viewLevelNav model.Tree (TreeMsg >> dispatch)
                div {
                    attr.id "hywe-sequence-selector"; attr.style "width: 100%;"
                    sequenceSliderWithRanks currentSqn minIdx maxIdx sliderRanksOpt (fun i -> SetSqnIndex i |> dispatch)
                    viewSliderRankBar ()
                }

                let editor = match model.PolygonEditor with Stable m | FreshlyImported m -> m
                let isMapSelected = editor.UseBoundary && editor.UseMapBase

                div {
                    attr.id "hywe-table-wrapper"; attr.style "width: 100%; overflow-x: auto;"
                    Analyze.viewHyweAnalyze dispatch currentSqn fCxls fClrs fAvls fSol fAdj (model.Derived.cxRto1 |> Array.tryItem elv |> Option.defaultValue 1.0) elv model.IsCoordsVisible isMapSelected
                }
            }

        | ViewPanel ->
            let idMap = TreeFilter.getHierarchicalIdMap model.Tree
            let hostIds =
                model.Tree.NestAnchors
                |> Map.toSeq
                |> Seq.choose (fun (_, guid) -> Map.tryFind guid idMap)
                |> Set.ofSeq

            let viewCxls, viewClrs =
                match hostIds.IsEmpty with
                | true ->
                    model.Derived.cxCxl1, model.Derived.cxClr1
                | false ->
                    let validIndices =
                        model.Derived.cxCxl1
                        |> Array.indexed
                        |> Array.filter (fun (_, c) -> not (hostIds.Contains(Hywe.Core.Coxel.prpVlu c.Rfid)))
                        |> Array.map fst

                    validIndices |> Array.map (fun i -> model.Derived.cxCxl1.[i]),
                    validIndices |> Array.map (fun i -> model.Derived.cxClr1.[i])

            let elevations3D = Serialization.getElevations model.Tree

            let withAlpha (a: string) (clr: string) =
                if clr.StartsWith("rgba(") then
                    let parts = clr.Substring(5, clr.Length - 6).Split(',')
                    if parts.Length >= 3 then $"rgba({parts.[0].Trim()},{parts.[1].Trim()},{parts.[2].Trim()},{a})" else clr
                elif clr.StartsWith("rgb(") then
                    let inner = clr.Substring(4, clr.Length - 5)
                    $"rgba({inner},{a})"
                else clr

            let ghostColor (_clr: string) = "rgba(210,214,220,0.18)"

            // Draw active level first so depth writes never occlude it behind ghosted levels
            let displayCxls, displayClrs =
                if model.IsolateActiveLevel3D then
                    let paired = Array.zip viewCxls viewClrs
                    let active =
                        paired
                        |> Array.filter (fun (c, _) -> let (_, _, z) = Hexel.hxlCrd c.Base in z = model.Tree.ActiveLevel)
                        |> Array.map (fun (c, clr) -> c, withAlpha "1.0" clr)
                    let others =
                        paired
                        |> Array.filter (fun (c, _) -> let (_, _, z) = Hexel.hxlCrd c.Base in z <> model.Tree.ActiveLevel)
                        |> Array.map (fun (c, clr) -> c, ghostColor clr)
                    Array.append active others |> Array.unzip
                else
                    viewCxls, (viewClrs |> Array.map (withAlpha "1.0"))

            let renderKey =
                let cxlSig =
                    displayCxls
                    |> Array.map (fun c -> $"{Coxel.prpVlu c.Rfid}:{Hexel.sqnToString c.Seqn}:{c.CellCount}:{c.Base}")
                    |> String.concat ";"
                let elvSig = elevations3D |> Array.map string |> String.concat ","
                $"{cxlSig}|{elvSig}|{model.ViewLocked}|{model.IsolateActiveLevel3D}|{model.Tree.ActiveLevel}"

            let sideEffect = async { do! ThreeD.extrudePolygons js "hywe-extruded-polygon" displayCxls displayClrs elevations3D model.ViewLocked renderKey } |> Async.StartImmediate
            div {
                attr.style "display: flex; flex-direction: column; align-items: center; gap: 8px; width: 100%; overflow-x: hidden;"

                NodeTree.viewLevelNav model.Tree (TreeMsg >> dispatch)

                div {
                    attr.id "hywe-sequence-selector"; attr.style "padding: 4px 0; width: 100%; max-width: 100vw; margin-top: 5px;"
                    sequenceSliderWithRanks currentSqn minIdx maxIdx sliderRanksOpt (fun i -> SetSqnIndex i |> dispatch)
                    viewSliderRankBar ()
                }

                div {
                    attr.style "width: 95%; max-width: 100%; aspect-ratio: 3/2; max-height: 70vh; position: relative; overflow: hidden; background: #f9f9f9; border-radius: 8px;"

                    button {
                        attr.``class`` ("hywe-btn" + (match model.IsolateActiveLevel3D with true -> " active" | false -> ""))
                        attr.title (match model.IsolateActiveLevel3D with true -> "Showing active level (others ghosted) — click for all levels" | false -> "Isolate active level (ghost other levels)")
                        attr.style (
                            "position: absolute; top: 10px; left: 10px; height: 34px; padding: 0 10px; border-radius: 17px; z-index: 10; border: none; backdrop-filter: blur(4px); font-size: 11px; font-weight: 600; " +
                            (if model.IsolateActiveLevel3D then "background: #333333; color: #ffffff;" else "background: rgba(255,255,255,0.75); color: #333333;"))
                        on.pointerdown (fun _ -> dispatch ToggleIsolateLevel3D)
                        text (if model.IsolateActiveLevel3D then I18n.fmt I18n.K.ThreeD.FocusFmt [| model.Tree.ActiveLevel |] else I18n.t I18n.K.ThreeD.AllLevels)
                    }

                    button {
                        attr.``class`` ("hywe-btn" + (match model.ViewLocked with true -> " active" | false -> ""))
                        attr.title (match model.ViewLocked with true -> "View Locked: Captured for cover" | false -> "Lock 3D view for report cover")
                        attr.style (sprintf "position: absolute; top: 10px; right: 10px; width: 34px; height: 34px; padding: 0; border-radius: 50%%; z-index: 10; border: none; backdrop-filter: blur(4px); background: %s; color: %s;"
                            (if model.ViewLocked then "rgba(51, 51, 51, 0.88)" else "rgba(255, 255, 255, 0.72)")
                            (if model.ViewLocked then "#ffffff" else "#333333"))
                        on.pointerdown (fun _ -> dispatch ToggleViewLock)
                        match model.ViewLocked with
                        | true -> drawMenuIcon pathLock
                        | false -> drawMenuIcon pathUnlock
                    }

                    canvas {
                        attr.id "hywe-extruded-polygon"
                        attr.style "width: 100%; height: 100%; display: block; touch-action: none;"
                    }
                }

                let d3LegendItems =
                    Array.zip viewCxls viewClrs
                    |> Array.filter (fun (c, _) ->
                        if not model.IsolateActiveLevel3D then true
                        else let (_, _, z) = Hexel.hxlCrd c.Base in z = model.Tree.ActiveLevel)
                    |> Array.map (fun (c, clr) -> I18n.tLabel (Coxel.prpVlu c.Name), clr)
                Graphics.viewLegend d3LegendItems
            }

        | BatchPanel ->
            div {
                attr.style "width: 100vw; margin-left: calc(-50vw + 50%); min-height: 500px; display: flex; flex-direction: column; align-items: center; background: #ffffff;"
                NodeTree.viewLevelNav model.Tree (TreeMsg >> dispatch)
                let toMarker lvl = match lvl with 0 -> "L0" | _ -> sprintf "L%d" lvl
                let rawResults = Cache.getAllVariations (toMarker model.Tree.ActiveLevel) model.LayoutCache
                match rawResults.Length > 0 && model.BatchProgress = 24 with
                | true ->
                    let results = rawResults |> Array.map (TreeFilter.filterBatchConfig false model.Tree)
                    let lvlStr = match model.Tree.ActiveLevel with 0 -> "L0" | lvl -> sprintf "L%d" lvl
                    let meta = ExportHelpers.createExportMetadata model lvlStr
                    div {
                        attr.style "display: flex; align-items: center; gap: 6px; margin: 4px 0 2px; font-size: 11px; color: #64748b;"
                        span { text (I18n.t I18n.K.Batch.SortLabel) }
                        button {
                            attr.``class`` ("hywe-btn" + (if not model.SortBatchByScore then " active" else ""))
                            attr.style "padding: 2px 8px; font-size: 10px; border-radius: 10px;"
                            on.click (fun _ -> if model.SortBatchByScore then dispatch ToggleBatchSort)
                            text (I18n.t I18n.K.Batch.SortSequence)
                        }
                        button {
                            attr.``class`` ("hywe-btn" + (if model.SortBatchByScore then " active" else ""))
                            attr.style "padding: 2px 8px; font-size: 10px; border-radius: 10px;"
                            on.click (fun _ -> if not model.SortBatchByScore then dispatch ToggleBatchSort)
                            text (I18n.t I18n.K.Batch.SortBestScore)
                        }
                    }
                    alternateConfigurations
                        model.TutorialStep.IsSome
                        results
                        model.SelectedPreviewIndex
                        model.Tree.ActiveLevel
                        model.SortBatchByScore
                        TapBatchPreview
                        dispatch
                        (fun () -> dispatch (SetActivePanel LayoutPanel))
                        js
                        meta
                | false ->
                    div {
                        attr.style "text-align:center; padding: 40px 20px; color: #888; width: 100%; display: flex; flex-direction: column; align-items: center;"

                        // Text Above - Multi-line, width constrained to match 4x6 grid (156px)
                        div {
                            attr.style "font-family: 'Outfit', system-ui, sans-serif; font-size: 1.1em; letter-spacing: 0.5px; color: #666; width: 156px; margin-bottom: 15px; text-align: center; font-weight: 500; line-height: 1.3;"
                            text (I18n.t I18n.K.Batch.Generating)
                        }

                        span { attr.``class`` "spinner"; attr.style "display: block; margin-bottom: 25px;" }

                        // Progress Grid (4x6) - Delicate filleted squares
                        div {
                            // 4 columns * 14px + 3 gaps * 14px = 56 + 42 = 98px
                            attr.style "display: grid; grid-template-columns: repeat(4, 14px); grid-template-rows: repeat(6, 14px); gap: 14px; margin: 0 auto; justify-content: center; width: 98px;"
                            forEach [0 .. 23] (fun i ->
                                let isComplete = i < model.BatchProgress
                                div {
                                    attr.style (sprintf "width: 14px; height: 14px; border: 1px solid #e0e0e0; border-radius: 3px; background: %s; transition: all 0.5s ease;"
                                        (match isComplete with true -> "rgba(136, 136, 136, 0.4)" | false -> "transparent"))
                                }
                            )
                        }

                        if model.IsHyweaving then
                            let isRtl = (I18n.getLocaleInfo model.Language).IsRtl
                            button {
                                attr.``class`` "hywe-btn"
                                attr.style (sprintf "margin-top: 24px; width: 98px; box-sizing: border-box; color: #E67E22; font-weight: 600; letter-spacing: %s;" (if isRtl then "0" else "0.5px"))
                                attr.disabled model.IsCancelling
                                on.click (fun _ -> dispatch CancelBatch)
                                text (
                                    if model.Language = "en" then
                                        if model.IsCancelling then "S T O P P I N G . . ." else "S T O P"
                                    else
                                        (if model.IsCancelling then I18n.t I18n.K.Batch.Stopping else I18n.t I18n.K.Batch.Stop).ToUpperInvariant()
                                )
                            }
                    }
            }

        | TeachPanel ->
            Teach.view model dispatch

        | ReportPanel ->
            Report.viewReport model dispatch
    }

let view model dispatch (js: IJSRuntime) =
    concat {
        viewNodeCodeButtons model dispatch js
        viewSessionMetadataBar model dispatch
        match model.TutorialStep with
        | Some step -> Tutorial.viewTutorialBanner model.TutorialLevel step model.TutorialAutoPlay dispatch
        | None -> empty()
        viewHyweTabs model dispatch
        viewHywePanels model dispatch js
        Overlays.viewConfirmOverlay model dispatch
        Overlays.viewLangModal model dispatch
        Overlays.viewLangUnsupportedModal model dispatch
    }
