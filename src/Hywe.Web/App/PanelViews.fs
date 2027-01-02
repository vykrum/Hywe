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
        | HomePanel ->
            Home.view model dispatch

        | TreePanel ->
            div {
                attr.id "hywe-tree-panel"
                attr.style "display: flex; flex-direction: column; align-items: center; width: 100%; gap: 10px; position: relative;"

                div {
                    attr.id "tree-mode-toolbar"
                    attr.style "position: absolute; top: 26px; right: 14px; z-index: 25; display: flex; flex-direction: column; align-items: center; gap: 6px;"

                    button {
                        attr.id "tree-floating-mode-btn"
                        attr.``class`` (if model.EditorMode = Syntax then "hywe-btn active" else "hywe-btn")
                        attr.style "padding: 4px;"
                        attr.title (match model.EditorMode with
                                    | Syntax | Describe -> "Switch to Interactive Node Graph"
                                    | Interactive -> "Switch to DSL Code Editor")
                        on.click (fun _ -> dispatch ToggleEditorMode)
                        iconSwitchNode model
                    }
                }

                viewEditorPanel model dispatch
                if model.EditorMode = Interactive then
                    viewUnifiedBotBar model dispatch
                else empty()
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
                        [| Hywe.Core.Asxel.outerBoundary z bg |]
                    | None -> model.Derived.cxOuIl

                let activeAsxel =
                    Hywe.Core.Asxel.tryFindStrategy model.AsxelStrategyId
                    |> Option.defaultValue Hywe.Core.Asxel.perimeterLoops

                let asxelIconSvg (id: string) =
                    match id with
                    | "perimeter-loops" ->
                        """<svg width="14" height="14" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.5" stroke-linejoin="round"><path d="M2.5 4.5 L8 2 L13.5 5.5 L12 12 L5.5 14 L2.5 9.5 Z"/></svg>"""
                    | "irregular-hexagons" ->
                        """<svg width="14" height="14" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.5" stroke-linejoin="round"><polygon points="8,1.8 13.4,4.9 13.4,11.1 8,14.2 2.6,11.1 2.6,4.9"/></svg>"""
                    | "staggered-squares" ->
                        """<svg width="14" height="14" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.5" stroke-linejoin="round"><rect x="2" y="2.5" width="7" height="5" rx="0.5"/><rect x="7" y="8.5" width="7" height="5" rx="0.5"/></svg>"""
                    | "orthogonal-blocks" ->
                        """<svg width="14" height="14" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.5" stroke-linejoin="round"><rect x="2.5" y="2.5" width="11" height="11" rx="0.5"/><line x1="8" y1="2.5" x2="8" y2="13.5"/><line x1="2.5" y1="8" x2="13.5" y2="8"/></svg>"""
                    | _ ->
                        """<svg width="14" height="14" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.5" stroke-linejoin="round"><polygon points="8,2 14,8 8,14 2,8"/></svg>"""

                div {
                    attr.style "display: flex; flex-direction: row; align-items: flex-start; gap: 6px; width: 100%;"

                    div {
                        attr.id "hywe-svg-wrapper"
                        attr.key (model.SrcOfTrth.GetHashCode().ToString() + "_" + currentSqn.ToString() + "_" + activeAsxel.Id)
                        attr.style "flex: 1 1 auto; min-width: 0;"
                        svgCoxels filteredCxls bdrToPass wtmkCxls model.Tree.ActiveLevel filteredClrs 20 activeAsxel (Some "layout-svg-output") (Some js)
                    }

                    div {
                        attr.id "hywe-asxel-switcher"
                        attr.style "position: relative; display: flex; flex-direction: column; align-items: center; gap: 4px; padding: 6px 2px 0 0; flex: 0 0 auto;"

                        button {
                            attr.``type`` "button"
                            attr.title activeAsxel.Name
                            "aria-label" => activeAsxel.Name
                            "aria-haspopup" => "menu"
                            "aria-expanded" => (if model.ShowAsxelDropdown then "true" else "false")
                            attr.style (
                                if model.ShowAsxelDropdown then
                                    "display: flex; align-items: center; justify-content: center; gap: 1px; width: 32px; height: 26px; padding: 0 2px; border-radius: 6px; border: 1px solid #334155; background: #334155; color: #ffffff; cursor: pointer;"
                                else
                                    "display: flex; align-items: center; justify-content: center; gap: 1px; width: 32px; height: 26px; padding: 0 2px; border-radius: 6px; border: 1px solid #e2e8f0; background: rgba(248, 250, 252, 0.85); color: #475569; cursor: pointer;"
                            )
                            on.click (fun _ -> ToggleAsxelDropdown |> dispatch)
                            rawHtml (asxelIconSvg activeAsxel.Id)
                            rawHtml """<svg width="8" height="8" viewBox="0 0 10 10" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round" style="opacity:0.7;"><polyline points="2,3.5 5,6.5 8,3.5"/></svg>"""
                        }

                        if model.ShowAsxelDropdown then
                            div {
                                "role" => "menu"
                                attr.style "position: absolute; top: 36px; right: 2px; z-index: 20; display: flex; flex-direction: column; gap: 3px; padding: 3px; border-radius: 8px; border: 1px solid #e2e8f0; background: rgba(255, 255, 255, 0.96); box-shadow: 0 4px 12px rgba(15, 23, 42, 0.08);"
                                for s in Hywe.Core.Asxel.defaultStrategies do
                                    let isActive = s.Id = activeAsxel.Id
                                    button {
                                        attr.``type`` "button"
                                        "role" => "menuitemradio"
                                        "aria-checked" => (if isActive then "true" else "false")
                                        attr.title s.Name
                                        "aria-label" => s.Name
                                        attr.style (
                                            if isActive then
                                                "display: flex; align-items: center; justify-content: center; width: 26px; height: 26px; padding: 0; border-radius: 5px; border: 1px solid #334155; background: #334155; color: #ffffff; cursor: pointer;"
                                            else
                                                "display: flex; align-items: center; justify-content: center; width: 26px; height: 26px; padding: 0; border-radius: 5px; border: 1px solid transparent; background: transparent; color: #64748b; cursor: pointer;"
                                        )
                                        on.click (fun _ -> SetAsxelStrategy s.Id |> dispatch)
                                        rawHtml (asxelIconSvg s.Id)
                                    }
                            }
                    }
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

            let activeAsxel3D =
                Hywe.Core.Asxel.tryFindStrategy model.AsxelStrategyId
                |> Option.defaultValue Hywe.Core.Asxel.perimeterLoops

            let renderKey =
                let cxlSig =
                    displayCxls
                    |> Array.map (fun c -> $"{Coxel.prpVlu c.Rfid}:{Hexel.sqnToString c.Seqn}:{c.CellCount}:{c.Base}")
                    |> String.concat ";"
                let elvSig = elevations3D |> Array.map string |> String.concat ","
                $"{activeAsxel3D.Id}|{model.DodecaMode3D}|{cxlSig}|{elvSig}|{model.ViewLocked}|{model.IsolateActiveLevel3D}|{model.Tree.ActiveLevel}"

            let sideEffect =
                async {
                    if model.DodecaMode3D then
                        do! ThreeD.renderDodecahedrons js "hywe-extruded-polygon" displayCxls displayClrs elevations3D model.ViewLocked renderKey
                    else
                        do! ThreeD.extrudePolygons js "hywe-extruded-polygon" activeAsxel3D displayCxls displayClrs elevations3D model.ViewLocked renderKey
                } |> Async.StartImmediate
            div {
                attr.style "display: flex; flex-direction: column; align-items: center; gap: 8px; width: 100%; overflow-x: hidden;"

                NodeTree.viewLevelNav model.Tree (TreeMsg >> dispatch)

                div {
                    attr.id "hywe-sequence-selector"; attr.style "padding: 4px 0; width: 100%; max-width: 100vw; margin-top: 5px;"
                    sequenceSliderWithRanks currentSqn minIdx maxIdx sliderRanksOpt (fun i -> SetSqnIndex i |> dispatch)
                    viewSliderRankBar ()
                }

                let massingLevels = viewCxls |> Mexel.groupByElevation
                if not (Array.isEmpty massingLevels) then
                    let sqnVal =
                        massingLevels.[0]
                        |> Array.tryHead
                        |> Option.map (fun c -> c.Seqn)
                        |> Option.defaultValue Hywe.Core.Hexel.Sqn.VRCWEE
                    let sunOffset =
                        Hywe.Core.Hexel.neighborOffsets sqnVal
                        |> Array.tryHead
                        |> Option.defaultValue (1, 2)
                    let m = Mexel.analyzeMassing sqnVal sunOffset massingLevels
                    if m.TotalVoxels > 0 then
                        let ohBg, ohClr =
                            if m.StructuralOverhangs = 0 then "#ecfdf5", "#047857"
                            else "#fff7ed", "#c2410c"
                        let svBg, svClr =
                            if m.SurfaceToVolumeRatio <= 2.5 then "#ecfdf5", "#047857"
                            elif m.SurfaceToVolumeRatio <= 4.0 then "#f8fafc", "#475569"
                            else "#fff7ed", "#c2410c"
                        let shadedPct = float m.ShadedVoxels * 100.0 / float m.TotalVoxels
                        let shBg, shClr =
                            if shadedPct <= 15.0 then "#ecfdf5", "#047857"
                            elif shadedPct <= 35.0 then "#f1f5f9", "#334155"
                            else "#fff7ed", "#c2410c"
                        let dualPct = float m.DualAspectVoxels * 100.0 / float m.TotalVoxels
                        let daBg, daClr =
                            if dualPct >= 50.0 then "#ecfdf5", "#047857"
                            elif dualPct >= 25.0 then "#f1f5f9", "#334155"
                            else "#fff7ed", "#c2410c"
                        let gGood = "#bbf7d0"
                        let gMid  = "#cbd5e1"
                        let gBad  = "#fed7aa"
                        let ohMax = max 4 (m.TotalVoxels / 4)
                        let ohGauge : Analyze.KpiGauge = {
                            Position = min 1.0 (float m.StructuralOverhangs / float ohMax)
                            TrackGradient = $"linear-gradient(to right, {gGood} 0%%, {gGood} 8%%, {gBad} 8%%, {gBad} 100%%)"
                            MinLabel = "0"
                            MaxLabel = sprintf "%d+" ohMax
                        }
                        let svGauge : Analyze.KpiGauge = {
                            Position = (m.SurfaceToVolumeRatio - 1.0) / 6.0
                            TrackGradient = $"linear-gradient(to right, {gGood} 0%%, {gGood} 25%%, {gMid} 25%%, {gMid} 50%%, {gBad} 50%%, {gBad} 100%%)"
                            MinLabel = "1.0"
                            MaxLabel = "7.0"
                        }
                        let shGauge : Analyze.KpiGauge = {
                            Position = shadedPct / 100.0
                            TrackGradient = $"linear-gradient(to right, {gGood} 0%%, {gGood} 15%%, {gMid} 15%%, {gMid} 35%%, {gBad} 35%%, {gBad} 100%%)"
                            MinLabel = "0%"
                            MaxLabel = "100%"
                        }
                        let daGauge : Analyze.KpiGauge = {
                            Position = dualPct / 100.0
                            TrackGradient = $"linear-gradient(to right, {gBad} 0%%, {gBad} 25%%, {gMid} 25%%, {gMid} 50%%, {gGood} 50%%, {gGood} 100%%)"
                            MinLabel = "0%"
                            MaxLabel = "100%"
                        }
                        div {
                            attr.style "width: 95%; max-width: 100%; display: flex; flex-wrap: wrap; gap: 12px; margin-bottom: 4px;"
                            Analyze.renderKpiCardWithGauge "Overhangs" (sprintf "%d" m.StructuralOverhangs) ohBg ohClr (sprintf "%d / %d" m.ActiveLevels m.FootprintCells) (Some ohGauge)
                            Analyze.renderKpiCardWithGauge "S/V Ratio" (sprintf "%.2f" m.SurfaceToVolumeRatio) svBg svClr (sprintf "%d / %d" m.ExposedSideFaces m.ExposedRoofFaces) (Some svGauge)
                            Analyze.renderKpiCardWithGauge "Self-Shaded" (sprintf "%.0f%%" shadedPct) shBg shClr (sprintf "%d / %d" m.ShadedVoxels m.TotalVoxels) (Some shGauge)
                            Analyze.renderKpiCardWithGauge "Dual-Aspect" (sprintf "%.0f%%" dualPct) daBg daClr (sprintf "%d / %d" m.DualAspectVoxels m.TotalVoxels) (Some daGauge)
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
                        attr.``class`` ("hywe-btn" + (match model.DodecaMode3D with true -> " active" | false -> ""))
                        attr.title (if model.DodecaMode3D then "Showing 3×2 Elongated Dodecahedron massing — click for Extrusions" else "Switch to 3×2 Elongated Dodecahedron massing")
                        attr.style (
                            "position: absolute; top: 10px; left: 108px; height: 34px; padding: 0 10px; border-radius: 17px; z-index: 10; border: none; backdrop-filter: blur(4px); font-size: 11px; font-weight: 600; " +
                            (if model.DodecaMode3D then "background: #333333; color: #ffffff;" else "background: rgba(255,255,255,0.75); color: #333333;"))
                        on.pointerdown (fun _ -> dispatch ToggleDodecaMode3D)
                        text (if model.DodecaMode3D then "Dodeca 3D" else "Extruded")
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
                    let activeAsxelBatch =
                        Hywe.Core.Asxel.tryFindStrategy model.AsxelStrategyId
                        |> Option.defaultValue Hywe.Core.Asxel.perimeterLoops

                    alternateConfigurations
                        model.TutorialStep.IsSome
                        activeAsxelBatch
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
        if model.ActivePanel <> HomePanel then
            viewNodeCodeButtons model dispatch js
            viewSessionMetadataBar model dispatch
            match model.TutorialStep with
            | Some step -> Tutorial.viewTutorialBanner model.TutorialLevel step model.TutorialAutoPlay dispatch
            | None -> empty()
            viewHyweTabs model dispatch
        elif model.InstallPromptAvailable then
            div {
                attr.style "display: flex; justify-content: flex-end; padding: 6px 10px 0 10px;"
                button {
                    attr.``class`` "hywe-btn"
                    attr.title "Install as an App"
                    attr.style "display: flex; align-items: center; justify-content: center; gap: 2px; padding: 1px 4px; border: 1px solid rgba(0,0,0,0.1); background: transparent; box-shadow: none; opacity: 0.6; transition: opacity 0.2s ease;"
                    on.click (fun _ -> dispatch InstallRequested)
                    rawHtml """<svg width="9" height="9" viewBox="0 0 24 24" fill="none" stroke="#666" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"></path><polyline points="7 10 12 15 17 10"></polyline><line x1="12" y1="15" x2="12" y2="3"></line></svg>"""
                    span { attr.style "font-size: 8.5px; font-weight: 400; color: #666; letter-spacing: -0.3px;"; text (I18n.t I18n.K.Common.Install) }
                }
            }
        viewHywePanels model dispatch js
        Overlays.viewConfirmOverlay model dispatch
        Overlays.viewLangModal model dispatch
        Overlays.viewLangUnsupportedModal model dispatch
    }
