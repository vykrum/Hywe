module Analyze

open Hywe.Core
open Hywe.Core.Coxel
open Bolero.Html
open ModelTypes

// --- UI MAPPING HELPERS ---

let getAspectBadge (cxl: Cxl) =
    let aspect = Metrics.roomAspect cxl
    let label, bg, clr =
        match Metrics.classifyProportion cxl with
        | Metrics.Unplaced -> "Unplaced", "#fef2f2", "#dc2626"
        | Metrics.Compact -> "Compact", "#ecfdf5", "#047857"
        | Metrics.Proportionate -> "Proportionate", "#f1f5f9", "#334155"
        | Metrics.Elongated -> "Elongated", "#fff7ed", "#c2410c"
    aspect, label, bg, clr

let getCompactnessStyle (rating: Metrics.CompactnessRating) =
    match rating with
    | Metrics.CompactForm -> "Compact", "#ecfdf5", "#047857"
    | Metrics.BalancedForm -> "Balanced", "#f1f5f9", "#334155"
    | Metrics.SprawledForm -> "Sprawled", "#fff7ed", "#c2410c"

let getOrientationLabel (solarVal: float option) (avl: int) =
    if avl <= 0 then "Internal", "#f2f2f2", "#888888"
    else
        match solarVal with
        | None -> "Exterior", "#f8fafc", "#475569"
        | Some s when s <= 0.0 -> "Internal", "#f2f2f2", "#888888"
        | Some s when s < 160.0 -> "North", "#e0f2fe", "#0369a1"
        | Some s when s < 235.0 -> "East / West", "#fef3c7", "#b45309"
        | _ -> "South", "#fee2e2", "#b91c1c"

let isRootLevel0 (rfid: string) (name: string) (elv: int) =
    if elv <> 0 then false
    else
        let stripped =
            if (rfid.StartsWith("L") || rfid.StartsWith("N")) && rfid.Contains(".") then
                rfid.Substring(rfid.IndexOf('.') + 1)
            else rfid
        stripped = "1" || name = "Root"

let renderKpiCard (title: string) (value: string) (badgeBg: string) (badgeClr: string) (subtext: string) =
    div {
        attr.``class`` "hywe-card"
        attr.``style`` "flex: 1 1 calc(20% - 10px); min-width: 155px; padding: 12px 14px;"
        div {
            attr.``style`` "font-size: 10px; color: #888; text-transform: uppercase; letter-spacing: 0.5px; font-weight: 500; margin-bottom: 6px;"
            text title
        }
        div {
            attr.``style`` "display: flex; align-items: center; gap: 8px; margin-bottom: 4px;"
            span {
                attr.``style`` $"display: inline-block; padding: 3px 8px; border-radius: var(--radius-sm); font-weight: 600; font-size: 13px; background: {badgeBg}; color: {badgeClr};"
                text value
            }
        }
        div {
            attr.``style`` "font-size: 11px; color: #666; line-height: 1.3;"
            text subtext
        }
    }

// --- ROW RENDERERS ---

let renderAreaRow (cxl: Cxl) (clr: string) (ratio: float) (elv: int) =
    let hxlAreaX = 4
    let isRootLvl0 = isRootLevel0 (prpVlu cxl.Rfid) (prpVlu cxl.Name) elv
    let count = match isRootLvl0 with | true -> (prpVlu cxl.Size |> float) + 1.0 | false -> (prpVlu cxl.Size |> float)
    let reqSz = count * float hxlAreaX
    let achSz = (float (Array.length cxl.Hxls)) * float hxlAreaX
    let isCreated = cxl.Hxls.Length > 0
    let achCl = match not isCreated || achSz < (reqSz * 0.99) with | true -> "red" | false -> "#646464"
    let aspect, aspLabel, _aspBg, aspClr = getAspectBadge cxl
    let aspTitle = if not isCreated then "Space not created (0 hexels generated)" else sprintf "Proportion aspect: %.2f" aspect

    tr {
        attr.``style`` $"background-color:{clr}; height: 32px;"
        td { 
            attr.width "15%"
            attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"
            text (prpVlu cxl.Rfid) 
        }
        td { 
            attr.width "35%"
            attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"
            text (prpVlu cxl.Name) 
        }
        td { 
            attr.width "15%"
            attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"
            text (sprintf "%.0f" reqSz) 
        }
        td { 
            attr.width "15%"
            attr.``style`` $"padding: 8px; text-align: center; color:{achCl}; border: 1px solid #eee;"
            text (sprintf "%.0f" achSz) 
        }
        td {
            attr.width "20%"
            attr.``style`` $"padding: 8px; text-align: center; border: 1px solid #eee; font-size: 11px; color: {aspClr};"
            attr.title aspTitle
            text aspLabel
        }
    }

let renderSolarRow (cxl: Cxl) (clr: string) (avl: int) (solarVal: float option) =
    let openCount = float avl
    tr {
        attr.``style`` $"background-color:{clr}; height: 32px;"
        td { 
            attr.width "15%"
            attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"
            text (prpVlu cxl.Rfid) 
        }
        td { 
            attr.width "35%"
            attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"
            text (prpVlu cxl.Name) 
        }
        td { 
            attr.width "25%"
            attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"
            text (sprintf "%.0f" openCount) 
        }
        td {
            attr.width "25%"
            attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee; font-size: 11px; color: #555;"
            match solarVal with
            | Some s -> attr.title (sprintf "Solar exposure rating: %.0f" s)
            | None -> attr.empty ()

            match solarVal with
            | Some s when s <= 0.0 ->
                text "None"
            | Some s ->
                let tier = 
                    if s < 160.0 then "Low"
                    elif s < 235.0 then "Moderate"
                    else "High"
                text (sprintf "%s (%.0f)" tier s)
            | None -> 
                text "-"
        }
    }

let renderAdjacencyCell isAdj color =
    match isAdj with
    | true ->
        td {
            attr.``style`` $"border: 1px solid #eee; padding: 0; background: {color}; height: 12px;"
            text ""
        }
    | false ->
        td {
            attr.``style`` "border: 1px solid #eee; padding: 0; background: #fafafa; height: 12px;"
            text ""
        }

let viewAdjacencyTable (sqnName: string) (names: string[]) (colors: string[]) (matrix: bool[][]) =
    match names.Length with
    | 0 -> div {}
    | _ ->
        div {
            attr.``style`` "width: 100%; box-sizing: border-box;"
            h3 { 
                attr.``style`` "font-size: 14px; color: #444; margin-bottom: 20px; border-left: 4px solid #888; padding-left: 10px; display: flex; justify-content: space-between; align-items: center;"
                text "ADJACENCY MATRIX" 
                span {
                    attr.``style`` "font-size: 10px; color: #aaa; font-weight: normal; margin-left: 10px; letter-spacing: 1px;"
                    text $"[{sqnName}]"
                }
            }
            div {
                attr.``style`` "overflow-x: auto;"
                table {
                    attr.``style`` "table-layout: fixed; width: 100%; border-collapse: collapse; font-size: 11px; color: #646464; opacity: 0.85;"
                    thead {
                        tr {
                            attr.``style`` "height: 32px;"
                            th { 
                                attr.``style`` "border: 1px solid #eee; padding: 4px; background: #fdfdfd; width: 80px;"
                                text "" 
                            }
                            for i in 0 .. colors.Length - 1 do
                                let c = colors.[i]
                                th { 
                                    attr.``style`` $"border: 1px solid #eee; padding: 0; background: {c}; color: #333; height: 12px;"
                                    text "" 
                                }
                        }
                    }
                    tbody {
                        for i in 0 .. matrix.Length - 1 do
                            let row = matrix.[i]
                            tr {
                                attr.``style`` "height: 32px;"
                                td { 
                                    attr.``style`` $"border: 1px solid #eee; padding: 4px 8px; background: {colors.[i]}; color: #333; text-align: left; font-size: 10px; overflow: hidden; text-overflow: ellipsis; white-space: nowrap;"
                                    text names.[i] 
                                }
                                for j in 0 .. row.Length - 1 do
                                    renderAdjacencyCell row.[j] colors.[j]
                            }
                    }
                }
            }
        }

let renderSpaceSyntaxRow (room: Metrics.RoomSpaceSyntax) (clr: string) =
    let depthStr = if room.StepDepth < 0 then "Isolated" else sprintf "%d" room.StepDepth
    let btwClr =
        if room.Betweenness >= 0.35 then "#c2410c"
        elif room.Betweenness >= 0.15 then "#b45309"
        else "#646464"
    tr {
        attr.``style`` $"background-color:{clr}; height: 32px;"
        td { attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"; text room.Rfid }
        td { attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"; text room.Name }
        td { attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"; text depthStr }
        td { attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"; text (sprintf "%d" room.Connectivity) }
        td { attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"; text (sprintf "%.2f" room.Integration) }
        td { attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"; text (sprintf "%.2f" room.Control) }
        td { attr.``style`` $"padding: 8px; text-align: center; border: 1px solid #eee; color: {btwClr}; font-weight: 500;"; text (sprintf "%.2f" room.Betweenness) }
    }

let viewHyweAnalyze (dispatch: Message -> unit) (sqn: string) (cxCxl1: Cxl[]) (cxClr1: string[]) (cxlAvl: int[]) (solarVals: float[] option) (cxAdj1: string[] * bool[][]) (ratio: float) (elv: int) (isCoordsVisible: bool) (_useMapBase: bool) =
    let metrics = Metrics.analyzeLayout cxCxl1 cxlAvl elv
    let totalReq = metrics.ConfigScore.TotalRequiredArea
    let totalAch = metrics.ConfigScore.TotalAchievedArea
    let totalOpen = cxlAvl |> Array.sumBy float

    let adjNames, adjMatrix = cxAdj1
    let compactnessBadge, compBg, compClr = getCompactnessStyle metrics.CompactnessRating
    let exposedPctStr = sprintf "%.0f%%" metrics.ExposedPct
    let exposedDescStr = sprintf "%d of %d spaces with perimeter contact" metrics.ExposedCount metrics.TotalRooms
    let depthStr = sprintf "%d Tiers" metrics.MaxTreeDepth

    let deltaJ = metrics.JaccardDelta
    let deltaJStr = sprintf "%.3f" deltaJ
    let deltaJBg, deltaJClr =
        if deltaJ <= 0.35 then "#ecfdf5", "#047857"
        elif deltaJ <= 0.55 then "#f1f5f9", "#334155"
        else "#fff7ed", "#c2410c"

    let deltaA = metrics.ConfigScore.AreaDelta
    let deltaAStr =
        if deltaA > 0.0 then sprintf "+%.0f units" deltaA
        elif deltaA < 0.0 then sprintf "%.0f units" deltaA
        else "0 units"
    let deltaABg, deltaAClr =
        if abs deltaA <= 4.0 then "#ecfdf5", "#047857"
        elif abs deltaA <= 20.0 then "#f1f5f9", "#334155"
        else "#fff7ed", "#c2410c"

    let syntax = metrics.SpaceSyntax
    let syntaxValStr = sprintf "Int %.2f" syntax.MeanIntegration
    let syntaxSubtext =
        match syntax.BottleneckRoom with
        | Some b -> sprintf "Max depth %d steps • Hub: %s (%.2f)" syntax.MaxStepDepth b syntax.MaxBetweenness
        | None -> sprintf "Max depth %d steps • Mean depth %.1f" syntax.MaxStepDepth syntax.MeanStepDepth
    let syntaxBg, syntaxClr =
        if syntax.MaxBetweenness >= 0.40 then "#fff7ed", "#c2410c"
        else "#ecfdf5", "#047857"

    div {
        attr.``style`` "width: 100%; padding: 10px; box-sizing: border-box; display: flex; flex-direction: column; gap: 20px;"

        // --- TOP QUALITATIVE ARCHITECTURAL KPIS ---
        div {
            attr.``style`` "width: 100%; display: flex; flex-wrap: wrap; gap: 12px;"

            renderKpiCard "Plan Compactness (I_comp)" compactnessBadge compBg compClr (sprintf "CI: %.3f • Envelope efficiency" metrics.CompactnessIndex)
            renderKpiCard "Exterior Access (E_ext)" exposedPctStr "#ecfdf5" "#047857" exposedDescStr
            renderKpiCard "Circulation Hierarchy" depthStr "#f8fafc" "#475569" "Spatial depth from arrival to private core"
            renderKpiCard "Adjacency Delta (ΔJ)" deltaJStr deltaJBg deltaJClr (sprintf "%d shared / %d total graph edges" metrics.SharedEdges metrics.UnionEdges)
            renderKpiCard "Total Area Deviation (ΔA)" deltaAStr deltaABg deltaAClr (sprintf "Achieved %.0f vs required %.0f" totalAch totalReq)
            renderKpiCard "Space Syntax (Graph)" syntaxValStr syntaxBg syntaxClr syntaxSubtext
        }

        // --- MAIN ANALYTICS TABLES ---
        div {
            attr.``style`` "width: 100%; display: flex; flex-wrap: wrap; gap: 30px; align-items: flex-start;"
            
            // 1. AREA METRICS (Pure Program Allocation)
            div {
                attr.``style`` "flex: 1 1 calc(50% - 15px); min-width: 250px; max-width: 100%;"
                h3 { 
                    attr.``style`` "font-size: 14px; color: #444; margin-bottom: 15px; border-left: 4px solid #888; padding-left: 10px; display: flex; justify-content: space-between; align-items: center;"
                    text "AREA METRICS"
                    span {
                        attr.``style`` "font-size: 10px; color: #aaa; font-weight: normal; margin-left: 10px; letter-spacing: 1px;"
                        text $"[{sqn}]"
                    }
                }

                div {
                    attr.``style`` "overflow-x: auto;"
                    table {
                        attr.``style`` "width: 100%; border-collapse: collapse; font-size: 11px; color: #646464; opacity: 0.85;"
                        thead {
                            tr {
                                attr.``style`` "height: 32px;"
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd;"; text "Index" }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd;"; text "Label" }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd;"; text "Required" }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd;"; text "Achieved" }
                                th { 
                                    attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd; cursor: help;"
                                    attr.title "Geometric room proportion derived from layout bounding aspect"
                                    text "Proportion" 
                                }
                            }
                        }
                        tbody {
                            for i in 0 .. cxCxl1.Length - 1 do
                                renderAreaRow cxCxl1.[i] cxClr1.[i] ratio elv
                        }
                        tfoot {
                            tr {
                                attr.``style`` "font-weight: bold; border-top: 2px solid #ddd; height: 32px;"
                                td { attr.colspan 2; attr.``style`` "border: 1px solid #eee; text-align: center; font-size: 10.5px; color: #888;"; text "Total" }
                                td { 
                                    attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"
                                    text (sprintf "%.0f" totalReq) 
                                }
                                td { 
                                    attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"
                                    text (sprintf "%.0f" totalAch) 
                                }
                                td { attr.``style`` "border: 1px solid #eee;" }
                            }
                        }
                    }
                }
            }

            // 2. ADJACENCY MATRIX
            div {
                attr.``style`` "flex: 1 1 calc(50% - 15px); min-width: 250px; max-width: 100%;"
                viewAdjacencyTable sqn adjNames cxClr1 adjMatrix
            }

            // 3. ENVELOPE ANALYSIS
            div {
                attr.``style`` "flex: 1 1 calc(50% - 15px); min-width: 250px; max-width: 100%;"
                h3 { 
                    attr.``style`` "font-size: 14px; color: #444; margin-bottom: 15px; border-left: 4px solid #f59e0b; padding-left: 10px; display: flex; justify-content: space-between; align-items: center;"
                    text "ENVELOPE ANALYSIS" 
                    span {
                        attr.``style`` "font-size: 10px; color: #aaa; font-weight: normal; margin-left: 10px; letter-spacing: 1px;"
                        text $"[{sqn}]"
                    }
                }

                div {
                    attr.``style`` "overflow-x: auto;"
                    table {
                        attr.``style`` "width: 100%; border-collapse: collapse; font-size: 11px; color: #646464; opacity: 0.85;"
                        thead {
                            tr {
                                attr.``style`` "height: 32px;"
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd;"; text "Index" }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd;"; text "Label" }
                                th { 
                                    attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd; cursor: help;"
                                    attr.title "Exterior boundary contact count"
                                    text "Open" 
                                }
                                th { 
                                    attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd; cursor: help;"
                                    attr.title "Relative solar exposure rating"
                                    text "Solar" 
                                }
                            }
                        }
                        tbody {
                            for i in 0 .. cxCxl1.Length - 1 do
                                let sVal = match solarVals with | Some arr -> Some arr.[i] | None -> None
                                renderSolarRow cxCxl1.[i] cxClr1.[i] cxlAvl.[i] sVal
                        }
                        tfoot {
                            tr {
                                attr.``style`` "font-weight: bold; border-top: 2px solid #ddd; height: 32px;"
                                td { attr.colspan 2; attr.``style`` "border: 1px solid #eee; text-align: center; font-size: 10.5px; color: #888;"; text "Total Open" }
                                td { 
                                    attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"
                                    text (sprintf "%.0f" totalOpen) 
                                }
                                td { attr.``style`` "border: 1px solid #eee;" }
                            }
                        }
                    }
                }
            }

            // 4. SPACE SYNTAX (Compiled Physical Graph)
            div {
                attr.``style`` "flex: 1 1 calc(50% - 15px); min-width: 250px; max-width: 100%;"
                h3 {
                    attr.``style`` "font-size: 14px; color: #444; margin-bottom: 15px; border-left: 4px solid #6366f1; padding-left: 10px; display: flex; justify-content: space-between; align-items: center;"
                    text "SPACE SYNTAX"
                    span {
                        attr.``style`` "font-size: 10px; color: #aaa; font-weight: normal; margin-left: 10px; letter-spacing: 1px;"
                        text $"[{sqn}]"
                    }
                }

                div {
                    attr.``style`` "overflow-x: auto;"
                    table {
                        attr.``style`` "width: 100%; border-collapse: collapse; font-size: 11px; color: #646464; opacity: 0.85;"
                        thead {
                            tr {
                                attr.``style`` "height: 32px;"
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd;"; text "Index" }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd;"; text "Label" }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd; cursor: help;"; attr.title "Shortest-path hops from arrival root"; text "Depth" }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd; cursor: help;"; attr.title "Direct physical neighbor count"; text "Deg" }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd; cursor: help;"; attr.title "Hillier-Hanson Integration (higher = more central/accessible)"; text "Integ" }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd; cursor: help;"; attr.title "Local access control over adjacent spaces"; text "Ctrl" }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd; cursor: help;"; attr.title "Normalized Betweenness Centrality (corridor/hub load)"; text "Btw" }
                            }
                        }
                        tbody {
                            for i in 0 .. syntax.Rooms.Length - 1 do
                                renderSpaceSyntaxRow syntax.Rooms.[i] cxClr1.[i]
                        }
                        tfoot {
                            tr {
                                attr.``style`` "font-weight: bold; border-top: 2px solid #ddd; height: 32px;"
                                td { attr.colspan 2; attr.``style`` "border: 1px solid #eee; text-align: center; font-size: 10.5px; color: #888;"; text "Mean / Max" }
                                td { attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"; text (sprintf "%.1f" syntax.MeanStepDepth) }
                                td { attr.``style`` "border: 1px solid #eee;" }
                                td { attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"; text (sprintf "%.2f" syntax.MeanIntegration) }
                                td { attr.``style`` "border: 1px solid #eee;" }
                                td { attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"; text (sprintf "%.2f" syntax.MaxBetweenness) }
                            }
                        }
                    }
                }
            }
        }

        // --- COORDINATES WINDOW ---
        if isCoordsVisible then
            div {
                attr.``style`` "width: 100%; margin-top: 10px; background: #fdfdfd; border: 1px solid #eee; padding: 15px; box-shadow: inset 0 2px 4px rgba(0,0,0,0.02); border-radius: 4px;"
                div {
                    attr.``style`` "display: flex; justify-content: space-between; align-items: center; margin-bottom: 10px;"
                    h4 { attr.``style`` "font-size: 11px; color: #888; margin: 0; letter-spacing: 1px;"; text "HEXEL COORDINATES (CSV)" }
                    div {
                        attr.``style`` "display: flex; gap: 10px;"
                        button {
                            attr.``class`` "hywe-btn"
                            attr.``style`` "font-size: 9px; padding: 4px 8px;"
                            on.click (fun _ -> dispatch DownloadCoordCsv)
                            text "Download CSV"
                        }
                        button {
                            attr.``class`` "hywe-btn"
                            attr.``style`` "font-size: 9px; padding: 4px 8px;"
                            on.click (fun _ -> dispatch ToggleCoords)
                            text "Close"
                        }
                    }
                }
                div {
                    attr.``style`` "max-height: 250px; overflow-y: auto; background: #fff; border: 1px solid #f5f5f5; padding: 10px;"
                    pre {
                        attr.``style`` "font-family: 'Cascadia Code', 'Consolas', monospace; font-size: 10px; color: #444; margin: 0; white-space: pre-wrap; word-break: break-all;"
                        text (FileManager.generateCoordinatesCsv [| (sqn, elv, cxCxl1) |])
                    }
                }
            }
    }
