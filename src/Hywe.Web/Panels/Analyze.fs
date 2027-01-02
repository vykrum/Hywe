module Analyze

open Hywe.Core
open Hywe.Core.Coxel
open Bolero.Html
open ModelTypes
open Hywe.Web

// --- UI MAPPING HELPERS ---

let getAspectBadge (cxl: Cxl) =
    let aspect = Mexel.roomAspect cxl
    let label, bg, clr =
        match Mexel.classifyProportion cxl with
        | Mexel.Unplaced -> (I18n.t I18n.K.Analyze.PropUnplaced), "#fef2f2", "#dc2626"
        | Mexel.Compact -> (I18n.t I18n.K.Analyze.PropCompact), "#ecfdf5", "#047857"
        | Mexel.Proportionate -> (I18n.t I18n.K.Analyze.PropProportionate), "#f1f5f9", "#334155"
        | Mexel.Elongated -> (I18n.t I18n.K.Analyze.PropElongated), "#fff7ed", "#c2410c"
    aspect, label, bg, clr

let getCompactnessStyle (rating: Mexel.CompactnessRating) =
    match rating with
    | Mexel.CompactForm -> (I18n.t I18n.K.Analyze.CompCompact), "#ecfdf5", "#047857"
    | Mexel.BalancedForm -> (I18n.t I18n.K.Analyze.CompBalanced), "#f1f5f9", "#334155"
    | Mexel.SprawledForm -> (I18n.t I18n.K.Analyze.CompSprawled), "#fff7ed", "#c2410c"

let getOrientationLabel (solarVal: float option) (avl: int) =
    if avl <= 0 then (I18n.t I18n.K.Analyze.OrientInternal), "#f2f2f2", "#888888"
    else
        match solarVal with
        | None -> (I18n.t I18n.K.Analyze.OrientExterior), "#f8fafc", "#475569"
        | Some s when s <= 0.0 -> (I18n.t I18n.K.Analyze.OrientInternal), "#f2f2f2", "#888888"
        | Some s when s < 160.0 -> (I18n.t I18n.K.Analyze.OrientNorth), "#e0f2fe", "#0369a1"
        | Some s when s < 235.0 -> (I18n.t I18n.K.Analyze.OrientEastWest), "#fef3c7", "#b45309"
        | _ -> (I18n.t I18n.K.Analyze.OrientSouth), "#fee2e2", "#b91c1c"

let isRootLevel0 (rfid: string) (name: string) (elv: int) =
    if elv <> 0 then false
    else
        let stripped =
            if (rfid.StartsWith("L") || rfid.StartsWith("N")) && rfid.Contains(".") then
                rfid.Substring(rfid.IndexOf('.') + 1)
            else rfid
        stripped = "1" || name = "Root"

type KpiGauge = {
    /// Marker position clamped to [0.0, 1.0].
    Position: float
    /// CSS linear-gradient describing good / balanced / watch zones left-to-right.
    TrackGradient: string
    /// Short left-edge label.
    MinLabel: string
    /// Short right-edge label.
    MaxLabel: string
}

let renderGaugeBar (g: KpiGauge) =
    let pct = max 0.0 (min 1.0 g.Position) * 100.0
    let leftCss = sprintf "%.1f%%" pct
    div {
        attr.``style`` "margin-top: 6px; width: 100%;"
        div {
            attr.``style`` $"position: relative; height: 6px; width: 100%%; border-radius: 3px; background: {g.TrackGradient}; overflow: visible;"
            div {
                attr.``style`` $"position: absolute; top: -2px; left: calc({leftCss} - 3px); width: 6px; height: 10px; border-radius: 3px; background: #0f172a; border: 1.5px solid #ffffff; box-shadow: 0 1px 2px rgba(0,0,0,0.28); box-sizing: border-box;"
            }
        }
        div {
            attr.``style`` "display: flex; justify-content: space-between; font-size: 8.5px; color: #94a3b8; margin-top: 2px; line-height: 1;"
            span { text g.MinLabel }
            span { text g.MaxLabel }
        }
    }

let renderKpiCardWithGauge (title: string) (value: string) (badgeBg: string) (badgeClr: string) (subtext: string) (gauge: KpiGauge option) =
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
        match gauge with
        | Some g -> renderGaugeBar g
        | None -> ()
    }

let renderKpiCard (title: string) (value: string) (badgeBg: string) (badgeClr: string) (subtext: string) =
    renderKpiCardWithGauge title value badgeBg badgeClr subtext None

// --- ROW RENDERERS ---

let renderAreaRow (cxl: Cxl) (clr: string) (ratio: float) (elv: int) =
    let hxlAreaX = Asxel.Dodeca3x2.cellArea
    let isRootLvl0 = isRootLevel0 (prpVlu cxl.Rfid) (prpVlu cxl.Name) elv
    let count = match isRootLvl0 with | true -> (prpVlu cxl.Size |> float) + 1.0 | false -> (prpVlu cxl.Size |> float)
    let reqSz = System.Math.Ceiling(count * hxlAreaX)
    let achSz = System.Math.Ceiling(float (Array.length cxl.Hxls) * hxlAreaX)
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
            text (I18n.tLabel (prpVlu cxl.Name)) 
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
            text (I18n.tLabel (prpVlu cxl.Name)) 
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
                text (I18n.t I18n.K.Common.None)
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
                text (I18n.t I18n.K.Analyze.AdjMatrix) 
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
                                    text (I18n.tLabel names.[i]) 
                                }
                                for j in 0 .. row.Length - 1 do
                                    renderAdjacencyCell row.[j] colors.[j]
                            }
                    }
                }
            }
        }

let renderSpaceSyntaxRow (room: Mexel.RoomSpaceSyntax) (clr: string) =
    let depthStr = if room.StepDepth < 0 then "Isolated" else sprintf "%d" room.StepDepth
    let btwClr =
        if room.Betweenness >= 0.35 then "#c2410c"
        elif room.Betweenness >= 0.15 then "#b45309"
        else "#646464"
    tr {
        attr.``style`` $"background-color:{clr}; height: 32px;"
        td { attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"; text room.Rfid }
        td { attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"; text (I18n.tLabel room.Name) }
        td { attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"; text depthStr }
        td { attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"; text (sprintf "%d" room.Connectivity) }
        td { attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"; text (sprintf "%.2f" room.Integration) }
        td { attr.``style`` "padding: 8px; text-align: center; border: 1px solid #eee;"; text (sprintf "%.2f" room.Control) }
        td { attr.``style`` $"padding: 8px; text-align: center; border: 1px solid #eee; color: {btwClr}; font-weight: 500;"; text (sprintf "%.2f" room.Betweenness) }
    }

let viewHyweAnalyze (dispatch: Message -> unit) (sqn: string) (cxCxl1: Cxl[]) (cxClr1: string[]) (cxlAvl: int[]) (solarVals: float[] option) (cxAdj1: string[] * bool[][]) (ratio: float) (elv: int) (isCoordsVisible: bool) (_useMapBase: bool) =
    let metrics = Mexel.analyzeLayout cxCxl1 cxlAvl elv
    let totalReq = metrics.ConfigScore.TotalRequiredArea
    let totalAch = metrics.ConfigScore.TotalAchievedArea
    let totalOpen = cxlAvl |> Array.sumBy float

    let adjNames, adjMatrix = cxAdj1
    let compactnessBadge, compBg, compClr = getCompactnessStyle metrics.CompactnessRating
    let exposedPctStr = sprintf "%.0f%%" metrics.ExposedPct
    let exposedDescStr = I18n.fmt I18n.K.Analyze.ExposedDescFmt [| metrics.ExposedCount; metrics.TotalRooms |]
    let depthStr = I18n.fmt I18n.K.Analyze.TiersFmt [| metrics.MaxTreeDepth |]

    let deltaJ = metrics.JaccardDelta
    let deltaJStr = sprintf "%.3f" deltaJ
    let deltaJBg, deltaJClr =
        if deltaJ <= 0.35 then "#ecfdf5", "#047857"
        elif deltaJ <= 0.55 then "#f1f5f9", "#334155"
        else "#fff7ed", "#c2410c"

    let deltaA = metrics.ConfigScore.AreaDelta
    let unitsWord = I18n.t I18n.K.Analyze.Units
    let deltaAStr =
        if deltaA > 0.0 then sprintf "+%.0f %s" deltaA unitsWord
        elif deltaA < 0.0 then sprintf "%.0f %s" deltaA unitsWord
        else sprintf "0 %s" unitsWord
    let deltaABg, deltaAClr =
        if abs deltaA <= 4.0 then "#ecfdf5", "#047857"
        elif abs deltaA <= 20.0 then "#f1f5f9", "#334155"
        else "#fff7ed", "#c2410c"

    let syntax = metrics.SpaceSyntax
    let syntaxValStr = sprintf "%s %.2f" (I18n.t I18n.K.Analyze.IntShort) syntax.MeanIntegration
    let syntaxSubtext =
        match syntax.BottleneckRoom with
        | Some b -> I18n.fmt I18n.K.Analyze.SyntaxHubFmt [| syntax.MaxStepDepth; I18n.tLabel b; syntax.MaxBetweenness |]
        | None -> I18n.fmt I18n.K.Analyze.SyntaxMeanFmt [| syntax.MaxStepDepth; syntax.MeanStepDepth |]
    let syntaxBg, syntaxClr =
        if syntax.MaxBetweenness >= 0.40 then "#fff7ed", "#c2410c"
        else "#ecfdf5", "#047857"

    div {
        attr.``style`` "width: 100%; padding: 10px; box-sizing: border-box; display: flex; flex-direction: column; gap: 20px;"

        // --- TOP QUALITATIVE ARCHITECTURAL KPIS ---
        let expBg, expClr =
            if metrics.ExposedPct >= 85.0 then "#ecfdf5", "#047857"
            elif metrics.ExposedPct >= 60.0 then "#f1f5f9", "#334155"
            else "#fff7ed", "#c2410c"

        let gGood = "#bbf7d0"
        let gMid  = "#cbd5e1"
        let gBad  = "#fed7aa"

        let compGauge : KpiGauge = {
            Position = metrics.CompactnessIndex
            TrackGradient = $"linear-gradient(to right, {gBad} 0%%, {gBad} 55%%, {gMid} 55%%, {gMid} 75%%, {gGood} 75%%, {gGood} 100%%)"
            MinLabel = "0.0"
            MaxLabel = "1.0"
        }
        let expGauge : KpiGauge = {
            Position = metrics.ExposedPct / 100.0
            TrackGradient = $"linear-gradient(to right, {gBad} 0%%, {gBad} 60%%, {gMid} 60%%, {gMid} 85%%, {gGood} 85%%, {gGood} 100%%)"
            MinLabel = "0%"
            MaxLabel = "100%"
        }
        let tierGauge : KpiGauge = {
            Position = float (max 0 (metrics.MaxTreeDepth - 1)) / 5.0
            TrackGradient = $"linear-gradient(to right, {gGood} 0%%, {gGood} 45%%, {gMid} 45%%, {gMid} 70%%, {gBad} 70%%, {gBad} 100%%)"
            MinLabel = "1"
            MaxLabel = "6+"
        }
        let adjGauge : KpiGauge = {
            Position = deltaJ
            TrackGradient = $"linear-gradient(to right, {gGood} 0%%, {gGood} 35%%, {gMid} 35%%, {gMid} 55%%, {gBad} 55%%, {gBad} 100%%)"
            MinLabel = "0.0"
            MaxLabel = "1.0"
        }
        let areaGauge : KpiGauge = {
            Position = min 1.0 (abs deltaA / 40.0)
            TrackGradient = $"linear-gradient(to right, {gGood} 0%%, {gGood} 10%%, {gMid} 10%%, {gMid} 50%%, {gBad} 50%%, {gBad} 100%%)"
            MinLabel = "0"
            MaxLabel = "±40+"
        }
        let synGauge : KpiGauge = {
            Position = min 1.0 (syntax.MaxBetweenness / 0.8)
            TrackGradient = $"linear-gradient(to right, {gGood} 0%%, {gGood} 31%%, {gMid} 31%%, {gMid} 50%%, {gBad} 50%%, {gBad} 100%%)"
            MinLabel = "0.0"
            MaxLabel = "0.8+"
        }

        div {
            attr.``style`` "width: 100%; display: flex; flex-wrap: wrap; gap: 12px;"

            renderKpiCardWithGauge
                (I18n.t I18n.K.Analyze.KpiCompact) compactnessBadge compBg compClr
                (I18n.fmt I18n.K.Analyze.CiSubFmt [| metrics.CompactnessIndex |])
                (Some compGauge)
            renderKpiCardWithGauge
                (I18n.t I18n.K.Analyze.KpiExposed) exposedPctStr expBg expClr
                exposedDescStr
                (Some expGauge)
            renderKpiCardWithGauge
                (I18n.t I18n.K.Analyze.KpiHierarchy) depthStr "#f8fafc" "#475569"
                (I18n.t I18n.K.Analyze.HierarchySub)
                (Some tierGauge)
            renderKpiCardWithGauge
                (I18n.t I18n.K.Analyze.KpiAdjDelta) deltaJStr deltaJBg deltaJClr
                (I18n.fmt I18n.K.Analyze.AdjSubFmt [| metrics.SharedEdges; metrics.UnionEdges |])
                (Some adjGauge)
            renderKpiCardWithGauge
                (I18n.t I18n.K.Analyze.KpiAreaDelta) deltaAStr deltaABg deltaAClr
                (I18n.fmt I18n.K.Analyze.AreaSubFmt [| System.Math.Ceiling totalAch; System.Math.Ceiling totalReq |])
                (Some areaGauge)
            renderKpiCardWithGauge
                (I18n.t I18n.K.Analyze.KpiSyntax) syntaxValStr syntaxBg syntaxClr
                syntaxSubtext
                (Some synGauge)
        }

        // --- MAIN ANALYTICS TABLES ---
        div {
            attr.``style`` "width: 100%; display: flex; flex-wrap: wrap; gap: 30px; align-items: flex-start;"
            
            // 1. AREA METRICS (Pure Program Allocation)
            div {
                attr.``style`` "flex: 1 1 calc(50% - 15px); min-width: 250px; max-width: 100%;"
                h3 { 
                    attr.``style`` "font-size: 14px; color: #444; margin-bottom: 15px; border-left: 4px solid #888; padding-left: 10px; display: flex; justify-content: space-between; align-items: center;"
                    text (I18n.t I18n.K.Analyze.AreaMetrics)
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
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd;"; text (I18n.t I18n.K.Analyze.Index) }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd;"; text (I18n.t I18n.K.Analyze.Label) }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd;"; text (I18n.t I18n.K.Analyze.Required) }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd;"; text (I18n.t I18n.K.Analyze.Achieved) }
                                th { 
                                    attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd; cursor: help;"
                                    attr.title "Geometric room proportion derived from layout bounding aspect"
                                    text (I18n.t I18n.K.Analyze.Proportion) 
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
                                td { attr.colspan 2; attr.``style`` "border: 1px solid #eee; text-align: center; font-size: 10.5px; color: #888;"; text (I18n.t I18n.K.Analyze.Total) }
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
                    text (I18n.t I18n.K.Analyze.Envelope) 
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
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd;"; text (I18n.t I18n.K.Analyze.Index) }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd;"; text (I18n.t I18n.K.Analyze.Label) }
                                th { 
                                    attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd; cursor: help;"
                                    attr.title "Exterior boundary contact count"
                                    text (I18n.t I18n.K.Analyze.Open) 
                                }
                                th { 
                                    attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd; cursor: help;"
                                    attr.title "Relative solar exposure rating"
                                    text (I18n.t I18n.K.Analyze.Solar) 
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
                                td { attr.colspan 2; attr.``style`` "border: 1px solid #eee; text-align: center; font-size: 10.5px; color: #888;"; text (I18n.t I18n.K.Analyze.TotalOpen) }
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
                    text (I18n.t I18n.K.Analyze.SpaceSyntax)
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
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd;"; text (I18n.t I18n.K.Analyze.Index) }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd;"; text (I18n.t I18n.K.Analyze.Label) }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd; cursor: help;"; attr.title "Shortest-path hops from arrival root"; text (I18n.t I18n.K.Analyze.Depth) }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd; cursor: help;"; attr.title "Direct physical neighbor count"; text (I18n.t I18n.K.Analyze.Deg) }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd; cursor: help;"; attr.title "Hillier-Hanson Integration (higher = more central/accessible)"; text (I18n.t I18n.K.Analyze.Integ) }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd; cursor: help;"; attr.title "Local access control over adjacent spaces"; text (I18n.t I18n.K.Analyze.Ctrl) }
                                th { attr.``style`` "border: 1px solid #eee; padding: 8px; background: #fdfdfd; cursor: help;"; attr.title "Normalized Betweenness Centrality (corridor/hub load)"; text (I18n.t I18n.K.Analyze.Btw) }
                            }
                        }
                        tbody {
                            for i in 0 .. syntax.Rooms.Length - 1 do
                                renderSpaceSyntaxRow syntax.Rooms.[i] cxClr1.[i]
                        }
                        tfoot {
                            tr {
                                attr.``style`` "font-weight: bold; border-top: 2px solid #ddd; height: 32px;"
                                td { attr.colspan 2; attr.``style`` "border: 1px solid #eee; text-align: center; font-size: 10.5px; color: #888;"; text (I18n.t I18n.K.Analyze.MeanMax) }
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
                    h4 { attr.``style`` "font-size: 11px; color: #888; margin: 0; letter-spacing: 1px;"; text (I18n.t I18n.K.Analyze.CsvTitle) }
                    div {
                        attr.``style`` "display: flex; gap: 10px;"
                        button {
                            attr.``class`` "hywe-btn"
                            attr.``style`` "font-size: 9px; padding: 4px 8px;"
                            on.click (fun _ -> dispatch DownloadCoordCsv)
                            text (I18n.t I18n.K.Analyze.DownloadCsv)
                        }
                        button {
                            attr.``class`` "hywe-btn"
                            attr.``style`` "font-size: 9px; padding: 4px 8px;"
                            on.click (fun _ -> dispatch ToggleCoords)
                            text (I18n.t I18n.K.Common.Close)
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
