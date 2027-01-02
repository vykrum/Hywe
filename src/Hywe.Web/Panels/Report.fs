module Report

open Bolero.Html
open ModelTypes
open System
open Hywe.Core
open Hywe.Core.Coxel
open Hywe.Web

// --- DATA TYPES ---

type PageEntry = {
    PageNumber: int
    SectionTitle: string
    Depth: int
}

// --- GENERATOR LOGIC ---

let getOrderedMarkers (tree: SubModel) =
    tree.Levels.Keys |> Seq.toList |> List.sort |> List.collect (fun lvl ->
        let levelMarker = match lvl with | 0 -> "L0" | _ -> sprintf "L%d" lvl
        let nests = tree.Nests |> Map.toList |> List.filter (fun (_, n) -> n.Level = lvl) |> List.map (fun (id, _) -> sprintf "N%d" id)
        levelMarker :: nests
    )

let getIdToLabelMap (tree: SubModel) : Map<string, string> =
    let rec traverse (m: string) (prefix: string) (node: TreeNode) =
        seq {
            yield $"{m}.{prefix}", I18n.tLabel node.Name
            yield prefix, I18n.tLabel node.Name
            yield! node.Children |> List.indexed |> Seq.collect (fun (i, child) -> traverse m $"{prefix}.{i + 1}" child)
        }
    seq {
        for kvp in tree.Levels do
            yield! traverse $"L{kvp.Key}" "1" kvp.Value
        for kvp in tree.Nests do
            yield! traverse $"N{kvp.Key}" "1" kvp.Value
    } |> Map.ofSeq

let resolveLabel (idToLabel: Map<string, string>) (rfid: string) (currentName: string) =
    if not (String.IsNullOrWhiteSpace currentName) && currentName <> rfid then
        I18n.tLabel currentName
    else
        let stripped = if rfid.Contains(".") then rfid.Substring(rfid.IndexOf('.') + 1) else rfid
        idToLabel
        |> Map.tryFind rfid
        |> Option.orElse (idToLabel |> Map.tryFind stripped)
        |> Option.defaultValue (if not (String.IsNullOrWhiteSpace currentName) then I18n.tLabel currentName else rfid)

let getMarkerTitle (marker: string) =
    match marker.StartsWith("N") with
    | true -> I18n.fmt I18n.K.Report.NestFmt [| marker.Substring(1) |]
    | false -> I18n.fmt I18n.K.Report.LevelFmt [| marker.Substring(1) |]

let buildPageManifest (opts: ReportOptions) (markers: string list) : PageEntry list =
    let initialPages, initialPageNum = 
        match opts.IncludeCover with
        | true -> [{ PageNumber = 1; SectionTitle = I18n.t I18n.K.Report.CoverPage; Depth = 0 }], 2
        | false -> [], 1

    let foldMarker (pages, pageNum) marker =
        let section = 
            Map.tryFind marker opts.LevelSections 
            |> Option.defaultValue { FlowChart = true; BatchOverview = true; Variations = true; SelectedVariations = Set.ofList [0..23]; IsFilterExpanded = false }
            
        let hasAny = section.FlowChart || section.BatchOverview || section.Variations
        match hasAny with
        | false -> (pages, pageNum)
        | true ->
            let title = getMarkerTitle marker
            let isNest = marker.StartsWith("N")
            let titleDepth, contentDepth = 
                match isNest with
                | true -> 1, 2
                | false -> 0, 1
            
            let p1 = { PageNumber = pageNum; SectionTitle = title; Depth = titleDepth } :: pages
            let n1 = pageNum + 1
            
            let p2, n2 = 
                match section.FlowChart with
                | true -> { PageNumber = n1; SectionTitle = I18n.t I18n.K.Report.FlowChart; Depth = contentDepth } :: p1, n1 + 1
                | false -> p1, n1
                
            let p3, n3 =
                match section.BatchOverview with
                | true ->
                    let pOut = { PageNumber = n2; SectionTitle = I18n.t I18n.K.Report.BatchOverview; Depth = contentDepth } :: p2
                    let numPages = int (System.Math.Ceiling(24.0 / 8.0))
                    let nOut = n2 + 1 + (match numPages > 1 with | true -> numPages - 1 | false -> 0)
                    pOut, nOut
                | false -> p2, n2
                
            let p4, n4 =
                match section.Variations with
                | true ->
                    [0..23] 
                    |> List.filter (fun i -> section.SelectedVariations.Contains(i))
                    |> List.fold (fun (accP, accN) i ->
                        { PageNumber = accN; SectionTitle = labelPhrase.[i].ToString(); Depth = contentDepth + 1 } :: accP, accN + 1
                    ) (p3, n3)
                | false -> p3, n3
                
            (p4, n4)
            
    let (finalPages, _) = markers |> List.fold foldMarker (initialPages, initialPageNum)
    finalPages |> List.rev

let renderFloorPlanSvg (shapes: BatchComponent[]) (wtmkShapes: BatchComponent[] option) (cxOuIl: (int*int)[][]) (maxW: float option) (maxH: float option) (targetFontSize: float) (containerWidth: float) : string =
    let shapePoints = 
        shapes 
        |> Array.collect (fun s -> 
            Array.init (s.points.Length / 2) (fun i -> s.points.[i*2], s.points.[i*2 + 1])
        )

    let wtmkPoints =
        match wtmkShapes with
        | Some ws -> 
            ws |> Array.collect (fun s -> 
                Array.init (s.points.Length / 2) (fun i -> s.points.[i*2], s.points.[i*2 + 1])
            )
        | None -> [||]
        
    let boundPoints = 
        cxOuIl 
        |> Array.collect id
        |> Array.map (fun (x, y) -> float x, float y)
        
    let allPoints = Array.concat [| shapePoints; wtmkPoints; boundPoints |]
    
    let minX, minY, maxX, maxY =
        match allPoints.Length with
        | 0 -> 0.0, 0.0, 1.0, 1.0
        | _ ->
            let xs = allPoints |> Array.map fst
            let ys = allPoints |> Array.map snd
            Array.min xs, Array.min ys, Array.max xs, Array.max ys

    let wtmkPolygons =
        match wtmkShapes with
        | Some ws ->
            ws |> Array.map (fun shp ->
                let pts = 
                    Array.init (shp.points.Length / 2) (fun i -> sprintf "%f,%f" shp.points.[i*2] shp.points.[i*2+1])
                    |> String.concat " "
                sprintf """<polygon points="%s" fill="#DDDDDD" stroke="#AAAAAA" stroke-width="0.1" opacity="0.3" />""" pts
            ) |> String.concat ""
        | None -> ""

    let polygons = 
        shapes |> Array.map (fun shp ->
            let pts = 
                Array.init (shp.points.Length / 2) (fun i -> sprintf "%f,%f" shp.points.[i*2] shp.points.[i*2+1])
                |> String.concat " "
            sprintf """<polygon points="%s" fill="%s" opacity="0.75" />""" pts shp.color
        ) |> String.concat ""
        
    let boundaries = 
        cxOuIl |> Array.map (fun bdr ->
            let pts = 
                bdr |> Array.map (fun (x,y) -> sprintf "%f,%f" (float x) (float y))
                |> String.concat " "
            sprintf """<polygon points="%s" fill="none" stroke="#000" stroke-width="0.1" opacity="0.1" />""" pts
        ) |> String.concat ""
    
    let pad = 8.0
    let contentW = maxX - minX
    let contentH = maxY - minY
    let w = match maxW with | Some v when v > 0.0 -> v | _ -> contentW
    let h = match maxH with | Some v when v > 0.0 -> v | _ -> contentH
    let ox = (w - contentW) / 2.0
    let oy = (h - contentH) / 2.0
    
    let viewBoxW = w + 2.0 * pad
    let fontSize = targetFontSize * viewBoxW / (containerWidth *1.5)
    
    let labels =
        shapes 
        |> Array.filter (fun _ -> shapes.Length <= 20 || containerWidth > 200.0)
        |> Array.filter (fun shp -> not (System.String.IsNullOrWhiteSpace(shp.name)) && shp.points.Length > 0)
        |> Array.map (fun shp ->
            let safeName = (I18n.tLabel shp.name).Replace("<", "&lt;").Replace(">", "&gt;")
            sprintf """<text x="%f" y="%f" text-anchor="middle" dominant-baseline="central" font-size="%f" fill="#111" font-family="Outfit, sans-serif" font-weight="normal" style="pointer-events: none;">%s</text>""" shp.lx shp.ly fontSize safeName
        ) |> String.concat ""
    
    sprintf """<svg viewBox="%f %f %f %f" xmlns="http://www.w3.org/2000/svg" width="100%%" height="100%%">
    <g transform="translate(%f, %f)">
    %s
    %s
    %s
    %s
    </g>
    </svg>""" (minX - pad - ox) (minY - pad - oy) (w + 2.0 * pad) (h + 2.0 * pad) 0.0 0.0 wtmkPolygons polygons boundaries labels

let rec private localizeTree (node: TreeNode) : TreeNode =
    { node with
        Name = I18n.tLabel node.Name
        Children = node.Children |> List.map localizeTree }

let renderFlowchartSvg (root: TreeNode) (colorMap: Map<string, string>) (maxW: float option) (maxH: float option) : string =
    Visualization.renderSvgToString (localizeTree root) colorMap maxW maxH

let renderAreaTable (cxls: Cxl[]) (cxlAvl: int[]) (colorMap: Map<string, string>) (elv: int) (idToLabelMap: Map<string, string>) : string =
    let fontSize = 
        match cxls.Length with
        | l when l > 25 -> "7.5px"
        | l when l > 15 -> "8.5px"
        | _ -> "9.5px"
    let header = sprintf "<table class=\"report-table\" style=\"font-size: %s;\">\n        <thead>\n            <tr><th>%s</th><th>%s</th><th>%s</th><th>%s</th><th>%s</th></tr>\n        </thead>\n        <tbody>\n" fontSize (I18n.t I18n.K.Analyze.Label) (I18n.t I18n.K.Report.ReqShort) (I18n.t I18n.K.Report.AchShort) (I18n.t I18n.K.Analyze.Open) (I18n.t I18n.K.Report.PropShort)
        
    let hxlAreaX = Asxel.Dodeca3x2.cellArea
    let rows = 
        cxls |> Array.mapi (fun i cxl ->
            let avl = match i < cxlAvl.Length with | true -> cxlAvl[i] | false -> 0
            let isRootLvl0 = 
                let id = prpVlu cxl.Rfid
                let stripped = if (id.StartsWith("L") || id.StartsWith("N")) && id.Contains(".") then id.Substring(id.IndexOf('.') + 1) else id
                (stripped = "1" || prpVlu cxl.Name = "Root") && elv = 0
            let count = match isRootLvl0 with | true -> (prpVlu cxl.Size |> float) + 1.0 | false -> (prpVlu cxl.Size |> float)
            let reqSz = int (System.Math.Ceiling(count * hxlAreaX))
            let achSz = int (System.Math.Ceiling(float (Array.length cxl.Hxls) * hxlAreaX))
            let opnSz = int (System.Math.Ceiling(float avl * hxlAreaX))
            let propLabel =
                match Mexel.classifyProportion cxl with
                | Mexel.Compact -> I18n.t I18n.K.Analyze.PropCompact
                | Mexel.Proportionate -> I18n.t I18n.K.Report.PropShort
                | Mexel.Elongated -> I18n.t I18n.K.Report.ElongShort
                | Mexel.Unplaced -> "—"
            let rfid = prpVlu cxl.Rfid
            let rawName = resolveLabel idToLabelMap rfid (prpVlu cxl.Name)
            let safeName = rawName.Replace("<", "&lt;").Replace(">", "&gt;")
            
            let clr = Map.tryFind rfid colorMap |> Option.defaultValue "#eee"
            let swatch = sprintf """<div style="width: 100%%; max-width: 12px; aspect-ratio: 1/1; background: %s; border: 1px solid #ccc; display: inline-block; border-radius: 2px; box-sizing: border-box; vertical-align: middle;"></div>""" clr
            
            sprintf "<tr><td title=\"%s\" style=\"white-space: nowrap;\">%s<span style=\"margin-left: 6px; vertical-align: middle;\">%s</span></td><td>%d</td><td>%d</td><td>%d</td><td>%s</td></tr>\n" safeName swatch safeName reqSz achSz opnSz propLabel
        ) |> String.concat ""
        
    header + rows + "</tbody></table>\n"

let renderKpiStrip (metrics: Mexel.LayoutMetrics) : string =
    let compStr =
        match metrics.CompactnessRating with
        | Mexel.CompactForm -> I18n.t I18n.K.Analyze.CompCompact
        | Mexel.BalancedForm -> I18n.t I18n.K.Analyze.CompBalanced
        | Mexel.SprawledForm -> I18n.t I18n.K.Analyze.CompSprawled
    sprintf
        """<div style="display: flex; flex-wrap: wrap; gap: 6px 10px; font-size: 8px; color: #475569; background: #fafafa; border: 1px solid #eee; border-radius: 3px; padding: 4px 7px; margin-bottom: 6px;">
            <span><b>I_comp:</b> %s (%.2f)</span>
            <span><b>E_ext:</b> %.0f%%</span>
            <span><b>%s</b> %d</span>
            <span><b>ΔJ:</b> %.3f</span>
            <span><b>ΔA:</b> %+.0f</span>
            <span><b>%s</b> %.2f</span>
        </div>"""
        compStr metrics.CompactnessIndex metrics.ExposedPct (I18n.t I18n.K.Report.TiersLabel) metrics.MaxTreeDepth metrics.JaccardDelta metrics.ConfigScore.AreaDelta (I18n.t I18n.K.Report.SyntaxLabel) metrics.SpaceSyntax.MeanIntegration

let renderAdjacencyMatrix (cxls: Cxl[]) (colorMap: Map<string, string>) (idToLabelMap: Map<string, string>) : string =
    let rfids = cxls |> Array.map (fun c -> prpVlu c.Rfid)
    let names = cxls |> Array.map (fun c -> resolveLabel idToLabelMap (prpVlu c.Rfid) (prpVlu c.Name))
    let _, matrix = Coxel.cxlAdj cxls
    let fontSize = 
        match names.Length with
        | l when l > 25 -> "6px"
        | l when l > 15 -> "7.5px"
        | _ -> "9px"
    let headerStart = sprintf "<table class=\"report-table adjacency-matrix\" style=\"font-size: %s; height: 100%%;\">\n        <thead>\n            <tr><th style=\"width: 32%%;\"></th>\n" fontSize
    
    let headerCols = 
        names |> Array.mapi (fun i name ->
            let safeName = name.Replace("<", "&lt;").Replace(">", "&gt;")
            let rfid = rfids.[i]
            let clr = Map.tryFind rfid colorMap |> Option.defaultValue "#eee"
            let swatch = sprintf """<div style="width: 100%%; aspect-ratio: 1/1; background: %s; border: 1px solid #ccc; display: block; border-radius: 2px; box-sizing: border-box; margin: auto;"></div>""" clr
            sprintf """<th class="adj-header" title="%s">%s</th>""" safeName swatch
        ) |> String.concat ""
        
    let theadEnd = "</tr></thead><tbody>\n"
    
    let rows = 
        matrix |> Array.mapi (fun i row ->
            let name = names.[i]
            let rfid = rfids.[i]
            let safeName = name.Replace("<", "&lt;").Replace(">", "&gt;")
            let clr = Map.tryFind rfid colorMap |> Option.defaultValue "#eee"
            let rowHeader = sprintf """<tr><th title="%s" style="background: %s; color: #222; font-weight: 500; font-size: %s; line-height: 1.2; text-align: left; padding: 0 5px; overflow: hidden; text-overflow: ellipsis; white-space: nowrap;">%s</th>""" safeName clr fontSize safeName
            let rowCells = 
                row |> Array.mapi (fun j adj ->
                    if adj then
                        let colClr = Map.tryFind rfids.[j] colorMap |> Option.defaultValue "#ddd"
                        sprintf """<td style="background: %s;"></td>""" colClr
                    else
                        """<td class="adj-false"></td>"""
                ) |> String.concat ""
            rowHeader + rowCells + "</tr>\n"
        ) |> String.concat ""
        
    headerStart + headerCols + theadEnd + rows + "</tbody></table>\n"

// --- HTML TEMPLATES ---

let tBase : Printf.StringFormat<string -> string> = """<!DOCTYPE html>
<html>
<head>
<meta charset="utf-8">
<title>%s Report</title>
<link rel="preconnect" href="https://fonts.googleapis.com">
<link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>
<link href="https://fonts.googleapis.com/css2?family=Outfit:wght@300;400;500;600&display=swap" rel="stylesheet">
<style>
@page { size: A3 landscape; margin: 0; }
body { font-family: 'Outfit', system-ui, -apple-system, sans-serif; margin: 0; padding: 0; background: #fff; color: #333; font-size: 14px; -webkit-print-color-adjust: exact; print-color-adjust: exact; }
.page { width: 420mm; height: 297mm; page-break-after: always; position: relative; box-sizing: border-box; overflow: hidden; }
.page-inner { padding: 8mm 15mm 25mm 15mm; height: 100%%; box-sizing: border-box; display: flex; flex-direction: column; }
.cover-page { display: flex; flex-direction: row; }
.cover-left { flex: 1; padding: 30mm; background: #f8f8f8; display: flex; flex-direction: column; justify-content: space-between; }
.cover-right { flex: 1.5; background: #fff; display: flex; align-items: center; justify-content: center; position: relative; }
.cover-right img { max-width: 100%%; max-height: 100%%; object-fit: contain; }
.cover-title { font-size: 42px; font-weight: 300; margin: 0 0 10px 0; letter-spacing: 2px; }
.cover-number { font-size: 18px; color: #666; margin-bottom: 40px; }
.cover-meta { margin-top: auto; }
.cover-meta table { border-collapse: collapse; font-size: 16px; }
.cover-meta td { padding: 8px 20px 8px 0; vertical-align: top; }
.cover-meta td:first-child { color: #888; text-transform: uppercase; letter-spacing: 1px; font-size: 12px; }
.header { display: flex; justify-content: space-between; align-items: flex-end; border-bottom: 1px solid #eee; padding-bottom: 4mm; margin-bottom: 4mm; }
.header-title { font-size: 24px; font-weight: 300; }
.header-subtitle { font-size: 14px; color: #888; letter-spacing: 1px; text-transform: uppercase; }
.footer { position: absolute; bottom: 10mm; left: 15mm; right: 15mm; display: flex; justify-content: space-between; font-size: 10px; color: #aaa; border-top: 1px solid #eee; padding-top: 3mm; }
.content-area { display: flex; flex: 1; gap: 10mm; min-height: 0; }
.col-left { flex: 1; display: flex; flex-direction: column; min-width: 0; }
.col-right { flex: 0 0 290px; width: 290px; display: flex; flex-direction: column; min-width: 0; container-type: inline-size; }
.report-table { width: 100%%; border-collapse: collapse; font-size: 9.5px; margin-bottom: 10px; }
.report-table tr { break-inside: avoid; page-break-inside: avoid; }
.report-table th, .report-table td { padding: 4px 6px; border-bottom: 1px solid #eee; text-align: left; }
.col-right .report-table th, .col-right .report-table td { padding: 3px 4px; }
.report-table th { background: #fafafa; font-weight: 600; color: #555; }
.adjacency-matrix { table-layout: fixed; width: 100%%; height: 100%%; margin: 0; border-collapse: collapse; font-size: 0; line-height: 0; }
.adjacency-matrix tr { height: 1%%; }
.adjacency-matrix th, .adjacency-matrix td { padding: 0; border: 1px solid #eee; text-align: center; vertical-align: middle; }
.adj-true { background: #ddd; color: #ddd; }
.adj-false { background: #fff; color: #fff; }
.toc-d0 { font-weight: 600; padding-top: 20px !important; border-bottom: 2px solid #eee !important; }
.batch-grid { display: grid; grid-template-columns: repeat(4, 1fr); grid-template-rows: repeat(2, 1fr); gap: 10px; width: 100%%; flex: 1; min-height: 0; }
.batch-cell { border: 1px solid #eee; display: flex; flex-direction: column; padding: 5px; box-sizing: border-box; }
.batch-cell svg { flex: 1; min-height: 0; }
.batch-label { font-size: 9px; text-align: center; color: #888; margin-top: 5px; }
.flow-chart { width: 100%%; height: 100%%; }
.layout-legend { display: flex; flex-wrap: wrap; align-items: center; justify-content: center; gap: 6px 10px; width: 100%%; margin: 8px auto 0 auto; box-sizing: border-box; }
.layout-legend-item { display: inline-flex; align-items: center; gap: 5px; padding: 2px 7px; background: #ffffff; border: 1px solid #e2e8f0; border-radius: 4px; box-sizing: border-box; }
.layout-legend-dot { width: 8px; height: 8px; border-radius: 50%%; flex-shrink: 0; border: 1px solid rgba(0, 0, 0, 0.15); display: inline-block; }
.layout-legend-label { font-size: 8px; font-weight: 500; color: #334155; line-height: 1.2; word-break: break-word; overflow-wrap: anywhere; }
</style>
</head>
<body>
"""

let tHeader : Printf.StringFormat<string -> string -> string> = """<div class="header">
    <div class="header-left">
        <div class="header-title">%s</div>
        <div class="header-subtitle">%s</div>
    </div>
    <div class="header-right" style="text-align: right;">
        <img src="https://vykrum.github.io/Hywe/images/hyweLogoBanner.png" style="width: 150px; height: auto;" />
    </div>
</div>"""

let tFooter : Printf.StringFormat<string -> string -> string> = """<div class="footer">
    <div style="font-size: 10px; color: #aaa;">%s</div>
    <span>%s</span>
</div>"""

let tCover : Printf.StringFormat<string -> string -> string -> string -> string -> string -> string -> string> = """<div class="page"><div class="cover-page" style="height:100%%;">
    <div class="cover-left" style="flex: 1; padding: 30mm; background: #f8f8f8; display: flex; flex-direction: column; justify-content: space-between; border-right: 1px solid #eee;">
        <div>
            <h1 class="cover-title">%s</h1>
        </div>
        <div class="cover-meta">
            <table>
                <tr><td>%s</td><td>%s</td></tr>
                <tr><td>%s</td><td>%s</td></tr>
            </table>
        </div>
    </div>
    <div class="cover-right" style="flex: 2; display: flex; align-items: center; justify-content: center; overflow: hidden; background: #ffffff; position: relative;">
        <div style="position: absolute; top: 10mm; right: 15mm;">
            <img src="https://vykrum.github.io/Hywe/images/hyweLogoBanner.png" style="width: 150px; height: auto;" />
        </div>
        %s
    </div>
</div>%s</div>"""

let tFlowChart : Printf.StringFormat<string -> string -> string -> string> = """<div class="page"><div class="page-inner">
    %s
    <div class="content-area" style="display: flex; align-items: center; justify-content: center;">
        %s
    </div>
    %s
</div></div>"""

let tBatchGrid1 : Printf.StringFormat<string -> string> = """<div class="page"><div class="page-inner">
    %s
    <div class="content-area" style="flex-direction: column;">
        <div class="batch-grid">"""

let tBatchCell : Printf.StringFormat<string -> string -> string> = """<div class="batch-cell" style="overflow: hidden; display: flex; flex-direction: column;">%s<div class="batch-label">%s</div></div>"""

let tBatchGrid2 : Printf.StringFormat<string -> string -> string> = """</div>%s</div>%s</div></div>"""

let tVariation : Printf.StringFormat<string -> string -> string -> string -> string -> string -> string -> string> = """<div class="page"><div class="page-inner">
    %s
    <div class="content-area">
        <div class="col-left" style="display: flex; flex-direction: column; min-width: 0;">
            <div style="flex: 1; min-height: 0;">%s</div>
            %s
        </div>
        <div class="col-right" style="display: flex; flex-direction: column; gap: 15px;">
            <div style="width: 100%%; flex: 1; min-height: 0; overflow: hidden;">
                <div>%s</div>
            </div>
            <div style="width: 100%%; margin-top: auto;">
                <div style="font-weight: 500; font-size: 10px; margin-bottom: 5px; text-transform: uppercase; letter-spacing: 1px; color: #555; text-align: left; border-bottom: 1px solid #eee; padding-bottom: 2px;">%s</div>
                <div style="width: 100%%; max-height: 280px; aspect-ratio: 1.35/1; overflow: hidden;">%s</div>
            </div>
        </div>
    </div>
    %s
</div></div>"""

let private computeBatchRankMap (baseLevel: int) (configs: BatchConfgrtns[]) : Map<int, int * float> =
    if Array.isEmpty configs then
        Map.empty
    else
        configs
        |> Array.mapi (fun i cfg ->
            let m = Mexel.analyzeLayout cfg.cxCxl1 cfg.cxlAvl baseLevel
            let sc = Mexel.scoreLayout Mexel.defaultScoringWeights m cfg.cxCxl1
            i, sc.Total)
        |> Array.sortByDescending snd
        |> Array.mapi (fun rIdx (i, sc) -> i, (rIdx + 1, sc))
        |> Map.ofArray

let private rankBadgeColors (rank: int) =
    match rank with
    | 1 -> "#fef3c7", "#92400e"
    | 2 | 3 -> "#e2e8f0", "#334155"
    | _ -> "#f1f5f9", "#64748b"

let generateReportHtml (opts: ReportOptions) (tree: SubModel) (batches: Map<string, BatchConfgrtns[]>) (sortByRank: bool) (reportDate: string) : string =
    let d = if String.IsNullOrWhiteSpace reportDate then DateTime.Now.ToString("dd MMM yyyy") else reportDate
    let baseHtml = sprintf tBase (I18n.fmt I18n.K.Report.ReportTitleFmt [| opts.ProjectTitle |])
    let markers = getOrderedMarkers tree
    let idToLabelMap = getIdToLabelMap tree
    
    let renderHeader title subtitle = sprintf tHeader title subtitle
    let renderFooter page = sprintf tFooter d (I18n.fmt I18n.K.Report.PageFmt [| page |])

    let coverHtml, coverPage = 
        match opts.IncludeCover with
        | true ->
            let captureHtml = 
                match opts.Captured3DImage with
                | Some url -> sprintf """<img src="%s" style="width: 100%%; height: 100%%; object-fit: contain;" />""" url
                | None -> ""
            [sprintf tCover opts.ProjectTitle (I18n.t I18n.K.Report.WovenBy) opts.Author (I18n.t I18n.K.Report.Date) d captureHtml (renderFooter 1)], 2
        | false -> [], 1

    let flowChartMaxW, flowChartMaxH =
        let allTrees = 
            markers |> List.choose (fun marker ->
                let s = Map.tryFind marker opts.LevelSections |> Option.defaultValue { FlowChart = true; BatchOverview = true; Variations = true; SelectedVariations = Set.ofList [0..23]; IsFilterExpanded = false }
                match s.FlowChart with
                | true -> 
                    match marker.StartsWith("N") with
                    | true ->
                        let nId = match Int32.TryParse(marker.Substring(1)) with true, v -> v | _ -> 1
                        Map.tryFind nId tree.Nests
                    | false ->
                        let lvl = match Int32.TryParse(marker.Substring(1)) with true, v -> v | _ -> 0
                        Map.tryFind lvl tree.Levels
                | false -> None
            )
        match allTrees.IsEmpty with
        | true -> None, None
        | false ->
            let bounds = allTrees |> List.map Visualization.calculateTreeBounds
            let mw = bounds |> List.map fst |> List.max
            let mh = bounds |> List.map snd |> List.max
            Some mw, Some mh

    let generateMarkerHtml (accHtml: string list, currentPage: int) marker =
        let section = 
            match Map.tryFind marker opts.LevelSections with
            | Some s -> s
            | None -> { FlowChart = true; BatchOverview = true; Variations = true; SelectedVariations = Set.ofList [0..23]; IsFilterExpanded = false }
        let batchInfo = batches.[marker]
        let baseLevel =
            match marker.StartsWith("N") with
            | true ->
                let nestId = match Int32.TryParse(marker.Substring(1)) with true, v -> v | _ -> 1
                match tree.Nests |> Map.tryFind nestId with | Some n -> n.Level | None -> 0
            | false ->
                match Int32.TryParse(marker.Substring(1)) with true, v -> v | _ -> 0
        let rankMap = computeBatchRankMap baseLevel batchInfo
        let maxW = match batchInfo.Length > 0 with | true -> Some (batchInfo |> Array.map (fun c -> c.w) |> Array.max) | false -> None
        let maxH = match batchInfo.Length > 0 with | true -> Some (batchInfo |> Array.map (fun c -> c.h) |> Array.max) | false -> None
        let title = getMarkerTitle marker

        let html1, page1 = 
            match section.FlowChart with
            | true ->
                let root = 
                    match marker.StartsWith("N") with
                    | true ->
                        let nId = match Int32.TryParse(marker.Substring(1)) with true, v -> v | _ -> 1
                        Map.tryFind nId tree.Nests |> Option.defaultValue tree.Levels.[0]
                    | false ->
                        let lvl = match Int32.TryParse(marker.Substring(1)) with true, v -> v | _ -> 0
                        Map.tryFind lvl tree.Levels |> Option.defaultValue tree.Levels.[0]
                let colorMap = 
                    match batchInfo.Length > 0 with 
                    | true -> 
                        batchInfo 
                        |> Array.collect (fun c -> c.shapes)
                        |> Array.map (fun s -> I18n.tLabel s.name, s.color)
                        |> Map.ofArray 
                    | false -> Map.empty
                let svg = renderFlowchartSvg root colorMap flowChartMaxW flowChartMaxH
                let res = sprintf tFlowChart (renderHeader (sprintf "%s — %s" (I18n.t I18n.K.Report.FlowChart) title) opts.ProjectTitle) svg (renderFooter currentPage)
                res :: accHtml, currentPage + 1
            | false -> accHtml, currentPage

        let orderedIndices =
            let limit = Math.Min(23, batchInfo.Length - 1)
            if limit < 0 then []
            elif sortByRank then
                [0 .. limit] |> List.sortBy (fun i -> rankMap |> Map.tryFind i |> Option.map fst |> Option.defaultValue (i + 1))
            else
                [0 .. limit]

        let html2, page2 = 
            match section.BatchOverview && batchInfo.Length > 0 with
            | true ->
                let chunks = orderedIndices |> List.chunkBySize 8
                let totalPages = chunks.Length
                
                let chunkHtmls, nextPg = 
                    chunks
                    |> List.mapi (fun pageIndex chunkIndices -> pageIndex, chunkIndices)
                    |> List.fold (fun (acc, pg) (pageIndex, chunkIndices) ->
                        let pageStr = match totalPages > 1 with | true -> sprintf " (%d/%d)" (pageIndex+1) totalPages | false -> ""
                        let grid1 = sprintf tBatchGrid1 (renderHeader (sprintf "%s — %s%s" (I18n.t I18n.K.Report.BatchOverview) title pageStr) opts.ProjectTitle)
                        
                        let cells = 
                            chunkIndices |> List.map (fun i ->
                                let conf = batchInfo.[i]
                                let svg = renderFloorPlanSvg conf.shapes conf.wtmkShapes conf.cxOuIl maxW maxH 7.5 200.0
                                let rankBadge =
                                    match Map.tryFind i rankMap with
                                    | Some (rank, score) ->
                                        let bg, fg = rankBadgeColors rank
                                        sprintf """<span style="padding: 1px 6px; border-radius: 8px; font-size: 8px; font-weight: 600; background: %s; color: %s;">#%d · %.1f</span>""" bg fg rank score
                                    | None -> ""
                                let cellLabel =
                                    sprintf """<div style="display: flex; align-items: center; justify-content: center; gap: 6px;"><span>%s [%s]</span>%s</div>"""
                                        (labelPhrase.[i].ToString()) conf.sqnName rankBadge
                                sprintf tBatchCell svg cellLabel
                            ) |> String.concat ""
                            
                        let chunkLegendItems =
                            chunkIndices
                            |> Seq.collect (fun i ->
                                batchInfo.[i].shapes
                                |> Array.choose (fun s ->
                                    let resolved = resolveLabel idToLabelMap s.name s.name
                                    let name = resolved.Trim()
                                    if String.IsNullOrWhiteSpace(name) then None
                                    else Some (name, s.color)))
                            |> Seq.distinctBy fst
                            |> Seq.sortBy fst
                        let batchLegendHtml = Graphics.renderLegendHtml chunkLegendItems
                        let grid2 = sprintf tBatchGrid2 batchLegendHtml (renderFooter pg)
                        (grid1 + cells + grid2) :: acc, pg + 1
                    ) (html1, page1)
                chunkHtmls, nextPg
            | false -> html1, page1

        let html3, page3 = 
            match section.Variations with
            | true ->
                orderedIndices
                |> List.filter (fun i -> section.SelectedVariations.Contains(i))
                |> List.fold (fun (acc, pg) i ->
                    let conf = batchInfo.[i]
                    let levelCxls = conf.cxCxl1
                    let levelShapes = conf.shapes
                    let svg = renderFloorPlanSvg levelShapes conf.wtmkShapes conf.cxOuIl maxW maxH 7.5 550.0
                    let cxlColorMap = Array.zip conf.cxCxl1 conf.cxClr1 |> Array.map (fun (c, clr) -> prpVlu c.Rfid, clr) |> Map.ofArray
                    let varMetrics = Mexel.analyzeLayout levelCxls conf.cxlAvl baseLevel
                    let varKpi = renderKpiStrip varMetrics
                    let areaTable = varKpi + renderAreaTable levelCxls conf.cxlAvl cxlColorMap baseLevel idToLabelMap
                    let adjMatrix = renderAdjacencyMatrix levelCxls cxlColorMap idToLabelMap
                    let varLegendItems =
                        levelShapes
                        |> Array.choose (fun s ->
                            let resolved = resolveLabel idToLabelMap s.name s.name
                            let name = resolved.Trim()
                            if String.IsNullOrWhiteSpace(name) then None
                            else Some (name, s.color))
                        |> Array.distinctBy fst
                        |> Array.sortBy fst
                    let varLegendHtml = Graphics.renderLegendHtml varLegendItems
                    let varTitle = sprintf "%s [%s] — %s" (labelPhrase.[i].ToString()) conf.sqnName title
                    let varSubtitle =
                        match Map.tryFind i rankMap with
                        | Some (rank, score) -> I18n.fmt I18n.K.Report.RankScoreFmt [| rank; batchInfo.Length; score |]
                        | None -> ""
                    let varHtml = sprintf tVariation (renderHeader varTitle varSubtitle) svg varLegendHtml areaTable (I18n.t I18n.K.Analyze.AdjMatrix) adjMatrix (renderFooter pg)
                    varHtml :: acc, pg + 1
                ) (html2, page2)
            | false -> html2, page2

        html3, page3

    let markerHtmls, _ = markers |> List.fold generateMarkerHtml (coverHtml, coverPage)
    
    let allHtmls = markerHtmls |> List.rev |> String.concat "\n"
    baseHtml + "\n" + allHtmls + "\n</body></html>\n"

// --- UI COMPONENTS ---

let private countWords (s: string) =
    if String.IsNullOrWhiteSpace s then 0
    else s.Split([| ' '; '\t'; '\n'; '\r' |], StringSplitOptions.RemoveEmptyEntries).Length

let viewReport (model: Model) dispatch =
    let opts = model.ReportOptions
    let updateOpts f = dispatch (UpdateReportOptions f)
    let enTitle = model.EnBaselineTitle |> Option.defaultValue opts.ProjectTitle
    let expWords = countWords enTitle
    let hasTitle = expWords >= 3 && enTitle.Trim().Length >= 8
    let hasAuthor = not (String.IsNullOrWhiteSpace opts.Author)
    let canGenerate = hasTitle && hasAuthor
    let markers = getOrderedMarkers model.Tree
    
    let renderToggleRow textLabel isChecked onChange =
        elt "label" {
            attr.``class`` "report-toggle-row"
            input {
                attr.``type`` "checkbox"
                attr.``checked`` isChecked
                on.change (fun _ -> onChange (not isChecked))
            }
            text textLabel
        }

    div {
        attr.``class`` "u-flex-col u-items-center u-gap-xl u-p-lg u-w-full u-max-w-800 fade-in"
        
        div {
            attr.``class`` "teach-intro-section"
            h2 { attr.``class`` "teach-intro-title"; text (I18n.t I18n.K.Report.Title) }
            p { 
                attr.``class`` "teach-intro-text"
                text (I18n.t I18n.K.Report.Subtitle)
            }
        }
        
        renderToggleRow (I18n.t I18n.K.Report.CoverPage) opts.IncludeCover (fun v -> updateOpts (fun o -> { o with IncludeCover = v }))
        
        if opts.IncludeCover then
            let isLocked = model.ViewLocked
            let noticeClass = if isLocked then "report-cover-notice locked" else "report-cover-notice unlocked"
            let msg = if isLocked then (I18n.t I18n.K.Report.CoverLocked) else (I18n.t I18n.K.Report.CoverUnlocked)

            div {
                attr.``class`` noticeClass
                if isLocked then
                    text msg
                else
                    a {
                        attr.style "color: inherit; text-decoration: underline; cursor: pointer;"
                        attr.title "Go to 3D panel to lock view"
                        on.click (fun _ -> dispatch (SetActivePanel ViewPanel))
                        text msg
                    }
            }

        forEach markers <| fun marker ->
            let isNest = marker.StartsWith("N")
            let s = match Map.tryFind marker opts.LevelSections with | Some sections -> sections | None -> { FlowChart = true; BatchOverview = true; Variations = true; SelectedVariations = Set.ofList [0..23]; IsFilterExpanded = false }
            div {
                attr.``class`` (if isNest then "hywe-card report-level-card is-nest" else "hywe-card report-level-card")
                div { attr.``class`` "report-level-header"; text (getMarkerTitle marker) }
                div {
                    attr.``class`` "report-section-toggles"
                    div {
                        attr.``class`` "report-toggle-group"
                        renderToggleRow (I18n.t I18n.K.Report.FlowChart) s.FlowChart (fun v -> updateOpts (fun o -> { o with LevelSections = Map.add marker { s with FlowChart = v } o.LevelSections }))
                        renderToggleRow (I18n.t I18n.K.Report.BatchGrid) s.BatchOverview (fun v -> updateOpts (fun o -> { o with LevelSections = Map.add marker { s with BatchOverview = v } o.LevelSections }))
                    }
                    div {
                        attr.``class`` "report-toggle-group with-action"
                        renderToggleRow (I18n.t I18n.K.Report.Variations) s.Variations (fun v -> updateOpts (fun o -> { o with LevelSections = Map.add marker { s with Variations = v } o.LevelSections }))
                        button {
                            attr.disabled (not s.Variations)
                            attr.``class`` "hywe-btn report-filter-toggle"
                            on.click (fun _ -> if s.Variations then updateOpts (fun o -> { o with LevelSections = Map.add marker { s with IsFilterExpanded = not s.IsFilterExpanded } o.LevelSections }))
                            text (if s.Variations && s.IsFilterExpanded then (I18n.t I18n.K.Report.FilterHide) else (I18n.t I18n.K.Report.FilterShow))
                        }
                    }
                }
                if s.Variations && s.IsFilterExpanded then
                    let lvlIdx =
                        if marker.StartsWith("N") then
                            let nestId = match Int32.TryParse(marker.Substring(1)) with true, v -> v | _ -> 1
                            match model.Tree.Nests |> Map.tryFind nestId with Some n -> n.Level | None -> 0
                        else
                            match Int32.TryParse(marker.Substring(1)) with true, v -> v | _ -> 0
                    let rawResults =
                        match Map.tryFind marker model.LayoutCache with
                        | Some arr -> arr |> Array.choose id
                        | None -> [||]
                    let rankMapOpt =
                        if rawResults.Length = 24 && model.BatchProgress = 24 then
                            rawResults
                            |> Array.map (TreeFilter.filterBatchConfig false model.Tree)
                            |> computeBatchRankMap lvlIdx
                            |> Some
                        else
                            None
                    let orderedIndices =
                        match model.SortBatchByScore, rankMapOpt with
                        | true, Some rm ->
                            [0..23] |> List.sortBy (fun i -> rm |> Map.tryFind i |> Option.map fst |> Option.defaultValue (i + 1))
                        | _ -> [0..23]
                    concat {
                        div {
                            attr.``class`` "variation-grid-controls"
                            button {
                                attr.``class`` "hywe-btn report-mini-btn"
                                on.click (fun _ -> updateOpts (fun o -> { o with LevelSections = Map.add marker { s with SelectedVariations = Set.ofList [0..23] } o.LevelSections }))
                                text (I18n.t I18n.K.Common.All)
                            }
                            button {
                                attr.``class`` "hywe-btn report-mini-btn"
                                on.click (fun _ -> updateOpts (fun o -> { o with LevelSections = Map.add marker { s with SelectedVariations = Set.empty } o.LevelSections }))
                                text (I18n.t I18n.K.Common.None)
                            }
                            match rankMapOpt with
                            | Some _ ->
                                button {
                                    attr.``class`` ("hywe-btn report-mini-btn" + (if model.SortBatchByScore then " active" else ""))
                                    attr.title "Toggle between sequence order and best rank order"
                                    on.click (fun _ -> dispatch ToggleBatchSort)
                                    text (if model.SortBatchByScore then (I18n.t I18n.K.Report.SortRank) else (I18n.t I18n.K.Report.SortSeq))
                                }
                            | None ->
                                button {
                                    attr.``class`` "hywe-btn report-mini-btn"
                                    attr.title "Compute all 24 variations to show ranks"
                                    on.click (fun _ -> dispatch ComputeBatchRanks)
                                    text (if model.IsHyweaving && model.BatchProgress > 0 && model.BatchProgress < 24 then $"Ranking ({model.BatchProgress}/24)" else (I18n.t I18n.K.Batch.RankBtn))
                                }
                        }
                        div {
                            attr.``class`` "variation-selection-grid"
                            forEach orderedIndices <| fun i ->
                                let isSelected = s.SelectedVariations.Contains(i)
                                let rankInfo = rankMapOpt |> Option.bind (Map.tryFind i)
                                div {
                                    attr.``class`` (if isSelected then "var-chip selected" else "var-chip")
                                    attr.title (match rankInfo with Some (r, sc) -> sprintf "%s · Rank #%d / 24 · Score %.0f" (labelPhrase.[i].ToString()) r sc | None -> labelPhrase.[i].ToString())
                                    on.click (fun _ ->
                                        let newSet = if isSelected then Set.remove i s.SelectedVariations else Set.add i s.SelectedVariations
                                        updateOpts (fun o -> { o with LevelSections = Map.add marker { s with SelectedVariations = newSet } o.LevelSections }))
                                    span { text (labelPhrase.[i].ToString()) }
                                    match rankInfo with
                                    | Some (r, _) ->
                                        let bg, fg =
                                            match r with
                                            | 1 -> "#fef3c7", "#92400e"
                                            | 2 | 3 -> "#e2e8f0", "#334155"
                                            | _ -> "transparent", "#94a3b8"
                                        span {
                                            attr.style $"margin-left: 4px; font-size: 9px; font-weight: {(if r <= 3 then 700 else 500)}; padding: 0 4px; border-radius: 6px; background: {bg}; color: {fg};"
                                            text $"#{r}"
                                        }
                                    | None -> empty()
                                }
                        }
                    }
            }

        let reportPages = buildPageManifest opts markers
        div {
            attr.``class`` "report-page-count"
            text (I18n.fmt I18n.K.Report.ReadyFmt [| reportPages.Length |])
        }
        
        if not canGenerate then
            let missing = [
                if not hasAuthor then I18n.t I18n.K.Report.MissingAuthor
                if not hasTitle then I18n.t I18n.K.Report.MissingName3
            ]
            div {
                attr.``class`` "report-warning"
                text (I18n.fmt I18n.K.Report.MissingFmt [| String.concat ", " missing |])
            }
        
        button {
            attr.``class`` ("hywe-btn hywe-btn-primary u-w-full u-max-w-800 u-mt-md" + (if model.IsGeneratingReport || not canGenerate then " disabled" else " active"))
            attr.title (if not canGenerate then "Please set Weave name (at least 3 words) and Woven by above" else "Generate Report (PDF)")
            attr.disabled (model.IsGeneratingReport || not canGenerate)
            on.click (fun _ -> dispatch GenerateReport)
            text (if model.IsGeneratingReport then (I18n.t I18n.K.Report.Generating) else (I18n.t I18n.K.Report.Generate))
        }
        
        if model.IsGeneratingReport then
            div {
                attr.``class`` "report-status"
                span { attr.``class`` "report-spinner" }
                text (I18n.t I18n.K.Report.Compiling)
            }
    }
