module Layout

open Bolero
open Bolero.Html
open Microsoft.JSInterop
open System
open ModelTypes
open Hywe.Core
open Hywe.Core.Hexel
open Hywe.Core.Coxel
open Hywe.Web
open Graphics
open PageElements

/// Point-in-polygon
let pointInPolygon 
    (px: float, py: float) 
    (poly: (float * float)[]) =
    let rec check i j acc =
        match i < poly.Length with
        | false -> acc
        | true ->
            let (xi, yi) = poly.[i]
            let (xj, yj) = poly.[j]
            
            let isIntersecting =
                match (yi > py, yj > py) with
                | (true, false) | (false, true) ->
                    let dy = yj - yi
                    if Math.Abs(dy) < 0.0001 then false
                    else 
                        px < (xj - xi) * (py - yi) / dy + xi
                | _ -> false
            check (i + 1) i (if isIntersecting then not acc else acc)
    
    match poly with
    | [||] -> false
    | _ -> check 0 (poly.Length - 1) false

/// Label position within coxel
let labelPosition 
    (poly: (float * float)[]) =
    match poly with
    | [||] -> 0.0, 0.0
    | [|p|] -> p
    | _ ->
        let cx, cy = polygonCentroid poly
        let avgx = poly |> Array.averageBy fst
        let avgy = poly |> Array.averageBy snd

        let rec inward (x, y) step =
            if pointInPolygon (x, y) poly then (x, y)
            else
                match step with
                | 0 -> (avgx, avgy)
                | _ -> inward ((x + avgx) / 2.0, (y + avgy) / 2.0) (step - 1)

        inward (cx, cy) 3

/// <summary> Nested Coxels SVG </summary>
/// <param name="cxl"> Array of coxels </param>
/// <param name="bdr"> Boundary polygons </param>
/// <param name="elv"> Elevation level </param>
/// <param name="clr"> Array of colors </param>
/// <param name="scl"> Scale factor </param>
/// <param name="svgId"> Optional id to assign to the SVG element </param>
/// <returns> Polygon Vertices </returns>

let private computeDensityFontPx (basePx: float) (centers: (float * float)[]) (idx: int) : float =
    let n = centers.Length
    if n <= 1 then basePx
    else
        let roomFactor = if n <= 6 then 1.0 else Math.Clamp(sqrt (8.0 / float n), 0.62, 1.0)
        let cx, cy = centers.[idx]
        let mutable minDist = Double.MaxValue
        for j = 0 to n - 1 do
            if j <> idx then
                let dx = fst centers.[j] - cx
                let dy = snd centers.[j] - cy
                let d = sqrt (dx * dx + dy * dy)
                if d < minDist then minDist <- d
        let localCap = if minDist = Double.MaxValue then basePx else max 6.5 (minDist * 0.24)
        max 6.5 (min (basePx * roomFactor) localCap)

let svgCoxels
    (cxl : Cxl[])
    (bdr : (int*int)[][])
    (wtmkCxls : Cxl[])
    (elv : int)
    (clr : string[])
    (scl : int)
    (strategy : Asxel.Strategy)
    (svgId : string option)
    (js : IJSRuntime option) = 
    
    match cxl with
    | [||] ->
        div {
            attr.style "display: flex; align-items: center; justify-content: center; min-height: 250px; width: 100%; pointer-events: none; user-select: none;"
            rawHtml """<svg width="160" height="160" viewBox="0 0 1200 1200" xmlns="http://www.w3.org/2000/svg"><path fill="#64748b" opacity="0.12" d="M 167 836 Q 167 850 179 857 L 279 915 Q 317 937 317 893 L 317 600 Q 317 575 342 575 L 500 575 Q 525 575 525 600 L 525 738 Q 525 788 575 788 L 748 788 Q 841 788 760 834 L 488 992 Q 450 1013 488 1035 L 588 1093 Q 600 1100 613 1093 L 1021 857 Q 1033 850 1033 364 Q 1033 350 1021 343 L 921 285 Q 883 263 883 307 L 883 613 Q 883 638 858 638 L 700 638 Q 675 638 675 613 L 675 450 Q 675 425 650 425 L 430 425 Q 337 425 418 378 L 713 208 Q 750 187 713 165 L 613 104 Q 600 100 588 104 L 179 343 Q 167 350 167 364 L 167 836 Z"/></svg>"""
        }
    | _ ->
        let padd = float (5*scl)
        let projectLoop (s: Sqn) (pts: (int * int)[]) =
            pts |> Array.map (fun (x, y) ->
                let (cx, cy) = svgToCartesian s (float x * 0.5, float y * 0.5)
                cx * float scl, cy * float scl)

        // Direct 2x lattice -> Cartesian mapping (no modulo shear) for discrete Asxel cells/dissolved loops
        let projectLattice2x (pts: (int * int)[]) =
            pts |> Array.map (fun (x, y) ->
                float x * 0.5 * float scl, float y * 0.5 * float scl)

        let projectStrategyLoop (s: Sqn) (pts: (int * int)[]) =
            if strategy.Id = Asxel.perimeterLoops.Id then
                projectLoop s pts
            else
                projectLattice2x pts

        // Assemble coxels via the active Asxel decomposition strategy
        let assemblies = Asxel.assembleAll strategy elv cxl
        let crd1 =
            assemblies
            |> Array.map (fun asm ->
                asm.Elements
                |> Array.choose (function
                    | Asxel.LoopSet loops ->
                        let proj = loops |> Array.map (projectStrategyLoop asm.Coxel.Seqn) |> Array.filter (fun p -> p.Length >= 3)
                        if proj.Length = 0 then None else Some (false, proj)
                    | Asxel.Cell(_, _, verts) ->
                        let proj = projectLattice2x verts
                        if proj.Length < 3 then None else Some (true, [| proj |])))

        // --- Coordinate Transformation & Offsetting ---
        let fallbackSqn = Hexel.VRCCNE 
        let activeSqn = 
            cxl 
            |> Array.tryFind (fun c -> let (_, _, z) = hxlCrd c.Base in z = elv)
            |> Option.map (fun c -> c.Seqn)
            |> Option.orElse (cxl |> Array.tryHead |> Option.map (fun c -> c.Seqn))
            |> Option.orElse (wtmkCxls |> Array.tryHead |> Option.map (fun c -> c.Seqn))
            |> Option.defaultValue fallbackSqn

        // Calculate scaled boundary points to include in bounds
        let bdrPoints = 
            bdr |> Array.collect (fun pts ->
                pts |> Array.map (fun (x, y) -> 
                    let (cx, cy) = toCartesian activeSqn (x, y)
                    cx * float scl, cy * float scl)
            )

        // Watermark silhouettes (always perimeter loops)
        let wtmkCrd1 =
            Asxel.assembleAll Asxel.perimeterLoops elv wtmkCxls
            |> Array.map (fun asm ->
                asm.Elements
                |> Array.collect (function
                    | Asxel.LoopSet loops -> loops |> Array.map (projectLoop asm.Coxel.Seqn)
                    | Asxel.Cell(_, _, verts) -> [| projectLoop asm.Coxel.Seqn verts |])
                |> Array.filter (fun p -> p.Length >= 3))

        // Calculate global shifts to normalize the layout within the SVG viewport
        let coxelAllPts = crd1 |> Array.collect (Array.collect (snd >> Array.concat))
        let allPoints = Array.concat [| coxelAllPts; wtmkCrd1 |> Array.collect Array.concat; bdrPoints |]
        match allPoints with
        | [||] -> div { attr.style "padding: 20px; color: #888;"; text (I18n.t I18n.K.Common.BaseUnavailable) }
        | _ ->
            let minX1 = fst (Array.minBy fst allPoints)
            let maxX1 = fst (Array.maxBy fst allPoints)
            let minY1 = snd (Array.minBy snd allPoints)
            let maxY1 = snd (Array.maxBy snd allPoints)
            
            // Shift points into the positive coordinate space with padding
            let shfX = (-1.0 * minX1) + padd
            let shfY = (-1.0 * minY1) + padd
        
            // Transform all vertices into positive viewport space
            let crd2 =
                crd1
                |> Array.map (Array.map (fun (isCell, loops) ->
                    isCell, loops |> Array.map (Array.map (fun (a, b) -> float a + shfX, float b + shfY))))
            let wtmkCrd2 = wtmkCrd1 |> Array.map (Array.map (Array.map (fun (a,b) -> float a+shfX, float b+shfY)))
            
            let wdt = int ((maxX1 - minX1)+(padd*2.0)+15.0)
            let hgt = int ((maxY1 - minY1)+(padd*1.0)+0.0)

            let clientW =
                match js with
                | Some runtime ->
                    try
                        match box runtime with
                        | :? Microsoft.JSInterop.IJSInProcessRuntime as inProc ->
                            let cw = inProc.Invoke<float>("getSvgWidth", svgId |> Option.defaultValue "layout-svg-output")
                            if cw > 0.0 then cw else 800.0
                        | _ -> 800.0
                    with _ -> 800.0
                | None -> 800.0

            // Responsive scale factor to guarantee consistent readable text size on screen
            let svgScale = float wdt / max 200.0 clientW
            let baseFontPx = max 10.0 (13.0 * svgScale)
            let roomDensity = if cxl.Length <= 6 then 1.0 else Math.Clamp(sqrt (8.0 / float cxl.Length), 0.62, 1.0)
            let dotRadius = sprintf "%.1f" (max 2.5 (4.5 * svgScale * roomDensity))
            let baseYOffset = max 7.0 (9.0 * svgScale)
            
            // Labels
            let lPs = Array.map(fun a -> 
                                        let gx, gy = cxlCnt a
                                        let x, y = toCartesian a.Seqn (gx, gy)
                                        (x * float scl) + shfX, (y * float scl) + shfY) cxl
            let lbl = Array.map2 (fun a b -> (I18n.tLabel (prpVlu a.Name)),b) cxl lPs

            svg {
                "viewBox" => $"0 0 {wdt} {hgt}"
                "width" => string wdt
                "height" => string hgt
                attr.``style`` "display: block; width: 100%; height: auto;"
                attr.id (svgId |> Option.defaultValue "")

                // Watermark Cells
                for loops in wtmkCrd2 do
                    match loops with
                    | [||] -> ()
                    | [| outer |] ->
                        plgn()
                            .pt(pointsToSvg outer)
                            .cl("#DDDDDD")
                            .st("#AAAAAA")
                            .sw("1")
                            .op("0.3")
                            .Elt()
                    | _ ->
                        plgnPath()
                            .d(loopsToSvgPath loops)
                            .cl("#DDDDDD")
                            .st("#AAAAAA")
                            .sw("1")
                            .op("0.3")
                            .Elt()

                let prp = Array.zip crd2 clr
                for (elements, color) in prp do
                    for (isCell, loops) in elements do
                        match loops with
                        | [||] -> ()
                        | [| outer |] ->
                            let strokeColor = if isCell then "rgba(255,255,255,0.75)" else "rgba(255,255,255,0.85)"
                            let strokeWidth = if isCell then "0.8" else "0.6"
                            plgn()
                                .pt(pointsToSvg outer)
                                .cl(color)
                                .st(strokeColor)
                                .sw(strokeWidth)
                                .op("0.75")
                                .Elt()
                        | _ ->
                            plgnPath()
                                .d(loopsToSvgPath loops)
                                .cl(color)
                                .st("rgba(255,255,255,0.85)")
                                .sw("0.6")
                                .op("0.75")
                                .Elt()

                // Boundary Outlines
                for boundary in bdr do
                    let xy =
                        boundary
                        |> Array.map (fun (x, y) -> 
                            let fallbackSqn = Hexel.VRCCNE 
                            let activeSqn = 
                                cxl 
                                |> Array.tryFind (fun c -> let (_, _, z) = hxlCrd c.Base in z = elv)
                                |> Option.map (fun c -> c.Seqn)
                                |> Option.defaultValue (if Array.isEmpty cxl then fallbackSqn else (Array.head cxl).Seqn)
                            let (cx, cy) = toCartesian activeSqn (x, y)
                            [| (cx * float scl) + shfX; (cy * float scl) + shfY |])
                        |> Array.concat
                        |> Array.map string
                        |> String.concat ","

                    // Draw boundary outline in contrasting color
                    plgn()
                        .pt(xy)
                        .st("#000000")
                        .cl("none")
                        .sw("2")
                        .op("0.1")
                        .Elt()

                let prp = Array.map2 (fun (crd, col) lblItem -> crd, col, lblItem) (Array.zip crd2 clr) lbl
                let centers = lbl |> Array.map snd

                for i, (elements, color, (fullName, (lx, ly))) in prp |> Array.indexed do
                    let x, y =
                        match elements with
                        | [||] -> -10.0, -10.0
                        | _ -> (lx, ly)

                    let lines = wrapLabelLines 12 fullName
                    let fontPx = computeDensityFontPx baseFontPx centers i
                    let roomYOffset = max 4.5 (baseYOffset * (fontPx / baseFontPx))
                    let lineStep = fontPx * 1.15
                    let topY = (y - roomYOffset) - (float (lines.Length - 1) * lineStep)

                    elt "text" {
                        "x" => $"{x}"
                        "y" => sprintf "%.1f" topY
                        "font-weight" => (if i = 0 then "700" else "400")
                        "fill" => (if i = 0 then "#333333" else "#666666")
                        "font-size" => sprintf "%.1fpx" fontPx
                        "font-family" => "Outfit, system-ui, sans-serif"
                        "text-anchor" => "middle"
                        "style" => "pointer-events: none;"
                        for li, ln in lines |> List.indexed do
                            elt "tspan" {
                                "x" => $"{x}"
                                "dy" => (if li = 0 then "0" else "1.15em")
                                text ln
                            }
                    }

                    crCl()
                        .cx($"{x}")
                        .cy($"{y}")
                        .cr(dotRadius)
                        .cl(color)
                        .Elt()
            
            }

let private escapeXml (str: string) =
    match str with
    | null | "" -> ""
    | s ->
        s.Replace("&", "&amp;")
         .Replace("<", "&lt;")
         .Replace(">", "&gt;")
         .Replace("\"", "&quot;")
         .Replace("'", "&apos;")

let private buildBatchStrategyShapes (strategy: Asxel.Strategy) (activeLevel: int) (cfg: BatchConfgrtns) =
    let useRawLattice = strategy.Id <> Asxel.perimeterLoops.Id
    let projectBatchLoop (s: Sqn) (pts: (int * int)[]) =
        pts |> Array.map (fun (x, y) ->
            if useRawLattice then
                float x * 0.5, float y * 0.5
            else
                svgToCartesian s (float x * 0.5, float y * 0.5))

    if not useRawLattice || Array.isEmpty cfg.cxCxl1 then
        cfg.shapes
        |> Array.map (fun s ->
            let pts = s.points |> Array.chunkBySize 2 |> Array.map (fun p -> p.[0], p.[1])
            {| color = s.color; name = s.name; loops = (if pts.Length >= 3 then [| pts |] else [||]); lx = s.lx; ly = s.ly |})
    else
        let asms = Asxel.assembleAll strategy activeLevel cfg.cxCxl1
        let rawLoops =
            asms
            |> Array.map (fun asm ->
                asm.Elements
                |> Array.collect (function
                    | Asxel.LoopSet ls -> ls
                    | Asxel.Cell(_, _, v) -> [| v |])
                |> Array.map (projectBatchLoop asm.Coxel.Seqn)
                |> Array.filter (fun p -> p.Length >= 3))
        let flat = rawLoops |> Array.collect Array.concat
        if flat.Length = 0 then [||]
        else
            let minX = flat |> Array.map fst |> Array.min
            let minY = flat |> Array.map snd |> Array.min
            rawLoops
            |> Array.mapi (fun i loops ->
                let shifted = loops |> Array.map (Array.map (fun (px, py) -> px - minX, py - minY))
                let clr = cfg.cxClr1 |> Array.tryItem i |> Option.defaultValue "#cbd5e1"
                let nm = cfg.cxCxl1 |> Array.tryItem i |> Option.map (fun c -> I18n.tLabel (prpVlu c.Name)) |> Option.defaultValue ""
                let lx, ly =
                    match Array.tryHead shifted with
                    | Some outer -> labelPosition outer
                    | None -> 0.0, 0.0
                {| color = clr; name = nm; loops = shifted; lx = lx; ly = ly |})

let generateSvgFromBatchConfig (strategy: Asxel.Strategy) (activeLevel: int) (cfg: BatchConfgrtns) (scl: float) =
    let shapes = buildBatchStrategyShapes strategy activeLevel cfg
    let allShapePts = shapes |> Array.collect (fun s -> s.loops |> Array.concat)
    let effW, effH =
        if allShapePts.Length = 0 then cfg.w, cfg.h
        else
            let maxX = allShapePts |> Array.map fst |> Array.max
            let maxY = allShapePts |> Array.map snd |> Array.max
            max cfg.w maxX, max cfg.h maxY
    let padd = 5.0 * scl
    let wdt = int (effW * scl + padd * 2.0 + 15.0)
    let hgt = int (effH * scl + padd * 1.0)
    
    let sb = System.Text.StringBuilder()
    let append (s: string) = sb.Append(s) |> ignore

    append $"""<?xml version="1.0" standalone="no"?>
<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {wdt} {hgt}" width="{wdt}" height="{hgt}">
"""
    
    // Boundary Outlines
    let sqn = match parseSqn cfg.sqnName with | Some s -> s | None -> Hexel.VRCCNE
    for poly in cfg.cxOuIl do
        let xy = 
            poly 
            |> Array.map (fun (x,y) -> svgToCartesian sqn (float x, float y))
            |> Array.map (fun (x,y) -> $"{x * scl + padd},{y * scl + padd}")
            |> String.concat " "
        append $"""    <polygon points="{xy}" fill="none" stroke="#000000" stroke-width="2" opacity="0.1" />
"""

    // Watermark Shapes
    match cfg.wtmkShapes with
    | Some wShapes ->
        for s in wShapes do
            if not (Array.isEmpty s.points) then
                let xy = 
                    s.points 
                    |> Array.chunkBySize 2 
                    |> Array.map (fun p -> $"{p.[0] * scl + padd},{p.[1] * scl + padd}") 
                    |> String.concat " "
                append $"""    <polygon points="{xy}" fill="#DDDDDD" stroke="#AAAAAA" stroke-width="0.1" opacity="0.3" />
"""
    | None -> ()

    let svgScale = float wdt / 800.0
    let baseFontPx = max 10.0 (13.0 * svgScale)
    let roomDensity = if shapes.Length <= 6 then 1.0 else Math.Clamp(sqrt (8.0 / float shapes.Length), 0.62, 1.0)
    let dotRadius = sprintf "%.1f" (max 2.5 (4.5 * svgScale * roomDensity))
    let baseYOffset = max 7.0 (9.0 * svgScale)
    let centers = shapes |> Array.map (fun s -> s.lx * scl + padd, s.ly * scl + padd)

    // Shapes
    for i, s in shapes |> Array.indexed do
        if not (Array.isEmpty s.loops) then
            let scaledLoops =
                s.loops |> Array.map (Array.map (fun (px, py) -> px * scl + padd, py * scl + padd))
            match scaledLoops with
            | [| outer |] ->
                let xy = outer |> Array.map (fun (px, py) -> $"{px},{py}") |> String.concat " "
                append $"""    <polygon points="{xy}" fill="{s.color}" stroke="rgba(255,255,255,0.85)" stroke-width="0.6" stroke-linejoin="round" opacity="0.75" />
"""
            | ls ->
                let d = loopsToSvgPath ls
                append $"""    <path d="{d}" fill="{s.color}" fill-rule="evenodd" stroke="rgba(255,255,255,0.85)" stroke-width="0.6" stroke-linejoin="round" opacity="0.75" />
"""
            // Labels
            let tx = s.lx * scl + padd
            let ty = s.ly * scl + padd
            let lines = wrapLabelLines 12 (I18n.tLabel s.name)
            let fontPx = computeDensityFontPx baseFontPx centers i
            let roomYOffset = max 4.5 (baseYOffset * (fontPx / baseFontPx))
            let lineStep = fontPx * 1.15
            let topY = (ty - roomYOffset) - (float (lines.Length - 1) * lineStep)
            let fw = if i = 0 then "700" else "400"
            let fl = if i = 0 then "#333333" else "#666666"
            let tspans =
                lines
                |> List.mapi (fun li ln ->
                    let dy = if li = 0 then "0" else "1.15em"
                    $"""<tspan x="{tx}" dy="{dy}">{escapeXml ln}</tspan>""")
                |> String.concat ""
            append $"""    <text x="{tx}" y="{topY:F1}" font-weight="{fw}" fill="{fl}" font-size="{fontPx:F1}px" font-family="Outfit, system-ui, sans-serif" text-anchor="middle" style="pointer-events: none;">{tspans}</text>
"""
            append $"""    <circle cx="{tx}" cy="{ty}" r="{dotRadius}" fill="{s.color}" />
"""
    
    append "</svg>"
    sb.ToString()

/// Extracts high-fidelity coordinates for Geometry generation
let getStaticGeometry (cxl: Cxl[]) (colors: string[]) (elv: int) (scl: int) =
    let coords =
        Asxel.assembleAll Asxel.perimeterLoops elv cxl
        |> Array.map (fun asm ->
            asm.Elements
            |> Array.collect (function
                | Asxel.LoopSet loops -> loops |> Array.tryHead |> Option.toArray
                | Asxel.Cell(_, _, verts) -> [| verts |])
            |> Array.tryHead
            |> Option.defaultValue [||]
            |> Array.map (fun (x, y) ->
                let (cx, cy) = svgToCartesian asm.Coxel.Seqn (float x * 0.5, float y * 0.5)
                cx * float scl, cy * float scl))
    
    // Safety check for empty geometry to prevent crash in Array.minBy
    let flattened = Array.concat coords
    match flattened.Length with
    | 0 -> 
        {| shapes = [||]; w = 1.0; h = 1.0 |}
    | _ ->
        let minX = fst (Array.minBy fst flattened)
        let maxX = fst (Array.maxBy fst flattened)
        let minY = snd (Array.minBy snd flattened)
        let maxY = snd (Array.maxBy snd flattened)
        
        let currentWidth = float (maxX - minX)
        let currentHeight = float (maxY - minY)
        
        // Prevent index errors by taking the minimum length of all input arrays
        let len = 
            [| coords.Length; cxl.Length; colors.Length |] 
            |> Array.min
        
        let shapes = 
            [| 0 .. len - 1 |] 
            |> Array.map (fun i ->
                try
                    let pts = coords.[i]
                    let label = cxl.[i]
                    
                    let lx, ly = labelPosition pts
                    
                    {|
                        color = colors.[i]
                        points = pts |> Array.collect (fun (px, py) -> [| px - minX; py - minY |])
                        name = I18n.tLabel (prpVlu label.Name)
                        lx = lx - minX
                        ly = ly - minY
                    |}
                with _ ->
                    {| points = [||]; name = ""; color = "rgba(0,0,0,0)"; lx = 0.0; ly = 0.0 |}
            )

        {| shapes = shapes; w = currentWidth; h = currentHeight |}

let alternateConfigurations 
    (isTutorial: bool)
    (strategy: Asxel.Strategy)
    (configs: BatchConfgrtns[]) 
    (selectedIndex: int option) 
    (activeLevel: int)
    (sortByScore: bool)
    (onTap: int -> Message)
    (dispatch: Message -> unit)
    (onClose: unit -> unit)
    (js: IJSRuntime)
    (meta: ExportMetadata): Node =
    
    // 1. GRID CONSTANTS
    let totalItems = configs.Length
    let cols = 4 
    let rows = (totalItems + cols - 1) / cols
    let cellW, cellH = 200.0, 240.0 
    let svgPadding = 20.0 

    // Re-assemble each configuration's shapes using the active Asxel strategy
    let strategyShapesByIdx = configs |> Array.map (buildBatchStrategyShapes strategy activeLevel)
    
    // 2. SCALE MATH (per-configuration bounding box so every layout centers cleanly above its label)
    let getBoundsBox (idx: int) (c: BatchConfgrtns) =
        let sqn = 
            match parseSqn c.sqnName with
            | Some s -> s
            | None -> Hexel.VRCCNE
        
        // Include both shape points and boundary points
        let allPts = 
            strategyShapesByIdx.[idx] |> Array.collect (fun s -> s.loops |> Array.concat)
        
        let bdrPts = 
            c.cxOuIl |> Array.collect (fun poly -> 
                poly |> Array.map (fun (x, y) -> svgToCartesian sqn (float x, float y)))
        
        let wtmkPts = 
            match c.wtmkShapes with
            | Some ws -> ws |> Array.collect (fun s -> s.points |> Array.chunkBySize 2 |> Array.map (fun p -> p.[0], p.[1]))
            | None -> [||]

        let combined = Array.concat [| allPts; bdrPts; wtmkPts |]
        if combined.Length = 0 then 0.0, 1.0, 0.0, 1.0
        else
            let minX = combined |> Array.map fst |> Array.min
            let maxX = combined |> Array.map fst |> Array.max
            let minY = combined |> Array.map snd |> Array.min
            let maxY = combined |> Array.map snd |> Array.max
            minX, maxX, minY, maxY

    let allBoxes = configs |> Array.mapi getBoundsBox
    let maxW = if allBoxes.Length > 0 then allBoxes |> Array.map (fun (x0, x1, _, _) -> x1 - x0) |> Array.max |> max 1.0 else 1.0
    let maxH = if allBoxes.Length > 0 then allBoxes |> Array.map (fun (_, _, y0, y1) -> y1 - y0) |> Array.max |> max 1.0 else 1.0
    let shapeZoneH = cellH - 48.0
    let scale = Math.Min(((cellW - 24.0) * 0.88) / maxW, ((shapeZoneH - 12.0) * 0.88) / maxH)

    // 3. CANVAS & LEGEND MATH
    let totalWidth = (float cols * cellW)
    let headerHeight = 60.0 
    let borderColor = "#444"

    let uniqueShapes = 
        match configs.Length with
        | 0 -> [||]
        | _ -> configs.[0].shapes |> Array.filter (fun s -> not (Array.isEmpty s.points)) |> Array.distinctBy (fun s -> s.name)

    let totalHeight = (float rows * cellH) + headerHeight + 25.0

    let totalVbW = totalWidth + (svgPadding * 2.0)
    let clientW =
        try
            match box js with
            | :? Microsoft.JSInterop.IJSInProcessRuntime as inProc ->
                let cw = inProc.Invoke<float>("getSvgWidth", "variation-svg-output")
                if cw > 0.0 then cw else 840.0
            | _ -> 840.0
        with _ -> 840.0

    let gridScale = totalVbW / max 200.0 clientW
    let cellFontSize = sprintf "%.1fpx" (max 9.0 (12.0 * gridScale))
    let cellCircleR = sprintf "%.1f" (max 3.5 (4.5 * gridScale))
    let cellTextYOffset = max 6.0 (8.5 * gridScale)
    let permFontSize = sprintf "%.1fpx" (max 8.0 (9.5 * gridScale))
    let permLabelOffset = max 7.0 (10.0 * gridScale)

    div {
        attr.id "pdf-export-container"
        attr.style "background: #ffffff; padding: 0px 40px; width: 100%; display: flex; flex-direction: column; align-items: center;"
        

        svg {
            attr.id "variation-svg-output"
            "viewBox" => $"{ -svgPadding } { -headerHeight } { totalWidth + (svgPadding * 2.0) } { totalHeight }"
            attr.style "display: block; width: 100%; height: auto; background: #ffffff;"
            
            // --- BACKGROUND CATCHER (Click Outside) ---
            elt "rect" {
                "x" => -svgPadding; "y" => -headerHeight
                "width" => totalWidth + (svgPadding * 2.0); "height" => totalHeight
                "fill" => "white"; "fill-opacity" => "0.01"
                on.click (fun _ -> dispatch (onTap -1))
            }

            // --- HEADER (Fixed Interpolation) ---
            let labelPhrase = "alternATE◦CONFIGURATions"
            let restrictedWidth = totalWidth * 0.7 
            let horizontalOffset = (totalWidth - restrictedWidth) / 2.0
            let charSpacing = restrictedWidth / float (labelPhrase.Length + 1)

            for i in 0 .. labelPhrase.Length - 1 do
                elt "text" {
                    "x" => (horizontalOffset + (charSpacing * float (i + 1)))
                    "y" => (-headerHeight / 1.5)
    
                    // Correct way to pass the string as an Attr
                    attr.style $"font-family: 'Outfit', system-ui, sans-serif; font-size: 22px; fill: {borderColor}; text-anchor: middle; font-weight: normal; dominant-baseline: hanging;"
    
                    text (labelPhrase.[i].ToString())
                }

            // --- THE GRID ---
            let scoredItems =
                configs
                |> Array.mapi (fun origIdx cfg ->
                    let metrics = Mexel.analyzeLayout cfg.cxCxl1 cfg.cxlAvl activeLevel
                    let score = Mexel.scoreLayout Mexel.defaultScoringWeights metrics cfg.cxCxl1
                    origIdx, cfg, score)

            let rankByOrigIdx =
                scoredItems
                |> Array.sortByDescending (fun (_, _, s) -> s.Total)
                |> Array.mapi (fun rankIdx (origIdx, _, _) -> origIdx, rankIdx + 1)
                |> Map.ofArray

            let displayItems =
                if sortByScore then
                    scoredItems |> Array.sortByDescending (fun (_, _, s) -> s.Total)
                else
                    scoredItems

            for pos in 0 .. (displayItems.Length - 1) do
                let origIdx, cfg, itemScore = displayItems.[pos]
                let rank = rankByOrigIdx |> Map.tryFind origIdx |> Option.defaultValue (pos + 1)
                let sqn = match parseSqn cfg.sqnName with | Some s -> s | None -> Hexel.VRCCNE
                let col, row = pos % cols, pos / cols
                let cMinX, cMaxX, cMinY, cMaxY = if origIdx < allBoxes.Length then allBoxes.[origIdx] else 0.0, 1.0, 0.0, 1.0
                let ox = (float col * cellW) + (cellW / 2.0) - (((cMinX + cMaxX) / 2.0) * scale)
                let oy = (float row * cellH) + 6.0 + (shapeZoneH / 2.0) - (((cMinY + cMaxY) / 2.0) * scale)
                let isSelected = selectedIndex = Some origIdx

                let staggerDelay = sprintf "%dms" (pos * 45)

                elt "g" {
                    attr.``class`` (if isTutorial then "batch-card-cascade" else "")
                    attr.style (if isTutorial then $"animation-delay: {staggerDelay}; transform-box: fill-box; transform-origin: center;" else "")

                    // Subtle card frame per variation
                    elt "rect" {
                        "x" => sprintf "%.1f" (float col * cellW + 6.0)
                        "y" => sprintf "%.1f" (float row * cellH + 6.0)
                        "width" => sprintf "%.1f" (cellW - 12.0)
                        "height" => sprintf "%.1f" (cellH - 12.0)
                        "rx" => "8"
                        "fill" => (if isSelected then "#f8fafc" else "#fcfcfd")
                        "stroke" => (if isSelected then "#94a3b8" elif rank = 1 then "#fde68a" else "#eef0f3")
                        "stroke-width" => (if isSelected then "1.3" else "0.9")
                    }

                    // 1. BOUNDARY
                    for poly in cfg.cxOuIl do
                        let xy = poly 
                                 |> Array.map (fun (x,y) -> svgToCartesian sqn (float x, float y))
                                 |> Array.map (fun (x,y) -> $"{ox + x * scale},{oy + y * scale}")
                                 |> String.concat " "
                        plgn().pt(xy).cl("none").st("#000000").sw("0.5").op("0.3").Elt()

                    // 1.5 WATERMARKS
                    match cfg.wtmkShapes with
                    | Some ws ->
                        for s in ws do
                            if not (Array.isEmpty s.points) then
                                let xy = s.points 
                                         |> Array.chunkBySize 2 
                                         |> Array.map (fun p -> $"{ox + p.[0] * scale},{oy + p.[1] * scale}") 
                                         |> String.concat " "
                                plgn().pt(xy).cl("#DDDDDD").st("#AAAAAA").sw("1").op("0.3").Elt()
                    | None -> ()

                    // 2. SHAPES
                    for j, s in strategyShapesByIdx.[origIdx] |> Array.indexed do
                        // Filter: Only show if shape has at least one loop
                        if not (Array.isEmpty s.loops) then
                            let scaledLoops =
                                s.loops |> Array.map (Array.map (fun (px, py) -> ox + px * scale, oy + py * scale))
            
                            elt "g" { 
                                on.click (fun _ -> dispatch (onTap origIdx))
                                "onclick:stopPropagation" => true
                    
                                attr.style "cursor: pointer;"
                                match scaledLoops with
                                | [| outer |] ->
                                    plgn().pt(pointsToSvg outer).cl(s.color).st("rgba(255,255,255,0.85)").sw("0.5").op("0.8").Elt()
                                | ls ->
                                    plgnPath().d(loopsToSvgPath ls).cl(s.color).st("rgba(255,255,255,0.85)").sw("0.5").op("0.8").Elt()

                                // Temporary Labels
                                if isSelected then
                                    let tx = ox + (s.lx * scale)
                                    let ty = oy + (s.ly * scale)
                                    let lines = wrapLabelLines 10 (I18n.tLabel s.name)
                                    let cellFontPx = max 9.0 (12.0 * gridScale)
                                    let topY = (ty - cellTextYOffset) - (float (lines.Length - 1) * cellFontPx * 1.15)

                                    elt "text" {
                                        "x" => $"{tx}"
                                        "y" => sprintf "%.1f" topY
                                        "font-weight" => (if j = 0 then "700" else "400")
                                        "fill" => (if j = 0 then "#333333" else "#666666")
                                        "font-size" => cellFontSize
                                        "font-family" => "Outfit, system-ui, sans-serif"
                                        "text-anchor" => "middle"
                                        "style" => "pointer-events: none;"
                                        for li, ln in lines |> List.indexed do
                                            elt "tspan" {
                                                "x" => $"{tx}"
                                                "dy" => (if li = 0 then "0" else "1.15em")
                                                text ln
                                            }
                                    }

                                    crCl()
                                        .cx($"{tx}")
                                        .cy($"{ty}")
                                        .cr(cellCircleR)
                                        .cl(s.color)
                                        .Elt()
                            }

                    // Permanent label & Rank/Score badge composed cleanly below the shape zone
                    let cellCenterX = (float col * cellW) + (cellW / 2.0)
                    let labelY = (float row * cellH) + cellH - 31.0
                    let letter = if origIdx < labelPhrase.Length then string labelPhrase.[origIdx] else ""
                    elt "text" {
                        "x" => sprintf "%.1f" cellCenterX
                        "y" => sprintf "%.1f" labelY
                        "text-anchor" => "middle"
                        "dominant-baseline" => "central"
                        "font-family" => "Outfit, system-ui, sans-serif"
                        "font-size" => "8.5"
                        "font-weight" => "500"
                        "letter-spacing" => "0.3px"
                        "fill" => "#64748b"
                        text $"{letter} [{cfg.sqnName}]"
                    }

                    // Clickable Rank / Score badge centered directly below the label
                    let badgeX = cellCenterX
                    let badgeY = (float row * cellH) + cellH - 16.0
                    let scoreText = sprintf "#%d · %.1f" rank itemScore.Total
                    let badgeBg, badgeFg =
                        match rank with
                        | 1 -> "#fef3c7", "#92400e"
                        | 2 | 3 -> "#e2e8f0", "#334155"
                        | _ -> "#f1f5f9", "#64748b"
                    elt "g" {
                        attr.style "cursor: pointer;"
                        "onclick:stopPropagation" => true
                        on.click (fun _ -> dispatch (SelectBatchVariation origIdx))
                        elt "title" { text (sprintf "Open %s in Layout (Rank #%d, Score %.1f)" cfg.sqnName rank itemScore.Total) }
                        elt "rect" {
                            "x" => sprintf "%.1f" (badgeX - 24.0)
                            "y" => sprintf "%.1f" (badgeY - 7.5)
                            "width" => "48"
                            "height" => "15"
                            "rx" => "7.5"
                            "fill" => badgeBg
                        }
                        elt "text" {
                            "x" => sprintf "%.1f" badgeX
                            "y" => sprintf "%.1f" badgeY
                            "text-anchor" => "middle"
                            "dominant-baseline" => "central"
                            "font-family" => "Outfit, system-ui, sans-serif"
                            "font-size" => (if rank <= 3 then "8.5" else "8")
                            "font-weight" => (if rank <= 3 then "700" else "600")
                            "fill" => badgeFg
                            text scoreText
                        }
                    }
                }

        }

        // --- UNIFIED LEGEND ---
        let batchLegendItems = uniqueShapes |> Array.map (fun s -> I18n.tLabel s.name, s.color)
        viewLegend batchLegendItems
    }
