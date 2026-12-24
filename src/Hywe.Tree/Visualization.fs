/// <summary>
/// Tree visualization layout, geometric bounds calculation, and standalone SVG generation.
/// </summary>
module Visualization

open System
open System.Text

/// <summary>
/// SVG graphic primitives for rendering tree nodes, connecting lines, and text labels.
/// </summary>
type VisualElement =
    | VLine of x1: float * y1: float * x2: float * y2: float * st: string
    | VPolygon of pts: string * fl: string * st: string * sw: string
    | VText of x: float * y: float * sz: int * ta: string * fl: string * nm: string


let private wrapLabelLines (name: string) : string[] =
    if String.IsNullOrWhiteSpace name || name.Length <= 11 then
        [| name |]
    else
        // Insert split points at spaces or CamelCase boundaries
        let sb = StringBuilder()
        for i = 0 to name.Length - 1 do
            let ch = name.[i]
            if i > 0 && Char.IsUpper ch && (Char.IsLower name.[i - 1] || (i + 1 < name.Length && Char.IsLower name.[i + 1])) then
                sb.Append(' ') |> ignore
            sb.Append(ch) |> ignore
        let tokens = sb.ToString().Split([| ' ' |], StringSplitOptions.RemoveEmptyEntries)
        if tokens.Length <= 1 then
            let mid = (name.Length + 1) / 2
            if name.Length > 14 then [| name.Substring(0, mid); name.Substring(mid) |]
            else [| name |]
        else
            let totalLen = tokens |> Array.sumBy (fun t -> t.Length)
            let target = totalLen / 2
            let mutable bestIdx = 1
            let mutable bestDiff = Int32.MaxValue
            let mutable acc = 0
            for i = 0 to tokens.Length - 2 do
                acc <- acc + tokens.[i].Length
                let diff = abs (acc - target)
                if diff < bestDiff then
                    bestDiff <- diff
                    bestIdx <- i + 1
            let line1 = String.Join(" ", tokens.[0 .. bestIdx - 1])
            let line2 = String.Join(" ", tokens.[bestIdx ..])
            [| line1; line2 |]

let private effectiveLineWidth (s: string) : float =
    s |> Seq.sumBy (fun c -> if int c > 127 then 1.55 else 1.0)

let private computeNameFontSize (lines: string[]) : int =
    let maxEff = lines |> Array.map effectiveLineWidth |> Array.max
    if maxEff <= 6.5 then 10
    elif maxEff <= 9.5 then 8
    elif maxEff <= 13.5 then 7
    else 6

let rec private layoutTreeViz (node: TreeNode) (depth: int) (currentX: float) : TreeNode * float =
    let verticalSpacing = 55.0 // 40 (height) + 15 (gap)
    let lines = wrapLabelLines node.Name
    let maxLineChars = lines |> Array.map (fun l -> l.Length) |> Array.max
    let fontSize = float (computeNameFontSize lines)
    let selfWidth = max 74.0 (float maxLineChars * (fontSize * 0.62) + 18.0)

    let laidOutChildren, childrenNextX =
        node.Children |> List.fold (fun (acc, cx) child ->
            let (cNode, nx) = layoutTreeViz child (depth + 1) cx
            (cNode :: acc, nx)
        ) ([], currentX)
        
    let laidOutChildren = List.rev laidOutChildren

    let x, finalX =
        match laidOutChildren.IsEmpty with
        | true -> currentX + selfWidth * 0.5, currentX + selfWidth
        | false -> 
            let avgX = laidOutChildren |> List.averageBy (fun n -> n.X)
            let minEnd = currentX + selfWidth
            avgX, max childrenNextX minEnd

    { node with X = x; Y = float depth * verticalSpacing; Children = laidOutChildren }, finalX

let private flattenTree (node: TreeNode) : TreeNode list =
    let rec loop n = n :: (n.Children |> List.collect loop)
    loop node

/// <summary>
/// Calculates the total width and height required to render a tree layout with standard margins.
/// </summary>
let calculateTreeBounds (root: TreeNode) =
    let root, _ = layoutTreeViz root 0 100.0
    let nodes = flattenTree root
    let margin = 50.0
    let minX = match nodes.IsEmpty with | true -> 0.0 | false -> nodes |> List.map (fun n -> n.X) |> List.min
    let maxX = match nodes.IsEmpty with | true -> 100.0 | false -> nodes |> List.map (fun n -> n.X) |> List.max
    let minY = match nodes.IsEmpty with | true -> 0.0 | false -> nodes |> List.map (fun n -> n.Y) |> List.min
    let maxY = match nodes.IsEmpty with | true -> 100.0 | false -> nodes |> List.map (fun n -> n.Y) |> List.max
    (maxX - minX + 2.0 * margin, maxY - minY + 2.0 * margin)

let private calculateTreeBoundsWithNodes (root: TreeNode) =
    let root, _ = layoutTreeViz root 0 100.0
    let nodes = flattenTree root
    let margin = 50.0
    let minX = match nodes.IsEmpty with | true -> 0.0 | false -> nodes |> List.map (fun n -> n.X) |> List.min
    let maxX = match nodes.IsEmpty with | true -> 100.0 | false -> nodes |> List.map (fun n -> n.X) |> List.max
    let minY = match nodes.IsEmpty with | true -> 0.0 | false -> nodes |> List.map (fun n -> n.Y) |> List.min
    let maxY = match nodes.IsEmpty with | true -> 100.0 | false -> nodes |> List.map (fun n -> n.Y) |> List.max
    let contentW = maxX - minX + 2.0 * margin
    let contentH = maxY - minY + 2.0 * margin
    let vbX = minX - margin
    let vbY = minY - margin
    ((vbX, vbY, contentW, contentH), nodes)

/// <summary>
/// Generates visual primitives (lines, polygons, text) and viewBox bounds for rendering a tree.
/// </summary>
let generateVisualElements (root: TreeNode) (colorMap: Map<string, string>) (forcedW: float option) (forcedH: float option) : VisualElement list * (float * float * float * float) =
    let (bounds, nodes) = calculateTreeBoundsWithNodes root
    let (vbX, vbY, vbW, vbH) = bounds
    
    let finalW = forcedW |> Option.defaultValue vbW
    let finalH = forcedH |> Option.defaultValue vbH
    
    let ox = (finalW - vbW) / 2.0
    let oy = (finalH - vbH) / 2.0
    
    let finalBounds = (vbX - ox, vbY - oy, finalW, finalH)
    
    let elements =
        let connections =
            nodes
            |> List.collect (fun node ->
                node.Children
                |> List.map (fun child ->
                    VLine(node.X, node.Y + 20.0, child.X, child.Y - 20.0, "#ccc")
                )
            )

        let renderNodes =
            nodes
            |> List.mapi (fun i node ->
                let safeName = node.Name.Replace("<", "&lt;").Replace(">", "&gt;")
                let fill = 
                    match node.Color with
                    | Some "#3498db" -> "#ebf5fb"
                    | Some "#2ecc71" -> "#eafaf1"
                    | Some color -> color
                    | None ->
                        match Map.tryFind node.Name colorMap with
                        | Some color -> color
                        | None -> "white"

                let isElevated = Math.Abs(node.Extrusion - 3.0) > 0.01 || node.Color = Some "#3498db"
                let isNested = node.Color = Some "#2ecc71"
                let hasBase = node.Base.IsSome
                
                let stroke = 
                    if isElevated then "#4a90e2"
                    elif isNested then "#2ecc71"
                    else "#d3d3d1"
                let strokeWidth = if isElevated || isNested then "2" else "1"
                
                let w, h = 50.0, 40.0
                let cx, cy = node.X, node.Y
                let pts = sprintf "%f,%f %f,%f %f,%f %f,%f %f,%f %f,%f" 
                            cx (cy - h/2.0)
                            (cx + w/2.0) (cy - h/4.0)
                            (cx + w/2.0) (cy + h/4.0)
                            cx (cy + h/2.0)
                            (cx - w/2.0) (cy + h/4.0)
                            (cx - w/2.0) (cy - h/4.0)
                
                let polygon = VPolygon(pts, fill, stroke, strokeWidth)
                
                let textFill = "#333"
                let lines = wrapLabelLines safeName
                let nameFontSz = computeNameFontSize lines
                let nameTexts =
                    if lines.Length = 1 then
                        [ VText(node.X, node.Y - 6.0, nameFontSz, "middle", textFill, lines.[0]) ]
                    else
                        [ VText(node.X, node.Y - 10.0, nameFontSz, "middle", textFill, lines.[0])
                          VText(node.X, node.Y - 1.0, nameFontSz, "middle", textFill, lines.[1]) ]
                
                let weightColor = match isElevated with | true -> "#4a90e2" | false -> "#888"
                let textWeight = VText(node.X, node.Y + 11.0, 9, "middle", weightColor, node.Weight)

                match hasBase with
                | true ->
                    let baseLabel = sprintf "B:%s" node.Base.Value
                    let textBase = VText(node.X + 22.0, node.Y - 18.0, 7, "start", "#27ae60", baseLabel)
                    polygon :: (nameTexts @ [textWeight; textBase])
                | false ->
                    polygon :: (nameTexts @ [textWeight])
            )
            |> List.concat

        connections @ renderNodes
    
    elements, finalBounds

/// <summary>
/// Renders a hierarchical tree into a self-contained SVG markup string.
/// </summary>
let private escapeXml (str: string) =
    match str with
    | null | "" -> ""
    | s ->
        s.Replace("&", "&amp;")
         .Replace("<", "&lt;")
         .Replace(">", "&gt;")
         .Replace("\"", "&quot;")
         .Replace("'", "&apos;")

let renderSvgToString (root: TreeNode) (colorMap: Map<string, string>) (forcedW: float option) (forcedH: float option) =
    let elements, bounds = generateVisualElements root colorMap forcedW forcedH

    let (vx, vy, vw, vh) = bounds
    let sb = StringBuilder()
    
    sprintf """<svg viewBox="%f %f %f %f" xmlns="http://www.w3.org/2000/svg" width="100%%" height="auto" style="background: #fafafa; border-radius: 12px; max-height: 100%%;">""" vx vy vw vh |> sb.AppendLine |> ignore
    
    let elStrings = 
        elements |> List.map (fun el ->
            match el with
            | VLine(x1, y1, x2, y2, st) ->
                sprintf """<line x1="%f" y1="%f" x2="%f" y2="%f" stroke="%s" stroke-width="0.8" stroke-linecap="round" />""" x1 y1 x2 y2 st
            | VPolygon(pts, fill, stroke, sw) -> 
                sprintf """<polygon points="%s" fill="%s" stroke="%s" stroke-width="%s" />""" pts fill stroke sw
            | VText(x, y, sz, ta, fl, nm) ->
                let fw = if sz >= 10 then "600" else "400"
                sprintf """<text x="%f" y="%f" font-family="Outfit, sans-serif" font-size="%dpx" font-weight="%s" text-anchor="%s" dominant-baseline="middle" fill="%s">%s</text>""" x y sz fw ta fl (escapeXml nm)
        )
        
    elStrings |> List.iter (fun s -> sb.AppendLine(s) |> ignore)
            
    sb.AppendLine("</svg>") |> ignore
    sb.ToString()
