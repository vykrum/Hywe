namespace Hywe.Core

/// <summary> 
/// Xyxel (XY Plane Layout Engine) 
/// Orchestrates collections of Coxels to resolve spatial distribution and boundary logic. 
/// Handles the horizontal "weaving" as the third stage in the hierarchy: Hexel-Coxel-Xyxel-Zaxel.
/// </summary>

module Xyxel =
    open System
    open Microsoft.FSharp.Reflection
    open Hexel
    open Coxel
    open Goxel
    open Lexel

    /// <summary>
    /// Attempts to parse a string value into an F# discriminated union case value by name (case-insensitive).
    /// </summary>
    /// <typeparam name="'T">The discriminated union type.</typeparam>
    /// <param name="s">String representation of the case name.</param>
    /// <returns>Some case value if matched; otherwise None.</returns>
    /// <example>
    /// <code>
    /// let sqnOpt = Xyxel.tryParseUnion&lt;Hexel.Sqn&gt; "VRCWEE"
    /// </code>
    /// </example>
    let tryParseUnion<'T> (s: string) : 'T option =
        match FSharpType.IsUnion typeof<'T> with
        | false -> None
        | true ->
            FSharpType.GetUnionCases typeof<'T>
            |> Array.tryFind (fun c -> c.Name.Equals(s, StringComparison.OrdinalIgnoreCase))
            |> Option.map (fun c -> FSharpValue.MakeUnion(c,[||]) :?> 'T)
    
    /// <summary> Represents the raw architectural tree with pre-calculated metrics to avoid redundant processing. </summary>
    type LayoutTree = {
        Raw: (string * int * string)[][]
        TotalArea: int
    }
    with 
        static member Create (raw: (string * int * string)[][]) =
            { Raw = raw; TotalArea = raw |> Array.concat |> Array.distinctBy (fun (id, _, _) -> id) |> Array.sumBy (fun (_, a, _) -> a) }

    /// <summary> Contextual parameters and overrides for layout generation. </summary>
    type LayoutOptions = {
        EntryFallback: string
        InitialOcc: Hxl[]
        Seq: Sqn option
        Width: int option
        Height: int option
        OuterStr: string option
        IslandsStr: string option
        ParentCxl: Cxl option
        Ratio: float option
        Elevation: int option
    }

    /// <summary> Fully resolved layout context, ready for spatial execution. </summary>
    type LayoutContext = {
        Seq: Sqn
        Elevation: int
        Boundary: (int*int)[]
        Islands: (int*int)[][]
        EntryAtr: string
        EntryFallback: Hxl
        InitialOcc: Hxl[]
        ScaledTree: (Prp * Prp * Prp)[][]
        Ratio: float
        Parent: Cxl option
        AutoCourts: bool
    }

    /// <summary>
    /// Proportionally scales architectural room areas to fit within a bounded boundary polygon, preserving relative sizing.
    /// </summary>
    /// <param name="boundaryArea">Total available area of the boundary polygon in grid units.</param>
    /// <param name="tree">Raw architectural room tree.</param>
    /// <param name="ratioOverride">Optional scaling ratio override.</param>
    /// <returns>Tuple of the scaled room tree (Refid, Count, Label)[][] and the final applied ratio.</returns>
    /// <example>
    /// <code>
    /// let raw = [| [| ("1", 40, "Living"); ("1.1", 20, "Kitchen") |] |]
    /// let tree = Xyxel.LayoutTree.Create raw
    /// let scaledTree, ratio = Xyxel.applyReproportioning 400L tree None
    /// </code>
    /// </example>
    let applyReproportioning (boundaryArea: int64) (tree: LayoutTree) (ratioOverride: float option) =
        let isUnbound = boundaryArea <= 0L
        
        let totalRequestedArea = float tree.TotalArea

        let ratio = 
            match ratioOverride with
            | Some r -> r
            | None ->
                match isUnbound || totalRequestedArea <= 0.0 with
                | true -> 0.25
                | false -> (float boundaryArea / (totalRequestedArea * 4.0))
        
        let tree = 
            tree.Raw |> Array.map (fun row ->
                row |> Array.map (fun (id, area, lb) ->
                    let finalCount = 
                        match area > 0 with
                        | true -> max 1 (int (Math.Round(float area * ratio)))
                        | false -> 0
                    (Refid id, Count finalCount, Label lb)
                )
            )
        tree, ratio

    /// <summary>
    /// Resolves all attributes, parses boundary geometries, and calculates scaling ratios into a <see cref="LayoutContext"/> ready for layout execution.
    /// </summary>
    /// <remarks>
    /// Boundary resolution follows this precedence:
    /// (1) <c>X="1"</c> forces an unbounded layout;
    /// (2) <c>opts.OuterStr</c> if non-empty;
    /// (3) <c>"O"</c> attribute if non-empty;
    /// (4) perimeter of <c>opts.ParentCxl</c> when <c>Width &gt; 0</c>;
    /// (5) axis-aligned rectangle <c>[0,0]..[W,H]</c> when <c>Width &gt; 0</c>.
    /// Net boundary area (outer minus <c>Islands</c>) is then used to scale <c>tree</c> via <see cref="applyReproportioning"/>.
    /// </remarks>
    /// <param name="attrs">Map of attribute key-value pairs (e.g. <c>"Q"</c>, <c>"L"</c>, <c>"W"</c>, <c>"H"</c>, <c>"O"</c>, <c>"I"</c>).</param>
    /// <param name="tree">Architectural layout tree (<see cref="LayoutTree"/>).</param>
    /// <param name="opts">Contextual options and overrides (<see cref="LayoutOptions"/>).</param>
    /// <returns>A fully resolved <see cref="LayoutContext"/> ready for <see cref="generateBaseCxl"/> and <see cref="generateCxlLayout"/>.</returns>
    /// <example>
    /// <code>
    /// let attrs = Map.ofList [ ("Q", "VRCWEE"); ("W", "30"); ("H", "30") ]
    /// let raw = [| [| ("1", 30, "Living"); ("1.1", 15, "Kitchen") |] |]
    /// let tree = Xyxel.LayoutTree.Create raw
    /// let opts = { EntryFallback = "0,0"; InitialOcc = [||]; Seq = None; Width = Some 30; Height = Some 30; OuterStr = None; IslandsStr = None; ParentCxl = None; Ratio = None; Elevation = Some 0 }
    /// let ctx = Xyxel.prepareLayoutContext attrs tree opts
    /// </code>
    /// </example>
    let private resolveBoundaryPolygon (attrs: Map<string, string>) (opts: LayoutOptions) (bdWd: int) (bdHt: int) =
        match opts.OuterStr with
        | Some ou when ou <> "" -> parseCoords ou
        | _ ->
            match attrs |> Map.tryFind "O" with
            | Some a when a <> "" -> parseCoords a
            | _ ->
                match attrs |> Map.tryFind "X" with
                | Some "1" -> [||]
                | _ ->
                    match opts.ParentCxl with
                    | Some parent when bdWd > 0 ->
                        cxlPrm parent (opts.Elevation |> Option.defaultValue 0) |> Goxel.cleanPolygon parent.Seqn
                    | _ ->
                        match bdWd > 0 with
                        | true -> parseCoords $"0,0,0,{bdHt},{bdWd},{bdHt},{bdWd},0"
                        | false -> [||]

    let prepareLayoutContext (attrs: Map<string, string>) (tree: LayoutTree) (opts: LayoutOptions) =
        let seq = 
            opts.Seq 
            |> Option.orElse (attrs |> Map.tryFind "Q" |> Option.bind tryParseUnion<Sqn>)
            |> Option.defaultValue VRCWEE
    
        let elv = opts.Elevation |> Option.defaultValue (attrs |> Map.tryFind "L" |> Option.bind (function Float v -> Some (int v) | _ -> None) |> Option.defaultValue 0)
        let bdWd = opts.Width |> Option.orElse (attrs |> Map.tryFind "W" |> Option.bind (function Int v -> Some v | _ -> None) |> Option.filter (fun v -> v > 0)) |> Option.defaultValue 0
        let bdHt = opts.Height |> Option.orElse (attrs |> Map.tryFind "H" |> Option.bind (function Int v -> Some v | _ -> None)) |> Option.defaultValue bdWd
        
        let bdOu = resolveBoundaryPolygon attrs opts bdWd bdHt
    
        let bdIs =
            match opts.IslandsStr with
            | Some il when il <> "" -> parseIslands il
            | _ -> 
                match attrs |> Map.tryFind "I" with 
                | Some a -> parseIslands a 
                | None -> [||]
    
        let entryAtrRaw = attrs |> Map.tryFind "E" |> Option.defaultValue "0"
        let entryAtr = 
            match entryAtrRaw with
            | "0" -> "0"
            | _ ->
                entryAtrRaw.Split ','
                |> Array.map (fun s -> match Double.TryParse s with true, v -> string (int (Math.Round(v))) | _ -> s)
                |> String.concat ","
    
        let entryFallback =
            match opts.EntryFallback.Split ',' with
            | [| Int x; Int y |] -> AV(x, y, elv)
            | _ -> 
                match bdWd with
                | 0 -> identity elv
                | _ -> AV(bdWd/2+2, bdHt/2+2, elv)

        let ntArea = polygonWithHolesArea bdOu bdIs
        let ratioOverride =
            match attrs |> Map.tryFind "X" with
            | Some "1" -> opts.Ratio |> Option.orElse (Some 0.25)
            | _ -> opts.Ratio
        let scaledTree, finalRatio = applyReproportioning ntArea tree ratioOverride

        let autoCourts =
            match attrs |> Map.tryFind "C" with
            | Some "1" | Some "true" -> true
            | _ -> false

        {
            Seq = seq
            Elevation = elv
            Boundary = bdOu
            Islands = bdIs
            EntryAtr = entryAtr
            EntryFallback = entryFallback
            InitialOcc = opts.InitialOcc |> Array.map (fun h -> let (x, y, _) = hxlCrd h in AV(x, y, elv))
            ScaledTree = scaledTree
            Ratio = finalRatio
            Parent = opts.ParentCxl
            AutoCourts = autoCourts
        }

    /// <summary>
    /// Calculates the ideal room area scaling ratio for a given layout configuration without preparing the full LayoutContext.
    /// </summary>
    /// <param name="attrs">Map of attribute key-value pairs.</param>
    /// <param name="tree">Architectural layout tree.</param>
    /// <param name="opts">Contextual options and overrides.</param>
    /// <returns>Computed area scaling ratio float.</returns>
    /// <example>
    /// <code>
    /// let attrs = Map.ofList [ ("W", "20"); ("H", "20") ]
    /// let tree = Xyxel.LayoutTree.Create [| [| ("1", 20, "Room") |] |]
    /// let opts = { EntryFallback = "0,0"; InitialOcc = [||]; Seq = None; Width = Some 20; Height = Some 20; OuterStr = None; IslandsStr = None; ParentCxl = None; Ratio = None; Elevation = Some 0 }
    /// let ratio = Xyxel.calculateTargetRatio attrs tree opts
    /// </code>
    /// </example>
    let calculateTargetRatio (attrs: Map<string, string>) (tree: LayoutTree) (opts: LayoutOptions) =
        let bdWd = opts.Width |> Option.orElse (attrs |> Map.tryFind "W" |> Option.bind (function Int v -> Some v | _ -> None) |> Option.filter (fun v -> v > 0)) |> Option.defaultValue 0
        let bdHt = opts.Height |> Option.orElse (attrs |> Map.tryFind "H" |> Option.bind (function Int v -> Some v | _ -> None)) |> Option.defaultValue bdWd
        
        let bdOu = resolveBoundaryPolygon attrs opts bdWd bdHt
    
        let bdIs =
            match opts.IslandsStr with
            | Some il when il <> "" -> parseIslands il
            | _ -> 
                match attrs |> Map.tryFind "I" with 
                | Some a -> parseIslands a 
                | None -> [||]
        
        let ntArea = polygonWithHolesArea bdOu bdIs
        let ratioOverride =
            match attrs |> Map.tryFind "X" with
            | Some "1" -> opts.Ratio |> Option.orElse (Some 0.25)
            | _ -> opts.Ratio
        let _, ratio = applyReproportioning ntArea tree ratioOverride
        ratio

    /// <summary>
    /// Extracts the root node from the <see cref="LayoutContext"/>, establishes boundary obstacle hexels, and generates the initial base Coxel.
    /// </summary>
    /// <remarks>
    /// When <c>ctx.Boundary</c> encloses a positive net area, all integer lattice coordinates within a 30-unit padded
    /// bounding box that lie outside <c>ctx.Boundary</c> or inside any <c>ctx.Islands</c> void are marked as obstacles
    /// before placing the root room via <see cref="Coxel.createBaseCoxel"/>.
    /// </remarks>
    /// <param name="ctx">Resolved layout context.</param>
    /// <returns><c>Some (rootCxl, nextOcc)</c> if <c>ctx.ScaledTree</c> contains at least one entry; otherwise <c>None</c>.</returns>
    /// <example>
    /// <code>
    /// match Xyxel.generateBaseCxl ctx with
    /// | Some (rootCxl, occ) -> printfn "Root room: %s" (Coxel.prpVlu rootCxl.Name)
    /// | None -> ()
    /// </code>
    /// </example>
    let private resolveBoundedEntry (ctx: LayoutContext) =
        let isInside (x, y) =
            Goxel.pointInPolygon (x, y) ctx.Boundary &&
            not (ctx.Islands |> Array.exists (Goxel.pointInPolygon (x, y)))

        let (fx, fy, _) = hxlCrd ctx.EntryFallback
        match ctx.EntryAtr with
        | "0" ->
            match isInside (fx, fy) with
            | true -> Some (ctx.EntryAtr, ctx.EntryFallback)
            | false ->
                let cx = (ctx.Boundary |> Array.sumBy fst) / max 1 ctx.Boundary.Length
                let cy = (ctx.Boundary |> Array.sumBy snd) / max 1 ctx.Boundary.Length
                let centroidCand = hxlVld ctx.Seq (AV(cx, cy, ctx.Elevation))
                let (cvx, cvy, _) = hxlCrd centroidCand
                match isInside (cvx, cvy) with
                | true -> Some ("0", centroidCand)
                | false ->
                    let allVtx = Array.append ctx.Boundary (ctx.Islands |> Array.collect id)
                    let minX = allVtx |> Array.minBy fst |> fst
                    let maxX = allVtx |> Array.maxBy fst |> fst
                    let minY = allVtx |> Array.minBy snd |> snd
                    let maxY = allVtx |> Array.maxBy snd |> snd
                    Array.allPairs [| minX .. maxX |] [| minY .. maxY |]
                    |> Array.filter isInside
                    |> Array.map (fun (x, y) -> hxlVld ctx.Seq (AV(x, y, ctx.Elevation)))
                    |> Array.filter (fun h -> let (x, y, _) = hxlCrd h in isInside (x, y))
                    |> Array.sortBy (fun h ->
                        let (x, y, _) = hxlCrd h
                        let dx = x - fx
                        let dy = y - fy
                        (dx * dx + dy * dy, x, y))
                    |> Array.tryHead
                    |> Option.map (fun h -> ("0", h))
        | s ->
            let (ex, ey) =
                match s.Split ',' with
                | [| Int x; Int y |] -> (x, y)
                | _ -> (fx, fy)
            match isInside (ex, ey) with
            | true -> Some (ctx.EntryAtr, ctx.EntryFallback)
            | false -> None

    let generateBaseCxl (ctx: LayoutContext) =
        let hasBoundary = Goxel.polygonWithHolesArea ctx.Boundary ctx.Islands > 0L
        let resolvedEntry =
            match ctx.Parent.IsNone && hasBoundary with
            | true -> resolveBoundedEntry ctx
            | false -> Some (ctx.EntryAtr, ctx.EntryFallback)

        match resolvedEntry with
        | None -> None
        | Some (entryAtr, entryFallback) ->
        let bndSet = 
            match hasBoundary with
            | true -> 
                let allVtx = Array.append ctx.Boundary (ctx.Islands |> Array.collect id)
                let minX = allVtx |> Array.minBy fst |> fst |> (fun x -> x - 30)
                let maxX = allVtx |> Array.maxBy fst |> fst |> (fun x -> x + 30)
                let minY = allVtx |> Array.minBy snd |> snd |> (fun y -> y - 30)
                let maxY = allVtx |> Array.maxBy snd |> snd |> (fun y -> y + 30)
    
                [| minX .. maxX |]
                |> Array.collect (fun x ->
                    [| minY .. maxY |]
                    |> Array.choose (fun y ->
                        let pt = (x, y)
                        let isOutside = not (Goxel.pointInPolygon pt ctx.Boundary)
                        let isInsideIsland = ctx.Islands |> Array.exists (Goxel.pointInPolygon pt)
                        match isOutside || isInsideIsland with
                        | true -> Some (RV(x, y, ctx.Elevation))
                        | false -> None
                    )
                )
            | false -> [||]
    
        let occ = Array.append ctx.InitialOcc bndSet |> hxlUni 1
        let flatEntries = ctx.ScaledTree |> Array.concat
    
        match Array.tryHead flatEntries with
        | None -> None
        | Some (id, ct, lb) ->
            let rootCxl, nextOcc = createBaseCoxel ctx.Seq ctx.Elevation entryAtr entryFallback id ct lb occ ctx.Parent
            Some (rootCxl, nextOcc)

    /// <summary>
    /// Internal variant of <see cref="generateCxlLayout"/> that runs automatic court insertion (<c>AutoCourts</c>)
    /// while protecting elevated circulation rooms (<paramref name="protectedRfids"/>) and sizing courts from <paramref name="heightAbove"/>.
    /// </summary>
    let internal generateCxlLayoutWithCourts (ctx: LayoutContext) (rootCxl: Cxl) (nextOcc: Hxl[]) (protectedRfids: Set<string>) (heightAbove: float) : Cxl[] * (int*int)[][] * float * Hxl[] =
        let seq = rootCxl.Seqn
        let _, _, elv = hxlCrd rootCxl.Base
        let baseOccKeys = hxlKeySet nextOcc

        // Precompute descendant counts per Refid in one deterministic O(N) pass so hub children
        // (parents of large subtrees, e.g. Lobby2/Lobby3) claim the widest open perimeter sector.
        let descCounts =
            let childrenMap = System.Collections.Generic.Dictionary<string, ResizeArray<string>>()
            for grp in ctx.ScaledTree do
                if grp.Length >= 2 then
                    let pId = prpVlu (let (r, _, _) = grp.[0] in r)
                    let list =
                        match childrenMap.TryGetValue(pId) with
                        | true, l -> l
                        | _ ->
                            let l = ResizeArray<string>()
                            childrenMap.[pId] <- l
                            l
                    for i = 1 to grp.Length - 1 do
                        let cId = prpVlu (let (r, _, _) = grp.[i] in r)
                        list.Add(cId)
            let memo = System.Collections.Generic.Dictionary<string, int>()
            let rec countDesc (id: string) =
                match memo.TryGetValue(id) with
                | true, v -> v
                | _ ->
                    let mutable total = 0
                    match childrenMap.TryGetValue(id) with
                    | true, kids ->
                        for k in kids do
                            total <- total + 1 + countDesc k
                    | _ -> ()
                    memo.[id] <- total
                    total
            for grp in ctx.ScaledTree do
                for (r, _, _) in grp do
                    countDesc (prpVlu r) |> ignore
            memo

        let weightsForGroup (grp: (Prp*Prp*Prp)[]) =
            if grp.Length <= 1 then [||]
            else
                Array.init (grp.Length - 1) (fun i ->
                    let cid = prpVlu (let (r, _, _) = grp.[i + 1] in r)
                    match descCounts.TryGetValue(cid) with
                    | true, v -> v
                    | _ -> 0)

        let rec buildTree (tre : (Prp*Prp*Prp)[][]) acc (occKeys: System.Collections.Generic.HashSet<int64>) =
            match tre with 
            | [||] -> acc
            | _ ->
                let group = Array.head tre
                let parentId = group |> Array.head |> fun (i,_,_) -> i
                match acc |> Array.tryFindIndex (fun x -> x.Rfid = parentId) with
                | Some idx ->
                    let host = acc.[idx]
                    let expectedChildren = group.Length - 1
                    let occSnapshot = System.Collections.Generic.HashSet<int64>(occKeys)
                    let childWeights = weightsForGroup group
                    let rawHost, rawChildren = Coxel.coxelChildrenWithKeysWeighted seq elv host group childWeights occKeys
                    let updatedHost, newCxls = Opxel.optimizeBranchWithKeys seq elv rawHost rawChildren group occKeys
                    let hasShortfall (h: Cxl) (cxls: Cxl[]) =
                        cxls.Length < expectedChildren
                        || (cxls |> Array.exists (fun c -> Array.isEmpty c.Hxls || not (Opxel.areAdjacent seq h c)))
                    let updatedHost, newCxls =
                        if hasShortfall updatedHost newCxls && expectedChildren > 1 then
                            let qOcc = System.Collections.Generic.HashSet<int64>(occSnapshot)
                            let qHost, qCxls = Opxel.refineBranchWithKeys seq elv host group qOcc 24
                            let scoreSet (h: Cxl) (cxls: Cxl[]) =
                                let nonEmpty = cxls |> Array.filter (fun c -> not (Array.isEmpty c.Hxls)) |> Array.length
                                let parentAdj = cxls |> Array.filter (fun c -> not (Array.isEmpty c.Hxls) && Opxel.areAdjacent seq h c) |> Array.length
                                let cells = cxls |> Array.sumBy (fun c -> c.Hxls.Length)
                                nonEmpty, parentAdj, cells
                            let dNonEmpty, dAdj, dCells = scoreSet updatedHost newCxls
                            let qNonEmpty, qAdj, qCells = scoreSet qHost qCxls
                            if qNonEmpty > dNonEmpty
                               || (qNonEmpty = dNonEmpty && qAdj > dAdj)
                               || (qNonEmpty = dNonEmpty && qAdj = dAdj && qCells > dCells) then
                                occKeys.Clear()
                                qOcc |> Seq.iter (fun k -> occKeys.Add(k) |> ignore)
                                qHost, qCxls
                            else
                                updatedHost, newCxls
                        else
                            updatedHost, newCxls
                    let finalHost, finalNewCxls, finalOccKeys, finalAcc =
                        match newCxls.Length < expectedChildren && acc.Length > 1 with
                        | false -> updatedHost, newCxls, occKeys, acc
                        | true ->
                            let boostedAcc = Opxel.redistributeLayoutWithKeys seq elv baseOccKeys acc
                            let boostedHost = boostedAcc.[idx]
                            let boostedOccKeys = System.Collections.Generic.HashSet<int64>(baseOccKeys)
                            boostedAcc
                            |> Array.iteri (fun i cx ->
                                match i = idx with
                                | true -> ()
                                | false ->
                                    boostedOccKeys.Add(packHxl cx.Base) |> ignore
                                    cx.Hxls |> Array.iter (fun h -> boostedOccKeys.Add(packHxl h) |> ignore))
                            let rh, rc = Coxel.coxelChildrenWithKeys seq elv boostedHost group boostedOccKeys
                            let uh, nc = Opxel.optimizeBranchWithKeys seq elv rh rc group boostedOccKeys
                            uh, nc, boostedOccKeys, boostedAcc
                    let nextAcc = Array.append (finalAcc |> Array.mapi (fun i cx -> match i = idx with true -> finalHost | false -> cx)) finalNewCxls
                    buildTree (Array.tail tre) nextAcc finalOccKeys
                | None -> buildTree (Array.tail tre) acc occKeys

        let rawResult =
            let flatCount = ctx.ScaledTree |> Array.concat |> Array.length
            match flatCount < 2 with
            | true -> [| rootCxl |]
            | false -> buildTree ctx.ScaledTree [| rootCxl |] (System.Collections.Generic.HashSet<int64>(baseOccKeys))

        let redistributed = Opxel.redistributeLayoutWithKeys seq elv baseOccKeys rawResult
        let result, carvedCourts =
            match ctx.AutoCourts with
            | true -> Opxel.applyAutoCourts seq elv baseOccKeys protectedRfids heightAbove redistributed
            | false -> redistributed, [||]

        let bounds =
            match Array.isEmpty ctx.Boundary with
            | true -> ctx.Islands
            | false -> Array.append [|ctx.Boundary|] ctx.Islands

        result, bounds, ctx.Ratio, carvedCourts

    /// <summary>
    /// Executes spatial construction for a single level, growing child Coxels recursively from the root Coxel according to the architectural tree.
    /// </summary>
    /// <remarks>
    /// Iteratively folds over <c>ctx.ScaledTree</c> branches, invoking <see cref="Coxel.coxelChildrenWithKeys"/> and <see cref="Opxel.optimizeBranchWithKeys"/> to grow
    /// child rooms against the updated parent and cumulative obstacle set, applies layout redistribution and optional automatic court insertion
    /// when <c>ctx.AutoCourts</c> is enabled, and returns cleaned outer perimeter polygons for each synthesized Coxel.
    /// </remarks>
    /// <param name="ctx">Resolved layout context.</param>
    /// <param name="rootCxl">Root base Coxel produced by <see cref="generateBaseCxl"/>.</param>
    /// <param name="nextOcc">Occupied hexel coordinates including boundaries and the root room.</param>
    /// <returns>A 3-tuple <c>(rooms, bounds, ratio)</c> containing all synthesized Coxels, cleaned 2D perimeter polygons, and the applied scaling ratio.</returns>
    /// <example>
    /// <code>
    /// match Xyxel.generateBaseCxl ctx with
    /// | Some (rootCxl, occ) ->
    ///     let rooms, bounds, ratio = Xyxel.generateCxlLayout ctx rootCxl occ
    ///     printfn "Compiled %d rooms at ratio %f" rooms.Length ratio
    /// | None -> ()
    /// </code>
    /// </example>
    let generateCxlLayout (ctx: LayoutContext) (rootCxl: Cxl) (nextOcc: Hxl[]) : Cxl[] * (int*int)[][] * float =
        let result, bounds, ratio, _ = generateCxlLayoutWithCourts ctx rootCxl nextOcc Set.empty 3.0
        result, bounds, ratio

