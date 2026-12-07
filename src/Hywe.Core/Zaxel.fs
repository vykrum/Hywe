namespace Hywe.Core

/// <summary> 
/// Zaxel (Z-Axis Layout Engine) 
/// Orchestrates collections of Xyxels to manage multi-level spatial logic and elevation-based construction. 
/// Completes the vertical assembly as the volumetric massing stage in the hierarchy: Hexel-Coxel-Xyxel-Zaxel.
/// </summary>

module Zaxel =
    open System
    open Hexel
    open Coxel
    open Goxel
    open Lexel
    open Xyxel
    open Nexel

    /// <summary> Internal state for multi-level construction. </summary>
    type BuildState = {
        Cxls: Cxl[]
        Bounds: (int*int)[][][]
        Elvs: float[]
        Ratio: float option
        RootW: int option
        RootH: int option
        RootO: string option
        RootI: string option
        PropagatedCourtHxls: Hxl[]
    }

    /// <summary>
    /// Recursively processes and generates a complete multi-level architectural layout from a multi-marker Hywe string.
    /// </summary>
    /// <remarks>
    /// Executes in two passes over the AST from <see cref="Lexel.processFullString"/>:
    /// <list type="number">
    /// <item><description><b>Pass 1 (Attribute &amp; Ratio Resolution):</b> Propagates inherited <c>W</c>, <c>H</c>, <c>O</c>, and <c>I</c> attributes across levels and computes a consistent global scaling ratio when bounded.</description></item>
    /// <item><description><b>Pass 2 (Synthesis &amp; Stacking):</b> Builds each <c>Level</c> via <see cref="Xyxel"/>, resolves any <c>Nest</c> blocks inside their host rooms via <see cref="Nexel"/>, and accumulates floor slab elevations.</description></item>
    /// </list>
    /// Repeated calls with identical inputs are completely deterministic.
    /// </remarks>
    /// <param name="fullStr">Full multi-level Hywe string (e.g. <c>"L0(Q=VRCWEE/W=30)(1/20/Hall)L1(Q=HRCWNN)(1/15/Bed)"</c>).</param>
    /// <param name="entryAtrFallback">Fallback entry coordinate string (e.g. <c>"0,0"</c>) when <c>E=</c> is omitted.</param>
    /// <param name="initialOcc">Array of initially occupied or obstacle hexels.</param>
    /// <param name="seqOverride">Optional zero-based level index and <see cref="Hexel.Sqn"/> sequence override.</param>
    /// <param name="ouStrOverride">Optional outer boundary string override.</param>
    /// <param name="ilStrOverride">Optional island obstacle string override.</param>
    /// <returns>A 4-tuple <c>(rooms, bounds, elvs, ratios)</c>: all synthesized Coxels, per-level boundary vertex polygons, floor slab elevation values, and applied scaling ratios.</returns>
    /// <example>
    /// <code>
    /// let hyweCode = "L0(Q=VRCWEE/W=30)(1/20/Hall)(1.1/10/Kitchen)L1(Q=HRCWNN)(1/15/Bed)"
    /// let rooms, bounds, elvs, ratios =
    ///     Zaxel.generateMultiLevelLayout hyweCode "0,0" [||] None None None
    /// let roomNames = rooms |> Array.map (fun r -> Coxel.prpVlu r.Name)
    /// </code>
    /// </example>
    /// <summary>
    /// Compiles pre-parsed <c>LexelBlock</c> levels into 3D multi-level layouts without re-parsing the <c>.hyw</c> string.
    /// </summary>
    let generateFromParsed (parsedLevels: LexelBlock list) (entryAtrFallback: string) (initialOcc: Hxl[]) (seqOverride: (int * Sqn) option) (ouStrOverride: string option) (ilStrOverride: string option) =
        
        // --- Pass 1: Resolve Attributes & Global Ratio ---
        let resolvedLevels, globalRatio =
            let initial = (ouStrOverride, ilStrOverride, None, None, None, 0) // O, I, W, H, Ratio, LvlIdx
            ((initial, []), parsedLevels)
            ||> List.fold (fun ((ou, il, w, h, r, lvlIdx), acc) segment ->
                match segment with
                | Level a_block ->
                    let a = a_block.Attributes
                    let curW = a.Width |> Option.map int |> Option.filter (fun v -> v > 0) |> Option.orElse w
                    let curH = a.Height |> Option.map int |> Option.orElse h
                    let curO = ouStrOverride |> Option.filter (fun s -> s <> "") |> Option.orElse (match a.OuterBoundary <> "" with true -> Some a.OuterBoundary | false -> None) |> Option.orElse ou
                    let curI = ilStrOverride |> Option.filter (fun s -> s <> "") |> Option.orElse (match a.Islands <> "" with true -> Some a.Islands | false -> None) |> Option.orElse il
                    
                    let rawTree = a_block.Tree |> List.map (fun g -> g |> List.map (fun n -> (n.Id, n.Area, n.Label)) |> List.toArray) |> List.toArray
                    let treeObj = LayoutTree.Create rawTree
                    let attrMap = Map.ofList [ "Q", a.Sequence; "L", string a.Level; "X", string a.Scale; "O", a.OuterBoundary; "I", a.Islands ]
                    
                    let targetSeq = seqOverride |> Option.map snd
                    let ratio = calculateTargetRatio attrMap treeObj { 
                        EntryFallback = entryAtrFallback; InitialOcc = initialOcc; Seq = targetSeq
                        Width = curW; Height = curH; OuterStr = curO; IslandsStr = curI
                        ParentCxl = None; Ratio = None; Elevation = Some lvlIdx 
                    }
                    
                    let nextR = match r with None -> Some ratio | Some current -> Some (min current ratio)
                    (curO, curI, curW, curH, nextR, lvlIdx + 1), (segment, Some treeObj, curW, curH, curO, curI, lvlIdx) :: acc
                | Nest n_block ->
                    (ou, il, w, h, r, lvlIdx), (segment, None, None, None, None, None, lvlIdx - 1) :: acc
            )
            |> fun ((_, _, _, _, r, _), levels) -> List.rev levels, r

        // --- Pass 2: Generation ---
        let protectedByLevel =
            resolvedLevels
            |> List.choose (fun (seg, _, _, _, _, _, lIdx) ->
                match seg with
                | Level b when lIdx > 0 && b.Attributes.Entry <> "0" && b.Attributes.Entry <> "" ->
                    Some (lIdx - 1, b.Attributes.Entry)
                | _ -> None)
            |> List.groupBy fst
            |> List.map (fun (lvl, items) -> lvl, items |> List.map snd |> Set.ofList)
            |> Map.ofList

        let levelExtrusions =
            resolvedLevels
            |> List.choose (fun (seg, _, _, _, _, _, lIdx) ->
                match seg with
                | Level b ->
                    let ext =
                        b.Tree
                        |> List.tryHead
                        |> Option.bind List.tryHead
                        |> Option.bind (fun n -> n.Extrusion)
                        |> Option.defaultValue 3.0
                    Some (lIdx, ext)
                | _ -> None)
            |> Map.ofList

        let rootAutoCourts =
            resolvedLevels
            |> List.tryPick (function
                | Level b, _, _, _, _, _, 0 -> Some b.Attributes.AutoCourts
                | _ -> None)
            |> Option.defaultValue false

        let initialState = { Cxls = [||]; Bounds = [||]; Elvs = [||]; Ratio = globalRatio; RootW = None; RootH = None; RootO = None; RootI = None; PropagatedCourtHxls = [||] }
        
        let finalState = 
            (initialState, resolvedLevels) 
            ||> List.fold (fun state (segment, treeObjOpt, w, h, o, iStr, lvlIdx) ->
                match segment with
                | Level a_block ->
                    let attrs = a_block.Attributes
                    let treeObj = treeObjOpt.Value
                    let attrMap = Map.ofList [ "Q", attrs.Sequence; "L", string attrs.Level; "X", string attrs.Scale; "E", attrs.Entry; "O", attrs.OuterBoundary; "I", attrs.Islands; "T", string attrs.Thickness; "C", (if attrs.AutoCourts || rootAutoCourts then "1" else "0") ]
                    
                    let bsHx = 
                        match lvlIdx with
                        | 0 -> None
                        | _ -> 
                            let targetId = attrs.Entry
                            state.Cxls |> Array.filter (fun c -> let (_, _, z) = hxlCrd c.Base in z = lvlIdx - 1) |> Array.tryFind (fun c -> let id = prpVlu c.Rfid in id = targetId || id.EndsWith("." + targetId))

                    // When generating configurations for upper levels, the base level (and intermediate levels)
                    // also generates a matching configuration so the root coxel gets its parent from HR if HR and VR if VR.
                    let targetSeq = 
                        match seqOverride with
                        | Some (_, s) -> Some s
                        | None ->
                            if lvlIdx = 0 then
                                let hasUpperHR = 
                                    resolvedLevels 
                                    |> List.exists (fun (seg, _, _, _, _, _, lIdx) -> 
                                        if lIdx > 0 then
                                            match seg with
                                            | Level l -> match tryParseUnion<Sqn> l.Attributes.Sequence with Some Hexel.Horizontal -> true | _ -> false
                                            | Nest n -> match tryParseUnion<Sqn> n.Attributes.Sequence with Some Hexel.Horizontal -> true | _ -> false
                                        else false)
                                match hasUpperHR, tryParseUnion<Sqn> attrs.Sequence with
                                | true, Some Hexel.Vertical -> Some HRCWNN
                                | _ -> None
                            else None

                    let ctx = prepareLayoutContext attrMap treeObj { 
                        EntryFallback = entryAtrFallback; InitialOcc = Array.append initialOcc state.PropagatedCourtHxls; Ratio = state.Ratio
                        Seq = targetSeq
                        Width = w; Height = h; OuterStr = o; IslandsStr = iStr; ParentCxl = bsHx; Elevation = Some lvlIdx 
                    }
                    
                    match generateBaseCxl ctx with
                    | Some (root, occ) ->
                        let protectedSet = protectedByLevel |> Map.tryFind lvlIdx |> Option.defaultValue Set.empty
                        let heightAbove =
                            levelExtrusions
                            |> Map.toSeq
                            |> Seq.filter (fun (k, _) -> k >= lvlIdx)
                            |> Seq.sumBy snd
                            |> max 3.0
                        let cxls, bounds, _, newCourts = generateCxlLayoutWithCourts ctx root occ protectedSet heightAbove
                        { state with Cxls = Array.append state.Cxls cxls; Bounds = Array.append state.Bounds [| bounds |]; Elvs = Array.append state.Elvs [| float attrs.Level |]; PropagatedCourtHxls = Array.append state.PropagatedCourtHxls newCourts }
                    | None -> { state with Elvs = Array.append state.Elvs [| float attrs.Level |] }
                | Nest n_block ->
                    let targetId = n_block.Attributes.Base
                    let targetLvl = n_block.Attributes.Level
                    match state.Cxls |> Array.filter (fun c -> let (_, _, z) = hxlCrd c.Base in z = targetLvl) |> Array.tryFind (fun c -> let id = prpVlu c.Rfid in id = targetId || id.EndsWith("." + targetId)) with
                    | Some hostCxl ->
                        let hostThickness = 
                            resolvedLevels 
                            |> List.tryPick (function 
                                | Level l, _, _, _, _, _, lIdx when lIdx = targetLvl -> Some l.Attributes.Thickness
                                | _ -> None)
                            |> Option.defaultValue 3.0
                        let nestSeqOverride =
                            match seqOverride with
                            | Some (_, s) -> Some (Hexel.sqnToString s)
                            | None ->
                                match hostCxl.Seqn with
                                | Hexel.Horizontal ->
                                    match tryParseUnion<Sqn> n_block.Attributes.Sequence with
                                    | Some Hexel.Vertical -> Some (Hexel.sqnToString hostCxl.Seqn)
                                    | _ -> None
                                | Hexel.Vertical ->
                                    match tryParseUnion<Sqn> n_block.Attributes.Sequence with
                                    | Some Hexel.Horizontal -> Some (Hexel.sqnToString hostCxl.Seqn)
                                    | _ -> None
                        match Nexel.generateNestLayout n_block hostCxl hostThickness state.Cxls nestSeqOverride with
                        | Some (cxls, bounds, _) ->
                            { state with Cxls = Array.append state.Cxls cxls; Bounds = Array.append state.Bounds [| bounds |] }
                        | None -> state
                    | None -> state
            )

        let finalElvs = 
            let topThickness = 
                parsedLevels 
                |> List.choose (function | Level l -> Some l.Attributes.Thickness | _ -> None)
                |> List.tryLast
                |> Option.defaultValue 3.0
            match finalState.Elvs with
            | [||] -> [||]
            | elvs -> Array.append elvs [| Array.last elvs + topThickness |]

        finalState.Cxls, finalState.Bounds, finalElvs, Array.replicate parsedLevels.Length (finalState.Ratio |> Option.defaultValue 0.0)

    /// <summary>
    /// Compiles a multi-level layout configuration across all elevation layers, computing boundaries,
    /// deterministic spatial placements, and vertical Z-extrusion levels.
    /// </summary>
    let generateMultiLevelLayout (fullStr: string) (entryAtrFallback: string) (initialOcc: Hxl[]) (seqOverride: (int * Sqn) option) (ouStrOverride: string option) (ilStrOverride: string option) =
        let parsedLevels = processFullString fullStr
        generateFromParsed parsedLevels entryAtrFallback initialOcc seqOverride ouStrOverride ilStrOverride

    /// <summary>Named result record returned by <see cref="generateLayoutResult"/> for ergonomic F# and C# interop.</summary>
    type LayoutResult = {
        Rooms: Cxl[]
        Bounds: (int * int)[][][]
        Elevations: float[]
        Ratios: float[]
    }

    /// <summary>
    /// Compiles a multi-level <c>.hyw</c> program string into a named <see cref="LayoutResult"/> record.
    /// </summary>
    /// <param name="fullStr">Full <c>.hyw</c> specification string.</param>
    /// <param name="entryAtrFallback">Fallback entry coordinates (e.g. <c>"0,0"</c>).</param>
    /// <param name="initialOcc">Initial obstacle hexels.</param>
    /// <param name="seqOverride">Optional level-index and sequence override.</param>
    /// <param name="ouStrOverride">Optional outer boundary string override.</param>
    /// <param name="ilStrOverride">Optional islands string override.</param>
    /// <returns>A <see cref="LayoutResult"/> containing compiled rooms, boundary contours, floor elevations, and scaling ratios.</returns>
    /// <example>
    /// <code>
    /// let res = Zaxel.generateLayoutResult "L0(Q=VRCWEE/W=30/H=20)(1/20/Living)(1.1/10/Entry)" "0,0" [||] None None None
    /// </code>
    /// </example>
    let generateLayoutResult (fullStr: string) (entryAtrFallback: string) (initialOcc: Hxl[]) (seqOverride: (int * Sqn) option) (ouStrOverride: string option) (ilStrOverride: string option) : LayoutResult =
        let rooms, bounds, elvs, ratios =
            generateMultiLevelLayout fullStr entryAtrFallback initialOcc seqOverride ouStrOverride ilStrOverride
        { Rooms = rooms; Bounds = bounds; Elevations = elvs; Ratios = ratios }

    /// <summary>
    /// Sweeps all 24 canonical <see cref="Hexel.Sqn"/> operators for a <c>.hyw</c> program,
    /// parsing the syntax once and reusing the AST across all 24 sequence compilations.
    /// </summary>
    /// <example>
    /// <code>
    /// let sweep = Zaxel.generateSequenceSweep "L0(Q=VRCWEE/W=20/H=20)(1/10/Living)(1.1/6/Entry)" "0,0" [||] 0 None None
    /// </code>
    /// </example>
    let generateSequenceSweep (fullStr: string) (entryAtrFallback: string) (initialOcc: Hxl[]) (elv: int) (ouStrOverride: string option) (ilStrOverride: string option) : (Sqn * LayoutResult)[] =
        let parsedLevels = processFullString fullStr
        Hexel.sqnArray
        |> Array.map (fun sqn ->
            let rooms, bounds, elvs, ratios =
                generateFromParsed parsedLevels entryAtrFallback initialOcc (Some (elv, sqn)) ouStrOverride ilStrOverride
            sqn, { Rooms = rooms; Bounds = bounds; Elevations = elvs; Ratios = ratios })
