namespace Hywe.Core

/// <summary>
/// Mexel (Metrics Hexel / Quantitative Spatial Evaluation)
/// Named as a spinoff on Metrics, Mexel provides quantitative spatial evaluation,
/// configuration scoring, and Space Syntax graph metrics for compiled <see cref="Coxel.Cxl"/> layouts.
/// </summary>
module Mexel =
    open System
    open Hexel
    open Coxel

    /// <summary>Geometric morphology classification for a single room.</summary>
    type RoomProportion =
        | Unplaced
        | Compact
        | Proportionate
        | Elongated

    /// <summary>Overall configuration completeness and target-fulfillment badge.</summary>
    type ScoreBadge =
        | Empty
        | Optimal
        | HighMatch
        | Complete
        | Incomplete

    /// <summary>
    /// Weights controlling how spatial quality dimensions combine into a composite layout score.
    /// </summary>
    /// <remarks>
    /// Values are normalized by their sum in <see cref="scoreLayout"/>; negative weights are clamped to <c>0.0</c>.
    /// </remarks>
    type ScoringWeights = {
        /// <summary>Weight for programmatic target area fulfillment.</summary>
        AreaFit: float
        /// <summary>Weight for plan compactness and room convexity (penalizing tails and lobes).</summary>
        Compactness: float
        /// <summary>Weight for exterior perimeter exposure across rooms.</summary>
        Exposure: float
        /// <summary>Weight for continuous bounding aspect ratio and room convexity.</summary>
        Proportion: float
        /// <summary>Weight for Space Syntax integration, low bottleneck load, and step-depth efficiency.</summary>
        Syntax: float
    }

    /// <summary>
    /// Multi-criteria configuration score breakdown (<c>0.0</c> to <c>100.0</c>) for ranking layout variations.
    /// </summary>
    type CompositeScore = {
        /// <summary>Weighted overall score (<c>0.0</c> to <c>100.0</c>); capped below <c>60.0</c> if any room or required adjacency is missing.</summary>
        Total: float
        /// <summary>Programmatic area-fulfillment sub-score (<c>0.0</c> to <c>100.0</c>).</summary>
        AreaScore: float
        /// <summary>Plan compactness and per-room convexity (tail/lobe-free) sub-score (<c>0.0</c> to <c>100.0</c>).</summary>
        CompactnessScore: float
        /// <summary>Exterior exposure coverage and perimeter intensity sub-score (<c>0.0</c> to <c>100.0</c>).</summary>
        ExposureScore: float
        /// <summary>Continuous aspect-ratio and convexity sub-score (<c>0.0</c> to <c>100.0</c>).</summary>
        ProportionScore: float
        /// <summary>Space Syntax integration, bottleneck, and depth sub-score (<c>0.0</c> to <c>100.0</c>).</summary>
        SyntaxScore: float
        /// <summary>True when every room in the layout received at least one hexel.</summary>
        AllSpacesCreated: bool
        /// <summary>True when all intended <c>Lexel</c> parent-child adjacencies are physically realized.</summary>
        AllRequiredAdjacenciesMet: bool
    }

    /// <summary>Overall plan compactness classification based on isoperimetric quotient.</summary>
    type CompactnessRating =
        | CompactForm
        | BalancedForm
        | SprawledForm

    /// <summary>Programmatic completeness and area-fulfillment score summary.</summary>
    type ConfigurationScore = {
        Score: float
        Badge: ScoreBadge
        CreatedCount: int
        TotalRooms: int
        TargetsMetCount: int
        AllSpacesCreated: bool
        TotalRequiredArea: float
        TotalAchievedArea: float
        AreaDelta: float
    }

    /// <summary>Per-room Space Syntax metrics computed on the compiled physical adjacency graph.</summary>
    type RoomSpaceSyntax = {
        Rfid: string
        Name: string
        StepDepth: int
        Connectivity: int
        MeanDepth: float
        Integration: float
        Control: float
        Betweenness: float
    }

    /// <summary>Level-wide Space Syntax summary across all compiled rooms.</summary>
    type SpaceSyntaxSummary = {
        MeanStepDepth: float
        MaxStepDepth: int
        MeanIntegration: float
        MaxBetweenness: float
        BottleneckRoom: string option
        Rooms: RoomSpaceSyntax[]
    }

    /// <summary>Consolidated KPI and topological summary for a compiled layout.</summary>
    type LayoutMetrics = {
        CompactnessIndex: float
        CompactnessRating: CompactnessRating
        TotalHexels: int
        TotalPerimeter: int
        ExposedCount: int
        TotalRooms: int
        ExposedPct: float
        MaxTreeDepth: int
        SharedEdges: int
        UnionEdges: int
        JaccardDelta: float
        ConfigScore: ConfigurationScore
        SpaceSyntax: SpaceSyntaxSummary
    }

    let private stripMarkerPrefix (id: string) =
        match (id.StartsWith("L") || id.StartsWith("N")) && id.Contains(".") with
        | true -> id.Substring(id.IndexOf('.') + 1)
        | false -> id

    let private isRootLevel0 (rfid: string) (name: string) (elv: int) =
        match elv <> 0 with
        | true -> false
        | false ->
            let stripped = stripMarkerPrefix rfid
            stripped = "1" || name = "Root"

    let private getParentId (id: string) =
        match id.Split('.') with
        | parts when parts.Length > 1 -> Some (String.concat "." parts.[0 .. parts.Length - 2])
        | _ -> None

    /// <summary>
    /// Computes the bounding-box aspect ratio (<c>max(dx, dy) / min(dx, dy)</c>) for a Coxel.
    /// </summary>
    /// <param name="cxl">The Coxel cluster to measure.</param>
    /// <returns>Bounding aspect ratio (&gt;= 1.0).</returns>
    /// <example>
    /// <code>
    /// let sqn = Hexel.Sqn.VRCWEE
    /// let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
    /// let rooms = Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 8, Coxel.Label "Hall") |] [||]
    /// let aspect = Mexel.roomAspect rooms.[0]
    /// </code>
    /// </example>
    let roomAspect (cxl: Cxl) : float =
        match Array.isEmpty cxl.Hxls with
        | true -> 1.0
        | false ->
            let xs = cxl.Hxls |> Array.map (fun h -> let x, _, _ = hxlCrd h in float x)
            let ys = cxl.Hxls |> Array.map (fun h -> let _, y, _ = hxlCrd h in float y)
            let dx = (Array.max xs) - (Array.min xs) + 1.0
            let dy = (Array.max ys) - (Array.min ys) + 1.0
            max dx dy / max 1.0 (min dx dy)

    /// <summary>
    /// Classifies a Coxel's 2D footprint into <see cref="RoomProportion"/> based on its bounding aspect ratio.
    /// </summary>
    /// <param name="cxl">The Coxel cluster to classify.</param>
    /// <returns>A <see cref="RoomProportion"/> union case.</returns>
    /// <example>
    /// <code>
    /// let sqn = Hexel.Sqn.VRCWEE
    /// let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
    /// let rooms = Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 8, Coxel.Label "Hall") |] [||]
    /// let prop = Mexel.classifyProportion rooms.[0]
    /// </code>
    /// </example>
    let classifyProportion (cxl: Cxl) : RoomProportion =
        match Array.isEmpty cxl.Hxls with
        | true -> Unplaced
        | false ->
            let aspect = roomAspect cxl
            match aspect <= 1.35, aspect <= 1.9 with
            | true, _ -> Compact
            | false, true -> Proportionate
            | false, false -> Elongated

    /// <summary>
    /// Computes the isoperimetric compactness index (<c>4 * pi * A / P^2</c>), total hexel count,
    /// and total outer perimeter edge count for a compiled layout.
    /// </summary>
    /// <param name="cxls">Compiled Coxel clusters.</param>
    /// <returns>Tuple <c>(compactnessIndex, totalHexels, totalPerimeter)</c>.</returns>
    /// <example>
    /// <code>
    /// let sqn = Hexel.Sqn.VRCWEE
    /// let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
    /// let rooms = Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 10, Coxel.Label "Hall") |] [||]
    /// let ci, area, perim = Mexel.computeCompactness rooms
    /// </code>
    /// </example>
    let computeCompactness (cxls: Cxl[]) : float * int * int =
        let occKeys =
            cxls
            |> Seq.collect (fun c -> seq { yield packHxl c.Base; yield! c.Hxls |> Seq.map packHxl })
            |> Set.ofSeq
        let totalHexels = occKeys.Count
        let sqn = match Array.tryHead cxls with Some c -> c.Seqn | None -> VRCCNE
        let offsets = neighborOffsets sqn
        let totalPerimeter =
            occKeys
            |> Seq.sumBy (fun k ->
                let x = unpackX k
                let y = unpackY k
                offsets
                |> Array.sumBy (fun (dx, dy) ->
                    match occKeys.Contains(packXY (x + dx) (y + dy)) with
                    | true -> 0
                    | false -> 1))
        let ci =
            match totalPerimeter with
            | 0 -> 0.0
            | p -> (4.0 * Math.PI * float totalHexels) / float (p * p)
        ci, totalHexels, totalPerimeter

    /// <summary>
    /// Computes the Jaccard graph divergence (<c>DeltaJ = 1 - |E_target ∩ E_compiled| / |E_target ∪ E_compiled|</c>)
    /// between the intended <c>Lexel</c> parent-child edges and the realized lattice adjacency matrix.
    /// </summary>
    /// <param name="cxls">Compiled Coxel clusters.</param>
    /// <param name="adjMatrix">Boolean adjacency matrix from <see cref="Coxel.cxlAdj"/>.</param>
    /// <returns>Tuple <c>(sharedEdges, unionEdges, deltaJ)</c>.</returns>
    /// <example>
    /// <code>
    /// let sqn = Hexel.Sqn.VRCWEE
    /// let s1 = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
    /// let s2 = Hexel.Hxl.AV(2, 0, 0) |> Hexel.hxlVld sqn
    /// let rooms = Coxel.coxel sqn 0 [| (s1, Coxel.Refid "1", Coxel.Count 4, Coxel.Label "A"); (s2, Coxel.Refid "1.1", Coxel.Count 4, Coxel.Label "B") |] [||]
    /// let _, adj = Coxel.cxlAdj rooms
    /// let shared, total, deltaJ = Mexel.computeJaccardDelta rooms adj
    /// </code>
    /// </example>
    let computeJaccardDelta (cxls: Cxl[]) (adjMatrix: bool[][]) : int * int * float =
        let targetEdges =
            cxls
            |> Array.choose (fun c ->
                let id = stripMarkerPrefix (prpVlu c.Rfid)
                getParentId id |> Option.map (fun pid -> min id pid, max id pid))
            |> Set.ofArray

        let compiledEdges =
            [| 0 .. cxls.Length - 1 |]
            |> Array.collect (fun i ->
                [| i + 1 .. cxls.Length - 1 |]
                |> Array.choose (fun j ->
                    match i < adjMatrix.Length && j < adjMatrix.[i].Length && adjMatrix.[i].[j] with
                    | true ->
                        let id1 = stripMarkerPrefix (prpVlu cxls.[i].Rfid)
                        let id2 = stripMarkerPrefix (prpVlu cxls.[j].Rfid)
                        Some (min id1 id2, max id1 id2)
                    | false -> None))
            |> Set.ofArray

        let interCount = Set.intersect targetEdges compiledEdges |> Set.count
        let unionCount = Set.union targetEdges compiledEdges |> Set.count
        let deltaJ =
            match unionCount with
            | 0 -> 0.0
            | u -> 1.0 - (float interCount / float u)
        interCount, unionCount, deltaJ

    /// <summary>
    /// Evaluates programmatic completeness (60%) and target area fulfillment (40%) for a level's Coxels.
    /// </summary>
    /// <param name="cxls">Compiled Coxel clusters.</param>
    /// <param name="elv">Elevation layer.</param>
    /// <returns>A <see cref="ConfigurationScore"/> record.</returns>
    /// <example>
    /// <code>
    /// let sqn = Hexel.Sqn.VRCWEE
    /// let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
    /// let rooms = Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 6, Coxel.Label "Hall") |] [||]
    /// let score = Mexel.computeConfigurationScore rooms 0
    /// </code>
    /// </example>
    let computeConfigurationScore (cxls: Cxl[]) (elv: int) : ConfigurationScore =
        let totalRooms = cxls.Length
        match totalRooms with
        | 0 ->
            {
                Score = 0.0; Badge = Empty; CreatedCount = 0; TotalRooms = 0
                TargetsMetCount = 0; AllSpacesCreated = false
                TotalRequiredArea = 0.0; TotalAchievedArea = 0.0; AreaDelta = 0.0
            }
        | _ ->
            let hxlAreaX = 4.0
            let createdCount = cxls |> Array.filter (fun c -> c.Hxls.Length > 0) |> Array.length
            let allSpacesCreated = (createdCount = totalRooms)
            let completenessRatio = float createdCount / float totalRooms

            let perRoom =
                cxls
                |> Array.map (fun c ->
                    let isRoot = isRootLevel0 (prpVlu c.Rfid) (prpVlu c.Name) elv
                    let reqCount = match isRoot with true -> (prpVlu c.Size |> float) + 1.0 | false -> (prpVlu c.Size |> float)
                    let achCount = float c.Hxls.Length
                    let isMet = achCount >= (reqCount * 0.99)
                    let ratio = match reqCount > 0.0 with true -> min 1.0 (achCount / reqCount) | false -> 1.0
                    (isMet, ratio, reqCount * hxlAreaX, achCount * hxlAreaX))

            let targetsMetCount = perRoom |> Array.filter (fun (m, _, _, _) -> m) |> Array.length
            let avgFulfillment = perRoom |> Array.averageBy (fun (_, r, _, _) -> r)
            let totalReq = perRoom |> Array.sumBy (fun (_, _, req, _) -> req)
            let totalAch = perRoom |> Array.sumBy (fun (_, _, _, ach) -> ach)

            let score =
                match allSpacesCreated with
                | true -> 60.0 + (avgFulfillment * 40.0)
                | false -> completenessRatio * 50.0 + (avgFulfillment * 9.0)

            let badge =
                match score >= 99.5, allSpacesCreated && score >= 85.0, allSpacesCreated with
                | true, _, _ -> Optimal
                | false, true, _ -> HighMatch
                | false, false, true -> Complete
                | false, false, false -> Incomplete

            {
                Score = score; Badge = badge; CreatedCount = createdCount; TotalRooms = totalRooms
                TargetsMetCount = targetsMetCount; AllSpacesCreated = allSpacesCreated
                TotalRequiredArea = totalReq; TotalAchievedArea = totalAch; AreaDelta = totalAch - totalReq
            }

    let private shortestPathsFrom (neighbors: int[][]) (startIdx: int) =
        let n = neighbors.Length
        let rec bfs (frontier: int list) (dist: Map<int, int>) =
            match frontier with
            | [] -> dist
            | _ ->
                let nextFrontier, nextDist =
                    frontier
                    |> List.collect (fun u ->
                        let du = dist.[u]
                        neighbors.[u] |> Array.toList |> List.map (fun v -> v, du + 1))
                    |> List.fold (fun (accF, accD) (v, dv) ->
                        match Map.containsKey v accD with
                        | true -> accF, accD
                        | false -> v :: accF, Map.add v dv accD) ([], dist)
                bfs (List.rev nextFrontier) nextDist

        match startIdx >= 0 && startIdx < n with
        | true -> bfs [ startIdx ] (Map.ofList [ (startIdx, 0) ])
        | false -> Map.empty

    let private shortestPathCounts (neighbors: int[][]) (source: int) =
        let n = neighbors.Length
        let rec bfs (frontier: int list) (dist: Map<int, int>) (sigma: Map<int, float>) (preds: Map<int, int list>) (order: int list) =
            match frontier with
            | [] -> dist, sigma, preds, order
            | _ ->
                let nextFrontier, nextDist, nextSigma, nextPreds =
                    frontier
                    |> List.collect (fun v -> neighbors.[v] |> Array.toList |> List.map (fun w -> v, w))
                    |> List.fold (fun (fAcc, dAcc: Map<int, int>, sAcc: Map<int, float>, pAcc: Map<int, int list>) (v, w) ->
                        let dv = dAcc.[v]
                        match Map.tryFind w dAcc with
                        | None ->
                            let nextD = Map.add w (dv + 1) dAcc
                            let nextS = Map.add w sAcc.[v] sAcc
                            let nextP = Map.add w [ v ] pAcc
                            (w :: fAcc), nextD, nextS, nextP
                        | Some dw when dw = dv + 1 ->
                            let curS = Map.tryFind w sAcc |> Option.defaultValue 0.0
                            let curP = Map.tryFind w pAcc |> Option.defaultValue []
                            fAcc, dAcc, Map.add w (curS + sAcc.[v]) sAcc, Map.add w (v :: curP) pAcc
                        | _ -> fAcc, dAcc, sAcc, pAcc) ([], dist, sigma, preds)
                let revNext = List.rev nextFrontier
                bfs revNext nextDist nextSigma nextPreds (revNext @ order)

        match source >= 0 && source < n with
        | false -> Map.empty
        | true ->
            let _, sigma, preds, order = bfs [ source ] (Map.ofList [ (source, 0) ]) (Map.ofList [ (source, 1.0) ]) Map.empty [ source ]
            let delta0 = Map.empty
            let _, finalDelta =
                order
                |> List.fold (fun (sMap, dMap: Map<int, float>) w ->
                    let dw = Map.tryFind w dMap |> Option.defaultValue 0.0
                    let sw = Map.tryFind w sMap |> Option.defaultValue 1.0
                    let ps = Map.tryFind w preds |> Option.defaultValue []
                    let nextD =
                        ps
                        |> List.fold (fun acc v ->
                            let sv = Map.tryFind v sMap |> Option.defaultValue 1.0
                            let dv = Map.tryFind v acc |> Option.defaultValue 0.0
                            Map.add v (dv + (sv / sw) * (1.0 + dw)) acc) dMap
                    sMap, nextD) (sigma, delta0)
            finalDelta |> Map.remove source

    /// <summary>
    /// Computes Space Syntax graph metrics (Step Depth from arrival, Connectivity, Mean Depth,
    /// Hillier &amp; Hanson Integration, Control, and normalized Betweenness Centrality) on the compiled
    /// doorway circulation graph (edges formed where a room's <c>Base</c> doorway hexel connects to another room).
    /// </summary>
    /// <param name="cxls">Compiled Coxel clusters.</param>
    /// <returns>A <see cref="SpaceSyntaxSummary"/> containing per-room and aggregate Space Syntax descriptors.</returns>
    /// <example>
    /// <code>
    /// let sqn = Hexel.Sqn.VRCWEE
    /// let s1 = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
    /// let s2 = Hexel.Hxl.AV(2, 0, 0) |> Hexel.hxlVld sqn
    /// let rooms = Coxel.coxel sqn 0 [| (s1, Coxel.Refid "1", Coxel.Count 4, Coxel.Label "Entry"); (s2, Coxel.Refid "1.1", Coxel.Count 4, Coxel.Label "Living") |] [||]
    /// let syntax = Mexel.computeSpaceSyntax rooms
    /// </code>
    /// </example>
    let computeSpaceSyntax (cxls: Cxl[]) : SpaceSyntaxSummary =
        let n = cxls.Length
        match n with
        | 0 ->
            {
                MeanStepDepth = 0.0; MaxStepDepth = 0; MeanIntegration = 0.0
                MaxBetweenness = 0.0; BottleneckRoom = None; Rooms = [||]
            }
        | _ ->
            let sqn = cxls.[0].Seqn
            let normAV h = let (x, y, z) = hxlCrd h in AV(x, y, z)
            let roomSets =
                cxls
                |> Array.map (fun c ->
                    Array.append [| c.Base |] c.Hxls
                    |> Array.map normAV
                    |> Set.ofArray)

            let doorwayNbrSets =
                cxls
                |> Array.mapi (fun i c ->
                    let otherCells =
                        roomSets
                        |> Array.mapi (fun j s -> match j <> i with true -> Some s | false -> None)
                        |> Array.choose id
                        |> Set.unionMany
                    let doorwayOpt =
                        c.Hxls
                        |> Array.tryFind (fun h ->
                            adjacent sqn (normAV h)
                            |> Array.tail
                            |> Array.exists (fun nbr -> Set.contains (normAV nbr) otherCells))
                    let doorway = doorwayOpt |> Option.defaultValue c.Base
                    adjacent sqn (normAV doorway)
                    |> Array.tail
                    |> Array.map normAV
                    |> Set.ofArray)

            let neighbors =
                [| 0 .. n - 1 |]
                |> Array.map (fun i ->
                    [| 0 .. n - 1 |]
                    |> Array.filter (fun j ->
                        i <> j &&
                        (not (Set.isEmpty (Set.intersect doorwayNbrSets.[i] roomSets.[j])) ||
                         not (Set.isEmpty (Set.intersect doorwayNbrSets.[j] roomSets.[i])))))

            let rootDists = shortestPathsFrom neighbors 0

            let rawBetweenness =
                [| 0 .. n - 1 |]
                |> Array.fold (fun acc s ->
                    let deltas = shortestPathCounts neighbors s
                    deltas |> Map.fold (fun a k v ->
                        let cur = Map.tryFind k a |> Option.defaultValue 0.0
                        Map.add k (cur + v) a) acc) Map.empty

            let normFactor =
                match n > 2 with
                | true -> float ((n - 1) * (n - 2))
                | false -> 1.0

            let roomMetrics =
                cxls
                |> Array.mapi (fun i cxl ->
                    let rfid = prpVlu cxl.Rfid
                    let name = prpVlu cxl.Name
                    let stepDepth = Map.tryFind i rootDists |> Option.defaultValue -1
                    let conn = neighbors.[i].Length
                    let dists = shortestPathsFrom neighbors i
                    let reachable = dists |> Map.filter (fun k _ -> k <> i)
                    let k = reachable.Count + 1
                    let meanDepth =
                        match reachable.Count with
                        | 0 -> 0.0
                        | cnt -> (reachable |> Map.toSeq |> Seq.sumBy (snd >> float)) / float cnt
                    let integration =
                        match k >= 3 with
                        | false -> 1.0
                        | true ->
                            let ra = (2.0 * (meanDepth - 1.0)) / float (k - 2)
                            1.0 / max 0.05 ra
                    let control =
                        neighbors.[i]
                        |> Array.sumBy (fun j ->
                            let deg = neighbors.[j].Length
                            match deg > 0 with true -> 1.0 / float deg | false -> 0.0)
                    let btw = (Map.tryFind i rawBetweenness |> Option.defaultValue 0.0) / normFactor
                    {
                        Rfid = rfid; Name = name; StepDepth = stepDepth; Connectivity = conn
                        MeanDepth = meanDepth; Integration = integration; Control = control; Betweenness = btw
                    })

            let reachableDepths = roomMetrics |> Array.choose (fun r -> match r.StepDepth >= 0 with true -> Some (float r.StepDepth) | false -> None)
            let meanStepDepth = match Array.isEmpty reachableDepths with true -> 0.0 | false -> Array.average reachableDepths
            let maxStepDepth = roomMetrics |> Array.map (fun r -> r.StepDepth) |> Array.max |> max 0
            let meanIntegration = roomMetrics |> Array.averageBy (fun r -> r.Integration)
            let topBottleneck = roomMetrics |> Array.maxBy (fun r -> r.Betweenness)
            let bottleneckRoom =
                match topBottleneck.Betweenness > 0.0 with
                | true -> Some topBottleneck.Name
                | false -> None

            {
                MeanStepDepth = meanStepDepth
                MaxStepDepth = maxStepDepth
                MeanIntegration = meanIntegration
                MaxBetweenness = topBottleneck.Betweenness
                BottleneckRoom = bottleneckRoom
                Rooms = roomMetrics
            }

    /// <summary>
    /// Computes all consolidated layout KPIs, configuration score, and Space Syntax metrics for a compiled level.
    /// </summary>
    /// <param name="cxls">Compiled Coxel clusters.</param>
    /// <param name="exposures">Exterior perimeter exposure counts per Coxel (from <see cref="Coxel.cxlExp"/>).</param>
    /// <param name="elv">Elevation layer.</param>
    /// <returns>A <see cref="LayoutMetrics"/> record containing all quantitative descriptors.</returns>
    /// <example>
    /// <code>
    /// let sqn = Hexel.Sqn.VRCWEE
    /// let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
    /// let rooms = Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 10, Coxel.Label "Hall") |] [||]
    /// let exposures = Coxel.cxlExp rooms sqn 0
    /// let metrics = Mexel.analyzeLayout rooms exposures 0
    /// </code>
    /// </example>
    let analyzeLayout (cxls: Cxl[]) (exposures: int[]) (elv: int) : LayoutMetrics =
        let ci, totalHexels, totalPerimeter = computeCompactness cxls
        let compRating =
            match ci >= 0.67, ci >= 0.60 with
            | true, _ -> CompactForm
            | false, true -> BalancedForm
            | false, false -> SprawledForm

        let exposedCount = exposures |> Array.filter (fun a -> a > 0) |> Array.length
        let exposedPct = match cxls.Length > 0 with true -> (float exposedCount / float cxls.Length) * 100.0 | false -> 0.0
        let maxTreeDepth =
            match Array.isEmpty cxls with
            | true -> 1
            | false -> cxls |> Array.map (fun c -> (prpVlu c.Rfid).Split('.').Length) |> Array.max

        let _, adjMatrix = cxlAdj cxls
        let sharedEdges, unionEdges, deltaJ = computeJaccardDelta cxls adjMatrix
        let configScore = computeConfigurationScore cxls elv
        let spaceSyntax = computeSpaceSyntax cxls

        {
            CompactnessIndex = ci
            CompactnessRating = compRating
            TotalHexels = totalHexels
            TotalPerimeter = totalPerimeter
            ExposedCount = exposedCount
            TotalRooms = cxls.Length
            ExposedPct = exposedPct
            MaxTreeDepth = maxTreeDepth
            SharedEdges = sharedEdges
            UnionEdges = unionEdges
            JaccardDelta = deltaJ
            ConfigScore = configScore
            SpaceSyntax = spaceSyntax
        }

    /// <summary>
    /// Default scoring weights prioritizing exterior exposure (<c>0.30</c>) and convex, tail-free spaces
    /// (<c>Compactness = 0.25</c>, <c>Proportion = 0.20</c>, <c>AreaFit = 0.15</c>, <c>Syntax = 0.10</c>).
    /// </summary>
    let defaultScoringWeights : ScoringWeights = {
        AreaFit = 0.15
        Compactness = 0.25
        Exposure = 0.30
        Proportion = 0.20
        Syntax = 0.10
    }

    /// <summary>
    /// Computes a weighted multi-criteria composite score (<c>0.0</c> to <c>100.0</c>) from <see cref="LayoutMetrics"/>, room geometry, and exposure.
    /// </summary>
    /// <remarks>
    /// Evaluates five continuous dimensions: exterior exposure coverage, per-room convexity (penalizing 1-neighbor tails and lobes),
    /// continuous bounding aspect ratio, programmatic area fulfillment, and Space Syntax efficiency.
    /// Incomplete layouts (<c>not AllSpacesCreated</c>) or layouts missing required <c>Lexel</c> parent-child adjacencies
    /// (<c>not AllRequiredAdjacenciesMet</c>) are capped at <c>59.0</c> so faulty configurations never outrank valid ones.
    /// </remarks>
    /// <param name="weights">Dimension weights (normalized automatically; see <see cref="defaultScoringWeights"/>).</param>
    /// <param name="metrics">Precomputed layout metrics from <see cref="analyzeLayout"/>.</param>
    /// <param name="cxls">Compiled Coxel clusters for the evaluated level.</param>
    /// <returns>A <see cref="CompositeScore"/> record containing the overall <c>Total</c> and per-dimension sub-scores.</returns>
    /// <example>
    /// <code>
    /// let res = Zaxel.generateLayoutResult "L0(Q=VRCCEE)(1/12/Entry)(1.1/10/Hall)" "0,0" [||] None None None
    /// let exposures = res.Rooms |> Array.map (fun _ -> 2)
    /// let metrics = Mexel.analyzeLayout res.Rooms exposures 0
    /// let ranked = Mexel.scoreLayout Mexel.defaultScoringWeights metrics res.Rooms
    /// printfn "Score: %.1f" ranked.Total
    /// </code>
    /// </example>
    let scoreLayout (weights: ScoringWeights) (metrics: LayoutMetrics) (cxls: Cxl[]) : CompositeScore =
        let clamp0100 v = max 0.0 (min 100.0 v)
        match Array.isEmpty cxls with
        | true ->
            {
                Total = 0.0; AreaScore = 0.0
                CompactnessScore = 0.0; ExposureScore = 0.0; ProportionScore = 0.0
                SyntaxScore = 0.0; AllSpacesCreated = false; AllRequiredAdjacenciesMet = false
            }
        | false ->
            let areaScore = clamp0100 metrics.ConfigScore.Score

            // Per-room convexity: reward low perimeter-to-area and zero protruding 1-neighbor tail cells
            let roomConvexity (c: Cxl) =
                match c.Hxls.Length with
                | 0 -> 0.0
                | n when n <= 2 -> 90.0
                | n ->
                    let keys = c.Hxls |> Array.map packHxl |> Set.ofArray
                    let offsets = neighborOffsets c.Seqn
                    let sameNbrCounts =
                        c.Hxls
                        |> Array.map (fun h ->
                            let x, y, _ = hxlCrd h
                            offsets
                            |> Array.sumBy (fun (dx, dy) ->
                                match keys.Contains(packXY (x + dx) (y + dy)) with
                                | true -> 1
                                | false -> 0))
                    let tailCount = sameNbrCounts |> Array.filter (fun cnt -> cnt <= 1) |> Array.length
                    let tailFreeRatio = 1.0 - (float tailCount / float n)
                    let perimEdges = sameNbrCounts |> Array.sumBy (fun cnt -> offsets.Length - cnt)
                    let roomIso =
                        match perimEdges with
                        | 0 -> 0.0
                        | p -> min 1.0 (((4.0 * Math.PI * float n) / float (p * p)) / 0.72)
                    clamp0100 (tailFreeRatio * 55.0 + roomIso * 45.0)

            let avgRoomConvexity = cxls |> Array.averageBy roomConvexity
            let planComp = clamp0100 ((metrics.CompactnessIndex / 0.75) * 100.0)
            let compScore = clamp0100 (avgRoomConvexity * 0.65 + planComp * 0.35)

            // Prioritize maximizing the number of rooms with exterior exposure, with perimeter intensity as tie-breaker
            let avgExposureIntensity =
                match metrics.TotalHexels <= 0 with
                | true -> 0.0
                | false ->
                    min 100.0 ((float metrics.ExposedCount / float cxls.Length) * 80.0 + min 1.0 (float metrics.TotalPerimeter / float (max 1 metrics.TotalHexels) * 0.85) * 20.0)
            let expScore = clamp0100 (metrics.ExposedPct * 0.80 + avgExposureIntensity * 0.20)

            // Continuous proportion curve combined with room convexity to penalize lobes
            let propScore =
                cxls
                |> Array.averageBy (fun c ->
                    match c.Hxls.Length with
                    | 0 -> 0.0
                    | _ ->
                        let aspect = roomAspect c
                        let aspectScore = 100.0 * Math.Exp(-0.35 * max 0.0 (aspect - 1.35))
                        aspectScore * 0.60 + roomConvexity c * 0.40)
                |> clamp0100

            // Combine Space Syntax integration, bottleneck avoidance, and mean step-depth efficiency
            let synScore =
                match cxls.Length <= 1 with
                | true -> 100.0
                | false ->
                    let integPart = min 1.0 (metrics.SpaceSyntax.MeanIntegration / 2.5) * 55.0
                    let btwPart = (1.0 - min 1.0 metrics.SpaceSyntax.MaxBetweenness) * 25.0
                    let depthPart = (1.0 / (1.0 + metrics.SpaceSyntax.MeanStepDepth * 0.25)) * 20.0
                    clamp0100 (integPart + btwPart + depthPart)

            // Hard gate: intended Lexel parent-child edges must all be realized
            let targetEdgeCount =
                cxls
                |> Array.choose (fun c -> getParentId (stripMarkerPrefix (prpVlu c.Rfid)))
                |> Array.length
            let allReqAdjMet = metrics.SharedEdges >= targetEdgeCount

            let wSum =
                max 0.0 weights.AreaFit + max 0.0 weights.Compactness +
                max 0.0 weights.Exposure + max 0.0 weights.Proportion + max 0.0 weights.Syntax
            let rawTotal =
                match wSum <= 1e-9 with
                | true -> 0.0
                | false ->
                    (max 0.0 weights.AreaFit * areaScore +
                     max 0.0 weights.Compactness * compScore +
                     max 0.0 weights.Exposure * expScore +
                     max 0.0 weights.Proportion * propScore +
                     max 0.0 weights.Syntax * synScore) / wSum

            let allCreated = metrics.ConfigScore.AllSpacesCreated
            let finalTotal =
                match allCreated, allReqAdjMet with
                | true, true -> clamp0100 rawTotal
                | _, adjMet ->
                    let completeness = float metrics.ConfigScore.CreatedCount / float (max 1 metrics.ConfigScore.TotalRooms)
                    let adjFactor = match adjMet with true -> 1.0 | false -> 0.85
                    min 59.0 (rawTotal * completeness * adjFactor)

            {
                Total = finalTotal
                AreaScore = areaScore
                CompactnessScore = compScore
                ExposureScore = expScore
                ProportionScore = propScore
                SyntaxScore = synScore
                AllSpacesCreated = allCreated
                AllRequiredAdjacenciesMet = allReqAdjMet
            }

    /// <summary>
    /// Options controlling simulated-annealing joint base-seed selection in <see cref="optimizeChildBases"/>.
    /// </summary>
    type BaseSelectionOptions = {
        /// <summary>Maximum number of candidate seed-vector evaluations.</summary>
        MaxEvaluations: int
        /// <summary>Required sibling adjacency pairs as 0-based indices into the generated children array.</summary>
        RequiredAdjacencies: (int * int)[]
        /// <summary>Scoring weights forwarded to <see cref="scoreLayout"/>.</summary>
        Weights: ScoringWeights
        /// <summary>Initial simulated annealing temperature.</summary>
        InitialTemperature: float
        /// <summary>Geometric cooling factor applied after each evaluation step.</summary>
        CoolingRate: float
        /// <summary>Deterministic PRNG seed for reproducible search.</summary>
        Seed: int
    }

    /// <summary>
    /// Default options for <see cref="optimizeChildBases"/> (80 evaluations, no extra sibling adjacency constraints).
    /// </summary>
    let defaultBaseSelectionOptions : BaseSelectionOptions = {
        MaxEvaluations = 80
        RequiredAdjacencies = [||]
        Weights = defaultScoringWeights
        InitialTemperature = 15.0
        CoolingRate = 0.94
        Seed = 42
    }

    /// <summary>
    /// Result of running <see cref="optimizeChildBases"/> over parent-boundary candidate seeds.
    /// </summary>
    type BaseSelectionResult = {
        /// <summary>Updated parent host Coxel.</summary>
        Host: Cxl
        /// <summary>Synthesized child Coxels grown from <see cref="SelectedBases"/>.</summary>
        Children: Cxl[]
        /// <summary>Best parent-boundary base seeds discovered (aligned with child specs).</summary>
        SelectedBases: Hxl[]
        /// <summary>Number of requested sibling adjacency pairs physically realized.</summary>
        RequiredAdjacenciesMet: int
        /// <summary>Total number of requested sibling adjacency pairs.</summary>
        RequiredAdjacenciesTotal: int
        /// <summary>Total child hexels created across all children.</summary>
        TotalChildCells: int
        /// <summary>Total target child hexels requested in the branch specification.</summary>
        TotalTargetChildCells: int
        /// <summary>Composite Mexel layout score for the best discovered candidate.</summary>
        Score: CompositeScore
        /// <summary>Scalar objective maximized by simulated annealing.</summary>
        Objective: float
        /// <summary>Number of candidate seed-vectors evaluated.</summary>
        Evaluations: int
    }

    /// <summary>
    /// Runs simulated annealing over parent-boundary base seeds (from <see cref="Coxel.hostBoundaryCells"/>)
    /// to jointly place child Coxels, maximizing completeness, target cell fulfillment, required sibling adjacencies,
    /// and <see cref="scoreLayout"/>.
    /// </summary>
    /// <param name="sqn">Traversal sequence defining lattice adjacency.</param>
    /// <param name="elv">Elevation layer.</param>
    /// <param name="bsCx">Parent host Coxel.</param>
    /// <param name="tre">Branch specification array: <c>[| parent; child0; child1; ... |]</c>.</param>
    /// <param name="occ">Already occupied obstacle hexels.</param>
    /// <param name="options">Simulated annealing configuration (see <see cref="defaultBaseSelectionOptions"/>).</param>
    /// <returns>A <see cref="BaseSelectionResult"/> containing the best host, children, bases, and scores.</returns>
    let optimizeChildBases
        (sqn: Sqn)
        (elv: int)
        (bsCx: Cxl)
        (tre: (Prp*Prp*Prp)[])
        (occ: Hxl[])
        (options: BaseSelectionOptions) : BaseSelectionResult =
        let childSpecs = if tre.Length > 1 then Array.tail tre else [||]
        let childCount = childSpecs.Length
        let targetChildCells = childSpecs |> Array.sumBy (fun (_, c, _) -> max 1 (int (prpVlu c)))
        let occSet = hxlKeySet occ

        // Normalize required adjacency pairs to valid distinct pairs within [0 .. childCount - 1]
        let reqPairs =
            options.RequiredAdjacencies
            |> Array.choose (fun (a, b) ->
                if a >= 0 && b >= 0 && a < childCount && b < childCount && a <> b then
                    Some (min a b, max a b)
                else
                    None)
            |> Array.distinct

        let countAdjMet (children: Cxl[]) =
            reqPairs
            |> Array.sumBy (fun (a, b) ->
                if a < children.Length && b < children.Length
                   && not (Array.isEmpty children.[a].Hxls)
                   && not (Array.isEmpty children.[b].Hxls)
                   && Opxel.areAdjacent sqn children.[a] children.[b] then 1 else 0)

        let evaluate (host: Cxl) (children: Cxl[]) (bases: Hxl[]) =
            let allRooms = Array.append [| host |] children
            let exposures = cxlExp allRooms sqn elv
            let metrics = analyzeLayout allRooms exposures elv
            let score = scoreLayout options.Weights metrics allRooms
            let adjMet = countAdjMet children
            let totalCells = children |> Array.sumBy (fun c -> c.Hxls.Length)
            let nonEmpty = children |> Array.filter (fun c -> not (Array.isEmpty c.Hxls)) |> Array.length
            let createdRatio = if childCount = 0 then 1.0 else float nonEmpty / float childCount
            let cellRatio = if targetChildCells = 0 then 1.0 else min 1.0 (float totalCells / float targetChildCells)
            let adjRatio = if reqPairs.Length = 0 then 1.0 else float adjMet / float reqPairs.Length
            let objective =
                createdRatio * 200.0
                + cellRatio * 150.0
                + adjRatio * 150.0
                + score.Total
            {
                Host = host
                Children = children
                SelectedBases = bases
                RequiredAdjacenciesMet = adjMet
                RequiredAdjacenciesTotal = reqPairs.Length
                TotalChildCells = totalCells
                TotalTargetChildCells = targetChildCells
                Score = score
                Objective = objective
                Evaluations = 1
            }

        if childCount = 0 then
            evaluate bsCx [||] [||]
        else
            // First ensure host has enough boundary cells by delegating once if needed
            let baseHost =
                let initialBoundary = hostBoundaryCells sqn bsCx.Hxls occSet
                if initialBoundary.Length >= childCount then
                    bsCx
                else
                    let expanded, _ = coxelChildrenWithKeys sqn elv bsCx tre (System.Collections.Generic.HashSet<int64>(occSet))
                    expanded

            let boundary = hostBoundaryCells sqn baseHost.Hxls occSet
            if boundary.Length <= childCount then
                let host, children = coxelChildrenFromSeedsWithKeys sqn elv baseHost tre boundary (System.Collections.Generic.HashSet<int64>(occSet))
                evaluate host children boundary
            else
                let m = boundary.Length
                let maxEvals = max 1 options.MaxEvaluations
                let rng = System.Random(options.Seed)

                // Initial seed indices evenly spaced around the angularly ordered parent boundary
                let initialIdx =
                    Array.init childCount (fun i ->
                        let raw = (i * m) / childCount
                        raw % m)

                let pickNeighbor (state: int[]) =
                    let next = Array.copy state
                    let move = rng.Next(3)
                    if move = 0 && childCount >= 2 then
                        // Swap two children's base assignments (effective for matching adjacency graphs)
                        let i = rng.Next(childCount)
                        let mutable j = rng.Next(childCount - 1)
                        if j >= i then j <- j + 1
                        let tmp = next.[i]
                        next.[i] <- next.[j]
                        next.[j] <- tmp
                    else
                        let i = rng.Next(childCount)
                        let used = System.Collections.Generic.HashSet<int>(next)
                        used.Remove(next.[i]) |> ignore
                        if move = 1 then
                            // Local shift along the boundary perimeter
                            let dir = if rng.Next(2) = 0 then 1 else -1
                            let step = 1 + rng.Next(max 1 (min 3 (m / max 2 childCount)))
                            let mutable cand = (next.[i] + dir * step + m * 2) % m
                            let mutable tries = 0
                            while used.Contains(cand) && tries < m do
                                cand <- (cand + dir + m) % m
                                tries <- tries + 1
                            if not (used.Contains(cand)) then
                                next.[i] <- cand
                        else
                            // Global jump to an unused boundary cell
                            let free =
                                [| 0 .. m - 1 |]
                                |> Array.filter (fun idx -> not (used.Contains(idx)))
                            if free.Length > 0 then
                                next.[i] <- free.[rng.Next(free.Length)]
                    next

                let evalIndices (idxs: int[]) =
                    let seeds = idxs |> Array.map (fun i -> boundary.[i])
                    let host, children =
                        coxelChildrenFromSeedsWithKeys
                            sqn elv baseHost tre seeds
                            (System.Collections.Generic.HashSet<int64>(occSet))
                    evaluate host children seeds

                let initRes = evalIndices initialIdx
                let mutable curIdx = initialIdx
                let mutable curObj = initRes.Objective
                let mutable best = initRes
                let mutable temp = max 1e-6 options.InitialTemperature
                let mutable evals = 1

                while evals < maxEvals do
                    let candIdx = pickNeighbor curIdx
                    let candRes = evalIndices candIdx
                    evals <- evals + 1

                    let delta = candRes.Objective - curObj
                    let accept =
                        delta >= 0.0 || rng.NextDouble() < System.Math.Exp(delta / temp)
                    if accept then
                        curIdx <- candIdx
                        curObj <- candRes.Objective
                    if candRes.Objective > best.Objective then
                        best <- candRes

                    temp <- max 1e-6 (temp * options.CoolingRate)

                { best with Evaluations = evals }
