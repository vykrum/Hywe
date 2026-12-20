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

    /// <summary>Weights controlling how spatial quality dimensions combine into a composite layout score.</summary>
    type ScoringWeights = {
        AreaFit: float
        Adjacency: float
        Compactness: float
        Exposure: float
        Proportion: float
        Syntax: float
    }

    /// <summary>Multi-criteria configuration score breakdown (0 to 100) for ranking layout variations.</summary>
    type CompositeScore = {
        Total: float
        AreaScore: float
        AdjacencyScore: float
        CompactnessScore: float
        ExposureScore: float
        ProportionScore: float
        SyntaxScore: float
        AllSpacesCreated: bool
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
        let occKeys = System.Collections.Generic.HashSet<int64>()
        cxls |> Array.iter (fun c ->
            occKeys.Add(packHxl c.Base) |> ignore
            c.Hxls |> Array.iter (fun h -> occKeys.Add(packHxl h) |> ignore))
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

    /// <summary>Balanced default scoring weights prioritizing area fit and adjacency fidelity.</summary>
    let defaultScoringWeights : ScoringWeights = {
        AreaFit = 0.25
        Adjacency = 0.25
        Compactness = 0.15
        Exposure = 0.15
        Proportion = 0.10
        Syntax = 0.10
    }

    /// <summary>
    /// Computes a weighted multi-criteria composite score (0 to 100) from <see cref="LayoutMetrics"/> and room proportions.
    /// Incomplete layouts (with unplaced rooms) are capped below 60 so they never outrank complete configurations.
    /// </summary>
    let scoreLayout (weights: ScoringWeights) (metrics: LayoutMetrics) (cxls: Cxl[]) : CompositeScore =
        let clamp0100 v = max 0.0 (min 100.0 v)
        if Array.isEmpty cxls then
            {
                Total = 0.0; AreaScore = 0.0; AdjacencyScore = 0.0
                CompactnessScore = 0.0; ExposureScore = 0.0; ProportionScore = 0.0
                SyntaxScore = 0.0; AllSpacesCreated = false
            }
        else
            let areaScore = clamp0100 metrics.ConfigScore.Score
            let adjScore = clamp0100 ((1.0 - metrics.JaccardDelta) * 100.0)
            let compScore = clamp0100 ((metrics.CompactnessIndex / 0.72) * 100.0)
            let expScore = clamp0100 metrics.ExposedPct
            let propScore =
                cxls
                |> Array.averageBy (fun c ->
                    match classifyProportion c with
                    | Compact -> 100.0
                    | Proportionate -> 90.0
                    | Elongated -> 45.0
                    | Unplaced -> 0.0)
                |> clamp0100
            let synScore =
                if cxls.Length <= 1 then 100.0
                else
                    let integPart = min 1.0 (metrics.SpaceSyntax.MeanIntegration / 2.5) * 75.0
                    let btwPart = (1.0 - min 1.0 metrics.SpaceSyntax.MaxBetweenness) * 25.0
                    clamp0100 (integPart + btwPart)

            let wSum =
                max 0.0 weights.AreaFit + max 0.0 weights.Adjacency + max 0.0 weights.Compactness +
                max 0.0 weights.Exposure + max 0.0 weights.Proportion + max 0.0 weights.Syntax
            let rawTotal =
                if wSum <= 1e-9 then 0.0
                else
                    (max 0.0 weights.AreaFit * areaScore +
                     max 0.0 weights.Adjacency * adjScore +
                     max 0.0 weights.Compactness * compScore +
                     max 0.0 weights.Exposure * expScore +
                     max 0.0 weights.Proportion * propScore +
                     max 0.0 weights.Syntax * synScore) / wSum

            let allCreated = metrics.ConfigScore.AllSpacesCreated
            let finalTotal =
                if allCreated then clamp0100 rawTotal
                else
                    let completeness = float metrics.ConfigScore.CreatedCount / float (max 1 metrics.ConfigScore.TotalRooms)
                    min 59.0 (rawTotal * completeness)

            {
                Total = finalTotal
                AreaScore = areaScore
                AdjacencyScore = adjScore
                CompactnessScore = compScore
                ExposureScore = expScore
                ProportionScore = propScore
                SyntaxScore = synScore
                AllSpacesCreated = allCreated
            }
