namespace Hywe.Core

/// <summary>
/// Asxel (Assembly of Hexels)
/// Provides pure, abstract topological and discrete geometric decomposition strategies
/// organized into two composable functional layers in 2x integer lattice space:
/// <list type="bullet">
/// <item><description><c>Primitives</c>: per-hexel discrete shapes (irregular hexagon, square block, running-bond staggered squares, etc.).</description></item>
/// <item><description><c>Refinements</c>: pure transforms and optimizations over cell sets (edge dissolution, orthogonal rectification, collinear cleanup).</description></item>
/// </list>
/// Contains no visual, SVG, or presentation concerns.
/// </summary>
module Asxel =
    open Hexel
    open Coxel

    /// <summary>
    /// A discrete geometric/topological element expressed in 2x half-unit integer lattice coordinates.
    /// </summary>
    type Element2x =
        /// <summary>Closed boundary loops (outer loop at index 0, followed by any interior hole loops).</summary>
        | LoopSet of loops: (int * int)[][]
        /// <summary>A sub-cell derived from a source <see cref="Hxl"/> with a stable local index and closed/ordered vertex loop.</summary>
        | Cell of source: Hxl * index: int * verts: (int * int)[]

    /// <summary>
    /// Abstract decomposition output for a single <see cref="Cxl"/> produced by a named strategy.
    /// </summary>
    type Assembly = {
        /// <summary>The originating Coxel.</summary>
        Coxel: Cxl
        /// <summary>Identifier of the strategy that produced this assembly.</summary>
        StrategyId: string
        /// <summary>The decomposed elements in 2x integer lattice coordinates.</summary>
        Elements: Element2x[]
    }

    /// <summary>
    /// Pluggable decomposition strategy that transforms a <see cref="Cxl"/> at an elevation into an <see cref="Assembly"/>.
    /// </summary>
    type Strategy = {
        /// <summary>Stable machine-readable identifier.</summary>
        Id: string
        /// <summary>Human-readable strategy name.</summary>
        Name: string
        /// <summary>Decomposes a single Coxel at the given elevation into abstract 2x lattice elements.</summary>
        Assemble: int -> Cxl -> Assembly
    }

    let private isOddRowOrCol (sqn: Sqn) (hxl: Hxl) : bool =
        let x, y, _ = hxlCrd hxl
        match sqn with
        | Vertical -> abs (y % 4) = 2
        | Horizontal -> abs (x % 4) = 2

    let private uniqueCoxelHexels (cxl: Cxl) : Hxl[] =
        match cxl.Hxls with
        | [||] -> [||]
        | hxls ->
            Array.append [| cxl.Base |] hxls
            |> Array.distinctBy packHxl

    let private toLoopSetElements (loops: (int * int)[][]) : Element2x[] =
        match loops with
        | [||] -> [||]
        | ls -> [| LoopSet ls |]

    let private makeAssembly (strategyId: string) (cxl: Cxl) (loops: (int * int)[][]) : Assembly =
        {
            Coxel = cxl
            StrategyId = strategyId
            Elements = toLoopSetElements loops
        }

    // =========================================================================
    // Layer 1: Basic Primitives (per-hexel shapes in 2x integer lattice space)
    // =========================================================================

    /// <summary>
    /// Basic per-hexel discrete primitives in 2x half-unit integer lattice coordinates.
    /// Add new shapes (e.g. arrow, chamfered cell, dual polygon) here and compose them
    /// with <see cref="Refinements"/> to form strategies.
    /// </summary>
    module Primitives =

        /// <summary>
        /// Exact irregular hexagon corner vertices of a single <see cref="Hxl"/> (Voronoi/dual cell).
        /// For <c>Horizontal</c> (flat-top), centered at (0,0) this matches the shifted unit polygon
        /// (0,1)-(1,2)-(2,2)-(3,1)-(2,0)-(1,0). For <c>Vertical</c> (pointy-top), it is the exact transpose.
        /// </summary>
        let irregularHexagon (sqn: Sqn) (hxl: Hxl) : Element2x =
            let x, y, _ = hxlCrd hxl
            let cx, cy = 2 * x, 2 * y
            let verts =
                match sqn with
                | Horizontal ->
                    [| (cx - 3, cy); (cx - 1, cy + 2); (cx + 1, cy + 2); (cx + 3, cy); (cx + 1, cy - 2); (cx - 1, cy - 2) |]
                | Vertical ->
                    [| (cx, cy - 3); (cx + 2, cy - 1); (cx + 2, cy + 1); (cx, cy + 3); (cx - 2, cy + 1); (cx - 2, cy - 1) |]
            Cell(hxl, 0, verts)

        /// <summary>
        /// Single aligned 4x4 square block (clockwise winding) centered on a <see cref="Hxl"/>.
        /// Preserves exact hexel centers with a 1-block stagger across odd rows/columns.
        /// </summary>
        let squareBlock (hxl: Hxl) : Element2x =
            let x, y, _ = hxlCrd hxl
            let cx, cy = 2 * x, 2 * y
            Cell(hxl, 0, [| (cx - 2, cy - 2); (cx + 2, cy - 2); (cx + 2, cy + 2); (cx - 2, cy + 2) |])

        /// <summary>
        /// Four running-bond 2x2 sub-squares (clockwise winding) centered on a <see cref="Hxl"/>
        /// with a half-square (1-unit in 2x space) offset between the two inner rows (Vertical)
        /// or columns (Horizontal). Tiles seamlessly with zero overlap and zero gaps.
        /// </summary>
        let staggeredSquares (sqn: Sqn) (hxl: Hxl) : Element2x[] =
            let x, y, _ = hxlCrd hxl
            let cx, cy = 2 * x, 2 * y
            match sqn with
            | Vertical ->
                [|
                    Cell(hxl, 0, [| (cx - 3, cy - 2); (cx - 1, cy - 2); (cx - 1, cy); (cx - 3, cy) |])
                    Cell(hxl, 1, [| (cx - 1, cy - 2); (cx + 1, cy - 2); (cx + 1, cy); (cx - 1, cy) |])
                    Cell(hxl, 2, [| (cx, cy); (cx + 2, cy); (cx + 2, cy + 2); (cx, cy + 2) |])
                    Cell(hxl, 3, [| (cx - 2, cy); (cx, cy); (cx, cy + 2); (cx - 2, cy + 2) |])
                |]
            | Horizontal ->
                [|
                    Cell(hxl, 0, [| (cx - 2, cy - 3); (cx, cy - 3); (cx, cy - 1); (cx - 2, cy - 1) |])
                    Cell(hxl, 1, [| (cx - 2, cy - 1); (cx, cy - 1); (cx, cy + 1); (cx - 2, cy + 1) |])
                    Cell(hxl, 2, [| (cx, cy); (cx + 2, cy); (cx + 2, cy + 2); (cx, cy + 2) |])
                    Cell(hxl, 3, [| (cx, cy - 2); (cx + 2, cy - 2); (cx + 2, cy); (cx, cy) |])
                |]

    // =========================================================================
    // Layer 2: Optimizations & Refinements (pure transforms over Element2x[])
    // =========================================================================

    /// <summary>
    /// Pure topological refinements and optimizations built on top of <see cref="Primitives"/>:
    /// edge dissolution into closed perimeter/hole loops, orthogonal grid rectification,
    /// and parity-shift alignment.
    /// </summary>
    module Refinements =

        /// <summary>Computes twice the signed shoelace area of a closed integer polygon.</summary>
        let signedArea2 (pts: (int * int)[]) : int64 =
            match pts.Length with
            | n when n < 3 -> 0L
            | n ->
                pts
                |> Array.mapi (fun i (x1, y1) ->
                    let x2, y2 = pts.[(i + 1) % n]
                    int64 x1 * int64 y2 - int64 x2 * int64 y1)
                |> Array.sum

        /// <summary>Removes collinear intermediate vertices from a closed integer polygon loop.</summary>
        let removeCollinearClosed (pts: (int * int)[]) : (int * int)[] =
            let rec simplify (ring: (int * int)[]) =
                match ring.Length with
                | n when n < 4 -> ring
                | n ->
                    let kept =
                        ring
                        |> Array.mapi (fun i ((x2, y2) as p2) ->
                            let x1, y1 = ring.[(i + n - 1) % n]
                            let x3, y3 = ring.[(i + 1) % n]
                            let cross = int64 (y2 - y1) * int64 (x3 - x2) - int64 (y3 - y2) * int64 (x2 - x1)
                            p2, cross <> 0L)
                        |> Array.choose (function
                            | p, true -> Some p
                            | _, false -> None)
                    match kept.Length < n && kept.Length >= 3 with
                    | true -> simplify kept
                    | false -> ring
            simplify pts

        let private splitEdgeToUnitSegments ((ax, ay) as a: int * int) ((bx, by) as b: int * int) : ((int * int) * (int * int)) seq =
            match ax = bx, ay = by, abs (by - ay) > 1, abs (bx - ax) > 1 with
            | true, false, true, _ ->
                let step = sign (by - ay)
                seq { ay .. step .. (by - step) }
                |> Seq.map (fun y -> (ax, y), (ax, y + step))
            | false, true, _, true ->
                let step = sign (bx - ax)
                seq { ax .. step .. (bx - step) }
                |> Seq.map (fun x -> (x, ay), (x + step, ay))
            | _ ->
                Seq.singleton (a, b)

        let private cancelEdge (edgeSet: Set<(int * int) * (int * int)>) ((a, b) as edge: (int * int) * (int * int)) =
            match a = b, Set.contains (b, a) edgeSet with
            | true, _ -> edgeSet
            | false, true -> Set.remove (b, a) edgeSet
            | false, false -> Set.add edge edgeSet

        let private normalizeAngleDiff (diff: float) : float =
            let rec wrap d =
                match d <= -System.Math.PI, d > System.Math.PI with
                | true, _ -> wrap (d + 2.0 * System.Math.PI)
                | _, true -> wrap (d - 2.0 * System.Math.PI)
                | false, false -> d
            wrap diff

        let private removeFirst (target: 'a) (items: 'a list) : 'a list =
            let rec loop acc = function
                | [] -> List.rev acc
                | h :: t when h = target -> List.rev acc @ t
                | h :: t -> loop (h :: acc) t
            loop [] items

        let private pickNextVertex (prev: int * int) (curr: int * int) (cands: (int * int) list) : (int * int) * (int * int) list =
            match cands with
            | [ single ] -> single, []
            | _ ->
                let inAngle = System.Math.Atan2(float (snd curr - snd prev), float (fst curr - fst prev))
                let turnAngle nxt =
                    let outAngle = System.Math.Atan2(float (snd nxt - snd curr), float (fst nxt - fst curr))
                    normalizeAngleDiff (outAngle - inAngle)
                let chosen = cands |> List.minBy turnAngle
                chosen, removeFirst chosen cands

        let private removeOutgoing (a: int * int) (b: int * int) (outgoing: Map<int * int, (int * int) list>) =
            match Map.tryFind a outgoing with
            | None -> outgoing
            | Some cands ->
                match removeFirst b cands with
                | [] -> Map.remove a outgoing
                | rest -> Map.add a rest outgoing

        /// <summary>
        /// Dissolves non-overlapping integer-coordinate cell polygons sharing exact edges (including
        /// axis-aligned half-edge T-junctions) into closed outer and interior hole boundary loops,
        /// sorted largest absolute area first (outer perimeter at index 0, holes thereafter).
        /// </summary>
        let dissolve (cells: Element2x[]) : (int * int)[][] =
            let edgeSet =
                cells
                |> Seq.collect (function
                    | Cell(_, _, rawVerts) when rawVerts.Length >= 3 ->
                        let verts =
                            match signedArea2 rawVerts < 0L with
                            | true -> Array.rev rawVerts
                            | false -> rawVerts
                        let n = verts.Length
                        seq { 0 .. n - 1 }
                        |> Seq.collect (fun i -> splitEdgeToUnitSegments verts.[i] verts.[(i + 1) % n])
                    | _ -> Seq.empty)
                |> Seq.fold cancelEdge Set.empty

            let initialOutgoing =
                edgeSet
                |> Seq.fold (fun acc (a, b) ->
                    let updated =
                        match Map.tryFind a acc with
                        | Some list -> b :: list
                        | None -> [ b ]
                    Map.add a updated acc) Map.empty

            let rec traceRing startV prev curr edges outgoing acc =
                match curr = startV with
                | true -> List.rev acc |> List.toArray, edges, outgoing
                | false ->
                    match Map.tryFind curr outgoing with
                    | Some cands when not (List.isEmpty cands) ->
                        let nxt, remaining = pickNextVertex prev curr cands
                        let nextEdges = Set.remove (curr, nxt) edges
                        let nextOutgoing =
                            match remaining with
                            | [] -> Map.remove curr outgoing
                            | rs -> Map.add curr rs outgoing
                        traceRing startV curr nxt nextEdges nextOutgoing (curr :: acc)
                    | _ ->
                        List.rev acc |> List.toArray, edges, outgoing

            let rec traceAll edges outgoing acc =
                match Set.isEmpty edges with
                | true -> acc
                | false ->
                    let (startV, secondV) as firstEdge = Set.minElement edges
                    let edges1 = Set.remove firstEdge edges
                    let outgoing1 = removeOutgoing startV secondV outgoing
                    let rawRing, edges2, outgoing2 = traceRing startV startV secondV edges1 outgoing1 [ startV ]
                    let cleaned = removeCollinearClosed rawRing
                    let nextAcc =
                        match cleaned.Length >= 3 with
                        | true -> cleaned :: acc
                        | false -> acc
                    traceAll edges2 outgoing2 nextAcc

            traceAll edgeSet initialOutgoing []
            |> List.toArray
            |> Array.sortByDescending (signedArea2 >> abs)

        /// <summary>
        /// Chooses the orthogonal row/column alignment shift (<c>+1</c> or <c>-1</c>) that aligns
        /// alternating odd rows (Vertical) or odd columns (Horizontal) flush with the even rows/columns.
        /// When odd rows/columns protrude below the even minimum, returns <c>+1</c>; otherwise <c>-1</c>.
        /// </summary>
        let chooseOrthogonalShift (sqn: Sqn) (hxls: Hxl[]) : int =
            let primaryCoord h =
                let x, y, _ = hxlCrd h
                match sqn with
                | Vertical -> x
                | Horizontal -> y

            let odd, even = hxls |> Array.partition (isOddRowOrCol sqn)
            match odd, even with
            | [||], _ | _, [||] -> -1
            | oddArr, evenArr ->
                let evenMin = evenArr |> Array.minBy primaryCoord |> primaryCoord
                let oddMin = oddArr |> Array.minBy primaryCoord |> primaryCoord
                match oddMin < evenMin with
                | true -> 1
                | false -> -1

        /// <summary>
        /// Shifts a sequence of staggered <see cref="Element2x.Cell"/> elements onto a pure orthogonal
        /// grid by offsetting odd rows (Vertical) or odd columns (Horizontal) by <c>shift</c> hexel
        /// half-steps (<c>2 * shift</c> in 2x coordinates).
        /// </summary>
        let rectify (shift: int) (sqn: Sqn) (blocks: Element2x[]) : Element2x[] =
            let delta = 2 * shift
            let dx, dy =
                match sqn with
                | Vertical -> delta, 0
                | Horizontal -> 0, delta

            blocks
            |> Array.map (function
                | Cell(src, idx, verts) ->
                    match isOddRowOrCol sqn src with
                    | false -> Cell(src, idx, verts)
                    | true ->
                        Cell(src, idx, verts |> Array.map (fun (vx, vy) -> (vx + dx, vy + dy)))
                | other -> other)

    // =========================================================================
    // Top-level aliases (convenience & backwards compatibility)
    // =========================================================================

    /// <summary>Alias for <see cref="Primitives.irregularHexagon"/>.</summary>
    let hexelToIrregularHexagon = Primitives.irregularHexagon

    /// <summary>Alias for <see cref="Primitives.squareBlock"/>.</summary>
    let hexelToSquareBlock = Primitives.squareBlock

    /// <summary>Alias for <see cref="Primitives.staggeredSquares"/>.</summary>
    let hexelToStaggeredSquares = Primitives.staggeredSquares

    /// <summary>Alias for <see cref="Refinements.chooseOrthogonalShift"/>.</summary>
    let chooseOrthogonalShift = Refinements.chooseOrthogonalShift

    /// <summary>Alias for <see cref="Refinements.dissolve"/>.</summary>
    let dissolveCellsToLoops = Refinements.dissolve

    /// <summary>Alias for <see cref="Refinements.rectify"/>.</summary>
    let rectifyBlocks = Refinements.rectify

    /// <summary>Collects the raw 4x4 staggered square block cells for all unique hexels in a <see cref="Cxl"/>.</summary>
    let squareBlocks (cxl: Cxl) : Element2x[] =
        uniqueCoxelHexels cxl
        |> Array.map Primitives.squareBlock

    /// <summary>Maps a single <see cref="Hxl"/> onto a pure orthogonal 4x4 grid with the given shift.</summary>
    let hexelToOrthogonalBlockWith (shift: int) (sqn: Sqn) (hxl: Hxl) : Element2x =
        [| Primitives.squareBlock hxl |]
        |> Refinements.rectify shift sqn
        |> Array.head

    /// <summary>Maps a single <see cref="Hxl"/> onto a pure orthogonal 4x4 grid (default shift <c>-1</c>).</summary>
    let hexelToOrthogonalBlock (sqn: Sqn) (hxl: Hxl) : Element2x =
        hexelToOrthogonalBlockWith -1 sqn hxl

    // =========================================================================
    // Layer 3: Strategy Presets (Primitives + Refinements composed as pipelines)
    // =========================================================================

    /// <summary>
    /// Current default decomposition: traces cleaned 2x outer perimeter and interior hole loops
    /// via <see cref="Coxel.cxlPrmLoops2x"/> and <see cref="Goxel.cleanPolygon2x"/>.
    /// </summary>
    let perimeterLoops : Strategy =
        {
            Id = "perimeter-loops"
            Name = "Perimeter Loops"
            Assemble = fun elv cxl ->
                cxlPrmLoops2x cxl elv
                |> Array.map (Goxel.cleanPolygon2x cxl.Seqn)
                |> Array.filter (fun pts -> pts.Length >= 3)
                |> makeAssembly "perimeter-loops" cxl
        }

    /// <summary>
    /// Per-cell irregular hexagon primitive dissolved into closed outer and interior hole loops.
    /// </summary>
    let irregularHexagons : Strategy =
        {
            Id = "irregular-hexagons"
            Name = "Irregular Hexagons"
            Assemble = fun _elv cxl ->
                uniqueCoxelHexels cxl
                |> Array.map (Primitives.irregularHexagon cxl.Seqn)
                |> Refinements.dissolve
                |> makeAssembly "irregular-hexagons" cxl
        }

    /// <summary>
    /// Running-bond staggered-square primitive (4 sub-squares per hexel, half-square offset)
    /// dissolved into closed outer and interior hole loops.
    /// </summary>
    let staggeredSquares : Strategy =
        {
            Id = "staggered-squares"
            Name = "Staggered Squares"
            Assemble = fun _elv cxl ->
                uniqueCoxelHexels cxl
                |> Array.collect (Primitives.staggeredSquares cxl.Seqn)
                |> Refinements.dissolve
                |> makeAssembly "staggered-squares" cxl
        }

    let private assembleOrthogonalWithShift (shift: int) (cxl: Cxl) : Assembly =
        squareBlocks cxl
        |> Refinements.rectify shift cxl.Seqn
        |> Refinements.dissolve
        |> makeAssembly "orthogonal-blocks" cxl

    /// <summary>
    /// Zero-stagger orthogonal refinement built on <see cref="Primitives.squareBlock"/>:
    /// snaps alternating odd rows/columns onto a regular square grid for the fewest possible
    /// offsets and cleanest rectangular rooms.
    /// </summary>
    let orthogonalBlocks : Strategy =
        {
            Id = "orthogonal-blocks"
            Name = "Orthogonal Blocks"
            Assemble = fun _elv cxl ->
                let shift = uniqueCoxelHexels cxl |> Refinements.chooseOrthogonalShift cxl.Seqn
                assembleOrthogonalWithShift shift cxl
        }

    /// <summary>
    /// Built-in decomposition strategies available for exploration and assembly.
    /// </summary>
    let defaultStrategies : Strategy[] =
        [| perimeterLoops; irregularHexagons; staggeredSquares; orthogonalBlocks |]

    /// <summary>
    /// Looks up a built-in strategy by its stable <see cref="Strategy.Id"/> (case-insensitive).
    /// </summary>
    let tryFindStrategy (id: string) : Strategy option =
        match System.String.IsNullOrWhiteSpace id with
        | true -> None
        | false ->
            defaultStrategies
            |> Array.tryFind (fun s -> System.String.Equals(s.Id, id, System.StringComparison.OrdinalIgnoreCase))

    /// <summary>
    /// Computes the cleaned 1x integer outer perimeter loop of a <see cref="Cxl"/>
    /// (suitable for host/nested boundary outlines and DSL <c>O=</c> attributes).
    /// </summary>
    let outerBoundary (elv: int) (cxl: Cxl) : (int * int)[] =
        cxlPrm cxl elv |> Goxel.cleanPolygon cxl.Seqn

    /// <summary>
    /// Computes the cleaned 1x outer boundary and its integer bounding dimensions
    /// <c>(pts, width, height)</c> for a <see cref="Cxl"/>.
    /// </summary>
    let outerBoundaryWithSize (elv: int) (cxl: Cxl) : (int * int)[] * int * int =
        let pts = outerBoundary elv cxl
        let minX, minY, maxX, maxY = Goxel.bounds pts
        pts, (maxX - minX), (maxY - minY)

    /// <summary>
    /// Applies a decomposition <see cref="Strategy"/> to a single <see cref="Cxl"/>.
    /// </summary>
    let assemble (strategy: Strategy) (elv: int) (cxl: Cxl) : Assembly =
        strategy.Assemble elv cxl

    /// <summary>
    /// Applies a decomposition <see cref="Strategy"/> to an array of <see cref="Cxl"/> instances.
    /// For <see cref="orthogonalBlocks"/>, uses a single shared parity shift computed across all
    /// provided coxels so neighboring rooms stay aligned with zero overlap.
    /// </summary>
    let assembleAll (strategy: Strategy) (elv: int) (cxls: Cxl[]) : Assembly[] =
        match strategy.Id = orthogonalBlocks.Id, cxls with
        | true, [||] -> [||]
        | true, arr ->
            let sharedShift =
                arr
                |> Array.collect uniqueCoxelHexels
                |> Refinements.chooseOrthogonalShift arr.[0].Seqn
            arr |> Array.map (assembleOrthogonalWithShift sharedShift)
        | false, arr ->
            arr |> Array.map (strategy.Assemble elv)

    // =========================================================================
    // Layer 4: Dodecahedron-ready 3×2 Assembly Projection (exact dyadic floats)
    // =========================================================================

    /// <summary>
    /// Single source of truth for the adjusted 3×2 dodecahedron-ready assembly projection.
    /// Keeps logical <see cref="Hexel"/> centers as clean integers while projecting physical
    /// vertices to the exact 1/2-flat-edge hexagon (-1.5,0)(-0.75,1)(0.75,1)(1.5,0)(0.75,-1)(-0.75,-1)
    /// (area = 4.5, zero IEEE-754 rounding error, exact 3D elongated dodecahedron cap planarity).
    /// </summary>
    module Dodeca3x2 =

        /// <summary>Physical unit area of one adjusted 3×2 Hygrid cell.</summary>
        let cellArea : float = 4.5

        /// <summary>Exact dyadic pitch factor (9/8 = 1.125) mapping logical Hexel centers to world space.</summary>
        let pitchScale : float = 9.0 / 8.0

        /// <summary>Projects a logical integer Hexel center (x, y) into physical 3×2 world space.</summary>
        let projectCenter (sqn: Sqn) (x: int, y: int) : float * float =
            match sqn with
            | Horizontal -> (float x * pitchScale, float y)
            | Vertical -> (float x, float y * pitchScale)

        /// <summary>Projects any logical integer vertex loop into physical 3×2 world space.</summary>
        let projectLoop (sqn: Sqn) (pts: (int * int)[]) : (float * float)[] =
            pts |> Array.map (projectCenter sqn)

        /// <summary>
        /// Exact 6-vertex 1/2-flat-edge hexagon for a logical <see cref="Hxl"/> in 3×2 physical space.
        /// For <c>Horizontal</c>, matches (0,1)(0.75,2)(2.25,2)(3,1)(2.25,0)(0.75,0) shifted to center (1.5,1).
        /// </summary>
        let hexagonVertices (sqn: Sqn) (hxl: Hxl) : (float * float)[] =
            let x, y, _ = hxlCrd hxl
            let cx, cy = projectCenter sqn (x, y)
            match sqn with
            | Horizontal ->
                [|
                    (cx - 1.5, cy)
                    (cx - 0.75, cy + 1.0)
                    (cx + 0.75, cy + 1.0)
                    (cx + 1.5, cy)
                    (cx + 0.75, cy - 1.0)
                    (cx - 0.75, cy - 1.0)
                |]
            | Vertical ->
                [|
                    (cx, cy - 1.5)
                    (cx + 1.0, cy - 0.75)
                    (cx + 1.0, cy + 0.75)
                    (cx, cy + 1.5)
                    (cx - 1.0, cy + 0.75)
                    (cx - 1.0, cy - 0.75)
                |]

        /// <summary>Computes the unsigned shoelace area of a physical floating-point polygon loop.</summary>
        let polygonAreaF (pts: (float * float)[]) : float =
            match pts.Length with
            | n when n < 3 -> 0.0
            | n ->
                let mutable sum = 0.0
                for i = 0 to n - 1 do
                    let x1, y1 = pts.[i]
                    let x2, y2 = pts.[(i + 1) % n]
                    sum <- sum + (x1 * y2 - x2 * y1)
                abs sum * 0.5
