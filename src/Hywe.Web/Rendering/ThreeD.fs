module ThreeD

open Hywe.Core
open Hywe.Core.Coxel
open Microsoft.JSInterop
open Graphics

module Mat4 =
    let create() = 
        [|
            1.0; 0.0; 0.0; 0.0
            0.0; 1.0; 0.0; 0.0
            0.0; 0.0; 1.0; 0.0
            0.0; 0.0; 0.0; 1.0
        |]
    
    let perspective (fovy: float) (aspect: float) (near: float) (far: float) =
        let f = 1.0 / System.Math.Tan(fovy / 2.0)
        let nf = 1.0 / (near - far)
        [|
            f / aspect; 0.0; 0.0; 0.0
            0.0; f; 0.0; 0.0
            0.0; 0.0; (far + near) * nf; -1.0
            0.0; 0.0; (2.0 * far * near) * nf; 0.0
        |]
        
    let lookAt (eye: float[]) (target: float[]) (up: float[]) =
        let ex, ey, ez = eye.[0], eye.[1], eye.[2]
        let tx, ty, tz = target.[0], target.[1], target.[2]
        let ux, uy, uz = up.[0], up.[1], up.[2]
        
        let dx, dy, dz = ex - tx, ey - ty, ez - tz
        let lenZ = System.Math.Sqrt(dx * dx + dy * dy + dz * dz)
        let zx, zy, zz = dx / lenZ, dy / lenZ, dz / lenZ
        
        let cx, cy, cz = uy * zz - uz * zy, uz * zx - ux * zz, ux * zy - uy * zx
        let lenX = System.Math.Sqrt(cx * cx + cy * cy + cz * cz)
        let xx, xy, xz = 
            match lenX with
            | 0.0 -> 1.0, 0.0, 0.0
            | l -> cx / l, cy / l, cz / l
        
        let yx, yy, yz = zy * xz - zz * xy, zz * xx - zx * xz, zx * xy - zy * xx
        
        [|
            xx; yx; zx; 0.0
            xy; yy; zy; 0.0
            xz; yz; zz; 0.0
            -(xx * ex + xy * ey + xz * ez)
            -(yx * ex + yy * ey + yz * ez)
            -(zx * ex + zy * ey + zz * ez)
            1.0
        |]

/// <summary>
/// Simple ear-clipping triangulation for concave, non-self-intersecting polygons.
/// </summary>
/// <param name="points">The 2D points forming the polygon boundary.</param>
/// <returns>An array of triangles (each defined by 3 points).</returns>
let triangulatePolygon (points: (float * float)[]) : (float * float)[][] =
    match points with
    | null -> [||]
    | pts when pts.Length < 3 -> [||]
    | pts ->
        let n = pts.Length
        let cross (ax, ay) (bx, by) (cx, cy) =
            (bx - ax) * (cy - ay) - (by - ay) * (cx - ax)

        let signedArea (ring: (float * float)[]) =
            let m = ring.Length
            [ 0 .. m - 1 ]
            |> List.sumBy (fun i ->
                let (x1, y1) = ring.[i]
                let (x2, y2) = ring.[(i + 1) % m]
                x1 * y2 - x2 * y1)

        let area = signedArea pts

        let initialIndices = 
            match area < 0.0 with
            | true -> [ n - 1 .. -1 .. 0 ]
            | false -> [ 0 .. n - 1 ]

        let pointInTriangle (ax, ay) (bx, by) (cx, cy) (px, py) =
            let c1 = cross (ax, ay) (bx, by) (px, py)
            let c2 = cross (bx, by) (cx, cy) (px, py)
            let c3 = cross (cx, cy) (ax, ay) (px, py)
            (c1 >= -1e-9 && c2 >= -1e-9 && c3 >= -1e-9) || (c1 <= 1e-9 && c2 <= 1e-9 && c3 <= 1e-9)

        let rec clip (ring: int list) (attempts: int) (acc: (float * float)[] list) : (float * float)[][] =
            match ring with
            | [ i0; i1; i2 ] ->
                let p1, p2, p3 = pts.[i0], pts.[i1], pts.[i2]
                let finalAcc =
                    if abs (cross p1 p2 p3) > 1e-9 then [| p1; p2; p3 |] :: acc else acc
                finalAcc |> List.rev |> List.toArray
            | curr :: next :: rest when attempts < ring.Length ->
                let prev = List.last rest
                let p1, p2, p3 = pts.[prev], pts.[curr], pts.[next]
                let area2 = cross p1 p2 p3
                let isConvex = area2 >= -1e-9
                let hasNoInternalPoints =
                    if abs area2 <= 1e-9 then true
                    else
                        rest
                        |> List.take (rest.Length - 1)
                        |> List.forall (fun idx ->
                            let p = pts.[idx]
                            p = p1 || p = p2 || p = p3 || not (pointInTriangle p1 p2 p3 p))

                match isConvex && hasNoInternalPoints with
                | true ->
                    let nextAcc = if abs area2 > 1e-9 then [| p1; p2; p3 |] :: acc else acc
                    clip (next :: rest) 0 nextAcc
                | false ->
                    let rotated = next :: rest @ [ curr ]
                    clip rotated (attempts + 1) acc
            | _ ->
                acc
                |> List.rev
                |> List.toArray

        clip initialIndices 0 []

/// <summary>
/// Triangulates an outer polygon with zero or more interior hole loops by bridging holes into the outer ring.
/// </summary>
let triangulatePolygonWithHoles (outer: (float * float)[]) (holes: (float * float)[][]) : (float * float)[][] =
    if isNull outer || outer.Length < 3 then [||]
    elif isNull holes || holes.Length = 0 then triangulatePolygon outer
    else
        let signedArea (pts: (float * float)[]) =
            let n = pts.Length
            let mutable s = 0.0
            for i = 0 to n - 1 do
                let (x1, y1) = pts.[i]
                let (x2, y2) = pts.[(i + 1) % n]
                s <- s + (x1 * y2 - x2 * y1)
            s

        let ensureCCW (pts: (float * float)[]) = if signedArea pts < 0.0 then Array.rev pts else pts
        let ensureCW (pts: (float * float)[]) = if signedArea pts > 0.0 then Array.rev pts else pts

        let mutable ring = ensureCCW outer |> ResizeArray
        let validHoles =
            holes
            |> Array.filter (fun h -> not (isNull h) && h.Length >= 3)
            |> Array.map ensureCW
            |> Array.sortByDescending (fun h -> h |> Array.map fst |> Array.max)

        let segmentsIntersect (a: float * float) (b: float * float) (c: float * float) (d: float * float) =
            let cross (ax, ay) (bx, by) (cx, cy) = (bx - ax) * (cy - ay) - (by - ay) * (cx - ax)
            let d1 = cross c d a
            let d2 = cross c d b
            let d3 = cross a b c
            let d4 = cross a b d
            ((d1 > 1e-9 && d2 < -1e-9) || (d1 < -1e-9 && d2 > 1e-9)) &&
            ((d3 > 1e-9 && d4 < -1e-9) || (d3 < -1e-9 && d4 > 1e-9))

        for hole in validHoles do
            // Find rightmost vertex of the hole
            let mutable hIdx = 0
            for i = 1 to hole.Length - 1 do
                if fst hole.[i] > fst hole.[hIdx] then hIdx <- i
            let mPt = hole.[hIdx]

            // Find a visible vertex on the current outer ring (closest to mPt that doesn't cross any ring edge)
            let mutable bestRIdx = -1
            let mutable bestDist2 = System.Double.MaxValue
            for rIdx = 0 to ring.Count - 1 do
                let rPt = ring.[rIdx]
                let dx = fst rPt - fst mPt
                let dy = snd rPt - snd mPt
                let d2 = dx * dx + dy * dy
                if d2 < bestDist2 then
                    let mutable blocked = false
                    let mutable ei = 0
                    while ei < ring.Count && not blocked do
                        let e1 = ring.[ei]
                        let e2 = ring.[(ei + 1) % ring.Count]
                        if e1 <> rPt && e2 <> rPt && segmentsIntersect mPt rPt e1 e2 then
                            blocked <- true
                        ei <- ei + 1
                    let mutable hi = 0
                    while hi < hole.Length && not blocked do
                        let e1 = hole.[hi]
                        let e2 = hole.[(hi + 1) % hole.Length]
                        if e1 <> mPt && e2 <> mPt && segmentsIntersect mPt rPt e1 e2 then
                            blocked <- true
                        hi <- hi + 1
                    if not blocked then
                        bestDist2 <- d2
                        bestRIdx <- rIdx

            if bestRIdx >= 0 then
                let spliced = ResizeArray<(float * float)>(ring.Count + hole.Length + 2)
                for i = 0 to bestRIdx do
                    spliced.Add(ring.[i])
                for k = 0 to hole.Length - 1 do
                    spliced.Add(hole.[(hIdx + k) % hole.Length])
                spliced.Add(hole.[hIdx])
                spliced.Add(ring.[bestRIdx])
                for i = bestRIdx + 1 to ring.Count - 1 do
                    spliced.Add(ring.[i])
                ring <- spliced

        triangulatePolygon (ring.ToArray())

/// <summary>
/// Triangulates a polygon, providing fallback coordinates for invalid input.
/// </summary>
/// <param name="poly2D">The polygon coordinates.</param>
/// <returns>A triangulated mesh.</returns>
let polygonMesh 
    (poly2D: (float * float)[]) 
    : (float * float)[][] =

    let basePoly = 
        match poly2D with
        | null -> [| (-2.0, -2.0); (-1.0, -2.0); (-1.0, -1.0); (-2.0, -1.0) |]
        | pts when pts.Length < 3 -> [| (-2.0, -2.0); (-1.0, -2.0); (-1.0, -1.0); (-2.0, -1.0) |]
        | pts -> pts

    triangulatePolygon basePoly

type ExtrudedGeometryData = {
    Meshes: float[][][][]
    Edges: float[][][]
    Heights: float[]
    BaseHeights: float[]
    Centroids: float[][]
    Colors: float[][]
}

/// <summary>
/// Purely computes 3D triangulated caps (with courtyard/island holes), perimeter wall loops, heights, and colors
/// for a set of Coxels without touching JS or GPU state.
/// </summary>
let buildExtrudedGeometry
    (strategy: Asxel.Strategy)
    (cxl: Cxl[])
    (colors: string[])
    (levelElevations: float[])
    : ExtrudedGeometryData =
    let useRawLattice = strategy.Id <> Asxel.perimeterLoops.Id
    let toLoops (x: Cxl) =
        let (_, _, z) = Hexel.hxlCrd x.Base
        let assembly = Asxel.assemble strategy z x
        assembly.Elements
        |> Array.collect (function
            | Asxel.LoopSet loops -> loops
            | Asxel.Cell(_, _, verts) -> [| verts |])
        |> Array.map (fun loop ->
            loop
            |> Array.map (fun (px, py) ->
                if useRawLattice then
                    float px * 0.5, float py * 0.5
                else
                    svgToCartesian x.Seqn (float px * 0.5, float py * 0.5))
            |> fun pts ->
                match pts with
                | [||] -> [||]
                | _ when pts.[0] = pts.[pts.Length - 1] -> pts.[0 .. pts.Length - 2]
                | _ -> pts)
        |> Array.filter (fun pts -> pts.Length >= 3)

    let normalizeColor (rgba: string) =
        let parts = 
            rgba.Replace("rgba(", "").Replace("rgb(", "").Replace(")", "").Split(',')
            |> Array.choose (fun s -> 
                match System.Double.TryParse(s.Trim()) with
                | true, v -> Some v
                | _ -> None)
        match parts with
        | [| r; g; b; a |] -> [| r / 255.0; g / 255.0; b / 255.0; a |]
        | [| r; g; b |] -> [| r / 255.0; g / 255.0; b / 255.0; 1.0 |]
        | _ -> [| 0.8; 0.8; 0.8; 1.0 |]

    let processedData =
        cxl 
        |> Array.mapi (fun i c -> 
            let loops = toLoops c
            let clr = colors |> Array.tryItem i |> Option.defaultValue "rgba(200,200,200,1)"
            (c, loops, clr))
        |> Array.filter (fun (_, loops, _) -> loops.Length > 0)

    let diffs = 
        match levelElevations with
        | null | [||] | [| _ |] -> [| 3.0 |]
        | elevations ->
            elevations
            |> Array.pairwise
            |> Array.map (fun (curr, next) -> next - curr)
    
    let avgHeight = 
        match diffs with
        | [||] -> 3.0
        | ds -> Array.average ds

    let geometries =
        processedData
        |> Array.collect (fun (c, loops, clr) ->
            let outer = loops.[0]
            let holes = if loops.Length > 1 then loops.[1..] else [||]
            let (_, _, z) = Hexel.hxlCrd c.Base
            let baseH = levelElevations |> Array.tryItem z |> Option.defaultValue (float z * avgHeight)
            let h = (diffs |> Array.tryItem z |> Option.defaultValue avgHeight) - 0.05

            let toCanvasPoint (x: float, y: float) =
                if useRawLattice then
                    [| x; -y |]
                else
                    let (cx, cy) = toCartesian c.Seqn (int (System.Math.Round(x)), int (System.Math.Round(y)))
                    [| cx; -cy |]

            let mesh =
                triangulatePolygonWithHoles outer holes
                |> Array.map (Array.map toCanvasPoint)

            let rawCx = match outer with [||] -> 0.0 | pts -> Array.averageBy fst pts
            let rawCy = match outer with [||] -> 0.0 | pts -> Array.averageBy snd pts
            let (cx, cy) = toCartesian c.Seqn (int (System.Math.Round(rawCx)), int (System.Math.Round(rawCy)))
            let centroid = [| cx; -cy; baseH + h / 2.0 |]
            let normClr = normalizeColor clr

            let outerEntry = {| Mesh = mesh; Edge = (outer |> Array.map toCanvasPoint); Height = h; BaseHeight = baseH; Centroid = centroid; Color = normClr |}
            let holeEntries =
                holes
                |> Array.map (fun hole ->
                    {| Mesh = [||]; Edge = (hole |> Array.map toCanvasPoint); Height = h; BaseHeight = baseH; Centroid = centroid; Color = normClr |})
            Array.append [| outerEntry |] holeEntries)

    {
        Meshes = geometries |> Array.map (fun g -> g.Mesh)
        Edges = geometries |> Array.map (fun g -> g.Edge)
        Heights = geometries |> Array.map (fun g -> g.Height)
        BaseHeights = geometries |> Array.map (fun g -> g.BaseHeight)
        Centroids = geometries |> Array.map (fun g -> g.Centroid)
        Colors = geometries |> Array.map (fun g -> g.Color)
    }

/// <summary>
/// Prepares coxel layout geometry and dispatches it to the WebGPU rendering pipeline.
/// Transforms 2D architectural coordinates into 3D extruded meshes with precise level elevations.
/// </summary>
/// <param name="js">The JavaScript runtime instance.</param>
/// <param name="canvasId">The target HTML canvas ID.</param>
/// <param name="cxl">Array of coxels to render.</param>
/// <param name="colors">Array of corresponding color assignments.</param>
/// <param name="levelElevations">The base Z-elevations for each architectural level.</param>
/// <param name="viewLocked">Determines if the camera is locked or interactive.</param>
/// <param name="renderKey">Memoization key used to skip redundant GPU uploads on unrelated re-renders.</param>
let extrudePolygons
    (js: IJSRuntime)
    (canvasId: string)
    (strategy: Asxel.Strategy)
    (cxl: Cxl[])
    (colors: string[])
    (levelElevations: float[])
    (viewLocked: bool)
    (renderKey: string)
    : Async<unit> =
    async {
        // Lazy-load WebGPU script on first 3D view before checking canvas state
        do! js.InvokeVoidAsync("ensureWebGpuLoaded").AsTask() |> Async.AwaitTask

        let! isCurrent = js.InvokeAsync<bool>("isWebGpuCanvasCurrent", canvasId, renderKey).AsTask() |> Async.AwaitTask
        if isCurrent then
            return ()

        // Register shaders before initialization
        do! js.InvokeVoidAsync("registerWebGPUShaders", 
                                Shaders.computeWgsl, 
                                Shaders.renderWgsl, 
                                Shaders.postProcessWgsl).AsTask()
            |> Async.AwaitTask

        let geo = buildExtrudedGeometry strategy cxl colors levelElevations

        do! Async.Sleep 30
        
        let projMatrix = Mat4.perspective (System.Math.PI / 4.0) 1.5 0.1 100.0 // Aspect 3/2 matches container

        match geo.Meshes with
        | [||] -> ()
        | _ ->
            do! js.InvokeVoidAsync("initWebGPUExtrudedPolygons", 
                                    canvasId, geo.Meshes, geo.Colors, geo.Heights, geo.BaseHeights, geo.Edges, geo.Centroids, 
                                    projMatrix, viewLocked, renderKey).AsTask()
                |> Async.AwaitTask
    }

/// <summary>Flat WebGPU-ready vertex buffers for 12×8 / 3×2 Elongated Dodecahedron massing.</summary>
type DodecaMeshData = {
    FacePos: float32[]
    FaceCol: float32[]
}

/// <summary>
/// Builds a flat, pre-shaded <see cref="DodecaMeshData"/> directly from <see cref="Asxel.Dodeca3x2"/>
/// using O(N) per-room opposing-face dissolution (zero ear-clipping, zero hole-bridging).
/// </summary>
let buildDodecaMesh
    (cxl: Cxl[])
    (colors: string[])
    (levelElevations: float[])
    : DodecaMeshData =
    let normalizeColor (rgba: string) =
        let parts =
            rgba.Replace("rgba(", "").Replace("rgb(", "").Replace(")", "").Split(',')
            |> Array.choose (fun s ->
                match System.Double.TryParse(s.Trim()) with
                | true, v -> Some v
                | _ -> None)
        match parts with
        | [| r; g; b; a |] -> (r / 255.0, g / 255.0, b / 255.0, a)
        | [| r; g; b |] -> (r / 255.0, g / 255.0, b / 255.0, 1.0)
        | _ -> (0.8, 0.8, 0.8, 1.0)

    let packXYZ (x: int) (y: int) (z: int) : int64 =
        ((int64 x &&& 0x1FFFFFL) <<< 42)
        ||| ((int64 y &&& 0x1FFFFFL) <<< 21)
        ||| (int64 z &&& 0x1FFFFFL)

    let diffs =
        match levelElevations with
        | null | [||] | [| _ |] -> [| 3.0 |]
        | elvs -> elvs |> Array.pairwise |> Array.map (fun (a, b) -> b - a)
    let avgH = match diffs with [||] -> 3.0 | ds -> Array.average ds

    let b = avgH * 0.5
    let c = avgH * 0.24
    let step = avgH

    let edgeNbrH = [| (-2, 1); (0, 2); (2, 1); (2, -1); (0, -2); (-2, -1) |]
    let edgeNbrV = [| (1, -2); (2, 0); (1, 2); (-1, 2); (-2, 0); (-1, -2) |]
    let evenToOddH = [| (0, 0); (0, -2); (-2, -1) |]
    let oddToEvenH = [| (0, 0); (0,  2); ( 2,  1) |]
    let evenToOddV = [| (0, 0); (-2, 0); (-1, -2) |]
    let oddToEvenV = [| (0, 0); ( 2, 0); ( 1,  2) |]

    let owner = System.Collections.Generic.Dictionary<int64, string>()
    let entries = ResizeArray<Cxl * string * (float * float * float * float) * Hexel.Hxl>()
    let mutable minX = System.Double.MaxValue
    let mutable maxX = System.Double.MinValue
    let mutable minY = System.Double.MaxValue
    let mutable maxY = System.Double.MinValue

    for i = 0 to cxl.Length - 1 do
        let room = cxl.[i]
        let rid = prpVlu room.Rfid
        let clr = colors |> Array.tryItem i |> Option.defaultValue "rgba(200,200,200,1)" |> normalizeColor
        let hs =
            Array.append [| room.Base |] room.Hxls
            |> Array.distinctBy Hexel.packHxl
        for h in hs do
            let x, y, z = Hexel.hxlCrd h
            owner.[packXYZ x y z] <- rid
            entries.Add((room, rid, clr, h))
            let wx, wy = Asxel.Dodeca3x2.projectCenter room.Seqn (x, y)
            if wx < minX then minX <- wx
            if wx > maxX then maxX <- wx
            if wy < minY then minY <- wy
            if wy > maxY then maxY <- wy

    if entries.Count = 0 then
        { FacePos = [||]; FaceCol = [||] }
    else
        let cx = (minX + maxX) * 0.5
        let cy = (minY + maxY) * 0.5
        let span = max 1.0 (max (maxX - minX + 3.0) (maxY - minY + 3.0))
        let sXY = 2.0 / span
        let sZ = sXY

        let lx, ly, lz = 0.42, -0.52, 0.74
        let lLen = sqrt (lx * lx + ly * ly + lz * lz)
        let nLx, nLy, nLz = lx / lLen, ly / lLen, lz / lLen

        let posOut = ResizeArray<float32>(entries.Count * 18 * 8)
        let colOut = ResizeArray<float32>(entries.Count * 24 * 8)

        let emitQuad (p0: float*float*float) (p1: float*float*float) (p2: float*float*float) (p3: float*float*float) (r: float, g: float, bl: float, a: float) =
            let x0, y0, z0 = p0
            let x1, y1, z1 = p1
            let x2, y2, z2 = p2
            let x3, y3, z3 = p3
            let ux, uy, uz = x1 - x0, y1 - y0, z1 - z0
            let vx, vy, vz = x2 - x0, y2 - y0, z2 - z0
            let nx, ny, nz = uy * vz - uz * vy, uz * vx - ux * vz, ux * vy - uy * vx
            let nl = sqrt (nx * nx + ny * ny + nz * nz)
            let shade =
                if nl < 1e-12 then 0.85
                else
                    let d = abs ((nx * nLx + ny * nLy + nz * nLz) / nl)
                    0.56 + 0.42 * d
            let cr = float32 (min 1.0 (r * shade))
            let cg = float32 (min 1.0 (g * shade))
            let cb = float32 (min 1.0 (bl * shade))
            let ca = float32 a

            // Triangle 1: p0, p1, p2
            posOut.Add(float32 x0); posOut.Add(float32 y0); posOut.Add(float32 z0)
            posOut.Add(float32 x1); posOut.Add(float32 y1); posOut.Add(float32 z1)
            posOut.Add(float32 x2); posOut.Add(float32 y2); posOut.Add(float32 z2)
            // Triangle 2: p0, p2, p3
            posOut.Add(float32 x0); posOut.Add(float32 y0); posOut.Add(float32 z0)
            posOut.Add(float32 x2); posOut.Add(float32 y2); posOut.Add(float32 z2)
            posOut.Add(float32 x3); posOut.Add(float32 y3); posOut.Add(float32 z3)

            for _ = 1 to 6 do
                colOut.Add(cr); colOut.Add(cg); colOut.Add(cb); colOut.Add(ca)

        let shouldEmit rid nx ny nz =
            match owner.TryGetValue(packXYZ nx ny nz) with
            | true, other -> other <> rid
            | false, _ -> true

        for (room, rid, clr, h) in entries do
            let x, y, z = Hexel.hxlCrd h
            let odd = (abs z % 2) = 1
            let sign = if odd then -1.0 else 1.0
            let isHoriz = match room.Seqn with | Hexel.Horizontal -> true | Hexel.Vertical -> false
            let baseWx, baseWy = Asxel.Dodeca3x2.projectCenter room.Seqn (x, y)
            let ox = (baseWx + (if odd then (if isHoriz then 0.75 else 1.0) else 0.0) - cx) * sXY
            let oy = (baseWy + (if odd then (if isHoriz then 1.0 else 0.75) else 0.0) - cy) * sXY
            let oz = (float z * step) * sZ
            let bS = b * sZ
            let cS = c * sZ

            let offs =
                if isHoriz then
                    [| (-1.5, 0.0); (-0.75, 1.0); (0.75, 1.0); (1.5, 0.0); (0.75, -1.0); (-0.75, -1.0) |]
                else
                    [| (0.0, -1.5); (1.0, -0.75); (1.0, 0.75); (0.0, 1.5); (-1.0, 0.75); (-1.0, -0.75) |]

            let pt (dx, dy) dz = (ox + dx * sign * sXY, -(oy + dy * sign * sXY), oz + dz)
            let topZ = [| bS - cS; bS; bS - cS; bS; bS - cS; bS |]
            let botZ = [| -bS + cS; -bS; -bS + cS; -bS; -bS + cS; -bS |]
            let topA = (ox, -oy, oz + bS + cS)
            let botA = (ox, -oy, oz - bS - cS)

            let edgeNbr = if isHoriz then edgeNbrH else edgeNbrV
            for i = 0 to 5 do
                let dx0, dy0 = edgeNbr.[i]
                let dx = if odd then -dx0 else dx0
                let dy = if odd then -dy0 else dy0
                if shouldEmit rid (x + dx) (y + dy) z then
                    let j = (i + 1) % 6
                    emitQuad (pt offs.[i] botZ.[i]) (pt offs.[j] botZ.[j]) (pt offs.[j] topZ.[j]) (pt offs.[i] topZ.[i]) clr

            let nbrD =
                match isHoriz, odd with
                | true, false -> evenToOddH
                | true, true -> oddToEvenH
                | false, false -> evenToOddV
                | false, true -> oddToEvenV

            let upR = [|
                (topA, pt offs.[1] topZ.[1], pt offs.[2] topZ.[2], pt offs.[3] topZ.[3])
                (topA, pt offs.[3] topZ.[3], pt offs.[4] topZ.[4], pt offs.[5] topZ.[5])
                (topA, pt offs.[5] topZ.[5], pt offs.[0] topZ.[0], pt offs.[1] topZ.[1])
            |]
            let dnR = [|
                (botA, pt offs.[3] botZ.[3], pt offs.[2] botZ.[2], pt offs.[1] botZ.[1])
                (botA, pt offs.[5] botZ.[5], pt offs.[4] botZ.[4], pt offs.[3] botZ.[3])
                (botA, pt offs.[1] botZ.[1], pt offs.[0] botZ.[0], pt offs.[5] botZ.[5])
            |]
            for k = 0 to 2 do
                let dx, dy = nbrD.[k]
                if shouldEmit rid (x + dx) (y + dy) (z + 1) then
                    let a, b0, c0, d0 = upR.[k]
                    emitQuad a b0 c0 d0 clr
                if shouldEmit rid (x + dx) (y + dy) (z - 1) then
                    let a, b0, c0, d0 = dnR.[k]
                    emitQuad a b0 c0 d0 clr

        { FacePos = posOut.ToArray(); FaceCol = colOut.ToArray() }

/// <summary>
/// Renders a multi-level Hywe layout in WebGPU using the 12×8 / 3×2 Elongated Dodecahedron
/// flat-buffer pipeline (bypassing compute shaders and ear-clipping).
/// </summary>
let renderDodecahedrons
    (js: IJSRuntime)
    (canvasId: string)
    (cxl: Cxl[])
    (colors: string[])
    (levelElevations: float[])
    (viewLocked: bool)
    (renderKey: string)
    : Async<unit> =
    async {
        do! js.InvokeVoidAsync("ensureWebGpuLoaded").AsTask() |> Async.AwaitTask

        let! isCurrent = js.InvokeAsync<bool>("isWebGpuCanvasCurrent", canvasId, renderKey).AsTask() |> Async.AwaitTask
        if isCurrent then
            return ()

        do! js.InvokeVoidAsync("registerWebGPUShaders",
                                Shaders.computeWgsl,
                                Shaders.renderWgsl,
                                Shaders.postProcessWgsl).AsTask()
            |> Async.AwaitTask

        let mesh = buildDodecaMesh cxl colors levelElevations
        do! Async.Sleep 20

        match mesh.FacePos with
        | [||] -> ()
        | _ ->
            do! js.InvokeVoidAsync("initWebGPUDodecaMesh",
                                    canvasId, mesh.FacePos, mesh.FaceCol,
                                    viewLocked, renderKey).AsTask()
                |> Async.AwaitTask
    }
