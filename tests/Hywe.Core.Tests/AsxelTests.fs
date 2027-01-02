namespace Hywe.Core.Tests

open Xunit
open Hywe.Core
open Hywe.Core.Hexel
open Hywe.Core.Coxel
open Hywe.Core.Asxel

module AsxelTests =

    let private makeRoom sqn count =
        let seed = AV(0, 0, 0) |> hxlVld sqn
        coxel sqn 0 [| (seed, Refid "1", Count count, Label "Hall") |] [||]
        |> Array.head

    let private emptyRoom sqn =
        {
            Name = Label "Empty"
            Rfid = Refid "0"
            Size = Count 0
            Seqn = sqn
            Base = AV(0, 0, 0)
            Hxls = [||]
        }

    [<Fact>]
    let ``perimeterLoops matches existing cxlPrmLoops2x and cleanPolygon2x pipeline`` () =
        let room = makeRoom VRCWEE 12
        let expected =
            cxlPrmLoops2x room 0
            |> Array.map (Goxel.cleanPolygon2x room.Seqn)
            |> Array.filter (fun pts -> pts.Length >= 3)

        let assembly = assemble perimeterLoops 0 room
        Assert.Equal("perimeter-loops", assembly.StrategyId)
        Assert.Equal(room.Rfid, assembly.Coxel.Rfid)
        Assert.Single(assembly.Elements) |> ignore

        match assembly.Elements.[0] with
        | LoopSet actual ->
            Assert.Equal(expected.Length, actual.Length)
            Array.iter2 (fun (e: (int * int)[]) (a: (int * int)[]) -> Assert.Equal<(int * int)>(e, a)) expected actual
        | _ -> Assert.Fail("Expected LoopSet element")

    [<Fact>]
    let ``hexelToStaggeredSquares produces 4 non-overlapping 2x2 sub-squares with provenance`` () =
        let h = AV(1, 2, 0)
        let cells = hexelToStaggeredSquares VRCWEE h
        Assert.Equal(4, cells.Length)

        let indices =
            cells
            |> Array.map (function
                | Cell(src, idx, verts) ->
                    Assert.Equal(h, src)
                    Assert.Equal(4, verts.Length)
                    // Each 2x2 square in 2x coordinates has area 4
                    Assert.Equal(4L, Goxel.polygonArea verts)
                    idx
                | _ ->
                    Assert.Fail("Expected Cell element")
                    -1)
        Assert.Equal<int[]>([| 0; 1; 2; 3 |], indices)

        // Sub-square centers must be distinct
        let centers =
            cells
            |> Array.map (function
                | Cell(_, _, verts) -> Goxel.centroid verts
                | _ -> (0, 0))
        Assert.Equal(4, (centers |> Array.distinct).Length)

    [<Theory>]
    [<InlineData("vertical")>]
    [<InlineData("horizontal")>]
    let ``staggeredSquares dissolves into single LoopSet preserving exact total area`` (orientation: string) =
        let sqn = if orientation = "vertical" then VRCWEE else HRCWNN
        let room = makeRoom sqn 10
        let assembly = assemble staggeredSquares 0 room
        Assert.Equal("staggered-squares", assembly.StrategyId)
        Assert.Single(assembly.Elements) |> ignore

        match assembly.Elements.[0] with
        | LoopSet loops ->
            Assert.NotEmpty(loops)
            let outerArea = Goxel.polygonArea loops.[0]
            let holeArea = loops.[1..] |> Array.sumBy Goxel.polygonArea
            // Each hexel is 4 squares of area 4 in 2x^2 coordinates => 16 per hexel
            Assert.Equal(int64 (16 * room.CellCount), outerArea - holeArea)
        | _ -> Assert.Fail("Expected LoopSet element")

        // Verify half-square running-bond stagger within a single hexel at (0,0)
        let originCenters =
            hexelToStaggeredSquares sqn (AV(0, 0, 0))
            |> Array.map (function
                | Cell(_, _, verts) -> Goxel.centroid verts
                | _ -> (0, 0))
        if orientation = "vertical" then
            // Top row (y = -1) is shifted by -1 in x relative to bottom row (y = +1)
            let topXs = originCenters |> Array.filter (fun (_, y) -> y < 0) |> Array.map fst |> Array.sort
            let botXs = originCenters |> Array.filter (fun (_, y) -> y > 0) |> Array.map fst |> Array.sort
            Assert.Equal(1, botXs.[0] - topXs.[0])
        else
            // Left col (x = -1) is shifted by -1 in y relative to right col (x = +1)
            let leftYs = originCenters |> Array.filter (fun (x, _) -> x < 0) |> Array.map snd |> Array.sort
            let rightYs = originCenters |> Array.filter (fun (x, _) -> x > 0) |> Array.map snd |> Array.sort
            Assert.Equal(1, rightYs.[0] - leftYs.[0])

    [<Theory>]
    [<InlineData("vertical")>]
    [<InlineData("horizontal")>]
    let ``irregularHexagons dissolves ring into outer and inner hole loops`` (orientation: string) =
        let sqn = if orientation = "vertical" then VRCWEE else HRCWNN
        let ringHexels = neighborOffsets sqn |> Array.map (fun (dx, dy) -> AV(dx, dy, 0))
        let ringRoom = {
            Name = Label "Ring"
            Rfid = Refid "9"
            Size = Count ringHexels.Length
            Seqn = sqn
            Base = ringHexels.[0]
            Hxls = ringHexels.[1..]
        }
        let assembly = assemble irregularHexagons 0 ringRoom
        Assert.Single(assembly.Elements) |> ignore
        match assembly.Elements.[0] with
        | LoopSet loops ->
            Assert.Equal(2, loops.Length)
            let outerArea = Goxel.polygonArea loops.[0]
            let holeArea = Goxel.polygonArea loops.[1]
            // 6 hexels around 1 empty center hexel => net area 6*16 = 96, hole area = 16
            Assert.Equal(16L, holeArea)
            Assert.Equal(96L, outerArea - holeArea)
        | _ -> Assert.Fail("Expected LoopSet element")

    [<Theory>]
    [<InlineData("vertical")>]
    [<InlineData("horizontal")>]
    let ``irregularHexagons emits exact corner-matching 6-vertex cells`` (orientation: string) =
        let sqn = if orientation = "vertical" then VRCWEE else HRCWNN
        let origin = AV(0, 0, 0)
        let vertsOf h =
            match hexelToIrregularHexagon sqn h with
            | Cell(_, idx, verts) ->
                Assert.Equal(0, idx)
                verts
            | _ ->
                Assert.Fail("Expected Cell element")
                [||]

        let v0 = vertsOf origin
        Assert.Equal(6, v0.Length)

        if orientation = "horizontal" then
            // Shifted by (+1.5, +1.0) after /2 => (0,1), (1,2), (2,2), (3,1), (2,0), (1,0)
            let expected = [| (-3, 0); (-1, 2); (1, 2); (3, 0); (1, -2); (-1, -2) |]
            Assert.Equal<(int * int)>(expected, v0)
        else
            let expected = [| (0, -3); (2, -1); (2, 1); (0, 3); (-2, 1); (-2, -1) |]
            Assert.Equal<(int * int)>(expected, v0)

        // Every adjacent neighbor must share exactly 2 corner vertices (one full edge)
        let s0 = Set.ofArray v0
        for (dx, dy) in neighborOffsets sqn do
            let sn = Set.ofArray (vertsOf (AV(dx, dy, 0)))
            let shared = Set.intersect s0 sn
            Assert.Equal(2, shared.Count)

    [<Theory>]
    [<InlineData("vertical")>]
    [<InlineData("horizontal")>]
    let ``orthogonalBlocks snaps a 2x2 hexel patch into a 4-corner rectangle`` (orientation: string) =
        let sqn = if orientation = "vertical" then VRCWEE else HRCWNN
        let hxls =
            if orientation = "vertical" then
                [| AV(0, 0, 0); AV(2, 0, 0); AV(1, 2, 0); AV(3, 2, 0) |]
            else
                [| AV(0, 0, 0); AV(0, 2, 0); AV(2, 1, 0); AV(2, 3, 0) |]
        let room = {
            Name = Label "Rect"
            Rfid = Refid "10"
            Size = Count 4
            Seqn = sqn
            Base = hxls.[0]
            Hxls = hxls.[1..]
        }
        let assembly = assemble orthogonalBlocks 0 room
        Assert.Equal("orthogonal-blocks", assembly.StrategyId)
        Assert.Single(assembly.Elements) |> ignore
        match assembly.Elements.[0] with
        | LoopSet [| outer |] ->
            // Pure rectangle => exactly 4 corners, area = 4 * 16 = 64
            Assert.Equal(4, outer.Length)
            Assert.Equal(64L, Goxel.polygonArea outer)
        | _ -> Assert.Fail("Expected a single 4-corner rectangular outer loop")

    [<Fact>]
    let ``orthogonalBlocks snaps protruding odd rows into exact 4-corner rectangle`` () =
        // Odd row y=2 starts at x=-1 (protruding left of even row x=0) => must pick shift +1
        let hxls = [| AV(0,0,0); AV(2,0,0); AV(4,0,0); AV(-1,2,0); AV(1,2,0); AV(3,2,0); AV(0,4,0); AV(2,4,0); AV(4,4,0) |]
        let room = {
            Name = Label "Rect"
            Rfid = Refid "11"
            Size = Count 9
            Seqn = VRCWEE
            Base = hxls.[0]
            Hxls = hxls.[1..]
        }
        let assembly = assemble orthogonalBlocks 0 room
        match assembly.Elements.[0] with
        | LoopSet [| outer |] ->
            Assert.Equal(4, outer.Length)
            Assert.Equal(144L, Goxel.polygonArea outer)
        | _ -> Assert.Fail("Expected a single 4-corner rectangular outer loop")

    [<Theory>]
    [<InlineData("vertical")>]
    [<InlineData("horizontal")>]
    let ``staggeredSquares has fewer or equal corners than running-bond sub-squares`` (orientation: string) =
        let sqn = if orientation = "vertical" then VRCWEE else HRCWNN
        let room = makeRoom sqn 10
        let countVerts loops = loops |> Array.sumBy Array.length

        let blockLoops =
            match (assemble staggeredSquares 0 room).Elements.[0] with
            | LoopSet loops -> loops
            | _ -> [||]
        let runningBondLoops =
            Array.append [| room.Base |] room.Hxls
            |> Array.distinctBy packHxl
            |> Array.collect (hexelToStaggeredSquares sqn)
            |> dissolveCellsToLoops

        Assert.True(countVerts blockLoops <= countVerts runningBondLoops)

    [<Fact>]
    let ``both built-in strategies return empty elements for empty coxel`` () =
        let room = emptyRoom VRCWEE
        Assert.Empty((assemble perimeterLoops 0 room).Elements)
        Assert.Empty((assemble irregularHexagons 0 room).Elements)
        Assert.Empty((assemble staggeredSquares 0 room).Elements)
        Assert.Empty((assemble orthogonalBlocks 0 room).Elements)

    [<Fact>]
    let ``tryFindStrategy resolves built-in strategies case-insensitively`` () =
        Assert.True(defaultStrategies.Length >= 4)
        Assert.Equal(Some "perimeter-loops", tryFindStrategy "PERIMETER-LOOPS" |> Option.map (fun s -> s.Id))
        Assert.Equal(Some "irregular-hexagons", tryFindStrategy "Irregular-Hexagons" |> Option.map (fun s -> s.Id))
        Assert.Equal(Some "staggered-squares", tryFindStrategy "staggered-squares" |> Option.map (fun s -> s.Id))
        Assert.Equal(Some "orthogonal-blocks", tryFindStrategy "ORTHOGONAL-BLOCKS" |> Option.map (fun s -> s.Id))
        Assert.True((tryFindStrategy "non-existent").IsNone)
        Assert.True((tryFindStrategy " ").IsNone)

    [<Fact>]
    let ``outerBoundaryWithSize matches cxlPrm, cleanPolygon, and bounds`` () =
        let room = makeRoom VRCWEE 10
        let expected = cxlPrm room 0 |> Goxel.cleanPolygon room.Seqn
        let minX, minY, maxX, maxY = Goxel.bounds expected
        let pts, w, h = outerBoundaryWithSize 0 room
        Assert.Equal<(int * int)>(expected, pts)
        Assert.Equal(maxX - minX, w)
        Assert.Equal(maxY - minY, h)

    [<Theory>]
    [<InlineData("VRCWEE")>]
    [<InlineData("HRCWNN")>]
    let ``Opxel optimizeOrthogonalExchange improves or preserves corners, areas, and connectivity`` (sqnStr: string) =
        let sqn = if sqnStr = "VRCWEE" then VRCWEE else HRCWNN
        let hyw = sprintf "L0(Q=%s/W=30/H=20)(1/30/Lobby)(1.1/20/Retail-A)(1.2/20/Retail-B)(1.3/15/Security)(1.4/15/Restrooms)" sqnStr
        let res = Zaxel.generateLayoutResult hyw "0,0" [||] None (Some "0,0,20,0,20,10,0,10") None
        let rooms = res.Rooms
        let before = Opxel.measureOrthogonalMetrics sqn rooms
        let optimized = Opxel.optimizeOrthogonalExchange 8 sqn rooms
        let after = Opxel.measureOrthogonalMetrics sqn optimized

        // Monotonic non-worsening objective
        Assert.True((after.Corners, after.Perimeter) <= (before.Corners, before.Perimeter))

        // Exact cell counts & connectivity preserved per room
        Array.iter2 (fun (r0: Cxl) (r1: Cxl) ->
            Assert.Equal(r0.CellCount, r1.CellCount)
            Assert.True(Opxel.isConnected sqn r1)) rooms optimized

        // End-to-end hand-off into Asxel.orthogonalBlocks preserves total area
        let totalCells = optimized |> Array.sumBy (fun r -> r.CellCount)
        let assembledArea =
            assembleAll orthogonalBlocks 0 optimized
            |> Array.sumBy (fun a ->
                match a.Elements with
                | [| LoopSet loops |] ->
                    Goxel.polygonArea loops.[0] - (loops.[1..] |> Array.sumBy Goxel.polygonArea)
                | _ -> 0L)
        Assert.Equal(int64 (16 * totalCells), assembledArea)

    [<Theory>]
    [<InlineData("vertical")>]
    [<InlineData("horizontal")>]
    let ``Opxel smooths exterior battlement teeth into clean edge without changing area`` (orientation: string) =
        let sqn = if orientation = "vertical" then VRCWEE else HRCWNN
        // Solid 3x2 base plus 2 separated top/right protruding teeth with empty pockets between
        let hxls =
            if orientation = "vertical" then
                [| AV(0,0,0); AV(2,0,0); AV(4,0,0); AV(6,0,0)
                   AV(1,2,0); AV(3,2,0); AV(5,2,0); AV(7,2,0)
                   AV(0,-4,0); AV(4,-4,0) |]
            else
                [| AV(0,0,0); AV(0,2,0); AV(0,4,0); AV(0,6,0)
                   AV(2,1,0); AV(2,3,0); AV(2,5,0); AV(2,7,0)
                   AV(-4,0,0); AV(-4,4,0) |]
        let dummy = {
            Name = Label "Other"
            Rfid = Refid "2"
            Size = Count 2
            Seqn = sqn
            Base = if orientation = "vertical" then AV(0,4,0) else AV(4,0,0)
            Hxls = if orientation = "vertical" then [| AV(0,4,0); AV(2,4,0) |] else [| AV(4,0,0); AV(4,2,0) |]
        }
        let room = {
            Name = Label "Edge"
            Rfid = Refid "1"
            Size = Count hxls.Length
            Seqn = sqn
            Base = hxls.[0]
            Hxls = hxls.[1..]
        }
        let before = Opxel.measureOrthogonalMetrics sqn [| room; dummy |]
        let optimized = Opxel.optimizeOrthogonalExchange 8 sqn [| room; dummy |]
        let after = Opxel.measureOrthogonalMetrics sqn optimized

        Assert.True((after.Corners, after.Perimeter) < (before.Corners, before.Perimeter))
        Assert.Equal(room.CellCount, optimized.[0].CellCount)
        Assert.Equal(dummy.CellCount, optimized.[1].CellCount)
        Assert.True(Opxel.isConnected sqn optimized.[0])
        Assert.True(Opxel.isConnected sqn optimized.[1])

    [<Fact>]
    let ``assembleAll supports custom pluggable strategies`` () =
        let rooms = [| makeRoom VRCWEE 4; makeRoom VRCWEE 6 |]
        let custom : Strategy = {
            Id = "single-centroid-cell"
            Name = "Centroid"
            Assemble = fun _ c ->
                let cx, cy = cxlCnt c
                {
                    Coxel = c
                    StrategyId = "single-centroid-cell"
                    Elements = [| Cell(c.Base, 0, [| (2 * cx, 2 * cy) |]) |]
                }
        }
        let assemblies = assembleAll custom 0 rooms
        Assert.Equal(2, assemblies.Length)
        assemblies |> Array.iter (fun a ->
            Assert.Equal("single-centroid-cell", a.StrategyId)
            Assert.Single(a.Elements) |> ignore)

    [<Fact>]
    let ``Dodeca3x2 emits exact 3x2 1-2-flat hexagon with area 4.5 and zero-gap neighbor seam`` () =
        Assert.Equal(4.5, Dodeca3x2.cellArea)
        Assert.Equal(1.125, Dodeca3x2.pitchScale)

        let vH = Dodeca3x2.hexagonVertices HRCWNN (AV(0, 0, 0))
        Assert.Equal(6, vH.Length)
        Assert.Equal(4.5, Dodeca3x2.polygonAreaF vH)

        // Exact dodecahedron cap planarity condition: v1 + v3 = v2
        let x1, y1 = vH.[1]
        let x2, y2 = vH.[2]
        let x3, y3 = vH.[3]
        Assert.Equal(x2, x1 + x3)
        Assert.Equal(y2, y1 + y3)

        // Adjacent Horizontal neighbor (2, 1) shares exact edge v2-v3 with (0, 0)
        let vNbr = Dodeca3x2.hexagonVertices HRCWNN (AV(2, 1, 0))
        Assert.Equal(vH.[2], vNbr.[0])
        Assert.Equal(vH.[3], vNbr.[5])

        // Vertical transpose also has exact area 4.5
        let vV = Dodeca3x2.hexagonVertices VRCWEE (AV(0, 0, 0))
        Assert.Equal(4.5, Dodeca3x2.polygonAreaF vV)
