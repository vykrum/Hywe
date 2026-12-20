namespace Hywe.Core.Tests

open Xunit
open Hywe.Core
open Hywe.Core.Hexel
open Hywe.Core.Coxel

module CoxelTests =

    [<Fact>]
    let ``prpVlu extracts values from Label, Refid, and Count`` () =
        Assert.Equal("Living", Coxel.prpVlu (Coxel.Label "Living"))
        Assert.Equal("1.0", Coxel.prpVlu (Coxel.Refid "1.0"))
        Assert.Equal("15", Coxel.prpVlu (Coxel.Count 15))

    [<Fact>]
    let ``coxel produces non-overlapping rooms and symmetric adjacency matrix`` () =
        let sqn = Hexel.Sqn.VRCWEE
        let livingSeed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
        let diningSeed = Hexel.Hxl.AV(4, 2, 0) |> Hexel.hxlVld sqn
        let program = [|
            (livingSeed, Coxel.Refid "1.0", Coxel.Count 15, Coxel.Label "Living")
            (diningSeed, Coxel.Refid "2.0", Coxel.Count 10, Coxel.Label "Dining")
        |]

        let rooms = Coxel.coxel sqn 0 program [||]
        Assert.Equal(2, rooms.Length)

        // All allocated hexels across rooms must have unique (x, y, z) coordinates
        let allCoords =
            rooms
            |> Array.collect (fun r -> Array.append [| r.Base |] r.Hxls |> Array.map Hexel.hxlCrd)
        let uniqueCoords = allCoords |> Array.distinct
        Assert.Equal(allCoords.Length, uniqueCoords.Length)

        // Adjacency matrix must be square and symmetric with false diagonal
        let labels, adj = Coxel.cxlAdj rooms
        Assert.Equal(2, labels.Length)
        Assert.Equal(2, adj.Length)
        Assert.False(adj.[0].[0])
        Assert.False(adj.[1].[1])
        Assert.Equal(adj.[0].[1], adj.[1].[0])

    [<Fact>]
    let ``cxlPrm returns non-empty boundary for synthesized room`` () =
        let sqn = Hexel.Sqn.VRCWEE
        let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
        let rooms = Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 12, Coxel.Label "Hall") |] [||]
        let perimeter = Coxel.cxlPrm rooms.[0] 0
        Assert.NotEmpty(perimeter)

    [<Fact>]
    let ``cxlPrm2x preserves half-unit midpoints as odd 2x integer coordinates`` () =
        let sqn = Hexel.Sqn.VRCWEE
        let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
        let rooms = Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 12, Coxel.Label "Hall") |] [||]
        let perimeter2x = Coxel.cxlPrm2x rooms.[0] 0
        Assert.NotEmpty(perimeter2x)
        // At least some boundary midpoints between adjacent hexels have odd sum (ox + ix) or (oy + iy)
        let hasOddHalfUnits = perimeter2x |> Array.exists (fun (x, y) -> abs (x % 2) = 1 || abs (y % 2) = 1)
        Assert.True(hasOddHalfUnits)

    [<Fact>]
    let ``coxelChildren expands 1-cell host and produces all connected children`` () =
        let sqn = Hexel.Sqn.VRCWEE
        let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
        let singleCellHost = {
            Name = Coxel.Label "Entry"
            Rfid = Coxel.Refid "1"
            Size = Coxel.Count 1
            Seqn = sqn
            Base = seed
            Hxls = [||]
        }
        let branch = [|
            (Coxel.Refid "1", Coxel.Count 1, Coxel.Label "Entry")
            (Coxel.Refid "1.1", Coxel.Count 4, Coxel.Label "Living")
            (Coxel.Refid "1.2", Coxel.Count 4, Coxel.Label "Kitchen")
            (Coxel.Refid "1.3", Coxel.Count 4, Coxel.Label "Study")
        |]

        let updatedHost, children, _ = Coxel.coxelChildren sqn 0 singleCellHost branch [||]
        Assert.Equal(3, children.Length)
        Assert.True(Opxel.isConnected sqn updatedHost)
        children
        |> Array.iter (fun child ->
            Assert.NotEmpty(child.Hxls)
            Assert.True(Opxel.isConnected sqn child)
            Assert.True(Opxel.areAdjacent sqn updatedHost child))

    [<Fact>]
    let ``coxelChildren preserves all children and connectivity when host is cornered by obstacles`` () =
        let sqn = Hexel.Sqn.VRCWEE
        let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
        let host = (Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 4, Coxel.Label "Core") |] [||]).[0]
        // Wall off negative X and negative Y around the origin to simulate a corner entry point
        let occ =
            Array.append
                (Array.allPairs [| -10 .. -2 |] [| -10 .. 10 |])
                (Array.allPairs [| -1 .. 10 |] [| -10 .. -2 |])
            |> Array.map (fun (x, y) -> Hexel.Hxl.RV(x, y, 0))
        let branch = [|
            (Coxel.Refid "1", Coxel.Count 4, Coxel.Label "Core")
            (Coxel.Refid "1.1", Coxel.Count 5, Coxel.Label "A")
            (Coxel.Refid "1.2", Coxel.Count 5, Coxel.Label "B")
            (Coxel.Refid "1.3", Coxel.Count 5, Coxel.Label "C")
        |]

        let rawHost, rawChildren, _ = Coxel.coxelChildren sqn 0 host branch occ
        let updatedHost, children, _ = Opxel.optimizeBranch sqn 0 rawHost rawChildren branch occ
        Assert.Equal(3, children.Length)
        Assert.True(Opxel.isConnected sqn updatedHost)
        let branchCoords =
            Array.append [| updatedHost |] children
            |> Array.collect (fun c -> Array.append [| c.Base |] c.Hxls |> Array.map Hexel.hxlCrd |> Array.distinct)
        Assert.Equal(branchCoords.Length, (branchCoords |> Array.distinct).Length)
        children
        |> Array.iter (fun child ->
            Assert.NotEmpty(child.Hxls)
            Assert.True(Opxel.isConnected sqn child)
            Assert.True(Opxel.areAdjacent sqn updatedHost child))

    [<Fact>]
    let ``Xyxel generateBaseCxl rejects entry point outside boundary`` () =
        let attrs = Map.ofList [ ("W", "20"); ("H", "20"); ("E", "50,50") ]
        let tree = Xyxel.LayoutTree.Create [| [| ("1", 10, "Hall") |] |]
        let opts : Xyxel.LayoutOptions = {
            EntryFallback = "10,10"
            InitialOcc = [||]
            Seq = Some Hexel.Sqn.VRCWEE
            Width = Some 20
            Height = Some 20
            OuterStr = None
            IslandsStr = None
            ParentCxl = None
            Ratio = None
            Elevation = Some 0
        }
        let ctx = Xyxel.prepareLayoutContext attrs tree opts
        let res = Xyxel.generateBaseCxl ctx
        Assert.True(res.IsNone)

    [<Fact>]
    let ``generateMultiLevelLayout places all 14 rooms with connectivity on constrained polygon with E=0`` () =
        let spec = "L0(Q=VRCCNW/L=0/W=30/H=30/X=0/E=0/B=0/O=3,6,26,0,30,30,0,21/I=/T=3)(1/105/Dock)(1.1/65/Habitation)(1.1.1/95/Lab)(1.1.1.1/137/<Arc>)(1.1.1.2/110/<Mod>)(1.1.1.3/148/<Echo>)(1.1.2/132/<Hex>)(1.1.3/85/<Nect>)(1.1.4/116/<Wax>)(1.1.5/114/<Brood>)(1.1.6/119/<Nect>)(1.1.7/106/<Nect>)(1.1.8/101/<Brood>)(1.1.9/118/<Sting>)"
        let rooms, _, _, _ = Zaxel.generateMultiLevelLayout spec "0,0" [||] None None None
        Assert.Equal(14, rooms.Length)
        let allCoords14 = rooms |> Array.collect (fun r -> Array.append [| r.Base |] r.Hxls |> Array.map Hexel.hxlCrd |> Array.distinct)
        Assert.Equal(allCoords14.Length, (allCoords14 |> Array.distinct).Length)
        rooms
        |> Array.iter (fun r ->
            Assert.NotEmpty(r.Hxls)
            Assert.True(Opxel.isConnected r.Seqn r))

    [<Fact>]
    let ``generateMultiLevelLayout places all 15 rooms including deep enclosed Bath-2`` () =
        let spec = "L0(Q=VRCCEE/L=0/W=30/H=30/X=0/E=0/B=0/O=0,0,30,0,30,30,0,30/I=/T=3)(1/12/Foyer)(1.1/12/Living)(1.1.1/18/Dining)(1.1.1.1/15/Kitchen)(1.1.1.1.1/6/Utility)(1.1.1.2/14/Bed-1)(1.1.1.2.1/8/Bath-1)(1.1.1.3/18/Bed-2)(1.1.1.3.1/10/Closet-2)(1.1.1.3.1.1/10/Bath-2)(1.1.1.4/18/Bed-3)(1.1.1.4.1/10/Bath-3)(1.1.1.4.2/11/Closet-3)(1.1.2/12/Staircase)(1.2/12/Study)"
        let rooms, _, _, _ = Zaxel.generateMultiLevelLayout spec "0,0" [||] None None None
        Assert.Equal(15, rooms.Length)
        let allCoords15 = rooms |> Array.collect (fun r -> Array.append [| r.Base |] r.Hxls |> Array.map Hexel.hxlCrd |> Array.distinct)
        Assert.Equal(allCoords15.Length, (allCoords15 |> Array.distinct).Length)
        rooms
        |> Array.iter (fun r ->
            Assert.NotEmpty(r.Hxls)
            Assert.True(Opxel.isConnected r.Seqn r))

    [<Fact>]
    let ``ensureContiguous defragments split coxel and preserves single connected clusters`` () =
        let sqn = Hexel.Sqn.VRCWEE
        let c1 = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
        let c2 = Hexel.Hxl.AV(2, 0, 0) |> Hexel.hxlVld sqn
        let c3 = Hexel.Hxl.AV(4, 0, 0) |> Hexel.hxlVld sqn
        let detached = Hexel.Hxl.AV(20, 20, 0) |> Hexel.hxlVld sqn
        let fragmented = {
            Name = Coxel.Label "Frag"
            Rfid = Coxel.Refid "1"
            Size = Coxel.Count 4
            Seqn = sqn
            Base = c1
            Hxls = [| c1; c2; c3; detached |]
        }

        Assert.False(Opxel.isConnected sqn fragmented)
        let fixedCxls = Opxel.ensureContiguous sqn [| fragmented |]
        Assert.True(Opxel.isConnected sqn fixedCxls.[0])
        Assert.Equal(3, fixedCxls.[0].Hxls.Length)

    [<Fact>]
    let ``cxlPrmLoops2x detects outer perimeter and inner island hole for donut coxel`` () =
        let sqn = Hexel.Sqn.VRCWEE
        let ring =
            Hexel.neighborOffsets sqn
            |> Array.map (fun (dx, dy) -> Hexel.Hxl.AV(dx, dy, 0))
        let donut = {
            Name = Coxel.Label "Donut"
            Rfid = Coxel.Refid "1"
            Size = Coxel.Count 6
            Seqn = sqn
            Base = ring.[0]
            Hxls = ring
        }
        let loops = Coxel.cxlPrmLoops2x donut 0
        Assert.Equal(2, loops.Length)
        Assert.True(Goxel.polygonArea loops.[0] > Goxel.polygonArea loops.[1])
        Assert.Equal(6, loops.[1].Length)

    [<Fact>]
    let ``compactifyLedger eliminates leaf tail cells on 15-room villa program`` () =
        let spec =
            "L0(Q=VRCCEE/L=0/W=76/H=76/X=2/E=0/B=0/O=0,0,76,0,76,76,0,76/I=/T=3)" +
            "(1/12/Foyer)(1.1/12/Living)(1.1.1/18/Dining)(1.1.1.1/15/Kitchen)(1.1.1.1.1/6/Utility)" +
            "(1.1.1.2/14/Bed-1)(1.1.1.2.1/8/Bath-1)(1.1.1.3/18/Bed-2)(1.1.1.3.1/10/Closet-2)" +
            "(1.1.1.3.1.1/10/Bath-2)(1.1.1.4/18/Bed-3)(1.1.1.4.1/10/Bath-3)(1.1.1.4.2/11/Closet-3)" +
            "(1.1.2/12/Staircase)(1.2/12/Study)"
        let rooms, _, _, _ = Zaxel.generateMultiLevelLayout spec "0,0" [||] None None None
        Assert.Equal(15, rooms.Length)
        let offsets = Hexel.neighborOffsets Hexel.Sqn.VRCCEE
        let leafTailCount =
            rooms
            |> Array.sumBy (fun r ->
                let coords = r.Hxls |> Array.map Hexel.hxlCrd |> Set.ofArray
                r.Hxls
                |> Array.filter (fun h ->
                    let x, y, z = Hexel.hxlCrd h
                    let ownCnt =
                        offsets
                        |> Array.filter (fun (dx, dy) -> coords.Contains(x + dx, y + dy, z))
                        |> Array.length
                    ownCnt = 1 && h <> r.Base)
                |> Array.length)
        Assert.True(leafTailCount <= 2, $"Expected <= 2 non-base leaf tail cells, got {leafTailCount}")
        rooms |> Array.iter (fun r -> Assert.True(Opxel.isConnected Hexel.Sqn.VRCCEE r))

    [<Fact>]
    let ``coxelChildrenWithKeys and optimizeBranchWithKeys do not overlap host or root coxel`` () =
        let sqn = Hexel.Sqn.HRCWNE
        let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
        let root = (Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 20, Coxel.Label "EntryFoyer") |] [||]).[0]
        let branch =
            [| (Coxel.Refid "1", Coxel.Count 20, Coxel.Label "EntryFoyer")
               (Coxel.Refid "1.1", Coxel.Count 20, Coxel.Label "Veranda 1")
               (Coxel.Refid "1.2", Coxel.Count 20, Coxel.Label "Veranda 2") |]
        let occ = System.Collections.Generic.HashSet<int64>()
        let rawHost, rawChildren = Coxel.coxelChildrenWithKeys sqn 0 root branch occ
        let optHost, optChildren = Opxel.optimizeBranchWithKeys sqn 0 rawHost rawChildren branch occ

        let assertDisjoint (rooms: Coxel.Cxl[]) =
            let seen = System.Collections.Generic.HashSet<int * int * int>()
            for r in rooms do
                let coords =
                    Array.append [| r.Base |] r.Hxls
                    |> Array.map Hexel.hxlCrd
                    |> Array.distinct
                for c in coords do
                    Assert.True(seen.Add(c), $"Duplicate coordinate {c} in room {Coxel.prpVlu r.Name}")

        assertDisjoint (Array.append [| rawHost |] rawChildren)
        assertDisjoint (Array.append [| optHost |] optChildren)

    [<Fact>]
    let ``generateMultiLevelLayout produces zero overlapping hexels across all rooms including root`` () =
        let spec =
            "L0(Q=HRCWNE/L=0/W=100/H=100/X=0/E=0/B=0/O=0,0,100,0,100,100,0,100/I=30,39,60,39,60,69,30,69/T=3)" +
            "(1/115/EntryFoyer)(1.1/120/Veranda 1)(1.1.1/122/Living)(1.1.1.1/120/Master)(1.1.1.2/114/Kitchen)" +
            "(1.2/118/Veranda 2)(1.2.1/116/Dining)(1.2.2/118/Guest)(1.2.3/112/Pavilion)"
        let rooms, _, _, _ = Zaxel.generateMultiLevelLayout spec "0,0" [||] None None None
        Assert.Equal(9, rooms.Length)
        let seen = System.Collections.Generic.HashSet<int * int * int>()
        for r in rooms do
            Assert.NotEmpty(r.Hxls)
            Assert.True(Opxel.isConnected Hexel.Sqn.HRCWNE r)
            Assert.Contains(r.Base, r.Hxls)
            let roomCoords = r.Hxls |> Array.map Hexel.hxlCrd
            Assert.Equal(roomCoords.Length, (roomCoords |> Array.distinct).Length)
            for c in roomCoords do
                Assert.True(seen.Add(c), $"Overlapping coordinate {c} on room {Coxel.prpVlu r.Name}")

    [<Fact>]
    let ``generateMultiLevelLayout VRCCEE with odd-y entry preserves sub-lattice parity and has zero overlaps`` () =
        let spec =
            "L0(Q=VRCCEE/L=0/W=100/H=100/X=0/E=0/B=0/O=0,0,100,0,100,100,0,100/I=30,39,60,39,60,69,30,69/T=3)" +
            "(1/115/EntryFoyer)(1.1/120/Veranda 1)(1.1.1/122/Living)(1.1.1.1/120/Master)(1.1.1.2/114/Kitchen)" +
            "(1.2/118/Veranda 2)(1.2.1/116/Dining)(1.2.2/118/Guest)(1.2.3/112/Pavilion)"
        let rooms, _, _, _ = Zaxel.generateMultiLevelLayout spec "15,5" [||] None None None
        Assert.Equal(9, rooms.Length)
        let seen = System.Collections.Generic.HashSet<int * int * int>()
        for r in rooms do
            Assert.NotEmpty(r.Hxls)
            Assert.True(Opxel.isConnected Hexel.Sqn.VRCCEE r)
            Assert.Contains(r.Base, r.Hxls)
            for h in r.Hxls do
                let _, y, _ = Hexel.hxlCrd h
                Assert.True(y % 2 <> 0, $"Room {Coxel.prpVlu r.Name} jumped to even-y cell {Hexel.hxlCrd h}")
                Assert.True(seen.Add(Hexel.hxlCrd h), $"Overlapping coordinate {Hexel.hxlCrd h} on room {Coxel.prpVlu r.Name}")

    [<Fact>]
    let ``redistributeLayout avoids extreme room size imbalance on VRCWEE`` () =
        let spec =
            "L0(Q=VRCWEE/L=0/W=100/H=100/X=0/E=0/B=0/O=0,0,100,0,100,100,0,100/I=30,39,60,39,60,69,30,69/T=3)" +
            "(1/115/EntryFoyer)(1.1/120/Veranda 1)(1.1.1/122/Living)(1.1.1.1/120/Master)(1.1.1.2/114/Kitchen)" +
            "(1.2/118/Veranda 2)(1.2.1/116/Dining)(1.2.2/118/Guest)(1.2.3/112/Pavilion)"
        let rooms, _, _, _ = Zaxel.generateMultiLevelLayout spec "15,5" [||] None None None
        Assert.Equal(9, rooms.Length)
        let counts = rooms |> Array.map (fun r -> r.Hxls.Length)
        let minC = Array.min counts
        let maxC = Array.max counts
        Assert.True(minC >= 100, $"Expected min room count >= 100, got {minC} (counts=%A{counts})")
        Assert.True(maxC <= 350, $"Expected max room count <= 350, got {maxC} (counts=%A{counts})")

    [<Fact>]
    let ``compactifyLedger and fillEnclosedGaps leave zero interior holes on VRCCNW and VRCWEE`` () =
        for q in [ "VRCCNW"; "VRCWEE" ] do
            let spec =
                $"L0(Q={q}/L=0/W=100/H=100/X=0/E=0/B=0/O=0,0,100,0,100,100,0,100/I=30,39,60,39,60,69,30,69/T=3)" +
                "(1/115/EntryFoyer)(1.1/120/Veranda 1)(1.1.1/122/Living)(1.1.1.1/120/Master)(1.1.1.2/114/Kitchen)" +
                "(1.2/118/Veranda 2)(1.2.1/116/Dining)(1.2.2/118/Guest)(1.2.3/112/Pavilion)"
            let rooms, _, _, _ = Zaxel.generateMultiLevelLayout spec "15,5" [||] None None None
            Assert.Equal(9, rooms.Length)
            for r in rooms do
                let loops = Coxel.cxlPrmLoops2x r 0
                Assert.True(loops.Length = 1, $"Expected 1 perimeter loop for {Coxel.prpVlu r.Name} under {q}, got {loops.Length}")

    [<Fact>]
    let ``polygonWithHolesArea handles unclosed polygons and reproportions to full boundary area`` () =
        let outer = [| (0, 0); (100, 0); (100, 100); (0, 100) |]
        let hole = [| (30, 39); (60, 39); (60, 69); (30, 69) |]
        Assert.Equal(900L, Goxel.polygonArea hole)
        Assert.Equal(9100L, Goxel.polygonWithHolesArea outer [| hole |])

        let spec =
            "L0(Q=VRCWEE/L=0/W=100/H=100/X=0/E=0/B=0/O=0,0,100,0,100,100,0,100/I=30,39,60,39,60,69,30,69/T=3)" +
            "(1/115/EntryFoyer)(1.1/120/Veranda 1)(1.1.1/122/Living)(1.1.1.1/120/Master)(1.1.1.2/114/Kitchen)" +
            "(1.2/118/Veranda 2)(1.2.1/116/Dining)(1.2.2/118/Guest)(1.2.3/112/Pavilion)"
        let rooms, _, _, _ = Zaxel.generateMultiLevelLayout spec "15,5" [||] None None None
        let totalCells = rooms |> Array.sumBy (fun r -> r.Hxls.Length)
        let totalTarget = rooms |> Array.sumBy (fun r -> int (Coxel.prpVlu r.Size))
        Assert.True(totalTarget >= 2274, $"Expected totalTarget >= 2274, got {totalTarget}")
        Assert.True(totalCells >= 2274, $"Expected totalCells >= 2274, got {totalCells}")

    [<Fact>]
    let ``boundary with absolute X=1 preserves outer boundary, island obstacles, and entry point`` () =
        let spec =
            "L0(Q=VRCWEE/L=0/W=100/H=100/X=1/E=0/B=0/O=0,0,100,0,100,100,0,100/I=30,39,60,39,60,69,30,69/T=3)" +
            "(1/115/EntryFoyer)(1.1/120/Veranda 1)(1.1.1/122/Living)(1.1.1.1/120/Master)(1.1.1.2/114/Kitchen)" +
            "(1.2/118/Veranda 2)(1.2.1/116/Dining)(1.2.2/118/Guest)(1.2.3/112/Pavilion)"
        let rooms, bounds, _, ratios = Zaxel.generateMultiLevelLayout spec "15,5" [||] None None None
        Assert.Equal(0.25, ratios.[0], 6)
        Assert.Equal(2, bounds.[0].Length)
        let root = rooms.[0]
        let bx, by, _ = Hexel.hxlCrd root.Base
        Assert.Equal((15, 5), (bx, by))
        let outer = [| (0, 0); (100, 0); (100, 100); (0, 100) |]
        let island = [| (30, 39); (60, 39); (60, 69); (30, 69) |]
        for r in rooms do
            for h in r.Hxls do
                let x, y, _ = Hexel.hxlCrd h
                Assert.True(Goxel.pointInPolygon (x, y) outer, $"Cell ({x},{y}) outside outer boundary")
                Assert.False(Goxel.pointInPolygon (x, y) island, $"Cell ({x},{y}) inside island")

    [<Fact>]
    let ``AutoCourts C=1 gives non-elevated rooms exposure in bounded and unbounded layouts without mutating Islands`` () =
        let assertExposureAndNoExtraBounds (spec: string) (expectedBoundCount: int) =
            let rooms, bounds, _, _ = Zaxel.generateMultiLevelLayout spec "40,40" [||] None None None
            Assert.True(rooms.Length >= 10)
            Assert.Equal(expectedBoundCount, bounds.[0].Length)
            Assert.Equal(expectedBoundCount, bounds.[1].Length)
            let offsets = Hexel.neighborOffsets Hexel.Sqn.VRCCEE
            let l0Rooms = rooms |> Array.filter (fun r -> let _, _, z = Hexel.hxlCrd r.Base in z = 0)
            let l0Owned =
                l0Rooms
                |> Array.collect (fun r -> r.Hxls |> Array.map Hexel.hxlCrd)
                |> Set.ofArray
            for r in l0Rooms do
                Assert.True(Opxel.isConnected Hexel.Sqn.VRCCEE r)
                let rfid = Coxel.prpVlu r.Rfid
                if rfid <> "L0.1.1" then
                    let hasExposure =
                        r.Hxls
                        |> Array.exists (fun h ->
                            let x, y, z = Hexel.hxlCrd h
                            offsets |> Array.exists (fun (dx, dy) -> not (l0Owned.Contains(x + dx, y + dy, z))))
                    Assert.True(hasExposure, $"Expected L0 room {Coxel.prpVlu r.Name} ({rfid}) to border exterior or carved court")

        let boundedSpec =
            "L0(Q=VRCCEE/L=0/W=80/H=80/X=0/E=0/B=0/O=0,0,80,0,80,80,0,80/I=/T=3/C=1)" +
            "(1/20/Entry)(1.1/16/Stair)(1.2/25/Hall)(1.2.1/20/Dining)(1.2.2/20/Kitchen)(1.2.3/20/Study)(1.2.4/20/Lounge)(1.2.5/20/Den)" +
            "L1(Q=VRCCEE/L=3/W=80/H=80/X=0/E=1.1/B=3/O=0,0,80,0,80,80,0,80/I=/T=3)" +
            "(1/16/UpperHall)(1.1/25/Master)(1.2/20/Guest)"
        assertExposureAndNoExtraBounds boundedSpec 1

        let unboundedSpec =
            "L0(Q=VRCCEE/L=0/W=80/H=80/X=1/E=0/B=0/O=/I=/T=3/C=1)" +
            "(1/120/Entry)(1.1/100/Stair)(1.2/140/Hall)(1.2.1/120/Dining)(1.2.2/120/Kitchen)(1.2.3/120/Study)(1.2.4/120/Lounge)(1.2.5/120/Den)" +
            "L1(Q=VRCCEE/L=3/W=80/H=80/X=1/E=1.1/B=3/O=/I=/T=3)" +
            "(1/100/UpperHall)(1.1/120/Master)(1.2/120/Guest)"
        assertExposureAndNoExtraBounds unboundedSpec 0

    [<Fact>]
    let ``All 24 sequence operators preserve connectivity, zero overlap, and boundary/island invariants`` () =
        let outer = [| (0, 0); (50, 0); (50, 50); (0, 50) |]
        let island = [| (20, 20); (30, 20); (30, 30); (20, 30) |]
        let specFor (sqn: Hexel.Sqn) =
            let q = Hexel.sqnToString sqn
            $"L0(Q={q}/L=0/W=50/H=50/X=0/E=0/B=0/O=0,0,50,0,50,50,0,50/I=20,20,30,20,30,30,20,30/T=3)" +
            "(1/20/Entry)(1.1/16/Living)(1.2/14/Kitchen)(1.1.1/12/Bedroom)"

        for sqn in Hexel.sqnArray do
            let res = Zaxel.generateLayoutResult (specFor sqn) "0,0" [||] None None None
            Assert.True(res.Rooms.Length >= 4, $"Expected at least 4 rooms for {sqn}")

            let seen = System.Collections.Generic.HashSet<int * int * int>()
            for r in res.Rooms do
                Assert.True(r.CellCount > 0, $"Empty room {Coxel.prpVlu r.Rfid} for {sqn}")
                Assert.True(Opxel.isConnected sqn r, $"Disconnected room {Coxel.prpVlu r.Rfid} for {sqn}")
                for h in r.Hxls do
                    let x, y, z = Hexel.hxlCrd h
                    Assert.True(seen.Add((x, y, z)), $"Overlapping hexel ({x},{y},{z}) for {sqn}")
                    Assert.True(Goxel.pointInPolygon (x, y) outer, $"Cell ({x},{y}) outside outer for {sqn}")
                    Assert.False(Goxel.pointInPolygon (x, y) island, $"Cell ({x},{y}) inside island for {sqn}")

    [<Fact>]
    let ``Zaxel.generateLayoutResult is strictly deterministic across repeated invocations`` () =
        let spec =
            "L0(Q=VRCCEE/L=0/W=60/H=60/X=0/E=0/B=0/O=0,0,60,0,60,60,0,60/I=/T=3/C=1)" +
            "(1/20/Entry)(1.1/16/Stair)(1.2/25/Hall)(1.2.1/18/Dining)(1.2.2/18/Kitchen)" +
            "L1(Q=VRCCEE/L=3/W=60/H=60/X=0/E=1.1/B=3/O=0,0,60,0,60,60,0,60/I=/T=3)" +
            "(1/16/UpperHall)(1.1/22/Master)(1.2/18/Guest)"

        let r1 = Zaxel.generateLayoutResult spec "0,0" [||] None None None
        let r2 = Zaxel.generateLayoutResult spec "0,0" [||] None None None

        Assert.Equal(r1.Ratios, r2.Ratios)
        Assert.Equal(r1.Elevations, r2.Elevations)
        Assert.Equal(r1.Rooms.Length, r2.Rooms.Length)
        for i = 0 to r1.Rooms.Length - 1 do
            Assert.Equal(Coxel.prpVlu r1.Rooms.[i].Rfid, Coxel.prpVlu r2.Rooms.[i].Rfid)
            Assert.Equal(r1.Rooms.[i].CellCount, r2.Rooms.[i].CellCount)
            Assert.Equal(Coxel.getCxlCoordsString r1.Rooms.[i], Coxel.getCxlCoordsString r2.Rooms.[i])
