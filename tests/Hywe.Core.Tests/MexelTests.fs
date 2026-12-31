namespace Hywe.Core.Tests

open Xunit
open Hywe.Core
open Hywe.Core.Coxel

module MexelTests =

    [<Fact>]
    let ``computeCompactness and classifyProportion return valid values`` () =
        let sqn = Hexel.Sqn.VRCWEE
        let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
        let rooms = Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 10, Coxel.Label "Hall") |] [||]
        let ci, totalHxls, totalPerim = Mexel.computeCompactness rooms
        Assert.True(ci > 0.0)
        Assert.True(totalHxls >= 10)
        Assert.True(totalPerim > 0)
        let prop = Mexel.classifyProportion rooms.[0]
        Assert.NotEqual(Mexel.Unplaced, prop)

    [<Fact>]
    let ``computeSpaceSyntax identifies middle bottleneck room in linear chain`` () =
        let sqn = Hexel.Sqn.VRCWEE
        let a = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
        let b = Hexel.Hxl.AV(2, 0, 0) |> Hexel.hxlVld sqn
        let c = Hexel.Hxl.AV(4, 0, 0) |> Hexel.hxlVld sqn
        let chain = [|
            { Name = Coxel.Label "A"; Rfid = Coxel.Refid "1"; Size = Coxel.Count 1; Seqn = sqn; Base = a; Hxls = [| a |] }
            { Name = Coxel.Label "B"; Rfid = Coxel.Refid "1.1"; Size = Coxel.Count 1; Seqn = sqn; Base = b; Hxls = [| b |] }
            { Name = Coxel.Label "C"; Rfid = Coxel.Refid "1.1.1"; Size = Coxel.Count 1; Seqn = sqn; Base = c; Hxls = [| c |] }
        |]

        let syntax = Mexel.computeSpaceSyntax chain
        Assert.Equal(3, syntax.Rooms.Length)
        Assert.Equal(0, syntax.Rooms.[0].StepDepth)
        Assert.Equal(1, syntax.Rooms.[1].StepDepth)
        Assert.Equal(2, syntax.Rooms.[2].StepDepth)
        Assert.Equal(1, syntax.Rooms.[0].Connectivity)
        Assert.Equal(2, syntax.Rooms.[1].Connectivity)
        Assert.Equal(1, syntax.Rooms.[2].Connectivity)
        Assert.Equal(Some "B", syntax.BottleneckRoom)
        Assert.True(syntax.Rooms.[1].Betweenness > syntax.Rooms.[0].Betweenness)
        Assert.True(syntax.Rooms.[1].Betweenness > syntax.Rooms.[2].Betweenness)

    [<Fact>]
    let ``analyzeLayout computes complete KPIs and Space Syntax for 15-room layout`` () =
        let spec = "L0(Q=VRCCEE/L=0/W=30/H=30/X=0/E=0/B=0/O=0,0,30,0,30,30,0,30/I=/T=3)(1/12/Foyer)(1.1/12/Living)(1.1.1/18/Dining)(1.1.1.1/15/Kitchen)(1.1.1.1.1/6/Utility)(1.1.1.2/14/Bed-1)(1.1.1.2.1/8/Bath-1)(1.1.1.3/18/Bed-2)(1.1.1.3.1/10/Closet-2)(1.1.1.3.1.1/10/Bath-2)(1.1.1.4/18/Bed-3)(1.1.1.4.1/10/Bath-3)(1.1.1.4.2/11/Closet-3)(1.1.2/12/Staircase)(1.2/12/Study)"
        let rooms, _, _, _ = Zaxel.generateMultiLevelLayout spec "0,0" [||] None None None
        let exposures = Coxel.cxlExp rooms Hexel.Sqn.VRCCEE 0
        let metrics = Mexel.analyzeLayout rooms exposures 0
        let score = Mexel.scoreLayout Mexel.defaultScoringWeights metrics rooms
        Assert.True(metrics.ConfigScore.AllSpacesCreated)
        Assert.True(score.AllRequiredAdjacenciesMet)
        Assert.Equal(15, metrics.TotalRooms)
        Assert.Equal(15, metrics.SpaceSyntax.Rooms.Length)
        Assert.True(metrics.CompactnessIndex > 0.0)
        Assert.True(metrics.SpaceSyntax.MeanIntegration > 0.0)
        metrics.SpaceSyntax.Rooms |> Array.iter (fun r -> Assert.True(r.StepDepth >= 0))
        // Every non-root room must remain physically adjacent to its tree parent.
        let stripPrefix (id: string) =
            if (id.StartsWith("L") || id.StartsWith("N")) && id.Contains(".") then id.Substring(id.IndexOf('.') + 1) else id
        rooms
        |> Array.iter (fun r ->
            let rid = stripPrefix (Coxel.prpVlu r.Rfid)
            let parts = rid.Split('.')
            if parts.Length > 1 then
                let pid = String.concat "." parts.[0 .. parts.Length - 2]
                let parent = rooms |> Array.find (fun p -> stripPrefix (Coxel.prpVlu p.Rfid) = pid)
                Assert.True(Opxel.areAdjacent Hexel.Sqn.VRCCEE parent r, $"Room {rid} ({Coxel.prpVlu r.Name}) is disconnected from parent {pid}."))

    [<Fact>]
    let ``scoreLayout produces bounded 0..100 scores and penalizes unplaced rooms`` () =
        let sqn = Hexel.Sqn.VRCCEE
        let spec = "L0(Q=VRCCEE/L=0/W=40/H=40/X=0/E=0/B=0/O=0,0,40,0,40,40,0,40/I=/T=3)(1/20/Entry)(1.1/16/Living)(1.2/14/Kitchen)"
        let res = Zaxel.generateLayoutResult spec "0,0" [||] None None None
        let exposures = res.Rooms |> Array.map (fun _ -> 2)
        let metrics = Mexel.analyzeLayout res.Rooms exposures 0
        let score = Mexel.scoreLayout Mexel.defaultScoringWeights metrics res.Rooms

        Assert.InRange(score.Total, 0.0, 100.0)
        Assert.InRange(score.AreaScore, 0.0, 100.0)
        Assert.InRange(score.CompactnessScore, 0.0, 100.0)
        Assert.InRange(score.ExposureScore, 0.0, 100.0)
        Assert.InRange(score.ProportionScore, 0.0, 100.0)
        Assert.InRange(score.SyntaxScore, 0.0, 100.0)
        Assert.True(score.AllSpacesCreated)
        Assert.True(score.AllRequiredAdjacenciesMet)

        // Penalize when a room has zero hexels (unplaced)
        let incompleteRooms =
            res.Rooms |> Array.mapi (fun i r -> if i = res.Rooms.Length - 1 then { r with Hxls = [||] } else r)
        let incMetrics = Mexel.analyzeLayout incompleteRooms exposures 0
        let incScore = Mexel.scoreLayout Mexel.defaultScoringWeights incMetrics incompleteRooms
        Assert.False(incScore.AllSpacesCreated)
        Assert.True(incScore.Total <= 59.0)
        Assert.True(incScore.Total < score.Total)

        // Empty layout yields 0
        let emptyScore = Mexel.scoreLayout Mexel.defaultScoringWeights (Mexel.analyzeLayout [||] [||] 0) [||]
        Assert.Equal(0.0, emptyScore.Total)

    [<Fact>]
    let ``coxelChildren with angular seed selection creates all 4x25 children`` () =
        let sqn = Hexel.Sqn.VRCCEE
        let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
        let parent = (Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 23, Coxel.Label "Core") |] [||]).[0]
        let branch = [|
            (Coxel.Refid "1", Coxel.Count 24, Coxel.Label "Core")
            (Coxel.Refid "1.1", Coxel.Count 25, Coxel.Label "C0")
            (Coxel.Refid "1.2", Coxel.Count 25, Coxel.Label "C1")
            (Coxel.Refid "1.3", Coxel.Count 25, Coxel.Label "C2")
            (Coxel.Refid "1.4", Coxel.Count 25, Coxel.Label "C3")
        |]

        let updatedHost, children, _ = Coxel.coxelChildren sqn 0 parent branch [||]
        Assert.Equal(4, children.Length)
        Assert.True(Opxel.isConnected sqn updatedHost)
        Assert.Equal(100, children |> Array.sumBy (fun c -> c.Hxls.Length))
        children
        |> Array.iter (fun c ->
            Assert.Equal(25, c.Hxls.Length)
            Assert.True(Opxel.isConnected sqn c)
            Assert.True(Opxel.areAdjacent sqn updatedHost c))

    [<Fact>]
    let ``optimizeChildBases hits 100/100 cells and 4/4 ring adjacencies within 80 evaluations`` () =
        let sqn = Hexel.Sqn.VRCCEE
        let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
        let parent = (Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 23, Coxel.Label "Core") |] [||]).[0]
        let branch = [|
            (Coxel.Refid "1", Coxel.Count 24, Coxel.Label "Core")
            (Coxel.Refid "1.1", Coxel.Count 25, Coxel.Label "C0")
            (Coxel.Refid "1.2", Coxel.Count 25, Coxel.Label "C1")
            (Coxel.Refid "1.3", Coxel.Count 25, Coxel.Label "C2")
            (Coxel.Refid "1.4", Coxel.Count 25, Coxel.Label "C3")
        |]
        let ring = [| (0, 1); (1, 2); (2, 3); (0, 3) |]
        let mexelScorer (host: Coxel.Cxl) (children: Coxel.Cxl[]) =
            let all = Array.append [| host |] children
            let exposures = Coxel.cxlExp all sqn 0
            (Mexel.scoreLayout Mexel.defaultScoringWeights (Mexel.analyzeLayout all exposures 0) all).Total
        let options = {
            Opxel.defaultBaseSelectionOptions with
                MaxEvaluations = 80
                RequiredAdjacencies = ring
                ScoreFn = Some mexelScorer
                Seed = 42
        }

        let res = Opxel.optimizeChildBases sqn 0 parent branch [||] options

        Assert.Equal(4, res.Children.Length)
        Assert.Equal(100, res.TotalTargetChildCells)
        Assert.Equal(100, res.TotalChildCells)
        Assert.Equal(4, res.RequiredAdjacenciesTotal)
        Assert.Equal(4, res.RequiredAdjacenciesMet)
        Assert.True(res.Evaluations <= 80)
        Assert.True(Opxel.isConnected sqn res.Host)
        res.Children
        |> Array.iter (fun c ->
            Assert.Equal(25, c.Hxls.Length)
            Assert.True(Opxel.isConnected sqn c)
            Assert.True(Opxel.areAdjacent sqn res.Host c))

        // Verify built-in heuristic (ScoreFn = None) also hits 100/100 and 4/4
        let fastRes =
            Opxel.optimizeChildBases sqn 0 parent branch [||]
                { Opxel.defaultBaseSelectionOptions with MaxEvaluations = 80; RequiredAdjacencies = ring; Seed = 42 }
        Assert.Equal(100, fastRes.TotalChildCells)
        Assert.Equal(4, fastRes.RequiredAdjacenciesMet)

        // Verify deterministic reproducibility with the same seed
        let res2 = Opxel.optimizeChildBases sqn 0 parent branch [||] options
        Assert.Equal(res.TotalChildCells, res2.TotalChildCells)
        Assert.Equal(res.RequiredAdjacenciesMet, res2.RequiredAdjacenciesMet)
        Assert.Equal(res.Objective, res2.Objective)
        Assert.Equal<Hexel.Hxl[]>(res.SelectedBases, res2.SelectedBases)

    [<Fact>]
    let ``optimizeChildBases handles single-cell host expansion and empty branch`` () =
        let sqn = Hexel.Sqn.VRCWEE
        let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
        let singleHost = {
            Name = Coxel.Label "Entry"
            Rfid = Coxel.Refid "1"
            Size = Coxel.Count 1
            Seqn = sqn
            Base = seed
            Hxls = [||]
        }

        let emptyBranch = [| (Coxel.Refid "1", Coxel.Count 1, Coxel.Label "Entry") |]
        let emptyRes = Opxel.optimizeChildBases sqn 0 singleHost emptyBranch [||] Opxel.defaultBaseSelectionOptions
        Assert.Empty(emptyRes.Children)
        Assert.Equal(0, emptyRes.TotalChildCells)

        let branch = [|
            (Coxel.Refid "1", Coxel.Count 1, Coxel.Label "Entry")
            (Coxel.Refid "1.1", Coxel.Count 4, Coxel.Label "A")
            (Coxel.Refid "1.2", Coxel.Count 4, Coxel.Label "B")
            (Coxel.Refid "1.3", Coxel.Count 4, Coxel.Label "C")
        |]
        let res = Opxel.optimizeChildBases sqn 0 singleHost branch [||] Opxel.defaultBaseSelectionOptions
        Assert.Equal(3, res.Children.Length)
        res.Children |> Array.iter (fun c -> Assert.NotEmpty(c.Hxls))
        Assert.True(Opxel.isConnected sqn res.Host)

    [<Fact>]
    let ``selectChildBasesQuantumInspired hits 100/100 and 4/4 ring adjacencies deterministically`` () =
        let sqn = Hexel.Sqn.VRCCEE
        let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
        let parent = (Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 23, Coxel.Label "Core") |] [||]).[0]
        let branch = [|
            (Coxel.Refid "1", Coxel.Count 24, Coxel.Label "Core")
            (Coxel.Refid "1.1", Coxel.Count 25, Coxel.Label "C0")
            (Coxel.Refid "1.2", Coxel.Count 25, Coxel.Label "C1")
            (Coxel.Refid "1.3", Coxel.Count 25, Coxel.Label "C2")
            (Coxel.Refid "1.4", Coxel.Count 25, Coxel.Label "C3")
        |]
        let ring = [| (0, 1); (1, 2); (2, 3); (0, 3) |]
        let options = {
            Opxel.defaultBaseSelectionOptions with
                MaxEvaluations = 80
                RequiredAdjacencies = ring
        }

        let res1 = Opxel.selectChildBasesQuantumInspired sqn 0 parent branch [||] options
        let res2 =
            Opxel.selectChildBasesQuantumInspired sqn 0 parent branch [||]
                { options with Seed = 999 } // Zero RNG: seed must not alter output

        Assert.Equal(4, res1.Children.Length)
        Assert.Equal(100, res1.TotalChildCells)
        Assert.Equal(4, res1.RequiredAdjacenciesMet)
        Assert.True(res1.Evaluations <= 80)
        Assert.True(Opxel.isConnected sqn res1.Host)
        res1.Children
        |> Array.iter (fun c ->
            Assert.Equal(25, c.Hxls.Length)
            Assert.True(Opxel.isConnected sqn c)
            Assert.True(Opxel.areAdjacent sqn res1.Host c))

        Assert.Equal(res1.Objective, res2.Objective)
        Assert.Equal<Hexel.Hxl[]>(res1.SelectedBases, res2.SelectedBases)

    [<Fact>]
    let ``selectChildBasesQuantumInspired beats equidistant perimeter on 20-hexel parent with 3x50 children`` () =
        let sqn = Hexel.Sqn.VRCCEE
        let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
        let parent = (Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 19, Coxel.Label "Core") |] [||]).[0]
        let branch = [|
            (Coxel.Refid "1", Coxel.Count 20, Coxel.Label "Core")
            (Coxel.Refid "1.1", Coxel.Count 50, Coxel.Label "C0")
            (Coxel.Refid "1.2", Coxel.Count 50, Coxel.Label "C1")
            (Coxel.Refid "1.3", Coxel.Count 50, Coxel.Label "C2")
        |]
        let tri = [| (0, 1); (1, 2); (0, 2) |]

        let eqHost, eqChildren, _ = Coxel.coxelChildren sqn 0 parent branch [||]
        let eqCi, _, eqPerim = Mexel.computeCompactness (Array.append [| eqHost |] eqChildren)

        let qiRes =
            Opxel.selectChildBasesQuantumInspired sqn 0 parent branch [||]
                { Opxel.defaultBaseSelectionOptions with MaxEvaluations = 80; RequiredAdjacencies = tri }
        let qiCi, _, qiPerim = Mexel.computeCompactness (Array.append [| qiRes.Host |] qiRes.Children)

        Assert.Equal(150, qiRes.TotalChildCells)
        Assert.Equal(3, qiRes.RequiredAdjacenciesMet)
        Assert.True(qiPerim <= eqPerim && qiCi >= eqCi)

    [<Fact>]
    let ``multi-spec VR and HR layouts preserve parent-child connectivity, self-connectivity, and determinism`` () =
        let stripPrefix (id: string) =
            if (id.StartsWith("L") || id.StartsWith("N")) && id.Contains(".") then id.Substring(id.IndexOf('.') + 1) else id

        let cases = [|
            ("VR-5room", Hexel.Sqn.VRCCEE, "L0(Q=VRCCEE/L=0/W=30/H=30/X=0/E=0/B=0/O=0,0,30,0,30,30,0,30/I=/T=3)(1/12/Core)(1.1/14/A)(1.2/14/B)(1.3/14/C)(1.4/14/D)")
            ("HR-5room", Hexel.Sqn.HRCCNN, "L0(Q=HRCCNN/L=0/W=30/H=30/X=0/E=0/B=0/O=0,0,30,0,30,30,0,30/I=/T=3)(1/12/Core)(1.1/14/A)(1.2/14/B)(1.3/14/C)(1.4/14/D)")
            ("VR-nested-10room", Hexel.Sqn.VRCWEE, "L0(Q=VRCWEE/L=0/W=34/H=34/X=0/E=0/B=0/O=0,0,34,0,34,34,0,34/I=/T=3)(1/14/Foyer)(1.1/16/Living)(1.1.1/14/Dining)(1.1.1.1/12/Kitchen)(1.1.2/12/Study)(1.2/14/Bed1)(1.2.1/8/Bath1)(1.3/14/Bed2)(1.3.1/8/Bath2)(1.4/10/Core)")
            ("HR-nested-10room", Hexel.Sqn.HRCWNN, "L0(Q=HRCWNN/L=0/W=34/H=34/X=0/E=0/B=0/O=0,0,34,0,34,34,0,34/I=/T=3)(1/14/Foyer)(1.1/16/Living)(1.1.1/14/Dining)(1.1.1.1/12/Kitchen)(1.1.2/12/Study)(1.2/14/Bed1)(1.2.1/8/Bath1)(1.3/14/Bed2)(1.3.1/8/Bath2)(1.4/10/Core)")
        |]

        for label, sqn, spec in cases do
            let rooms1, _, _, _ = Zaxel.generateMultiLevelLayout spec "0,0" [||] None None None
            let rooms2, _, _, _ = Zaxel.generateMultiLevelLayout spec "0,0" [||] None None None

            // 1. All spaces created and internally connected
            Assert.All(rooms1, fun r ->
                Assert.True(r.Hxls.Length > 0, $"{label}: room {Coxel.prpVlu r.Rfid} is empty.")
                Assert.True(Opxel.isConnected sqn r, $"{label}: room {Coxel.prpVlu r.Rfid} is disconnected."))

            // 2. Every non-root room physically adjacent to its tree parent
            rooms1
            |> Array.iter (fun r ->
                let rid = stripPrefix (Coxel.prpVlu r.Rfid)
                let parts = rid.Split('.')
                if parts.Length > 1 then
                    let pid = String.concat "." parts.[0 .. parts.Length - 2]
                    let parent = rooms1 |> Array.find (fun p -> stripPrefix (Coxel.prpVlu p.Rfid) = pid)
                    Assert.True(Opxel.areAdjacent sqn parent r, $"{label}: room {rid} lost adjacency to parent {pid}."))

            // 3. Bit-identical determinism across runs
            let canon (rs: Coxel.Cxl[]) =
                rs
                |> Array.map (fun r ->
                    let cells = r.Hxls |> Array.map Hexel.hxlCrd |> Array.sort |> Array.map string |> String.concat ";"
                    $"{Coxel.prpVlu r.Rfid}|{cells}")
                |> String.concat "\n"
            Assert.Equal(canon rooms1, canon rooms2)

    [<Fact>]
    let ``AutoCourts with max-cut selection remains connected and deterministic`` () =
        let sqn = Hexel.Sqn.VRCCEE
        let spec = "L0(Q=VRCCEE/L=0/W=30/H=30/X=0/E=0/B=0/C=1/O=0,0,30,0,30,30,0,30/I=/T=3)(1/12/Foyer)(1.1/16/Living)(1.1.1/18/Dining)(1.1.1.1/15/Kitchen)(1.1.1.2/14/Bed-1)(1.1.1.3/18/Bed-2)(1.1.1.4/18/Bed-3)(1.1.2/12/Staircase)(1.2/12/Study)"
        let rooms1, _, _, _ = Zaxel.generateMultiLevelLayout spec "0,0" [||] None None None
        let rooms2, _, _, _ = Zaxel.generateMultiLevelLayout spec "0,0" [||] None None None

        Assert.All(rooms1, fun r ->
            Assert.True(r.Hxls.Length > 0)
            Assert.True(Opxel.isConnected sqn r))

        let canon (rs: Coxel.Cxl[]) =
            rs
            |> Array.map (fun r ->
                let cells = r.Hxls |> Array.map Hexel.hxlCrd |> Array.sort |> Array.map string |> String.concat ";"
                $"{Coxel.prpVlu r.Rfid}|{cells}")
            |> String.concat "\n"
        Assert.Equal(canon rooms1, canon rooms2)

    [<Fact>]
    let ``analyzeMassing computes overhangs, S/V ratio, shading, and dual-aspect exposure`` () =
        let sqn = Hexel.Sqn.VRCCEE
        let mkCxl rid cells =
            let hs = cells |> Array.map (fun (x, y) -> Hexel.Hxl.AV(x, y, 0) |> Hexel.hxlVld sqn)
            { Coxel.Seqn = sqn; Coxel.Rfid = Coxel.Refid rid; Coxel.Name = Coxel.Label rid; Coxel.Size = Coxel.Count cells.Length; Coxel.Base = hs.[0]; Coxel.Hxls = hs }
        // Level 0: (0,0) + (2,0); Level 1: (0,0) supported + (1,2) unsupported overhang (which also shades L0 (0,0) from sun offset (1,2))
        let l0 = [| mkCxl "L0.1" [| (0, 0); (2, 0) |] |]
        let l1 = [| mkCxl "L1.1" [| (0, 0); (1, 2) |] |]
        let m = Mexel.analyzeMassing sqn (1, 2) [| l0; l1 |]
        Assert.Equal(4, m.TotalVoxels)
        Assert.Equal(2, m.FootprintCells)
        Assert.Equal(2, m.ActiveLevels)
        Assert.Equal(1, m.StructuralOverhangs) // (1,2) on L1 has no support below
        Assert.Equal(3, m.ExposedRoofFaces)    // L0 (2,0) + both L1 voxels
        Assert.Equal(1, m.ShadedVoxels)        // L0 (0,0) shaded by L1 (1,2)
        Assert.Equal(4, m.DualAspectVoxels)    // all 4 cells have at least one opposite open pair
        Assert.True(m.SurfaceToVolumeRatio > 0.0)

    [<Fact>]
    let ``optimizeMassingStack eliminates upper-floor overhang deterministically`` () =
        let sqn = Hexel.Sqn.VRCCEE
        let mkCxl rid cells =
            let hs = cells |> Array.map (fun (x, y) -> Hexel.Hxl.AV(x, y, 0) |> Hexel.hxlVld sqn)
            { Coxel.Seqn = sqn; Coxel.Rfid = Coxel.Refid rid; Coxel.Name = Coxel.Label rid; Coxel.Size = Coxel.Count cells.Length; Coxel.Base = hs.[0]; Coxel.Hxls = hs }
        // Level 0 occupies (0,0) and (2,0); Level 1 starts shifted off-center at (2,0) + (4,0) -> 1 overhang!
        let l0 = [| mkCxl "L0.1" [| (0, 0); (2, 0) |] |]
        let l1 = [| mkCxl "L1.1" [| (2, 0); (4, 0) |] |]
        let res1 = Mexel.optimizeMassingStack sqn (1, 2) [| l0; l1 |] 8
        let res2 = Mexel.optimizeMassingStack sqn (1, 2) [| l0; l1 |] 8
        Assert.Equal(1, res1.MetricsBefore.StructuralOverhangs)
        Assert.Equal(0, res1.MetricsAfter.StructuralOverhangs) // snapped directly over L0 (0,0) + (2,0)!
        Assert.True(res1.AcceptedShifts >= 1)
        Assert.Equal(res1.MetricsAfter, res2.MetricsAfter)
        Assert.Equal(res1.AcceptedShifts, res2.AcceptedShifts)
        // Exact voxel count preserved
        Assert.Equal(res1.MetricsBefore.TotalVoxels, res1.MetricsAfter.TotalVoxels)

    [<Fact>]
    let ``Hotel 61-room floor layout spans full site with hub seeding and determinism`` () =
        let sqn = Hexel.Sqn.VRCCSW
        let spec =
            "L0(Q=VRCCSW/L=0/W=90/H=40/X=0/E=0/B=0/O=0,0,20,0,32,7,52,0,83,7,86,34,76,40,4,40,7,20,0,14/I=/T=3)" +
            "(1/50/Lobby)" +
            "(1.1/40/Room2)(1.1.1/20/Bath2)(1.2/40/Room3)(1.2.1/20/Bath3)(1.3/40/Room4)(1.3.1/20/Bath4)(1.4/40/Room5)(1.4.1/20/Bath5)" +
            "(1.5/40/Room6)(1.5.1/20/Bath6)(1.6/40/Room7)(1.6.1/20/Bath7)(1.7/40/Room8)(1.7.1/20/Bath8)(1.8/40/Room9)(1.8.1/20/Bath9)(1.9/40/Room10)(1.9.1/20/Bath10)" +
            "(1.10/50/Lobby2)" +
            "(1.10.1/40/Room11)(1.10.1.1/20/Bath11)(1.10.2/40/Room12)(1.10.2.1/20/Bath12)(1.10.3/40/Room13)(1.10.3.1/20/Bath13)(1.10.4/40/Room14)(1.10.4.1/20/Bath14)" +
            "(1.10.5/40/Room15)(1.10.5.1/20/Bath15)(1.10.6/40/Room16)(1.10.6.1/20/Bath16)(1.10.7/40/Room17)(1.10.7.1/20/Bath17)(1.10.8/40/Room18)(1.10.8.1/20/Bath18)(1.10.9/40/Room19)(1.10.9.1/20/Bath19)(1.10.10/40/Room20)(1.10.10.1/20/Bath20)" +
            "(1.10.11/50/Lobby3)" +
            "(1.10.11.1/40/Room21)(1.10.11.1.1/20/Bath21)(1.10.11.2/40/Room22)(1.10.11.2.1/20/Bath22)(1.10.11.3/40/Room23)(1.10.11.3.1/20/Bath23)(1.10.11.4/40/Room24)(1.10.11.4.1/20/Bath24)(1.10.11.5/40/Room25)(1.10.11.5.1/20/Bath25)(1.10.11.6/40/Room26)(1.10.11.6.1/20/Bath26)(1.10.11.7/40/Room27)(1.10.11.7.1/20/Bath27)(1.10.11.8/40/Room28)(1.10.11.8.1/20/Bath28)(1.10.11.9/40/Room29)(1.10.11.9.1/20/Bath29)(1.10.11.10/40/Room30)(1.10.11.10.1/20/Bath30)"
        let rooms1, _, _, _ = Zaxel.generateMultiLevelLayout spec "0,0" [||] None None None
        let rooms2, _, _, _ = Zaxel.generateMultiLevelLayout spec "0,0" [||] None None None
        let maxX = rooms1 |> Array.collect (fun r -> r.Hxls) |> Array.map (fun h -> let x, _, _ = Hexel.hxlCrd h in x) |> Array.max
        let totalCells = rooms1 |> Array.sumBy (fun r -> r.Hxls.Length)
        Assert.True(rooms1.Length >= 58, $"Expected >= 58 rooms created (got {rooms1.Length}).")
        Assert.True(totalCells >= 550, $"Expected >= 550 hexels utilized (got {totalCells}).")
        Assert.True(maxX >= 70, $"Expected layout to span across 90-wide site without runaway overgrow (maxX={maxX}).")
        // Verify no room grows much larger than its reproportioned target (+15%, min +1 cell).
        rooms1
        |> Array.iter (fun r ->
            let target = max 1 (int (Coxel.prpVlu r.Size))
            let cap = target + max 1 (int (System.Math.Round(float target * 0.15)))
            Assert.True(r.Hxls.Length <= cap, $"Room {Coxel.prpVlu r.Name} ({r.Hxls.Length}) exceeded overgrow cap {cap} (target={target})."))
        let exps = Coxel.cxlExp rooms1 sqn 0
        let metrics = Mexel.analyzeLayout rooms1 exps 0
        let score = Mexel.scoreLayout Mexel.defaultScoringWeights metrics rooms1
        Assert.True(score.AllRequiredAdjacenciesMet, "Expected all parent-child adjacencies met.")
        // Bit-identical determinism across runs
        let canon (rs: Coxel.Cxl[]) =
            rs |> Array.map (fun r ->
                let cs = r.Hxls |> Array.map Hexel.hxlCrd |> Array.sort |> Array.map string |> String.concat ";"
                $"{Coxel.prpVlu r.Rfid}|{cs}") |> String.concat "\n"
        Assert.Equal(canon rooms1, canon rooms2)

    [<Fact>]
    let ``analyzeMassing includes distinct Base cell and ignores RV/EX placeholders`` () =
        let sqn = Hexel.Sqn.VRCCEE
        let b = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
        let h1 = Hexel.Hxl.AV(2, 0, 0) |> Hexel.hxlVld sqn
        let placeholder = Hexel.Hxl.RV(99, 99, 0)
        let excluded = Hexel.Hxl.EX(10, 10, 0)
        let cxl =
            { Coxel.Seqn = sqn
              Coxel.Rfid = Coxel.Refid "L0.1"
              Coxel.Name = Coxel.Label "Room"
              Coxel.Size = Coxel.Count 2
              Coxel.Base = b
              Coxel.Hxls = [| h1; placeholder; excluded |] }
        let m = Mexel.analyzeMassing sqn (2, 0) [| [| cxl |] |]
        Assert.Equal(2, m.TotalVoxels)
        Assert.Equal(2, m.FootprintCells)
        Assert.Equal(1, m.ActiveLevels)
        Assert.Equal(0, m.StructuralOverhangs)
        Assert.Equal(2, m.ExposedRoofFaces)

    [<Fact>]
    let ``analyzeMassing handles empty inputs and fully enclosed interior voxel`` () =
        let sqn = Hexel.Sqn.HRCWNN
        let empty = Mexel.analyzeMassing sqn (0, 2) [||]
        Assert.Equal(0, empty.TotalVoxels)
        Assert.Equal(0.0, empty.SurfaceToVolumeRatio)

        let emptyLvl = Mexel.analyzeMassing sqn (0, 2) [| [||] |]
        Assert.Equal(0, emptyLvl.TotalVoxels)

        // Center (0,0) plus all 6 HR neighbors: in a tight 7-hex flower, NO voxel has an opposite open pair.
        // Adding one protruding wing cell creates exactly 1 dual-aspect voxel (1 < 8).
        let offsets = Hexel.neighborOffsets sqn
        let ring = offsets |> Array.map (fun (dx, dy) -> Hexel.Hxl.AV(dx, dy, 0) |> Hexel.hxlVld sqn)
        let center = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
        let wing = Hexel.Hxl.AV(0, 4, 0) |> Hexel.hxlVld sqn
        let cxl =
            { Coxel.Seqn = sqn
              Coxel.Rfid = Coxel.Refid "L0.1"
              Coxel.Name = Coxel.Label "Court"
              Coxel.Size = Coxel.Count 7
              Coxel.Base = center
              Coxel.Hxls = ring }
        let mFlower = Mexel.analyzeMassing sqn (0, 2) [| [| cxl |] |]
        Assert.Equal(7, mFlower.TotalVoxels)
        Assert.Equal(0, mFlower.DualAspectVoxels)

        let cxlWing = { cxl with Size = Coxel.Count 8; Hxls = Array.append ring [| wing |] }
        let mWing = Mexel.analyzeMassing sqn (0, 2) [| [| cxlWing |] |]
        Assert.Equal(8, mWing.TotalVoxels)
        Assert.Equal(1, mWing.DualAspectVoxels) // only the protruding wing cell has opposite open pairs

    [<Fact>]
    let ``optimizeMassingStack handles single level and zero maxPasses`` () =
        let sqn = Hexel.Sqn.VRCCEE
        let mkCxl rid cells =
            let hs = cells |> Array.map (fun (x, y) -> Hexel.Hxl.AV(x, y, 0) |> Hexel.hxlVld sqn)
            { Coxel.Seqn = sqn; Coxel.Rfid = Coxel.Refid rid; Coxel.Name = Coxel.Label rid; Coxel.Size = Coxel.Count cells.Length; Coxel.Base = hs.[0]; Coxel.Hxls = hs.[1..] }
        let l0 = [| mkCxl "L0.1" [| (0, 0); (2, 0) |] |]
        let l1 = [| mkCxl "L1.1" [| (2, 0); (4, 0) |] |]

        let single = Mexel.optimizeMassingStack sqn (1, 2) [| l0 |] 4
        Assert.Equal(0, single.AcceptedShifts)
        Assert.Equal(single.MetricsBefore, single.MetricsAfter)

        let zeroPass = Mexel.optimizeMassingStack sqn (1, 2) [| l0; l1 |] 0
        Assert.Equal(0, zeroPass.AcceptedShifts)
        Assert.Equal(1, zeroPass.MetricsAfter.StructuralOverhangs)

    [<Fact>]
    let ``optimizeMassingStackWith respects blocked cell masks and handles 3-level stack`` () =
        let sqn = Hexel.Sqn.VRCCEE
        let mkCxl rid cells =
            let hs = cells |> Array.map (fun (x, y) -> Hexel.Hxl.AV(x, y, 0) |> Hexel.hxlVld sqn)
            { Coxel.Seqn = sqn; Coxel.Rfid = Coxel.Refid rid; Coxel.Name = Coxel.Label rid; Coxel.Size = Coxel.Count cells.Length; Coxel.Base = hs.[0]; Coxel.Hxls = hs.[1..] }
        let l0 = [| mkCxl "L0.1" [| (0, 0); (2, 0) |] |]
        let l1 = [| mkCxl "L1.1" [| (2, 0); (4, 0) |] |]
        let l2 = [| mkCxl "L2.1" [| (2, 0); (4, 0) |] |]

        // Block (0,0) on L1 so L1 cannot shift onto (0,0)+(2,0)
        let blockedL1 = System.Collections.Generic.HashSet<int64>()
        blockedL1.Add(Hexel.packXY 0 0) |> ignore
        let masks : (System.Collections.Generic.HashSet<int64> option)[] = [| None; Some blockedL1; None |]

        let resBlocked = Mexel.optimizeMassingStackWith sqn (1, 2) Mexel.defaultMassingWeights (Some masks) [| l0; l1; l2 |] 8
        let l1HasBlocked =
            resBlocked.Levels.[1]
            |> Array.collect (fun c -> Array.append [| c.Base |] c.Hxls)
            |> Array.exists (fun h -> blockedL1.Contains(Hexel.packHxl h))
        Assert.False(l1HasBlocked)

        let resFree = Mexel.optimizeMassingStackWith sqn (1, 2) Mexel.defaultMassingWeights None [| l0; l1; l2 |] 8
        Assert.Equal(0, resFree.MetricsAfter.StructuralOverhangs)
        Assert.Equal(3, resFree.MetricsAfter.ActiveLevels)
        Assert.Equal(6, resFree.MetricsAfter.TotalVoxels)
