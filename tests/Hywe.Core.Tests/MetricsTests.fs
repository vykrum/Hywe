namespace Hywe.Core.Tests

open Xunit
open Hywe.Core
open Hywe.Core.Coxel

module MetricsTests =

    [<Fact>]
    let ``computeCompactness and classifyProportion return valid values`` () =
        let sqn = Hexel.Sqn.VRCWEE
        let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
        let rooms = Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 10, Coxel.Label "Hall") |] [||]
        let ci, totalHxls, totalPerim = Metrics.computeCompactness rooms
        Assert.True(ci > 0.0)
        Assert.True(totalHxls >= 10)
        Assert.True(totalPerim > 0)
        let prop = Metrics.classifyProportion rooms.[0]
        Assert.NotEqual(Metrics.Unplaced, prop)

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

        let syntax = Metrics.computeSpaceSyntax chain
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
        let metrics = Metrics.analyzeLayout rooms exposures 0
        Assert.True(metrics.ConfigScore.AllSpacesCreated)
        Assert.Equal(15, metrics.TotalRooms)
        Assert.Equal(15, metrics.SpaceSyntax.Rooms.Length)
        Assert.True(metrics.CompactnessIndex > 0.0)
        Assert.True(metrics.SpaceSyntax.MeanIntegration > 0.0)
        metrics.SpaceSyntax.Rooms |> Array.iter (fun r -> Assert.True(r.StepDepth >= 0))
