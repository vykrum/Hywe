namespace Hywe.Core.Tests

open Xunit
open Hywe.Core
open Hywe.Core.Lexel
open Hywe.Core.Nexel
open Hywe.Core.Zaxel

module LexelZaxelTests =

    [<Fact>]
    let ``parseAttributes and processFullString parse multi-level hywe spec`` () =
        let attrs = Lexel.parseAttributes "(Q=VRCWEE/L=0/X=1.0/W=40/H=30)"
        Assert.Equal("VRCWEE", attrs.Sequence)
        Assert.Equal(0, attrs.Level)
        Assert.Equal(Some 40.0, attrs.Width)
        Assert.Equal(Some 30.0, attrs.Height)

        let spec =
            "L0(Q=VRCWEE/W=30/H=20)(1/20/Living)(1.1/10/Entry)" +
            "L1(Q=HRCWNN/W=30/H=20)(2/15/MasterBed)(2.1/6/Ensuite)"
        let blocks = Lexel.processFullString spec
        Assert.Equal(2, blocks.Length)

    [<Fact>]
    let ``generateMultiLevelLayout is deterministic for identical inputs`` () =
        let hyweCode =
            "L0(Q=VRCWEE/W=30/H=20)(1/20/Living)(1.1/10/Entry)" +
            "L1(Q=HRCWNN/W=30/H=20)(2/15/MasterBed)(2.1/6/Ensuite)"

        let rooms1, bounds1, elvs1, ratios1 =
            Zaxel.generateMultiLevelLayout hyweCode "0,0" [||] None None None
        let rooms2, bounds2, elvs2, ratios2 =
            Zaxel.generateMultiLevelLayout hyweCode "0,0" [||] None None None

        Assert.NotEmpty(rooms1)
        Assert.NotEmpty(elvs1)
        Assert.Equal<Coxel.Cxl>(rooms1, rooms2)
        Assert.Equal<float>(elvs1, elvs2)
        Assert.Equal<float>(ratios1, ratios2)
        Assert.Equal(bounds1.Length, bounds2.Length)

    [<Fact>]
    let ``Nexel marker helpers identify nest blocks`` () =
        Assert.True(Nexel.isNestMarker "N1")
        Assert.False(Nexel.isNestMarker "L0")
        Assert.Equal(Some 2, Nexel.getNestIndex "N2")

    [<Fact>]
    let ``generateMultiLevelLayout produces bit-identical canonical digest across runtimes`` () =
        let spec = "L0(Q=VRCCEE/L=0/W=30/H=30/X=0/E=0/B=0/O=0,0,30,0,30,30,0,30/I=/T=3)(1/12/Foyer)(1.1/12/Living)(1.1.1/18/Dining)(1.1.1.1/15/Kitchen)(1.1.1.1.1/6/Utility)(1.1.1.2/14/Bed-1)(1.1.1.2.1/8/Bath-1)(1.1.1.3/18/Bed-2)(1.1.1.3.1/10/Closet-2)(1.1.1.3.1.1/10/Bath-2)(1.1.1.4/18/Bed-3)(1.1.1.4.1/10/Bath-3)(1.1.1.4.2/11/Closet-3)(1.1.2/12/Staircase)(1.2/12/Study)"
        let rooms, _, _, _ = Zaxel.generateMultiLevelLayout spec "0,0" [||] None None None
        let canonical =
            rooms
            |> Array.map (fun r ->
                let bx, by, bz = Hexel.hxlCrd r.Base
                let cells =
                    r.Hxls
                    |> Array.map Hexel.hxlCrd
                    |> Array.sort
                    |> Array.map (fun (x, y, z) -> $"{x},{y},{z}")
                    |> String.concat ";"
                $"{Coxel.prpVlu r.Rfid}|{Coxel.prpVlu r.Name}|{bx},{by},{bz}|{cells}")
            |> String.concat "\n"
        let digest =
            System.Security.Cryptography.SHA256.HashData(System.Text.Encoding.UTF8.GetBytes(canonical))
            |> System.Convert.ToHexString
        Assert.Equal("ED01EE28F2C52C54C06A5E20E6D8CEBAFD5055D76A5C4C6D39A7A8B1DDE7F4C5", digest)
