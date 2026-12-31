(**
---
title: Hywe.Core API Documentation
---

# Hywe.Core API Documentation

**Deterministic Spatial Topology & Integer Lattice Packing Engine**

`Hywe.Core` is an open-source, zero-dependency .NET library (`net10.0` / `net8.0`) for the **Hygrid Woven Ensemble (HYWE)**. It resolves relational, hierarchical architectural intent deterministically onto an integer hybrid orthogonal-hexagonal lattice.

[![NuGet Version](https://img.shields.io/nuget/v/Hywe.Core.svg)](https://www.nuget.org/packages/Hywe.Core)

```bash
dotnet add package Hywe.Core
```

Or reference it directly in an F# Interactive script (`.fsx` via `dotnet fsi`):

```fsharp
#r "nuget: Hywe.Core"                              // From NuGet (standalone scripts)
// #r "src/Hywe.Core/bin/Debug/net10.0/Hywe.Core.dll" // Local repo build
```

---

## Architectural Pipeline & Modules

The engine compiles abstract architectural programs into resolved 2D floorplans, optimized spatial allocations, modular assembly loops, quantitative metrics, and 3D volumetric massing across ten decoupled modules:

> **Lexel (AST)** + **Hexel (Lattice)** + **Goxel (Geometry)** &rarr; **Coxel (Clustering)** &harr; **Opxel (Optimization)** &rarr; **Asxel (Assembly)** &rarr; **Xyxel (Planar)** &rarr; **Nexel (Nesting)** &rarr; **Zaxel (3D Stacking)** &rarr; **Mexel (Metrics)**

| Module | Source | Role | Reference |
| :--- | :--- | :--- | :--- |
| **Lexel** | `src/Hywe.Core/Lexel.fs` | `.hyw` syntax parser, attribute blocks, and hierarchical ASTs | [Lexel API & Examples](reference/hywe-core-lexel.html) |
| **Hexel** | `src/Hywe.Core/Hexel.fs` | Atomic cell states (`Hxl`), $Q_{24}$ sequence operators (`Sqn`), packed `int64` keys, and $O(1)$ neighbor checks | [Hexel API & Examples](reference/hywe-core-hexel.html) |
| **Goxel** | `src/Hywe.Core/Goxel.fs` | Site boundary/island rasterization (`hxlLin`, `hxlPgn`), polygon cleanup (`cleanPolygon2x`), and hole-area metrics | [Goxel API & Examples](reference/hywe-core-goxel.html) |
| **Asxel** | `src/Hywe.Core/Asxel.fs` | *Assembly* spinoff: pluggable 2x lattice decomposition strategies (`perimeterLoops`, `irregularHexagons`, `staggeredSquares`, `orthogonalBlocks`), `squareBlocks`/`rectifyBlocks` pipeline, edge-dissolved `LoopSet`s, and 1x outer boundaries | [Asxel API & Examples](reference/hywe-core-asxel.html) |
| **Coxel** | `src/Hywe.Core/Coxel.fs` | Deterministic multi-room spatial clustering (`coxel`), multi-loop donut perimeters (`cxlPrmLoops`), and adjacency matrices (`cxlAdj`) | [Coxel API & Examples](reference/hywe-core-coxel.html) |
| **Opxel** | `src/Hywe.Core/Opxel.fs` | *Optimization* spinoff: connectivity-preserving branch resilience, proportional rebalancing, layout redistribution, and automatic court insertion (`coxelChildren`, `redistributeLayout`) | [Opxel API & Examples](reference/hywe-core-opxel.html) |
| **Xyxel** | `src/Hywe.Core/Xyxel.fs` | Planar level orchestrator: resolves boundaries via `Goxel`, synthesizes rooms via `Coxel`/`Opxel`, and applies rotation/ratio sweeps | [Xyxel API & Examples](reference/hywe-core-xyxel.html) |
| **Nexel** | `src/Hywe.Core/Nexel.fs` | Recursive sub-layout synthesis inside host room boundaries | [Nexel API & Examples](reference/hywe-core-nexel.html) |
| **Zaxel** | `src/Hywe.Core/Zaxel.fs` | Multi-level vertical aggregation, upward court propagation, floor-to-floor elevations, and 3D massing (`generateMultiLevelLayout`, `generateLayoutResult`) | [Zaxel API & Examples](reference/hywe-core-zaxel.html) |
| **Mexel** | `src/Hywe.Core/Mexel.fs` | *Metrics* spinoff: quantitative spatial evaluation, compactness, configuration scoring, and Space Syntax graph metrics (`analyzeLayout`) | [Mexel API & Examples](reference/hywe-core-mexel.html) |

---

## Application Examples

> <strong><code>.hyw</code> Program Syntax:</strong> Architectural programs are written as marker-prefixed strings (`L#` for levels, `N#` for nested spaces) followed by `(Key=Value/...)` attributes (including `C=1` for automatic consolidated courts) and `(ID/Area/Label)` nodes. See the full <a href="https://wiki.hywe.in/Grammar"><strong><code>.hyw</code> Grammar Specification</strong></a> on the Wiki.

### F# (End-to-End Multi-Level `.hyw` Compilation)
*)
(*** hide ***)
#r "../src/Hywe.Core/bin/Debug/net10.0/Hywe.Core.dll"
(** *)
open Hywe.Core

// 1. Define a multi-level architectural program in .hyw syntax
let hyweCode =
    "L0(Q=VRCWEE/W=30/H=20)(1/20/Living)(1.1/10/Entry)(1.2/12/Kitchen)" +
    "L1(Q=HRCWNN/W=30/H=20)(1/15/MasterBed)(1.1/6/Ensuite)"

// 2. Synthesize all levels, boundaries, and elevations deterministically
//    (use Zaxel.generateLayoutResult for a named record, or generateMultiLevelLayout for a tuple)
let result =
    Zaxel.generateLayoutResult hyweCode "0,0" [||] None None None

// 3. Extract constituent hexel coordinates (x, y, z) for each room
//    Note: requested areas (e.g. 20, 10, 12) are scaled by `result.Ratios` to fit the WxH envelope,
//    `z` is the integer level index, and physical floor heights come from `result.Elevations`.
result.Rooms
|> Array.iter (fun cxl ->
    let coords = cxl.Hxls |> Array.map Hexel.hxlCrd
    printfn "%s (%s) [%d cells]: %A"
        (Coxel.prpVlu cxl.Name)
        (Coxel.prpVlu cxl.Rfid)
        cxl.CellCount
        coords)
(*** include-output ***)
(**
> **Coordinate & Scaling Conventions:**
> - **Area-to-hexel scaling:** Requested node areas in `.hyw` (e.g., `20`, `10`, `12`) are multiplied by the per-level `Ratios` value computed from the `W`/`H` site envelope and rounded to integer hexel counts.
> - **`Base` vs `Hxls`:** `Cxl.Base` stores the anchor/doorway cell separately from `Cxl.Hxls`; use `cxl.CellCount` for the deduplicated total cell count.
> - **`z` vs `Elevations`:** In `(x, y, z)` coordinates, `z` is the **level index** (`0`, `1`, ...). Physical floor-to-floor Z heights are returned in `Elevations`.

### C# (Direct .NET Interoperability)

`Hywe.Core` compiles to a standard .NET assembly (`net10.0` / `net8.0`) and can be called directly from C# (e.g. ASP.NET, Rhino 8 / Grasshopper, Revit 2025+, or Unity):

```csharp
using System;
using Hywe.Core;

// 1. Configure sequence operator and level index
var sqn = Hexel.Sqn.VRCWEE;
var level = 0;

// 2. Define room seeds snapped to legal lattice parity
var livingBase = Hexel.hxlVld(sqn, Hexel.Hxl.NewAV(0, 0, level));
var diningBase = Hexel.hxlVld(sqn, Hexel.Hxl.NewAV(8, 0, level));

var program = new[]
{
    Tuple.Create(livingBase, Coxel.Prp.NewRefid("1"), Coxel.Prp.NewCount(15), Coxel.Prp.NewLabel("Living Room")),
    Tuple.Create(diningBase, Coxel.Prp.NewRefid("1.1"), Coxel.Prp.NewCount(10), Coxel.Prp.NewLabel("Dining Area"))
};

// 3. Synthesize spatial clusters (or call Zaxel.generateLayoutResult for full .hyw compilation)
var rooms = Coxel.coxel(sqn, level, program, Array.Empty<Hexel.Hxl>());

// 4. Inspect resolved rooms and Base34 coordinates
Array.ForEach(rooms, room =>
{
    Console.WriteLine($"Room: {Coxel.prpVlu(room.Name)} (ID: {Coxel.prpVlu(room.Rfid)})");
    Console.WriteLine($"  Anchor Base: {Hexel.hxlCrd(room.Base)}");
    Console.WriteLine($"  Cells Allocated: {room.CellCount}");
    Console.WriteLine($"  Base34 Coordinates: {Coxel.getCxlCoordsString(room)}\n");
});
```

---

## Ecosystem Links

- [**HYWE Web App**](https://hywe.in) — Interactive browser-based spatial design environment.
- [**HYWE Wiki**](https://wiki.hywe.in) — Conceptual foundations, formal specifications, and benchmarks.
- [**GitHub Repository**](https://github.com/vykrum/Hywe) — Source code, test suite, and issue tracker.
- [**NuGet Package**](https://www.nuget.org/packages/Hywe.Core) — `dotnet add package Hywe.Core`.
*)
