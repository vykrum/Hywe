# H Y W E
### **Hy**grid **W**oven **E**nsemble
*A computational spatial design environment for early-stage architecture.*

[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](LICENSE) [![Language: F#](https://img.shields.io/badge/Language-F%23-30B0C7.svg)](https://fsharp.org/) [![NuGet: Hywe.Core](https://img.shields.io/nuget/v/Hywe.Core.svg)](https://www.nuget.org/packages/Hywe.Core) [![Platform: WebAssembly](https://img.shields.io/badge/Platform-WebAssembly-654FF0.svg)](https://webassembly.org/) [![Graphics: WebGPU](https://img.shields.io/badge/Graphics-WebGPU-orange.svg)](https://gpuweb.github.io/gpuweb/) [![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24472628.svg)](https://doi.org/10.5281/zenodo.24472628) [![Dataset: Hugging Face](https://img.shields.io/badge/Dataset-%F0%9F%A4%97%20Hugging%20Face-ffd21e)](https://huggingface.co/datasets/vykrum/hywe-spatial-dataset)

**[Launch HYWE (hywe.in)](https://hywe.in)** · **[Wiki & Research Reference](https://wiki.hywe.in)** · **[API Reference](https://hywe.in/api/)** · **[Spatial Dataset](https://data.hywe.in)**

---

![HYWE Banner](src/Hywe.Web/wwwroot/images/hyweLogoBanner.png)

> **HYWE** is a computational design environment and open research project where **structured intent** transforms into **spatial configurations** through **deterministic computation**.
>
> - **[HYWE Web App](https://hywe.in)** (`hywe.in`) — Direct-manipulation spatial design environment.
> - **[HYWE Engine](https://github.com/vykrum/Hywe)** (`repo.hywe.in`) — Open-source computational engine.
> - **[HYWE API Docs](https://hywe.in/api/)** (`api.hywe.in`) — Standalone .NET engine API documentation and type reference.
> - **[HYWE Wiki](https://wiki.hywe.in)** (`wiki.hywe.in`) — Comprehensive research documentation, ontology, and specifications.
> - **[HYWE Spatial Dataset](https://data.hywe.in)** (`data.hywe.in`) — Structured corpus of procedural design intent and deterministic configurations.

---

## The Architectural Proposition: Relationships Before Geometry

In traditional CAD and BIM environments, geometry is drawn manually while relationships remain implicit. In generative diffusion models, images are stochastically sampled without topological guarantees or spatial continuity.

**HYWE inverts this paradigm:**
$$\text{Programmatic Intent} \longrightarrow \text{Relational Topology} \longrightarrow \text{Deterministic Permutations} \longrightarrow \text{Resolved Geometry}$$

1. **Relationships Before Geometry**: Designers define programmatic hierarchies, room capacities, and flow dependencies. Spatial boundaries and layouts are calculated as emergent consequences of those relationships.
2. **Connectivity Over Adjacency**: Connectivity is the declared architectural requirement in the program graph; adjacency emerges organically from topological packing, sequence operators, and boundary constraints.
3. **Deterministic Spatial Synthesis**: No random seeds, no hallucinated geometry. For a fixed engine version, identical canonical inputs always resolve into the exact same spatial configuration.

> [!IMPORTANT]
> **Operational Scope**: HYWE is an open-source research project and deterministic spatial compiler—not a commercial SaaS product, detailed building modeling (BIM) platform, or CAD replacement. It operates exclusively at early-stage architectural programming, zoning, and volumetric massing, with `Hywe.Core` serving as a standalone headless library and `hywe.in` as its browser sandbox.

---

## The 30-Second Workflow

1. **Declare Intent**: Construct an architectural hierarchy in the Interactive Node Tree (via direct manipulation or **Voice Commands**), describe it in natural language (**AI Describe**, text or voice), or author compact syntax `(1/15/Lobby)` — with multilingual UI, RTL, and voice support layered over canonical English syntax.
2. **Define Constraints**: Sketch site boundaries or internal courtyard/void islands in the Polygon Boundary Editor.
3. **Generate Configurations**: The engine sweeps through 24 canonical sequence operators, computing bit-exact planar packings and 3D massings.
4. **Evaluate & Export**: Inspect quantitative compactness, verified adjacency matrices, and export vector SVGs, multi-page PDF dossiers, or dataset records.

---

### Overview Video
<video src="https://github.com/user-attachments/assets/b285dbd8-33bd-45c1-998e-87e2ce0b0d0d" width="100%" controls autoplay loop muted></video>

### Interface & Functional Modules
*Click any interface preview to view in full resolution.*

<img width="776" height="1600" alt="09" src="https://github.com/user-attachments/assets/59d5a79a-5677-4c3e-9233-e351942d8c06" />
<img width="776" height="1600" alt="08" src="https://github.com/user-attachments/assets/05a598a1-b9c0-462e-9a5c-a1802b759da8" />
<img width="776" height="1600" alt="07" src="https://github.com/user-attachments/assets/ef09038d-4da2-441e-987b-41cff804a78a" />
<img width="776" height="1600" alt="06" src="https://github.com/user-attachments/assets/0b0feedc-9acb-4719-8766-0cd8d846104a" />
<img width="722" height="1600" alt="05" src="https://github.com/user-attachments/assets/0babd86b-5fc1-466c-b248-680a84c03c83" />
<img width="722" height="1600" alt="01" src="https://github.com/user-attachments/assets/6957427e-82cf-4115-9c15-fa7292978725" />
<img width="722" height="1600" alt="02" src="https://github.com/user-attachments/assets/abf9867a-5346-4338-a67c-68f7f825d0ec" />
<img width="776" height="1600" alt="03" src="https://github.com/user-attachments/assets/cb6231b8-0bc8-4e59-8da4-dac179cb161f" />
<img width="776" height="1600" alt="04" src="https://github.com/user-attachments/assets/de52c713-61a8-4892-9153-9278a4faaa1b" />


| **Intro & Hierarchy** | **Layout Generation** | **Volumetric Massing** | **Spatial Analysis** |
| :---: | :---: | :---: | :---: |
| <a href="https://github.com/user-attachments/assets/0e30e79a-f130-4d64-9119-c8e66a4fd6a9"><img src="[https://github.com/user-attachments/assets/0e30e79a-f130-4d64-9119-c8e66a4fd6a9](https://github.com/user-attachments/assets/8a5e5870-4730-4c70-b304-07e29811281e)" alt="HYWE Landing" width="100%"/></a><br/><sub>Interactive node-tree programmatic hierarchy</sub> | <a href="https://github.com/user-attachments/assets/4ef3335f-d905-43fa-ac98-3226700249a6"><img src="https://github.com/user-attachments/assets/4ef3335f-d905-43fa-ac98-3226700249a6" alt="HYWE Layout" width="100%"/></a><br/><sub>Deterministic Hygrid planar packing & SVG export</sub> | <a href="https://github.com/user-attachments/assets/eba2ff4f-c36b-49a3-9500-3e7192bf7f1a"><img src="https://github.com/user-attachments/assets/eba2ff4f-c36b-49a3-9500-3e7192bf7f1a" alt="HYWE 3D" width="100%"/></a><br/><sub>WebGPU 3D vertical stacking & massing</sub> | <a href="https://github.com/user-attachments/assets/dc798c70-4da7-45b7-8334-4749fe857689"><img src="https://github.com/user-attachments/assets/dc798c70-4da7-45b7-8334-4749fe857689" alt="HYWE Analyze" width="100%"/></a><br/><sub>Compactness metrics & graph adjacency verification</sub> |
| **Procedural Generation** | **Boundary Condition** | **Dataset Preparation** | **Report Compilation** |
| <a href="https://github.com/user-attachments/assets/e017254d-b070-47b0-994e-1a7f07419787"><img src="https://github.com/user-attachments/assets/e017254d-b070-47b0-994e-1a7f07419787" alt="HYWE Batch" width="100%"/></a><br/><sub>24 canonical operator sequence sweeps</sub> | <a href="https://github.com/user-attachments/assets/dde4d99e-5f6f-481e-bfd2-16388f92801c"><img src="https://github.com/user-attachments/assets/dde4d99e-5f6f-481e-bfd2-16388f92801c" alt="HYWE Boundary" width="100%"/></a><br/><sub>Polygon boundary capture & site confinement</sub> | <a href="https://github.com/user-attachments/assets/9156d9e1-965f-4b63-8267-381fbdd28341"><img src="https://github.com/user-attachments/assets/9156d9e1-965f-4b63-8267-381fbdd28341" alt="HYWE Teach" width="100%"/></a><br/><sub>Spatial intent capture & JSONL dataset commit</sub> | <a href="https://github.com/user-attachments/assets/bfd74716-dd8d-46f3-aba8-1ac531f966d5"><img src="https://github.com/user-attachments/assets/bfd74716-dd8d-46f3-aba8-1ac531f966d5" alt="HYWE Report" width="100%"/></a><br/><sub>Automated multi-page PDF spatial dossiers</sub> |

---

## Two-Layer Architecture & Platform Ontology

HYWE deliberately maintains a **two-layer vocabulary architecture** ([Platform Ontology](https://wiki.hywe.in/Platform-Ontology)), preventing low-level implementation mechanics from obscuring architectural thinking:

```mermaid
graph TD
    subgraph "Architectural Domain Layer (Design-Facing)"
        Intent[Programmatic Hierarchy & Flow]
        Rules[Sequence Rules & Site Boundaries]
        SpatialUnit[Spatial Program Units]
        SpatialEnsemble[Resolved Spatial Ensemble]
        AnalysisOut[Compactness & Circulation Metrics]
    end

    subgraph "Computational Engine Layer (Implementation-Facing)"
        Lexel[Lexel: AST Grammar & Tokenizer]
        Hexel[Hexel: Atomic Substrate & Q24 Sequences]
        Goxel[Goxel: Boundary Rasterization & Polygon Cleanup]
        Asxel[Asxel: Modular Decomposition & Assembly]
        Coxel[Coxel: Synchronous Clustering & Perimeters]
        Opxel[Opxel: Branch Resilience & Layout Optimization]
        Xyxel[Xyxel: Planar Level Orchestration]
        Nexel[Nexel: Hierarchical Space Nesting]
        Zaxel[Zaxel: Multi-Level Volumetric Massing]
        Mexel[Mexel: Quantitative & Space Syntax Metrics]
    end

    Intent --> Lexel
    Rules --> Hexel
    Rules --> Goxel
    Lexel --> Xyxel
    Hexel --> Coxel
    Goxel --> Xyxel
    Coxel --> Opxel
    Opxel --> Xyxel
    Xyxel --> Nexel
    Xyxel --> Zaxel
    Nexel --> SpatialEnsemble
    Zaxel --> SpatialEnsemble
    Coxel --> Asxel
    Goxel --> Asxel
    Asxel --> SpatialEnsemble
    SpatialEnsemble --> Mexel
    Mexel --> AnalysisOut
```

> [!NOTE]
> **Hygrid as Spatial Substrate**: Hygrid is a discrete spatial computational substrate built on integer lattice primitives, anisotropic parity constraints, and 24 deterministic sequence operators ($Q_{24}$) to compile architectural programmes into pre-geometric configurations.

| Architectural Concept | Engine Component | Mathematical Transformation | Output |
| :--- | :--- | :--- | :--- |
| **Program Intent** | `Lexel` | AST tokenization and parent-child hierarchy validation | Abstract Program Tree |
| **Spatial Discretization** | `Hexel` | Coordinate allocation, packed `int64` lookups, & $Q_{24}$ operators | Tagged Integer Triples `(AV\|RV\|EX)` |
| **Site Geometry** | `Goxel` | Boundary/island rasterization, polygon cleanup, & hole-area math | Occupancy Masks & Clean Contours |
| **Assembly / Decomposition** | `Asxel` | *Assembly* spinoff: pluggable 2x lattice decomposition (`perimeterLoops`, `irregularHexagons`, `staggeredSquares`, `orthogonalBlocks`) & edge-dissolved loops | Outer/Hole `LoopSet`s & Sub-Cells |
| **Spatial Clustering** | `Coxel` | Synchronous cluster growth, adjacency (`cxlAdj`), & donut perimeters | Clustered Tile Envelopes |
| **Layout Optimization** | `Opxel` | *Optimization* spinoff: branch repair, contiguity, & ledger rebalancing | Connected, Balanced Envelopes |
| **Planar Configuration** | `Xyxel` | Single-level orchestration, boundary fitting, & rotation sweeps | Planar Level Layout |
| **Hierarchical Nesting** | `Nexel` | Sub-space confinement within parent spatial footprints | Multi-level Nesting |
| **Volumetric Stacking** | `Zaxel` | Vertical floor assignments and elevation extrusion | WebGPU 3D Mesh |
| **Spatial Evaluation** | `Mexel` | *Metrics* spinoff: compactness, scoring, & Space Syntax centrality | Quantitative KPIs & Graph Metrics |

---

## Research Rigor & Deterministic Compiler Guarantees

HYWE's formal guarantees are codified in the [Canonical Conformance Specification](https://wiki.hywe.in/Canonical-Conformance-Specification):

1. **Fixed Engine Version Invariant**:
   $$F(P, Q, L, O, I) \longrightarrow C$$
   For any programmatic intent $P$, sequence operator $Q$, level $L$, boundary $O$, and islands $I$, identical inputs evaluated on the same engine version yield the identical discrete configuration $C$.
2. **Zero Hash Divergence**: Across 720 empirical benchmark evaluations (72 canonical configurations $\times$ 10 runs), the engine demonstrated **100.0% state validity and zero hash divergence**.
3. **Sub-Second Compilation Budget**: Core compilation absorbs layout synthesis at ~1 s for 1,000 synthetic nodes under WebAssembly (.NET 10), strictly decoupled from browser DOM mutation and WebGPU rendering passes ([Benchmarks](https://wiki.hywe.in/Benchmarks)).
4. **Emergent Circulation Hypothesis**: Investigates whether navigational structure emerges directly from programmatic relations and lattice packing, rather than being imposed as a pre-modeled static corridor network.

---

## Downstream Application: HYWE Spatial Dataset & Benchmark

HYWE provides an automated pipeline contributing to the open **[HYWE Spatial Dataset](https://huggingface.co/datasets/vykrum/hywe-spatial-dataset)** on Hugging Face, while `Hywe.Core` serves as a deterministic verification harness for evaluating spatial reasoning and LLM-generated `.hyw` programs:

$$\text{Design Intent} \longrightarrow \text{HYWE Syntax} \longrightarrow \text{24 Sequence Sweeps} \longrightarrow \text{Hynteract Ingestion} \longrightarrow \text{JSONL Spatial Corpus}$$

* **Compact Token Representation**: Programmatic intent and multi-level layout sweeps are represented as pure, lightweight text strings, eliminating monolithic CAD meshes and enabling stateless URL sharing.
* **Hynteract Provenance Gate**: Submissions pass through the [Hynteract](https://github.com/vykrum/Hynteract) ingestion service for grammar validation, profanity/link scanning, duplicate detection, and pre-flight cache readiness checks.

---

## Technical Stack

* **Language**: [F#](https://fsharp.org/) (functional-first, dependency-free core engine)
* **Frontend**: [Bolero](https://fsbolero.io/) (Blazor WebAssembly with Elmish architecture)
* **3D Graphics**: [WebGPU](https://gpuweb.github.io/gpuweb/) (zero-dependency native shader pipeline)
* **Data Pipeline**: Serverless Node.js edge functions ([Hynteract](https://github.com/vykrum/Hynteract))

### Ecosystem & Community

* **AEC Open Source**: Listed in the **[AEC Open Source Directory](https://directory.opensource.construction/)**, a curated directory of open-source projects for the Architecture, Engineering, and Construction (AEC) industry.
* **F# Community**: Featured as a highlighted project in [F# Weekly #18 (2026)](https://sergeytihon.com/2026/05/03/f-weekly-18-2026-game-boy-emulator-in-f/) and [F# Weekly #35 (2026)](https://sergeytihon.com/2026/08/30/f-weekly-35-2026-fabulous-10-net-conf-2026-announced-and-c-15-preview/), covering its use of F#, WebAssembly, WebGPU, and computational spatial design.

---

## Documentation & Research Reference

* **[HYWE API Reference (api.hywe.in)](https://hywe.in/api/)**: Auto-generated .NET API documentation and XML examples for the `Hywe.Core` NuGet package.
* **[HYWE Core API Guide (Wiki)](https://wiki.hywe.in/Hywe-Core-API)**: NuGet installation, F#/C# quickstarts, and repository structure.
* **[Hugging Face Dataset (vykrum/hywe-spatial-dataset)](https://huggingface.co/datasets/vykrum/hywe-spatial-dataset)**: Open benchmark corpus of machine-readable architectural spatial configurations.
* **[HYWE Wiki (wiki.hywe.in)](https://wiki.hywe.in)**:
  * **01 — Understand**: [[Philosophy]](https://wiki.hywe.in/Computational-Spatial-Design) · [[Ontology]](https://wiki.hywe.in/Platform-Ontology) · [[Guarantees]](https://wiki.hywe.in/Guarantees-and-Non-Guarantees)
  * **02 — Use**: [[Getting Started]](https://wiki.hywe.in/Getting-Started) · [[Interface Guide]](https://wiki.hywe.in/Input) · [[Boundary Editor]](https://wiki.hywe.in/Boundary)
  * **03 — Engine**: [[Canonical Conformance Spec]](https://wiki.hywe.in/Canonical-Conformance-Specification) · [[Hygrid]](https://wiki.hywe.in/Hygrid) · [[Formal Model]](https://wiki.hywe.in/Formal-Model)
  * **04 — Research**: [[Benchmarks]](https://wiki.hywe.in/Benchmarks) · [[Research Questions]](https://wiki.hywe.in/Research-Questions) · [[Data Collection]](https://wiki.hywe.in/Data-Collection)
* **[Agent & LLM Reference (llms.txt)](llms.txt)**: Machine-readable architectural guide.

### Using `Hywe.Core` (.NET NuGet Package)

```bash
dotnet add package Hywe.Core
```

```fsharp
open Hywe.Core

let sqn = Hexel.Sqn.VRCWEE
let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
let rooms = Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1.0", Coxel.Count 15, Coxel.Label "Living") |] [||]
```

See the **[HYWE Core API Guide](https://wiki.hywe.in/Hywe-Core-API)** for C# usage and **[api.hywe.in](https://hywe.in/api/)** for the full type reference.

---

## Contributing & Citation

Contributions to the HYWE engine and spatial research tools are welcome. Please refer to [CONTRIBUTING.md](CONTRIBUTING.md) for local setup instructions.

If you utilize HYWE or the HYWE Spatial Dataset in academic or computational design research, please cite:

**Author:** Vikram Subbaiah ([ORCID: 0009-0000-2438-7308](https://orcid.org/0009-0000-2438-7308))

```bibtex
@misc{subbaiah_hywe_2026,
  author = {Subbaiah, Vikram},
  title = {HYWE: A Computational Spatial Design Environment for Deterministic Relational Spatial Configuration},
  year = {2026},
  publisher = {Zenodo and Hugging Face},
  doi = {10.5281/zenodo.24472628},
  url = {https://doi.org/10.5281/zenodo.24472628},
  orcid = {0009-0000-2438-7308},
  note = {Software archive via Zenodo (DOI: 10.5281/zenodo.24472628); Spatial Dataset via Hugging Face (https://huggingface.co/datasets/vykrum/hywe-spatial-dataset)}
}
```

---

## License

This project is open source and available under the [MIT License](LICENSE).

**Open-Source & IP Policy:** HYWE's core source code and public documentation are open source under their respective licences. This does not extend to independent applications, derivative products, physical prototypes, CAD/fabrication files, experimental data, or other projects built with HYWE (including via the `Hywe.Core` NuGet package), which remain independently owned and may be maintained as proprietary work.
