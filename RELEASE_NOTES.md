# Hywe.Core Release Notes

All notable changes to the `Hywe.Core` NuGet package and engine are documented in this file.

---

## [Unreleased]

---

## [2026.12.31] — 2026-12-31

### Added
- **`Hywe.Core.Asxel`**: Added pure topological and discrete geometric assembly module (`Asxel.fs`) in 2× integer lattice space with orthogonal exchange support, applied across 3D, Batch, and static SVG/PNG exports, plus an icon-only pattern switcher in the UI.
- **`Hywe.Core.Mexel`**: Added deterministic 3D volumetric and environmental massing analysis and optimization:
  - `MassingMetrics` & `analyzeMassing`: computes total voxels, footprint cells, active levels, structural overhangs, exposed side/roof faces, surface-to-volume ratio, solar self-shading, and dual-aspect exposure (combining `Base` and `Hxls`, ignoring `RV`/`EX` placeholders).
  - `groupByElevation`: groups flat `Cxl[]` outputs into elevation-ordered level buckets.
  - `MassingWeights`, `defaultMassingWeights`, `MassingOptimizationResult`, `optimizeMassingStack`, and `optimizeMassingStackWith`: deterministic coordinate-descent upper-floor alignment minimizing overhangs, shading, and S/V ratio with optional per-level blocked-cell masks.
  - Opt-in simulated annealing joint base-selection optimizer and updated `scoreLayout` weighting (`AreaFit` at `0.30` with `<85%` count-fidelity penalty).
- **`Hywe.Core.Opxel` / `Xyxel` / `Coxel`**:
  - Deterministic quantum-inspired base selector in `Opxel` wired as a gated shortfall fallback in `Xyxel`, with XY-inspired boundary swaps.
  - O(N) zero-RNG subtree-aware hub seeding and multi-hop BFS `chainRebalanceLedger` in `Opxel.fs`.
  - Hyquan triangle-compactness growth scoring backported into `Opxel.growLedgerToBudget`.
  - Max-cut daylighting scoring for `AutoCourts` growth and non-mutating `TreeLinks` / `canCarveSafely` guards for `tryBridgeToExistingCourt` (Hotel 61-room benchmark: 61/61, Exp 98.4%, Total 80.31, Adj=true).
  - Room overgrow cap with low-to-high free hexel redistribution to inadequate coxels.
- **Canonical `PatchHandoff` v1.0**: Added spec, JSON schemas, fixtures, and validator.
- **`Hywe.Web` — 3D Massing, Home & Exports**:
  - Added `HomePanel` shopfront landing page, unified bot bar, rectangular boundary normalization, and boundary auto-activation.
  - Wired `Mexel.groupByElevation` and `Mexel.analyzeMassing` into the **3D** panel (`ViewPanel`) with inline KPI range gauges above the WebGPU canvas, clean white 3D cards, and cached WebGPU pipelines/bundles with a dirty-flag render loop.
  - Thin white SVG loop borders, room color grouping by base label (keeping root color), and multi-line wrapped/density-scaled room labels matching legend casing.
- **Multilingual i18n & RTL Support**:
  - Added Arabic/Urdu RTL support, mirrored toolbars/controls, localized flowchart/report/adjacency labels, and 3-wave panel-wise lazy i18n loading.
  - Kept `SrcOfTrth` permanently in English via display-label overlay, with localStorage English title/author baseline, automatic untranslated-key cache repair, and live Groq/Gemini model discovery with 429 retry fallback in the worker.
  - Moved worker HTTP, hashing, and transliteration from JS to idiomatic F# with reflection-free `Utf8JsonWriter` serialization for trimmed Blazor WASM.
- **Tests**: Added multi-spec VR/HR connectivity and determinism stress tests.

### Fixed
- Enforced parent-child connectivity across ledger transfers and base selectors.
- Fixed RTL positioning for the `HomePanel` language dropdown and `Install` button contrast.
- Refined `TutorialAutoPlay` to start paused on the welcome step and load tutorial locale on demand.

**Full Changelog**: https://github.com/vykrum/Hywe/compare/v2026.12.20...v2026.12.31

---

## [2026.12.20] — 2026-12-20

<!-- Release notes generated using configuration in .github/release.yml at main -->

## What's Changed
### 📦 Other Changes & Pull Requests
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/530
* perf(core,web): pack Mexel compactness, add Zaxel.generateSequenceSwe… by @vykrum in https://github.com/vykrum/Hywe/pull/531
* ci: use GA .NET 10.0.x SDK without preview quality flag by @vykrum in https://github.com/vykrum/Hywe/pull/532
* fix(core): restore full 2-cycle proportional redistribution in Opxel by @vykrum in https://github.com/vykrum/Hywe/pull/533
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/534
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/535
* refactor(web): remove intro splash and collapse-to-about styles by @vykrum in https://github.com/vykrum/Hywe/pull/536
* refactor(web): simplify loader to background animation and move intro… by @vykrum in https://github.com/vykrum/Hywe/pull/537
* perf(web): inline critical loader CSS, defer stylesheets, and remove … by @vykrum in https://github.com/vykrum/Hywe/pull/538
* perf(web): compress loader videos, remove loader.jpeg, and add Releas… by @vykrum in https://github.com/vykrum/Hywe/pull/539
* feat(web): add level and nest selector to Layout, Analyze, and Batch … by @vykrum in https://github.com/vykrum/Hywe/pull/540
* fix(core,web): refine tail elimination in Opxel and remove Opera Mini… by @vykrum in https://github.com/vykrum/Hywe/pull/541
* ci(pages): skip unused brotli compression in deploy workflow by @vykrum in https://github.com/vykrum/Hywe/pull/542
* perf(web,core,ci): preload Blazor, lazy-load WebGPU, bound outer-tail… by @vykrum in https://github.com/vykrum/Hywe/pull/543
* ci(pages): upgrade pages actions and replace deprecated Node 20 base-… by @vykrum in https://github.com/vykrum/Hywe/pull/544
* perf(ci): enable WebAssembly AOT compilation for GitHub Pages deploy by @vykrum in https://github.com/vykrum/Hywe/pull/545
* perf(web): refine service worker precaching and use local relative im… by @vykrum in https://github.com/vykrum/Hywe/pull/546
* refactor(web): extract StateHelpers, TutorialState, and PanelViews an… by @vykrum in https://github.com/vykrum/Hywe/pull/547
* perf(core): simplify compactifyLedger to majority-neighbor reassignment by @vykrum in https://github.com/vykrum/Hywe/pull/548
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/549
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/550
* Prefer convex slot selection in coxelWithKeys and fill enclosed gaps by @vykrum in https://github.com/vykrum/Hywe/pull/551
* Remove unused cxlHxl and deduplicate Opxel rebalance and normalizatio… by @vykrum in https://github.com/vykrum/Hywe/pull/552
* Fix unclosed polygonArea shoelace wrap and preserve child target sizes by @vykrum in https://github.com/vykrum/Hywe/pull/553
* Preserve explicit outer boundary and entry resolution in absolute X=1… by @vykrum in https://github.com/vykrum/Hywe/pull/554
* Add AutoCourts option with consolidated level courts and upward propa… by @vykrum in https://github.com/vykrum/Hywe/pull/555
* Update XML documentation and fsdocs index for AutoCourts by @vykrum in https://github.com/vykrum/Hywe/pull/556
* Unify level breadcrumbs and terminal height bar across all panels by @vykrum in https://github.com/vykrum/Hywe/pull/557
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/558
* Remove duplicate About HYWE from Waggle Exchange and improve mobile t… by @vykrum in https://github.com/vykrum/Hywe/pull/559
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/560
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/561
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/562
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/563
* docs: enrich Mexel XML documentation by @vykrum in https://github.com/vykrum/Hywe/pull/564
* ui(web): add report rank/score labels, fix batch spacing, refine rank… by @vykrum in https://github.com/vykrum/Hywe/pull/565
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/566


**Full Changelog**: https://github.com/vykrum/Hywe/compare/v2026.12.4...v2026.12.20

---

## [2026.12.4] — 2026-12-04

<!-- Release notes generated using configuration in .github/release.yml at main -->

## What's Changed
### 📦 Other Changes & Pull Requests
* Update RELEASE_NOTES with 2026.11.24 changes by @vykrum in https://github.com/vykrum/Hywe/pull/479
* docs(release): add 2026.11.24 release notes, bump version to 2026.11.… by @vykrum in https://github.com/vykrum/Hywe/pull/480
* chore(release): 2026.11.24 by @github-actions[bot] in https://github.com/vykrum/Hywe/pull/481
* docs: ensure fsdocs builds Hywe.Core before doc generation and enrich… by @vykrum in https://github.com/vykrum/Hywe/pull/482
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/483
* ci: resolve invalid context access warnings in ReleaseToNuGet workflow by @vykrum in https://github.com/vykrum/Hywe/pull/484
* docs: open XML API reference pages immediately from module links by @vykrum in https://github.com/vykrum/Hywe/pull/485
* docs: make Overview page redirect to XML-generated Hywe.Core namespac… by @vykrum in https://github.com/vykrum/Hywe/pull/486
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/487
* docs: use Zenodo Concept DOI 10.5281/zenodo.24472628 so badge and cit… by @vykrum in https://github.com/vykrum/Hywe/pull/488
* feat: add API Reference icon to footer and link hywe.in/api across we… by @vykrum in https://github.com/vykrum/Hywe/pull/489
* docs: add HYWE API Reference to README Documentation & Research Refer… by @vykrum in https://github.com/vykrum/Hywe/pull/490
* docs: add article:author and article:published_time for LinkedIn meta… by @vykrum in https://github.com/vykrum/Hywe/pull/491
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/492
* docs: mention local dotnet test and benchmark commands in CONTRIBUTIN… by @vykrum in https://github.com/vykrum/Hywe/pull/493
* ci: merge ci.yml test gate into DeployToGitHubPages.yml by @vykrum in https://github.com/vykrum/Hywe/pull/494
* docs: display api.hywe.in label in About modal and README by @vykrum in https://github.com/vykrum/Hywe/pull/495
* ui: remove API icon link from footer bar by @vykrum in https://github.com/vykrum/Hywe/pull/496
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/497
* ci: upgrade actions/checkout and actions/setup-dotnet to v5 for Node 24 by @vykrum in https://github.com/vykrum/Hywe/pull/498
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/499
* chore: exclude fsproj/xml/props/svg from GitHub Linguist language bar by @vykrum in https://github.com/vykrum/Hywe/pull/500
* docs: summarize .hyw syntax and link to Wiki Grammar spec on Overview by @vykrum in https://github.com/vykrum/Hywe/pull/501
* docs: fix bold+code formatting in index.fsx for FSharp.Formatting by @vykrum in https://github.com/vykrum/Hywe/pull/502
* chore: let authored JS/CSS/HTML count naturally in GitHub Linguist wh… by @vykrum in https://github.com/vykrum/Hywe/pull/503
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/504
* Refactor perimeter extraction to 2x half-unit integers in Hywe.Core by @vykrum in https://github.com/vykrum/Hywe/pull/505
* feat: add Voice + Text Describe input mode via Hynteract by @vykrum in https://github.com/vykrum/Hywe/pull/506
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/507
* feat: add zero-LLM voice tree editing and AI Describe icon by @vykrum in https://github.com/vykrum/Hywe/pull/508
* ui: improve Describe mode toolbar, active icon contrast, and Generate… by @vykrum in https://github.com/vykrum/Hywe/pull/509
* feat: enable Describe mode across all browsers with Hynteract fallback by @vykrum in https://github.com/vykrum/Hywe/pull/510
* ui: use astroid AI icon and vertical top-right tree toolbar by @vykrum in https://github.com/vykrum/Hywe/pull/511
* refactor: extract declarative VoiceTreeVocabulary.fs for voice commands by @vykrum in https://github.com/vykrum/Hywe/pull/512
* docs: update README, llms-full, and About modal for AI Describe and V… by @vykrum in https://github.com/vykrum/Hywe/pull/513
* docs: clarify compiler-first, open-research, and benchmark direction by @vykrum in https://github.com/vykrum/Hywe/pull/514
* feat(core): add deterministic host expansion, child repair, and globa… by @vykrum in https://github.com/vykrum/Hywe/pull/515
* ci: trigger push workflow only on main to avoid duplicate PR runs by @vykrum in https://github.com/vykrum/Hywe/pull/516
* fix(core): rescue boxed-in hosts during buildTree via redistributeLayout by @vykrum in https://github.com/vykrum/Hywe/pull/517
* fix(core): enforce contiguous defragmentation and unique hexel ownership by @vykrum in https://github.com/vykrum/Hywe/pull/518
* Updates by @vykrum in https://github.com/vykrum/Hywe/pull/519
* feat(core): consolidate layout metrics and add Space Syntax analysis by @vykrum in https://github.com/vykrum/Hywe/pull/520
* refactor(core): extract Opxel from Coxel and rename Metrics to Mexel by @vykrum in https://github.com/vykrum/Hywe/pull/521
* perf(core): use packed int64 keys in hot loops and support donut peri… by @vykrum in https://github.com/vykrum/Hywe/pull/522
* docs: add Opxel and Mexel to fsdocs landing page by @vykrum in https://github.com/vykrum/Hywe/pull/523
* docs,feat(core): align pipeline topology, add LayoutResult/CellCount,… by @vykrum in https://github.com/vykrum/Hywe/pull/524
* docs: add Opxel and Mexel to fsdocs sidebar template by @vykrum in https://github.com/vykrum/Hywe/pull/525
* docs: sync llms-full.txt with 9-module Hywe.Core pipeline by @vykrum in https://github.com/vykrum/Hywe/pull/526
* perf(core): deduplicate hxlPgn and thread occKeys across Xyxel/Opxel/… by @vykrum in https://github.com/vykrum/Hywe/pull/527
* test: rename MetricsTests to MexelTests, validate Opxel/Mexel XML exa… by @vykrum in https://github.com/vykrum/Hywe/pull/528

## New Contributors
* @github-actions[bot] made their first contribution in https://github.com/vykrum/Hywe/pull/481

**Full Changelog**: https://github.com/vykrum/Hywe/compare/v2026.11.24...v2026.12.4

---

## [2026.11.24] — 2026-11-24

<!-- Release notes generated using configuration in .github/release.yml at v2026.11.24 -->



**Full Changelog**: https://github.com/vykrum/Hywe/compare/v2026.11.23...v2026.11.24

---

## [2026.11.24] — 2026-11-24

### Highlights
- Comprehensive XML documentation and IntelliSense code usage examples across all 7 core modules (`Hexel`, `Coxel`, `Goxel`, `Lexel`, `Xyxel`, `Nexel`, `Zaxel`).
- Multi-page documentation overhaul with dedicated module reference pages, interactive code tooltips, and syntax-highlighted examples.
- Automated release management pipeline with Zenodo DOI sync and NuGet Trusted Publishing.

### Modules & Documentation
- **`Hywe.Core.Hexel`**: Added complete `<summary>`, `<param>`, `<returns>`, and `<example><code>` usage blocks for coordinate validation (`hxlVld`), neighbor offsets (`sequence`, `adjacent`), cluster growth (`increment`, `availableSet`), and perimeter analysis (`bndSqn`, `hxlOfs`).
- **`Hywe.Core.Coxel`**: Added usage examples for concurrent clustering (`coxel`), child room expansion (`coxelChildren`), root initialization (`createBaseCoxel`), perimeter exposure (`cxlExp`), and topological adjacency matrix computation (`cxlAdj`).
- **`Hywe.Core.Goxel`**: Added usage examples for vector line drawing (`hxlLin`), discrete polygon fill (`hxlPgn`), geometry cleanup (`cleanPolygon`, `removeSawtooth`), and Shoelace area calculations with hole subtraction (`polygonWithHolesArea`).
- **`Hywe.Core.Lexel`**: Added usage examples for syntax attribute parsing (`parseAttributes`), node AST parsing (`parseNodes`), multi-level spec processing (`processFullString`), and sequence injection (`injectSqn`).
- **`Hywe.Core.Xyxel`**: Added usage examples for discriminated union parsing (`tryParseUnion`), site boundary area scaling (`applyReproportioning`), and layout generation (`generateCxlLayout`).
- **`Hywe.Core.Nexel`**: Added usage examples for nested sub-layout markers (`isNestMarker`) and embedded parent-space nesting (`generateNestLayout`).
- **`Hywe.Core.Zaxel`**: Added usage examples for volumetric massing and multi-level floor plan generation (`generateMultiLevelLayout`).
- **Web Documentation**: Added dedicated module pages (`hexel.md`, `coxel.md`, `goxel.md`, `lexel.md`, `xyxel.md`, `nexel.md`, `zaxel.md`) with copy-pasteable F# code recipes.

---

## [2026.11.23] — 2026-11-23

### Highlights
- Official public release of `Hywe.Core` on [NuGet.org](https://www.nuget.org/packages/Hywe.Core/2026.11.23).
- Zero external runtime dependencies.
- Dual-targeted for **.NET 10.0** and **.NET 8.0 (LTS)** with full symbol package (`snupkg`) support.

### Architecture & Modules
- **`Hywe.Core.Hexel`**:
  - Implements the atomic Hygrid lattice cell representation (`Hxl`) with available, reserved, and external states.
  - 24 canonical sequence operators ($\mathcal{Q}_{24}$): 12 vertical and 12 horizontal orientations.
  - Discrete coordinate arithmetic, parity validation (`hxlVld`), neighbor traversal, and $O(1)$ hash-set membership checks (`availableSet`, `incrementSet`, `incrementsSet`).
  - Cavity detection (`cavityScan`, `enclosedCavities`) and perimeter analysis.

- **`Hywe.Core.Coxel`**:
  - Encapsulates discrete architectural spatial clusters and zones (`Cxl`).
  - Deterministic concurrent room expansion engine (`coxel`) with obstacle collision avoidance.
  - Recursive child space clustering (`coxelChildren`).
  - Topological spatial adjacency matrix generation (`cxlAdj`) and boundary perimeter extraction (`cxlPrm`).
  - Space-separated Base34 coordinate serialization (`getCxlCoordsString`).

- **`Hywe.Core.Goxel`**:
  - Vector geometry bridge translating discrete lattice coordinates into planar geometry.
  - Raster line generation (`hxlLin`) and discrete polygon fill (`hxlPgn`).
  - Polygon cleanup pipeline: collinear point elimination (`removeCollinear`), duplicate vertex deduplication (`dedupeSequential`), sawtooth reduction (`removeSawtooth`), and winding normalization (`normalizeWinding`).
  - Planar polygon Shoelace area calculation (`polygonArea`) and nested island/void subtraction (`polygonWithHolesArea`).

- **`Hywe.Core.Lexel`**:
  - Strongly-typed Abstract Syntax Tree (`LexelNode`, `LexelAttributes`, `LevelBlock`, `NestBlock`).
  - Parsing engine for `.hyw` domain-specific architectural syntax and node token streams (`(ID/Count/Label)`).
  - Multi-level program splitting (`processFullString`).

- **`Hywe.Core.Xyxel`**:
  - 2D planar layout planning, boundary polyline fitting, and boundary obstacle compilation.
  - Target area reproportioning to fit within physical site net boundary areas (`applyReproportioning`).

- **`Hywe.Core.Nexel`**:
  - Recursive spatial nesting engine (`generateNestLayout`) generating sub-room layouts embedded inside parent spaces.

- **`Hywe.Core.Zaxel`**:
  - Multi-level vertical aggregation and 3D volumetric massing accumulator (`BuildState`).
  - Unified multi-level synthesis pipeline (`generateMultiLevelLayout`).

---

### Links & Reference
- **NuGet Package**: [https://www.nuget.org/packages/Hywe.Core/2026.11.23](https://www.nuget.org/packages/Hywe.Core/2026.11.23)
- **API Documentation**: [https://hywe.in/api/](https://hywe.in/api/)
- **Wiki Reference**: [https://wiki.hywe.in](https://wiki.hywe.in)
- **GitHub Repository**: [https://github.com/vykrum/Hywe](https://github.com/vykrum/Hywe)
