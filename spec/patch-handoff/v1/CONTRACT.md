# PatchHandoff v1.0 Contract

Canonical, language-agnostic interface between **`Hywe.Core`** (host engine) and any external patch solver (classical, native, quantum, or hybrid).

```text
Hywe.Core (Step 1)                     External Solver (Step 2)             Hywe.Core (Step 3)
──────────────────                     ────────────────────────             ──────────────────
Valid layout ──► PatchRequest (v1.0) ──► Optimize patch window ──► PatchResponse (v1.0)
                                        (exact areas, links,       (accept ONLY if feasible
                                         frozen cells/border)       AND strictly better)
```

---

## 1. CLI Convention (Optional)

Solvers exposed as command-line tools SHOULD accept:

```text
<solver> --patch-in <request.json> --patch-out <response.json>
```

---

## 2. Schemas

- Request schema: [`patch-request.schema.json`](./patch-request.schema.json)
- Response schema: [`patch-response.schema.json`](./patch-response.schema.json)
- `schemaVersion` MUST be `"1.0"`.
- Coordinates `(x, y)` are pure integers on the **Hygrid** lattice.

---

## 3. Lattice Neighbor Offsets

Orientation is determined by `orientation`:
- **`HR`** (starts with `H`/`h`): `HRCCNN` offsets
  `[(0, 2), (-2, 1), (-2, -1), (0, -2), (2, -1), (2, 1)]`
- **`VR`** (default / starts with `V`/`v`): `VRCCEE` offsets
  `[(2, 0), (1, 2), (-1, 2), (-2, 0), (-1, -2), (1, -2)]`

Every metric below is computed over the **combined owner map** of `cells` ∪ `frozenBorder`.

---

## 4. Exact Metric Definitions (`PatchMetrics`)

1. **`internalBoundaryEdges`** (`int`, lower is better):
   Count of undirected neighbor edges `((x1, y1), (x2, y2))` inside `cells ∪ frozenBorder` where `owner(c1) ≠ owner(c2)`. Count each unordered pair exactly once (e.g., only when `owner(neighbor) > owner(cell)`).
2. **`tailCells`** (`int`, lower is better):
   Count of active cells in `cells` (not `frozenBorder`) whose room has **≥ 3 total cells** (including `frozenBorder`) and that have **≤ 1 same-room neighbor** in `cells ∪ frozenBorder`.
3. **`linksTotal`** (`int`):
   `requiredLinks.length`.
4. **`linksMet`** (`int`):
   Count of pairs `[roomA, roomB]` in `requiredLinks` for which there exists at least one cell of `roomA` and one cell of `roomB` in `cells ∪ frozenBorder` that are Hygrid neighbors.
5. **`allConnected`** (`bool`):
   `true` if and only if for every room in `rooms` with `> 1` cell in `cells ∪ frozenBorder`, all cells of that room form a single connected component under Hygrid adjacency.

---

## 5. Hard Constraints & Gatekeeper Rules

A host gatekeeper (`Hywe.Core`) MUST reject a `PatchResponse` unless **all** of the following hold:

1. **Identity & version match:** `schemaVersion == "1.0"` and `patchId` matches the request.
2. **Coordinate preservation:** The set of `(x, y)` coordinates in `response.cells` matches `request.cells` exactly (no added, dropped, or duplicated cells).
3. **Frozen cell preservation:** Every cell with `frozen == true` in `request.cells` keeps the exact same `roomId` and `frozen == true`.
4. **Exact room areas:** For every room in `rooms`, the count of assigned cells in `response.cells` equals the count in `request.cells` (area-preserving reassignment).
5. **Feasibility (non-regression):**
   - `metricsAfter.allConnected == true`
   - `metricsAfter.linksMet >= metricsBefore.linksMet` (and typically `== linksTotal` for valid warm starts)
6. **Strict improvement (acceptance criterion):**
   - `accepted == true` only when:
     - `metricsAfter.internalBoundaryEdges < metricsBefore.internalBoundaryEdges`, **OR**
     - `metricsAfter.internalBoundaryEdges == metricsBefore.internalBoundaryEdges` **AND** `metricsAfter.tailCells < metricsBefore.tailCells`.
7. **Rejection semantics:** If no feasible improving solution is found, the solver MUST set `accepted = false`, return `cells` equal to `request.cells`, and set `metricsAfter` equal to `metricsBefore`.

> **Note:** Host engines SHOULD independently recompute `metricsBefore`, `metricsAfter`, and all hard constraints from `cells` + `frozenBorder` before applying an accepted patch.

---

## 6. Reference Conformance Fixtures

| Fixture | Orientation | Cells | Expected Result |
| :--- | :---: | :---: | :--- |
| [`fixtures/vr-seam.request.json`](./fixtures/vr-seam.request.json) / [`vr-seam.response.json`](./fixtures/vr-seam.response.json) | `VR` | 10 | `accepted: true`, boundary `6 → 5`, tails `0 → 0`, links `2/2`, connected `true` |
| [`fixtures/hr-seam.request.json`](./fixtures/hr-seam.request.json) / [`hr-seam.response.json`](./fixtures/hr-seam.response.json) | `HR` | 10 | `accepted: true`, boundary `6 → 5`, tails `0 → 0`, links `2/2`, connected `true` |
