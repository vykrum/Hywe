namespace Hywe.Core

/// <summary>
/// Opxel (Optimization Hexel / Spatial Ledger &amp; Branch Resilience)
/// Named as a spinoff on Optimization, Opxel provides purely functional, connectivity-preserving
/// host expansion, child branch repair, proportional rebalancing, and global layout redistribution
/// over <see cref="Coxel.Cxl"/> clusters.
/// </summary>
module Opxel =
    open Hexel
    open Coxel
    open System.Collections.Frozen

    // --- 1. Normalization & Connectivity ---

    let private normalizeAV elv h =
        let (x, y, _) = hxlCrd h
        AV(x, y, elv)

    let private toAVSet elv (hxls: Hxl[]) =
        hxls |> Array.map (normalizeAV elv) |> Set.ofArray

    let private toFrozenAVSet elv (hxls: Hxl[]) =
        FrozenSet.ToFrozenSet(hxls |> Array.map (normalizeAV elv))

    let private bfsReachable (sqn: Sqn) (elv: int) (cellSet: Set<Hxl>) (start: Hxl) : Set<Hxl> =
        let rec step (frontier: Hxl[]) (visited: Set<Hxl>) =
            match Array.isEmpty frontier with
            | true -> visited
            | false ->
                let next =
                    frontier
                    |> Array.collect (fun h -> (adjacent sqn h) |> Array.tail)
                    |> Array.map (normalizeAV elv)
                    |> Array.distinct
                    |> Array.filter (fun n -> Set.contains n cellSet && not (Set.contains n visited))
                step next (next |> Array.fold (fun acc n -> Set.add n acc) visited)
        let anchor = match Set.contains start cellSet with true -> start | false -> Set.minElement cellSet
        step [| anchor |] (Set.singleton anchor)

    let private isConnectedSet (sqn: Sqn) (elv: int) (start: Hxl) (cellSet: Set<Hxl>) : bool =
        match Set.count cellSet <= 1 with
        | true -> true
        | false -> (bfsReachable sqn elv cellSet start).Count = cellSet.Count

    /// <summary>
    /// Checks whether all cells of a Coxel (<c>Base</c> and <c>Hxls</c>) form a single connected component on the lattice.
    /// </summary>
    /// <param name="sqn">Traversal sequence defining lattice adjacency.</param>
    /// <param name="cxl">The Coxel cluster to validate.</param>
    /// <returns><c>true</c> if all cells in the Coxel are mutually reachable; otherwise <c>false</c>.</returns>
    /// <example>
    /// <code>
    /// let sqn = Hexel.Sqn.VRCWEE
    /// let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
    /// let rooms = Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 8, Coxel.Label "Hall") |] [||]
    /// let connected = Opxel.isConnected sqn rooms.[0]
    /// </code>
    /// </example>
    let isConnected (sqn: Sqn) (cxl: Cxl) : bool =
        let (_, _, elv) = hxlCrd cxl.Base
        let cellSet = Array.append [| cxl.Base |] cxl.Hxls |> toAVSet elv
        isConnectedSet sqn elv (normalizeAV elv cxl.Base) cellSet

    /// <summary>
    /// Checks whether two Coxels share at least one adjacent lattice edge.
    /// </summary>
    /// <param name="sqn">Traversal sequence defining lattice adjacency.</param>
    /// <param name="a">First Coxel cluster.</param>
    /// <param name="b">Second Coxel cluster.</param>
    /// <returns><c>true</c> if at least one cell in <paramref name="a"/> is adjacent to a cell in <paramref name="b"/>; otherwise <c>false</c>.</returns>
    /// <example>
    /// <code>
    /// let sqn = Hexel.Sqn.VRCWEE
    /// let s1 = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
    /// let s2 = Hexel.Hxl.AV(2, 0, 0) |> Hexel.hxlVld sqn
    /// let rooms = Coxel.coxel sqn 0 [| (s1, Coxel.Refid "1", Coxel.Count 4, Coxel.Label "A"); (s2, Coxel.Refid "2", Coxel.Count 4, Coxel.Label "B") |] [||]
    /// let touching = Opxel.areAdjacent sqn rooms.[0] rooms.[1]
    /// </code>
    /// </example>
    let areAdjacent (sqn: Sqn) (a: Cxl) (b: Cxl) : bool =
        let (_, _, elv) = hxlCrd a.Base
        let bSet = Array.append [| b.Base |] b.Hxls |> toFrozenAVSet elv
        Array.append [| a.Base |] a.Hxls
        |> Array.exists (fun h ->
            (adjacent sqn (normalizeAV elv h))
            |> Array.tail
            |> Array.exists (fun n -> bSet.Contains(normalizeAV elv n)))

    // --- 2. Host Expansion & Branch Seed Selection ---

    let private isBlocked (occSet: FrozenSet<Hxl>) (localSet: Set<Hxl>) (h: Hxl) =
        occSet.Contains(h) || Set.contains h localSet

    let private openNeighborCount (sqn: Sqn) (elv: int) (occSet: FrozenSet<Hxl>) (localSet: Set<Hxl>) (h: Hxl) =
        let av = normalizeAV elv h
        (adjacent sqn av)
        |> Array.tail
        |> Array.filter (fun n -> not (isBlocked occSet localSet (normalizeAV elv n)))
        |> Array.length

    let private viableHostCells (sqn: Sqn) (elv: int) (hostHxls: Hxl[]) (occSet: FrozenSet<Hxl>) =
        let localSet = toAVSet elv hostHxls
        hostHxls
        |> Array.filter (fun x -> AV(hxlCrd x) = x && openNeighborCount sqn elv occSet localSet x > 0)
        |> Array.sortByDescending (fun x -> openNeighborCount sqn elv occSet localSet x)

    let private expandHostForChildren (sqn: Sqn) (elv: int) (bsCx: Cxl) (needed: int) (occ: Hxl[]) (occSet: FrozenSet<Hxl>) =
        let initial =
            match Array.isEmpty bsCx.Hxls with
            | true -> [| normalizeAV elv bsCx.Base |]
            | false -> bsCx.Hxls
        let maxSteps = max 12 (needed * 4)

        let rec grow (cur: Hxl[]) (stepsLeft: int) =
            let viable = viableHostCells sqn elv cur occSet
            match viable.Length >= needed || stepsLeft <= 0 with
            | true ->
                let checkedHxls = cur |> hxlChk sqn elv occ
                checkedHxls, viableHostCells sqn elv checkedHxls occSet
            | false ->
                let curNorm = cur |> Array.map (normalizeAV elv)
                let localSet = Set.ofArray curNorm

                let candidates =
                    curNorm
                    |> Array.collect (fun h -> (adjacent sqn h) |> Array.tail)
                    |> Array.map (normalizeAV elv)
                    |> Array.distinct
                    |> Array.filter (fun n -> not (isBlocked occSet localSet n))

                match Array.isEmpty candidates with
                | true ->
                    let checkedHxls = cur |> hxlChk sqn elv occ
                    checkedHxls, viableHostCells sqn elv checkedHxls occSet
                | false ->
                    let best = candidates |> Array.maxBy (openNeighborCount sqn elv occSet localSet)
                    let nextCur = Array.append cur [| best |] |> hxlChk sqn elv occ
                    grow nextCur (stepsLeft - 1)

        grow initial maxSteps

    let private selectChildSeeds (sqn: Sqn) (elv: int) (viableSeeds: Hxl[]) (needed: int) (occSet: FrozenSet<Hxl>) =
        match needed <= 0 || Array.isEmpty viableSeeds with
        | true -> [||]
        | false ->
            match viableSeeds.Length <= needed with
            | true -> viableSeeds
            | false ->
                let divs = viableSeeds.Length / needed
                viableSeeds
                |> Array.chunkBySize divs
                |> Array.take needed
                |> Array.map (fun chunk -> chunk |> Array.maxBy (openNeighborCount sqn elv occSet Set.empty))

    let private repairMissingChildren (sqn: Sqn) (elv: int) (updatedHost: Cxl) (children: Cxl[]) (tre: (Prp*Prp*Prp)[]) (occ: Hxl[]) (occSet: FrozenSet<Hxl>) =
        let expected = Array.tail tre
        let childValid (c: Cxl) = not (Array.isEmpty c.Hxls) && isConnected sqn c

        let needsRepair =
            expected
            |> Array.exists (fun (r, _, _) ->
                match children |> Array.tryFind (fun c -> c.Rfid = r) with
                | Some c -> not (childValid c)
                | None -> true)

        match needsRepair with
        | false -> updatedHost, children
        | true ->
            let tryReassignFromSibling (hostSet: Set<Hxl>) (current: Cxl[]) rfid count label =
                current
                |> Array.indexed
                |> Array.filter (fun (_, c) -> c.Hxls.Length > 1)
                |> Array.sortByDescending (fun (_, c) -> c.Hxls.Length)
                |> Array.tryPick (fun (idx, donor) ->
                    let donorBaseAv = normalizeAV elv donor.Base
                    donor.Hxls
                    |> Array.filter (fun h ->
                        let hav = normalizeAV elv h
                        hav <> donorBaseAv &&
                        ((adjacent sqn hav) |> Array.tail |> Array.exists (fun n -> Set.contains (normalizeAV elv n) hostSet)))
                    |> Array.tryPick (fun cell ->
                        let cellAv = normalizeAV elv cell
                        let trimmed = donor.Hxls |> Array.filter (fun x -> normalizeAV elv x <> cellAv)
                        let trimmedDonor = { donor with Hxls = trimmed }
                        match not (Array.isEmpty trimmed) && isConnected sqn trimmedDonor with
                        | true ->
                            let newChild = { Name = label; Rfid = rfid; Size = count; Seqn = sqn; Base = cellAv; Hxls = [| cellAv |] }
                            Some (idx, trimmedDonor, newChild)
                        | false -> None))

            let tryCarveFromHost (host: Cxl) rfid count label =
                match host.Hxls.Length > 1 with
                | false -> None
                | true ->
                    let hostBaseAv = normalizeAV elv host.Base
                    host.Hxls
                    |> Array.filter (fun h -> normalizeAV elv h <> hostBaseAv)
                    |> Array.rev
                    |> Array.tryPick (fun cell ->
                        let cellAv = normalizeAV elv cell
                        let trimmed = host.Hxls |> Array.filter (fun x -> normalizeAV elv x <> cellAv)
                        let trimmedHost = { host with Hxls = trimmed }
                        match not (Array.isEmpty trimmed) && isConnected sqn trimmedHost with
                        | true ->
                            let newChild = { Name = label; Rfid = rfid; Size = count; Seqn = sqn; Base = cellAv; Hxls = [| cellAv |] }
                            Some (trimmedHost, newChild)
                        | false -> None)

            let step (host: Cxl, current: Cxl[]) (rfid, count, label) =
                match current |> Array.exists (fun c -> c.Rfid = rfid && childValid c) with
                | true -> host, current
                | false ->
                    let hostCells = Array.append [| host.Base |] host.Hxls |> Array.map (normalizeAV elv)
                    let hostSet = Set.ofArray hostCells
                    let cleaned = current |> Array.filter (fun c -> c.Rfid <> rfid)
                    let localClaimed =
                        Array.append hostCells (cleaned |> Array.collect (fun c -> Array.append [| c.Base |] c.Hxls))
                        |> toAVSet elv

                    let openHostNbrs =
                        hostCells
                        |> Array.collect (fun h -> (adjacent sqn h) |> Array.tail)
                        |> Array.map (normalizeAV elv)
                        |> Array.distinct
                        |> Array.filter (fun n -> not (isBlocked occSet localClaimed n))
                        |> Array.sortByDescending (openNeighborCount sqn elv occSet localClaimed)

                    match Array.tryHead openHostNbrs with
                    | Some seed ->
                        let claimed = Array.append occ (Set.toArray localClaimed) |> hxlUni 1
                        let grown = coxel sqn elv [| seed, rfid, count, label |] claimed
                        let newChild =
                            match Array.tryHead grown with
                            | Some c when not (Array.isEmpty c.Hxls) -> c
                            | _ -> { Name = label; Rfid = rfid; Size = count; Seqn = sqn; Base = seed; Hxls = [| seed |] }
                        host, Array.append cleaned [| newChild |]
                    | None ->
                        match tryReassignFromSibling hostSet cleaned rfid count label with
                        | Some (donorIdx, trimmedDonor, newChild) ->
                            let nextChildren =
                                cleaned
                                |> Array.mapi (fun i c -> match i = donorIdx with true -> trimmedDonor | false -> c)
                                |> fun updated -> Array.append updated [| newChild |]
                            host, nextChildren
                        | None ->
                            match tryCarveFromHost host rfid count label with
                            | Some (trimmedHost, newChild) -> trimmedHost, Array.append cleaned [| newChild |]
                            | None -> host, cleaned

            expected |> Array.fold step (updatedHost, children |> Array.filter childValid)

    // --- 3. Pure Functional SpatialLedger ---

    let private computeProportionalTargets (desired: int[]) (totalBudget: int) =
        let count = desired.Length
        match count = 0 || totalBudget <= 0 with
        | true -> desired
        | false ->
            let sumDesired = desired |> Array.sum |> max 1
            let raw =
                desired
                |> Array.map (fun d -> max 1 (int (System.Math.Round(float d * float totalBudget / float sumDesired))))
            let diff = totalBudget - Array.sum raw

            let rec adjust (arr: int[]) (rem: int) =
                match rem = 0 with
                | true -> arr
                | false ->
                    match rem > 0 with
                    | true ->
                        let idx =
                            arr
                            |> Array.indexed
                            |> Array.maxBy (fun (i, v) -> desired.[i] - v)
                            |> fst
                        let next = arr |> Array.mapi (fun i v -> match i = idx with true -> v + 1 | false -> v)
                        adjust next (rem - 1)
                    | false ->
                        let candidates = arr |> Array.indexed |> Array.filter (fun (_, v) -> v > 1)
                        match Array.isEmpty candidates with
                        | true -> arr
                        | false ->
                            let idx = candidates |> Array.maxBy (fun (i, v) -> v - desired.[i]) |> fst
                            let next = arr |> Array.mapi (fun i v -> match i = idx with true -> v - 1 | false -> v)
                            adjust next (rem + 1)

            adjust raw diff

    type private SpatialLedger = {
        OccSet: FrozenSet<Hxl>
        Owners: Map<Hxl, int>
        Buckets: Map<int, Set<Hxl>>
        Bases: Map<int, Hxl>
    }

    let private ledgerOfCxls (elv: int) (occSet: FrozenSet<Hxl>) (cxls: Cxl[]) : SpatialLedger =
        let addOwner (owners: Map<Hxl, int>, buckets: Map<int, Set<Hxl>>, bases: Map<int, Hxl>) (idx: int, cxl: Cxl) =
            let baseAv = normalizeAV elv cxl.Base
            let candidates =
                Array.append [| baseAv |] (cxl.Hxls |> Array.map (normalizeAV elv))
                |> Array.distinct
                |> Array.filter (fun h -> not (Map.containsKey h owners))
            let nextOwners = candidates |> Array.fold (fun m h -> Map.add h idx m) owners
            let bucket = Set.ofArray candidates
            let chosenBase =
                match Set.contains baseAv bucket with
                | true -> baseAv
                | false -> candidates |> Array.tryHead |> Option.defaultValue baseAv
            nextOwners, Map.add idx bucket buckets, Map.add idx chosenBase bases

        let owners, buckets, bases =
            cxls
            |> Array.indexed
            |> Array.fold addOwner (Map.empty, Map.empty, Map.empty)
        { OccSet = occSet; Owners = owners; Buckets = buckets; Bases = bases }

    let private ledgerCellCount (ledger: SpatialLedger) (idx: int) =
        ledger.Buckets |> Map.tryFind idx |> Option.map Set.count |> Option.defaultValue 0

    let private ledgerTotalCount (ledger: SpatialLedger) =
        ledger.Owners.Count

    let private isCellFreeInLedger (ledger: SpatialLedger) (hostSet: Set<Hxl>) (cell: Hxl) =
        not (ledger.OccSet.Contains(cell)) &&
        not (Set.contains cell hostSet) &&
        not (Map.containsKey cell ledger.Owners)

    let private claimLedgerCell (ledger: SpatialLedger) (ownerIdx: int) (cell: Hxl) : SpatialLedger option =
        match ledger.OccSet.Contains(cell) || Map.containsKey cell ledger.Owners with
        | true -> None
        | false ->
            let bucket = ledger.Buckets |> Map.tryFind ownerIdx |> Option.defaultValue Set.empty |> Set.add cell
            let baseCell = ledger.Bases |> Map.tryFind ownerIdx |> Option.defaultValue cell
            Some {
                ledger with
                    Owners = Map.add cell ownerIdx ledger.Owners
                    Buckets = Map.add ownerIdx bucket ledger.Buckets
                    Bases = Map.add ownerIdx baseCell ledger.Bases
            }

    let private transferLedgerCell (sqn: Sqn) (elv: int) (ledger: SpatialLedger) (fromIdx: int) (toIdx: int) (cell: Hxl) : SpatialLedger option =
        match fromIdx <> toIdx && Map.tryFind cell ledger.Owners = Some fromIdx with
        | false -> None
        | true ->
            let fromBucket = ledger.Buckets |> Map.tryFind fromIdx |> Option.defaultValue Set.empty
            let toBucket = ledger.Buckets |> Map.tryFind toIdx |> Option.defaultValue Set.empty
            let fromBase = ledger.Bases |> Map.tryFind fromIdx |> Option.defaultValue cell
            let toBase = ledger.Bases |> Map.tryFind toIdx |> Option.defaultValue cell
            match cell <> fromBase && fromBucket.Count > 1 && not (Set.contains cell toBucket) with
            | false -> None
            | true ->
                let nextFrom = Set.remove cell fromBucket
                let nextTo = Set.add cell toBucket
                match isConnectedSet sqn elv fromBase nextFrom && isConnectedSet sqn elv toBase nextTo with
                | false -> None
                | true ->
                    Some {
                        ledger with
                            Owners = Map.add cell toIdx ledger.Owners
                            Buckets = ledger.Buckets |> Map.add fromIdx nextFrom |> Map.add toIdx nextTo
                    }

    let private ledgerToCxls (elv: int) (template: Cxl[]) (ledger: SpatialLedger) : Cxl[] =
        template
        |> Array.mapi (fun i cxl ->
            let bucket = ledger.Buckets |> Map.tryFind i |> Option.defaultValue Set.empty
            let baseCell = ledger.Bases |> Map.tryFind i |> Option.defaultValue (normalizeAV elv cxl.Base)
            let hxls =
                match Set.isEmpty bucket with
                | true -> [||]
                | false -> Set.toArray bucket
            { cxl with Base = baseCell; Hxls = hxls })

    let private growLedgerToBudget (sqn: Sqn) (elv: int) (hostSet: Set<Hxl>) (ledger: SpatialLedger) (targets: int[]) (allowOvergrow: bool) =
        let totalBudget = Array.sum targets

        let rec step (cur: SpatialLedger) (stepsLeft: int) =
            match stepsLeft <= 0 || (allowOvergrow && ledgerTotalCount cur >= totalBudget) with
            | true -> cur
            | false ->
                let eligible =
                    [| 0 .. targets.Length - 1 |]
                    |> Array.filter (fun i -> allowOvergrow || ledgerCellCount cur i < targets.[i])
                    |> Array.sortByDescending (fun i -> targets.[i] - ledgerCellCount cur i)

                let candidate =
                    eligible
                    |> Array.tryPick (fun i ->
                        let bucket = cur.Buckets |> Map.tryFind i |> Option.defaultValue Set.empty
                        bucket
                        |> Seq.collect (fun h -> (adjacent sqn h) |> Array.tail)
                        |> Seq.map (normalizeAV elv)
                        |> Seq.tryFind (isCellFreeInLedger cur hostSet)
                        |> Option.map (fun cell -> i, cell))

                match candidate |> Option.bind (fun (idx, cell) -> claimLedgerCell cur idx cell) with
                | None -> cur
                | Some nextLedger -> step nextLedger (stepsLeft - 1)

        let maxSteps =
            match allowOvergrow with
            | true -> max 0 (totalBudget - ledgerTotalCount ledger)
            | false ->
                [| 0 .. targets.Length - 1 |]
                |> Array.sumBy (fun i -> max 0 (targets.[i] - ledgerCellCount ledger i))
        step ledger maxSteps

    let private rebalanceLedger (sqn: Sqn) (elv: int) (ledger: SpatialLedger) (targets: int[]) (ratioMode: bool) (maxSteps: int) =
        let countOf i (l: SpatialLedger) = ledgerCellCount l i
        let rec step (cur: SpatialLedger) (stepsLeft: int) =
            match stepsLeft <= 0 with
            | true -> cur
            | false ->
                let deficits =
                    [| 0 .. targets.Length - 1 |]
                    |> Array.filter (fun i -> countOf i cur < targets.[i])
                    |> fun arr ->
                        match ratioMode with
                        | true -> arr |> Array.sortBy (fun i -> float (countOf i cur) / float targets.[i])
                        | false -> arr |> Array.sortByDescending (fun i -> targets.[i] - countOf i cur)

                let donors =
                    [| 0 .. targets.Length - 1 |]
                    |> Array.filter (fun j ->
                        let c = countOf j cur
                        c > 1 && (ratioMode || c > targets.[j]))
                    |> fun arr ->
                        match ratioMode with
                        | true -> arr |> Array.sortByDescending (fun j -> float (countOf j cur) / float targets.[j])
                        | false -> arr |> Array.sortByDescending (fun j -> countOf j cur - targets.[j])

                let nextOpt =
                    deficits
                    |> Array.tryPick (fun defIdx ->
                        let la = countOf defIdx cur
                        let ta = targets.[defIdx]
                        let defBucket = cur.Buckets |> Map.tryFind defIdx |> Option.defaultValue Set.empty
                        donors
                        |> Array.filter (fun donIdx ->
                            donIdx <> defIdx &&
                            (not ratioMode || (countOf donIdx cur - 1) * ta > (la + 1) * targets.[donIdx]))
                        |> Array.tryPick (fun donIdx ->
                            let donBucket = cur.Buckets |> Map.tryFind donIdx |> Option.defaultValue Set.empty
                            donBucket
                            |> Seq.filter (fun h ->
                                (adjacent sqn h)
                                |> Array.tail
                                |> Array.exists (fun n -> Set.contains (normalizeAV elv n) defBucket))
                            |> Seq.tryPick (transferLedgerCell sqn elv cur donIdx defIdx)))

                match nextOpt with
                | None -> cur
                | Some nextLedger -> step nextLedger (stepsLeft - 1)
        step ledger maxSteps

    // --- 4. Public Ledger & Branch Operations ---

    /// <summary>
    /// Ensures every Coxel in an array is unfragmented with contiguous hexels and unique ownership,
    /// keeping the largest connected component per Coxel and reassigning any orphaned cells to adjacent Coxels.
    /// </summary>
    /// <param name="sqn">Traversal sequence defining lattice adjacency.</param>
    /// <param name="cxls">Array of Coxel clusters to validate and defragment.</param>
    /// <returns>Array of contiguous, single-component, non-overlapping Coxels.</returns>
    /// <example>
    /// <code>
    /// let sqn = Hexel.Sqn.VRCWEE
    /// let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
    /// let rooms = Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 8, Coxel.Label "Hall") |] [||]
    /// let contiguous = Opxel.ensureContiguous sqn rooms
    /// </code>
    /// </example>
    let ensureContiguous (sqn: Sqn) (cxls: Cxl[]) : Cxl[] =
        let deduplicateOwnership (input: Cxl[]) =
            let folder (seen: Set<Hxl>, acc: Cxl list) (cxl: Cxl) =
                let (_, _, elv) = hxlCrd cxl.Base
                let uniqueHxls =
                    cxl.Hxls
                    |> Array.distinctBy (normalizeAV elv)
                    |> Array.filter (fun h -> not (Set.contains (normalizeAV elv h) seen))
                let baseAv = normalizeAV elv cxl.Base
                let finalHxls =
                    match Array.isEmpty uniqueHxls && not (Set.contains baseAv seen) with
                    | true -> [| cxl.Base |]
                    | false -> uniqueHxls
                let newBase =
                    match not (Set.contains baseAv seen) with
                    | true -> cxl.Base
                    | false ->
                        match Array.tryHead finalHxls with
                        | Some h -> h
                        | None -> cxl.Base
                let nextSeen =
                    Array.append [| newBase |] finalHxls
                    |> Array.fold (fun s h -> Set.add (normalizeAV elv h) s) seen
                nextSeen, ({ cxl with Base = newBase; Hxls = finalHxls } :: acc)

            input
            |> Array.fold folder (Set.empty, [])
            |> snd
            |> List.rev
            |> List.toArray

        let deduped = deduplicateOwnership cxls
        match Array.forall (isConnected sqn) deduped with
        | true -> deduped
        | false ->
            let componentsOf (elv: int) (cxl: Cxl) =
                let allSet = Array.append [| cxl.Base |] cxl.Hxls |> toAVSet elv

                let rec split (remaining: Set<Hxl>) (acc: Set<Hxl> list) =
                    match Set.isEmpty remaining with
                    | true -> acc
                    | false ->
                        let seed = Set.minElement remaining
                        let comp = bfsReachable sqn elv allSet seed
                        split (Set.difference remaining comp) (comp :: acc)

                split allSet []
                |> List.sortByDescending Set.count

            let keepMain, orphans =
                deduped
                |> Array.map (fun cxl ->
                    let (_, _, elv) = hxlCrd cxl.Base
                    match isConnected sqn cxl with
                    | true -> cxl, [||]
                    | false ->
                        match componentsOf elv cxl with
                        | [] -> cxl, [||]
                        | mainComp :: rest ->
                            let mainArr = Set.toArray mainComp
                            let newBase =
                                match Set.contains (normalizeAV elv cxl.Base) mainComp with
                                | true -> cxl.Base
                                | false -> mainArr.[0]
                            let keptHxls = cxl.Hxls |> Array.filter (fun h -> Set.contains (normalizeAV elv h) mainComp)
                            let finalHxls =
                                match Array.isEmpty keptHxls with
                                | true -> mainArr
                                | false -> keptHxls
                            let orphanCells = rest |> List.toArray |> Array.collect Set.toArray
                            { cxl with Base = newBase; Hxls = finalHxls }, orphanCells)
                |> Array.unzip

            let allOrphans = orphans |> Array.concat
            let absorb (state: Cxl[]) (cell: Hxl) =
                let (_, _, elv) = hxlCrd cell
                let cellAv = normalizeAV elv cell
                let nbrs = (adjacent sqn cellAv) |> Array.tail |> Array.map (normalizeAV elv) |> Set.ofArray
                let targetIdx =
                    state
                    |> Array.tryFindIndex (fun c ->
                        Array.append [| c.Base |] c.Hxls
                        |> Array.exists (fun h -> Set.contains (normalizeAV elv h) nbrs))
                match targetIdx with
                | None -> state
                | Some idx ->
                    state
                    |> Array.mapi (fun i c ->
                        match i = idx with
                        | true -> { c with Hxls = Array.append c.Hxls [| cellAv |] }
                        | false -> c)

            allOrphans |> Array.fold absorb keepMain

    /// <summary>
    /// Generates child Coxels hierarchically around a parent Coxel host with deterministic host expansion,
    /// missing-child repair, proportional ledger rebalancing, and single-owner contiguity verification.
    /// </summary>
    /// <param name="sqn">Traversal sequence.</param>
    /// <param name="elv">Elevation layer.</param>
    /// <param name="bsCx">Parent host Coxel.</param>
    /// <param name="tre">Array of (RefId, Count, Label) specifications for the branch.</param>
    /// <param name="occ">Already occupied hexels.</param>
    /// <returns>Updated parent Coxel, generated child Coxels, and updated occupied hexels.</returns>
    /// <example>
    /// <code>
    /// let sqn = Hexel.Sqn.VRCWEE
    /// let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
    /// let parentCxl = (Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 4, Coxel.Label "Living") |] [||]).[0]
    /// let branch = [| (Coxel.Refid "1", Coxel.Count 4, Coxel.Label "Living"); (Coxel.Refid "1.1", Coxel.Count 2, Coxel.Label "Balcony") |]
    /// let updatedParent, children, newOcc = Opxel.coxelChildren sqn 0 parentCxl branch [||]
    /// </code>
    /// </example>
    let coxelChildren (sqn : Sqn) (elv : int) (bsCx : Cxl) (tre : (Prp*Prp*Prp)[]) (occ : Hxl[]) =
        let cnt = (Array.length tre) - 1
        let occSet = toFrozenAVSet elv occ
        let desiredHostCount = int (prpVlu (let (_, c, _) = tre.[0] in c))
        let desiredChildCounts = Array.tail tre |> Array.map (fun (_, c, _) -> max 1 (int (prpVlu c)))
        let desiredChildrenTotal = desiredChildCounts |> Array.sum

        let finalParentHxls, chHx = expandHostForChildren sqn elv bsCx cnt occ occSet
        let initialHost = { bsCx with Hxls = finalParentHxls }

        let hostExtra = max 0 (finalParentHxls.Length - desiredHostCount)
        let preTargets = computeProportionalTargets desiredChildCounts (max cnt (desiredChildrenTotal - hostExtra))
        let adjustedTre =
            tre
            |> Array.mapi (fun i (r, c, l) ->
                match i = 0 with
                | true -> (r, c, l)
                | false -> (r, Count preTargets.[i - 1], l))

        let chBs = selectChildSeeds sqn elv chHx cnt occSet
        let ini = Array.map2 (fun a (b, c, d) -> a, b, c, d) chBs (Array.tail adjustedTre |> Array.take chBs.Length)
        let cxc1 = coxel sqn elv ini occ
        let updatedBsCx, repaired = repairMissingChildren sqn elv initialHost cxc1 adjustedTre occ occSet

        let actualChildrenTotal = repaired |> Array.sumBy (fun c -> c.Hxls.Length)
        let postTargets = computeProportionalTargets desiredChildCounts (max actualChildrenTotal (desiredChildrenTotal - hostExtra))

        let rec pumpAndRebalance (cur: Cxl[]) (cyclesLeft: int) =
            match cyclesLeft <= 0 with
            | true -> cur
            | false ->
                let hostSet = Array.append [| updatedBsCx.Base |] updatedBsCx.Hxls |> toAVSet elv
                let ledger0 = ledgerOfCxls elv occSet cur
                let ledger1 = growLedgerToBudget sqn elv hostSet ledger0 postTargets false
                let ledger2 = growLedgerToBudget sqn elv hostSet ledger1 postTargets true
                let ledger3 = rebalanceLedger sqn elv ledger2 postTargets false (cur.Length * 3)
                let ledger4 = growLedgerToBudget sqn elv hostSet ledger3 postTargets false
                let refilled = ledgerToCxls elv cur ledger4
                match refilled = cur with
                | true -> refilled
                | false -> pumpAndRebalance refilled (cyclesLeft - 1)

        let balanced =
            match repaired.Length = desiredChildCounts.Length with
            | true -> pumpAndRebalance repaired 2
            | false -> repaired

        let chOc1 = 
            Array.concat [|
                occ
                [| updatedBsCx.Base |]
                updatedBsCx.Hxls
                balanced |> Array.collect (fun cx -> Array.append [| cx.Base |] cx.Hxls)
            |]
            |> hxlUni 2

        let finalCxc =
            balanced |> Array.map (fun x -> 
                let clusterOcc = hxlSet (Array.append chOc1 x.Hxls)
                let h2 = hxlChkSet sqn elv clusterOcc x.Hxls
                let baseCheck = hxlChkSet sqn elv clusterOcc [|x.Base|]
                let b2 = match baseCheck with | [||] -> x.Base | _ -> baseCheck.[0]
                { x with Hxls = h2; Base = b2 })

        let verifiedAll = ensureContiguous sqn (Array.append [| updatedBsCx |] finalCxc)
        let verifiedHost = verifiedAll.[0]
        let verifiedChildren = Array.tail verifiedAll
        let verifiedOcc =
            Array.concat [|
                occ
                [| verifiedHost.Base |]
                verifiedHost.Hxls
                verifiedChildren |> Array.collect (fun cx -> Array.append [| cx.Base |] cx.Hxls)
            |]
            |> hxlUni 2

        verifiedHost, verifiedChildren, verifiedOcc

    /// <summary>
    /// Redistributes unclaimed boundary cells and cross-branch surpluses across all Coxels in a level
    /// so enclosed descendants can absorb available capacity while preserving cluster connectivity.
    /// </summary>
    /// <param name="sqn">Traversal sequence defining lattice adjacency.</param>
    /// <param name="elv">Elevation layer.</param>
    /// <param name="occ">Occupied obstacle and boundary hexels.</param>
    /// <param name="cxls">Synthesized Coxel clusters for the level.</param>
    /// <returns>Updated array of connected Coxels with balanced cell allocations.</returns>
    /// <example>
    /// <code>
    /// let sqn = Hexel.Sqn.VRCWEE
    /// let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
    /// let rooms = Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 10, Coxel.Label "Hall") |] [||]
    /// let balanced = Opxel.redistributeLayout sqn 0 [||] rooms
    /// </code>
    /// </example>
    let redistributeLayout (sqn: Sqn) (elv: int) (occ: Hxl[]) (cxls: Cxl[]) : Cxl[] =
        match cxls.Length <= 1 with
        | true -> cxls
        | false ->
            let targets = cxls |> Array.map (fun c -> max 1 (int (prpVlu c.Size)))
            let totalTarget = Array.sum targets
            let actualTotal = cxls |> Array.sumBy (fun c -> c.Hxls.Length)
            match actualTotal >= totalTarget with
            | true -> cxls
            | false ->
                let occSet = toFrozenAVSet elv occ

                let rec cycle (cur: SpatialLedger) (cyclesLeft: int) =
                    match cyclesLeft <= 0 with
                    | true -> cur
                    | false ->
                        let grownUnder = growLedgerToBudget sqn elv Set.empty cur targets false
                        let grownFull = growLedgerToBudget sqn elv Set.empty grownUnder targets true
                        let swallowed = rebalanceLedger sqn elv grownFull targets true (cxls.Length * 6)
                        match swallowed.Owners = cur.Owners with
                        | true -> swallowed
                        | false -> cycle swallowed (cyclesLeft - 1)

                let final =
                    ledgerOfCxls elv occSet cxls
                    |> fun l -> cycle l 2
                    |> ledgerToCxls elv cxls
                let allOcc =
                    final
                    |> Array.collect (fun cx -> cx.Hxls)
                    |> Array.append occ
                    |> hxlUni 2
                let normalized =
                    final
                    |> Array.map (fun x ->
                        let clusterOcc = hxlSet (Array.append allOcc x.Hxls)
                        let h2 = hxlChkSet sqn elv clusterOcc x.Hxls
                        let baseCheck = hxlChkSet sqn elv clusterOcc [| x.Base |]
                        let b2 = match baseCheck with | [||] -> x.Base | _ -> baseCheck.[0]
                        { x with Hxls = h2; Base = b2 })
                ensureContiguous sqn normalized
