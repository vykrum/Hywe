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
    open System.Collections.Generic

    // --- 1. Normalization & Connectivity (Packed int64) ---

    let private bfsReachable (offsets: (int * int)[]) (cellSet: HashSet<int64>) (start: int64) (skipKey: int64 option) : HashSet<int64> =
        let visited = HashSet<int64>()
        let q = Queue<int64>()
        let validCell n =
            cellSet.Contains(n) &&
            (match skipKey with Some s -> n <> s | None -> true)
        let anchorOpt =
            match validCell start with
            | true -> Some start
            | false -> cellSet |> Seq.tryFind validCell
        match anchorOpt with
        | None -> visited
        | Some anchor ->
            visited.Add(anchor) |> ignore
            q.Enqueue(anchor)
            let rec drain () =
                match q.Count = 0 with
                | true -> visited
                | false ->
                    let k = q.Dequeue()
                    let x = unpackX k
                    let y = unpackY k
                    offsets
                    |> Array.iter (fun (dx, dy) ->
                        let nk = packXY (x + dx) (y + dy)
                        match validCell nk && visited.Add(nk) with
                        | true -> q.Enqueue(nk)
                        | false -> ())
                    drain ()
            drain ()

    let private isConnectedSet (offsets: (int * int)[]) (start: int64) (cellSet: HashSet<int64>) : bool =
        match cellSet.Count <= 1 with
        | true -> true
        | false -> (bfsReachable offsets cellSet start None).Count = cellSet.Count

    let private isConnectedWithout (offsets: (int * int)[]) (start: int64) (cellSet: HashSet<int64>) (removed: int64) : bool =
        match cellSet.Count <= 2 with
        | true -> true
        | false -> (bfsReachable offsets cellSet start (Some removed)).Count = (cellSet.Count - 1)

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
        let offsets = neighborOffsets sqn
        let cellSet = HashSet<int64>(cxl.Hxls.Length + 1)
        let baseKey = packHxl cxl.Base
        cellSet.Add(baseKey) |> ignore
        cxl.Hxls |> Array.iter (fun h -> cellSet.Add(packHxl h) |> ignore)
        isConnectedSet offsets baseKey cellSet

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
        let offsets = neighborOffsets sqn
        let bSet = HashSet<int64>(b.Hxls.Length + 1)
        bSet.Add(packHxl b.Base) |> ignore
        b.Hxls |> Array.iter (fun h -> bSet.Add(packHxl h) |> ignore)
        let hasNbr h =
            let k = packHxl h
            let x = unpackX k
            let y = unpackY k
            offsets |> Array.exists (fun (dx, dy) -> bSet.Contains(packXY (x + dx) (y + dy)))
        hasNbr a.Base || (a.Hxls |> Array.exists hasNbr)

    // --- 2. Branch Repair & Resilience ---

    let private repairMissingChildren (sqn: Sqn) (offsets: (int * int)[]) (elv: int) (updatedHost: Cxl) (children: Cxl[]) (tre: (Prp*Prp*Prp)[]) (occSet: HashSet<int64>) =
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
            let tryReassignFromSibling (hostSet: HashSet<int64>) (current: Cxl[]) rfid count label =
                current
                |> Array.indexed
                |> Array.filter (fun (_, c) -> c.Hxls.Length > 1)
                |> Array.sortByDescending (fun (_, c) -> c.Hxls.Length)
                |> Array.tryPick (fun (idx, donor) ->
                    let donorBaseKey = packHxl donor.Base
                    donor.Hxls
                    |> Array.filter (fun h ->
                        let hk = packHxl h
                        let x = unpackX hk
                        let y = unpackY hk
                        hk <> donorBaseKey &&
                        (offsets |> Array.exists (fun (dx, dy) -> hostSet.Contains(packXY (x + dx) (y + dy)))))
                    |> Array.tryPick (fun cell ->
                        let cellKey = packHxl cell
                        let trimmed = donor.Hxls |> Array.filter (fun x -> packHxl x <> cellKey)
                        let trimmedDonor = { donor with Hxls = trimmed }
                        match not (Array.isEmpty trimmed) && isConnected sqn trimmedDonor with
                        | true ->
                            let cellAv = unpackAV elv cellKey
                            let newChild = { Name = label; Rfid = rfid; Size = count; Seqn = sqn; Base = cellAv; Hxls = [| cellAv |] }
                            Some (idx, trimmedDonor, newChild)
                        | false -> None))

            let tryCarveFromHost (host: Cxl) rfid count label =
                match host.Hxls.Length > 1 with
                | false -> None
                | true ->
                    let hostBaseKey = packHxl host.Base
                    host.Hxls
                    |> Array.filter (fun h -> packHxl h <> hostBaseKey)
                    |> Array.rev
                    |> Array.tryPick (fun cell ->
                        let cellKey = packHxl cell
                        let trimmed = host.Hxls |> Array.filter (fun x -> packHxl x <> cellKey)
                        let trimmedHost = { host with Hxls = trimmed }
                        match not (Array.isEmpty trimmed) && isConnected sqn trimmedHost with
                        | true ->
                            let cellAv = unpackAV elv cellKey
                            let newChild = { Name = label; Rfid = rfid; Size = count; Seqn = sqn; Base = cellAv; Hxls = [| cellAv |] }
                            Some (trimmedHost, newChild)
                        | false -> None)

            let step (host: Cxl, current: Cxl[]) (rfid, count, label) =
                match current |> Array.exists (fun c -> c.Rfid = rfid && childValid c) with
                | true -> host, current
                | false ->
                    let hostKeys = Array.append [| host.Base |] host.Hxls |> Array.map packHxl
                    let hostSet = HashSet<int64>(hostKeys)
                    let cleaned = current |> Array.filter (fun c -> c.Rfid <> rfid)
                    let localClaimed = HashSet<int64>(hostKeys)
                    cleaned |> Array.iter (fun c ->
                        localClaimed.Add(packHxl c.Base) |> ignore
                        c.Hxls |> Array.iter (fun h -> localClaimed.Add(packHxl h) |> ignore))

                    let openHostNbrs =
                        hostKeys
                        |> Array.collect (fun k ->
                            let x = unpackX k
                            let y = unpackY k
                            offsets |> Array.map (fun (dx, dy) -> packXY (x + dx) (y + dy)))
                        |> Array.distinct
                        |> Array.filter (fun n -> not (isBlocked occSet localClaimed n))
                        |> Array.sortByDescending (openNeighborCountKey offsets occSet localClaimed)

                    match Array.tryHead openHostNbrs with
                    | Some seedKey ->
                        let seed = unpackAV elv seedKey
                        let claimedKeys = HashSet<int64>(occSet)
                        claimedKeys.UnionWith(localClaimed)
                        let grown = coxelWithKeys sqn elv [| seed, rfid, count, label |] claimedKeys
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

    let private stripMarkerPrefix (id: string) =
        match (id.StartsWith("L") || id.StartsWith("N")) && id.Contains(".") with
        | true -> id.Substring(id.IndexOf('.') + 1)
        | false -> id

    let private getParentRfid (id: string) =
        match id.Split('.') with
        | parts when parts.Length > 1 -> Some (String.concat "." parts.[0 .. parts.Length - 2])
        | _ -> None

    let private buildTreeLinks (cxls: Cxl[]) : int[][] =
        let n = cxls.Length
        let ids = cxls |> Array.map (fun c -> stripMarkerPrefix (prpVlu c.Rfid))
        let idToIdx = Dictionary<string, int>(n)
        for i = 0 to n - 1 do
            idToIdx.[ids.[i]] <- i
        let lists = Array.init n (fun _ -> ResizeArray<int>())
        for i = 0 to n - 1 do
            match getParentRfid ids.[i] with
            | Some pid ->
                let mutable pIdx = -1
                if idToIdx.TryGetValue(pid, &pIdx) && pIdx <> i then
                    lists.[i].Add(pIdx)
                    lists.[pIdx].Add(i)
            | None -> ()
        lists |> Array.map (fun l -> l.ToArray())

    let private bucketsAdjacent (offsets: (int * int)[]) (a: HashSet<int64>) (b: HashSet<int64>) : bool =
        let small, large = if a.Count <= b.Count then a, b else b, a
        let mutable found = false
        let mutable e = small.GetEnumerator()
        while not found && e.MoveNext() do
            let k = e.Current
            let x = unpackX k
            let y = unpackY k
            let mutable d = 0
            while not found && d < offsets.Length do
                let dx, dy = offsets.[d]
                if large.Contains(packXY (x + dx) (y + dy)) then
                    found <- true
                d <- d + 1
        found

    type private SpatialLedger = {
        OccSet: HashSet<int64>
        Owners: Dictionary<int64, int>
        Buckets: HashSet<int64>[]
        Bases: int64[]
        TreeLinks: int[][]
    }

    let private ledgerOfCxls (occSet: HashSet<int64>) (cxls: Cxl[]) : SpatialLedger =
        let owners = Dictionary<int64, int>()
        let buckets = Array.init cxls.Length (fun _ -> HashSet<int64>())
        let bases = Array.zeroCreate<int64> cxls.Length
        cxls
        |> Array.iteri (fun idx cxl ->
            let baseKey = packHxl cxl.Base
            let bucket = buckets.[idx]
            let tryAdd h =
                let hk = packHxl h
                match owners.TryAdd(hk, idx) with
                | true -> bucket.Add(hk) |> ignore
                | false -> ()
            tryAdd cxl.Base
            cxl.Hxls |> Array.iter tryAdd
            bases.[idx] <-
                match bucket.Contains(baseKey) with
                | true -> baseKey
                | false -> bucket |> Seq.tryHead |> Option.defaultValue baseKey)
        { OccSet = occSet; Owners = owners; Buckets = buckets; Bases = bases; TreeLinks = buildTreeLinks cxls }

    let private ledgerCellCount (ledger: SpatialLedger) (idx: int) =
        ledger.Buckets.[idx].Count

    let private ledgerTotalCount (ledger: SpatialLedger) =
        ledger.Owners.Count

    let private isCellFreeInLedger (ledger: SpatialLedger) (hostSet: HashSet<int64>) (key: int64) =
        not (ledger.OccSet.Contains(key)) &&
        not (hostSet.Contains(key)) &&
        not (ledger.Owners.ContainsKey(key))

    let private claimLedgerCell (ledger: SpatialLedger) (ownerIdx: int) (key: int64) : bool =
        match ledger.OccSet.Contains(key) || not (ledger.Owners.TryAdd(key, ownerIdx)) with
        | true -> false
        | false ->
            ledger.Buckets.[ownerIdx].Add(key) |> ignore
            true

    let private transferLedgerCell (offsets: (int * int)[]) (ledger: SpatialLedger) (fromIdx: int) (toIdx: int) (key: int64) : bool =
        let mutable curOwner = -1
        match fromIdx <> toIdx && ledger.Owners.TryGetValue(key, &curOwner) && curOwner = fromIdx with
        | false -> false
        | true ->
            let fromBucket = ledger.Buckets.[fromIdx]
            let toBucket = ledger.Buckets.[toIdx]
            let fromBase = ledger.Bases.[fromIdx]
            let toBase = ledger.Bases.[toIdx]
            match key <> fromBase && fromBucket.Count > 1 && not (toBucket.Contains(key)) with
            | false -> false
            | true ->
                let x = unpackX key
                let y = unpackY key
                let fromNeighborCount =
                    offsets
                    |> Array.filter (fun (dx, dy) -> fromBucket.Contains(packXY (x + dx) (y + dy)))
                    |> Array.length
                let toAdjacent =
                    toBucket.Count = 0 ||
                    (offsets |> Array.exists (fun (dx, dy) -> toBucket.Contains(packXY (x + dx) (y + dy))))
                let fromSafe = fromNeighborCount <= 1 || isConnectedWithout offsets fromBase fromBucket key
                let toSafe = toAdjacent || isConnectedSet offsets toBase toBucket
                match fromSafe && toSafe with
                | false -> false
                | true ->
                    // Snapshot which parent-child links touching fromIdx are currently adjacent so we never sever them.
                    let links = ledger.TreeLinks.[fromIdx]
                    let mutable brokeLink = false
                    if links.Length > 0 then
                        let x = unpackX key
                        let y = unpackY key
                        // Fast check: only inspect links where `key` is actually adjacent to the linked neighbor.
                        let wasTouching = ResizeArray<int>()
                        for i = 0 to links.Length - 1 do
                            let other = links.[i]
                            if other <> toIdx then
                                let otherBucket = ledger.Buckets.[other]
                                let mutable adjKey = false
                                let mutable d = 0
                                while not adjKey && d < offsets.Length do
                                    let dx, dy = offsets.[d]
                                    if otherBucket.Contains(packXY (x + dx) (y + dy)) then
                                        adjKey <- true
                                    d <- d + 1
                                if adjKey then
                                    wasTouching.Add(other)
                        ledger.Owners.[key] <- toIdx
                        fromBucket.Remove(key) |> ignore
                        toBucket.Add(key) |> ignore
                        let mutable wi = 0
                        while not brokeLink && wi < wasTouching.Count do
                            let other = wasTouching.[wi]
                            if not (bucketsAdjacent offsets fromBucket ledger.Buckets.[other]) then
                                brokeLink <- true
                            wi <- wi + 1
                        if brokeLink then
                            // Roll back transfer to preserve parent-child connectivity.
                            ledger.Owners.[key] <- fromIdx
                            toBucket.Remove(key) |> ignore
                            fromBucket.Add(key) |> ignore
                            false
                        else
                            true
                    else
                        ledger.Owners.[key] <- toIdx
                        fromBucket.Remove(key) |> ignore
                        toBucket.Add(key) |> ignore
                        true

    let private ledgerToCxls (elv: int) (template: Cxl[]) (ledger: SpatialLedger) : Cxl[] =
        template
        |> Array.mapi (fun i cxl ->
            let bucket = ledger.Buckets.[i]
            let baseCell = unpackAV elv ledger.Bases.[i]
            let hxls =
                match bucket.Count = 0 with
                | true -> [||]
                | false ->
                    let arr = Array.zeroCreate<Hxl> bucket.Count
                    let mutable idx = 0
                    for k in bucket do
                        arr.[idx] <- unpackAV elv k
                        idx <- idx + 1
                    arr
            { cxl with Base = baseCell; Hxls = hxls })

    /// Upper bound for room over-allocation: allow slight variation (~15%, min +1 cell)
    /// above the specified/reproportioned target without runaway growth into open space.
    let private overgrowCap (target: int) : int =
        let t = max 1 target
        t + max 1 (int (System.Math.Round(float t * 0.15)))

    let private growLedgerToBudget (offsets: (int * int)[]) (hostSet: HashSet<int64>) (ledger: SpatialLedger) (targets: int[]) (allowOvergrow: bool) =
        let totalBudget = Array.sum targets
        let candidates = ResizeArray<int64>()

        let rec step (stepsLeft: int) =
            match stepsLeft <= 0 || (allowOvergrow && ledgerTotalCount ledger >= totalBudget) with
            | true -> ()
            | false ->
                let eligible =
                    [| 0 .. targets.Length - 1 |]
                    |> Array.filter (fun i -> allowOvergrow || ledgerCellCount ledger i < targets.[i])
                    |> Array.sortByDescending (fun i -> targets.[i] - ledgerCellCount ledger i)

                let beforeCount = ledgerTotalCount ledger
                eligible
                |> Array.iter (fun i ->
                    let need =
                        match allowOvergrow with
                        | true ->
                            let remaining = max 0 (totalBudget - ledgerTotalCount ledger)
                            min remaining (max 1 (remaining / max 1 eligible.Length))
                        | false -> max 0 (targets.[i] - ledgerCellCount ledger i)
                    match need <= 0 with
                    | true -> ()
                    | false ->
                        candidates.Clear()
                        let bucket = ledger.Buckets.[i]
                        let scored = ResizeArray<int64 * int>()
                        let seenCand = HashSet<int64>()
                        for k in bucket do
                            let x = unpackX k
                            let y = unpackY k
                            for d = 0 to offsets.Length - 1 do
                                let dx, dy = offsets.[d]
                                let nk = packXY (x + dx) (y + dy)
                                if isCellFreeInLedger ledger hostSet nk && seenCand.Add(nk) then
                                    let nx = unpackX nk
                                    let ny = unpackY nk
                                    let mutable ownNbrs = 0
                                    let mutable otherNbrs = 0
                                    let mutable prevOwn = false
                                    let mutable firstOwn = false
                                    let mutable triangles = 0
                                    for d2 = 0 to offsets.Length - 1 do
                                        let dx2, dy2 = offsets.[d2]
                                        let adj = packXY (nx + dx2) (ny + dy2)
                                        let isOwn = bucket.Contains(adj)
                                        if d2 = 0 then firstOwn <- isOwn
                                        if isOwn then
                                            ownNbrs <- ownNbrs + 1
                                            if prevOwn then triangles <- triangles + 1
                                        elif ledger.Owners.ContainsKey(adj) then
                                            otherNbrs <- otherNbrs + 1
                                        prevOwn <- isOwn
                                    if prevOwn && firstOwn then triangles <- triangles + 1
                                    // Compactness + triangle bias (from Hyquan MultiRoomPartition.qs ApplyTriangleCompactnessReward)
                                    let sc = ownNbrs * 10 + triangles * 6 - otherNbrs
                                    scored.Add(nk, sc)
                        if scored.Count > 0 then
                            scored.Sort(fun (k1, s1) (k2, s2) ->
                                let c = compare s2 s1
                                if c <> 0 then c else compare k1 k2)
                            let take = min need scored.Count
                            for t = 0 to take - 1 do
                                let nk, _ = scored.[t]
                                if claimLedgerCell ledger i nk then
                                    candidates.Add(nk))

                match ledgerTotalCount ledger = beforeCount with
                | true -> ()
                | false -> step (stepsLeft - 1)

        let maxSteps =
            match allowOvergrow with
            | true -> max 0 (totalBudget - ledgerTotalCount ledger)
            | false ->
                [| 0 .. targets.Length - 1 |]
                |> Array.sumBy (fun i -> max 0 (targets.[i] - ledgerCellCount ledger i))
        step maxSteps

    let private rebalanceLedger (offsets: (int * int)[]) (ledger: SpatialLedger) (targets: int[]) (ratioMode: bool) (maxSteps: int) =
        let countOf i = ledgerCellCount ledger i
        let defRing = HashSet<int64>()
        let candidateBuf = ResizeArray<int64>()
        let rec step (stepsLeft: int) =
            match stepsLeft <= 0 with
            | true -> ()
            | false ->
                let deficits =
                    [| 0 .. targets.Length - 1 |]
                    |> Array.filter (fun i -> countOf i < targets.[i])
                    |> fun arr ->
                        match ratioMode with
                        | true -> arr |> Array.sortBy (fun i -> countOf i, float (countOf i) / float targets.[i], i)
                        | false -> arr |> Array.sortByDescending (fun i -> targets.[i] - countOf i)

                let donors =
                    [| 0 .. targets.Length - 1 |]
                    |> Array.filter (fun j ->
                        let c = countOf j
                        c > 1 && (ratioMode || c > targets.[j]))
                    |> fun arr ->
                        match ratioMode with
                        | true -> arr |> Array.sortByDescending (fun j -> float (countOf j) / float targets.[j])
                        | false -> arr |> Array.sortByDescending (fun j -> countOf j - targets.[j])

                let transferred =
                    (false, deficits)
                    ||> Array.fold (fun moved defIdx ->
                        let mutable la = countOf defIdx
                        let ta = targets.[defIdx]
                        let defBucket = ledger.Buckets.[defIdx]
                        defRing.Clear()
                        for k in defBucket do
                            let x = unpackX k
                            let y = unpackY k
                            offsets |> Array.iter (fun (dx, dy) -> defRing.Add(packXY (x + dx) (y + dy)) |> ignore)
                        let mutable anyMoved = false
                        let mutable dIdx = 0
                        while dIdx < donors.Length && la < ta do
                            let donIdx = donors.[dIdx]
                            dIdx <- dIdx + 1
                            if donIdx <> defIdx && (not ratioMode || (countOf donIdx - 1) * ta > (la + 1) * targets.[donIdx]) then
                                candidateBuf.Clear()
                                for key in ledger.Buckets.[donIdx] do
                                    if defRing.Contains(key) then
                                        candidateBuf.Add(key)
                                let mutable cIdx = 0
                                while cIdx < candidateBuf.Count && la < ta && countOf donIdx > 1 && (not ratioMode || (countOf donIdx - 1) * ta > (la + 1) * targets.[donIdx]) do
                                    let key = candidateBuf.[cIdx]
                                    cIdx <- cIdx + 1
                                    if transferLedgerCell offsets ledger donIdx defIdx key then
                                        anyMoved <- true
                                        la <- la + 1
                        moved || anyMoved)

                match transferred with
                | false -> ()
                | true -> step (stepsLeft - 1)
        step maxSteps

    /// Multi-hop BFS pressure-chain rebalancing: shifts surplus cells from over-allocated rooms
    /// to starved rooms across intermediate rooms (each intermediate gains 1 and loses 1, keeping
    /// its exact count) while preserving connectivity, base cells, and TreeLinks adjacency.
    let private chainRebalanceLedger (offsets: (int * int)[]) (ledger: SpatialLedger) (targets: int[]) (maxChains: int) =
        let n = targets.Length
        let countOf i = ledgerCellCount ledger i
        let buildAdj () =
            let adj = Array.init n (fun _ -> HashSet<int>())
            for kv in ledger.Owners do
                let k, owner = kv.Key, kv.Value
                let x, y = unpackX k, unpackY k
                for i = 0 to offsets.Length - 1 do
                    let dx, dy = offsets.[i]
                    let mutable nbOwner = -1
                    if ledger.Owners.TryGetValue(packXY (x + dx) (y + dy), &nbOwner) && nbOwner <> owner then
                        adj.[owner].Add(nbOwner) |> ignore
            adj

        let tryPushAlongPath (path: int[]) : bool =
            // path = [| defIdx; r_1; ...; donIdx |] -> push 1 cell per hop toward defIdx
            let moved = ResizeArray<int * int * int64>()
            let mutable ok = true
            let mutable hop = 0
            while ok && hop < path.Length - 1 do
                let receiver = path.[hop]
                let giver = path.[hop + 1]
                let recvBucket = ledger.Buckets.[receiver]
                let mutable picked = false
                let candBuf = ResizeArray<int64>()
                for key in ledger.Buckets.[giver] do
                    if key <> ledger.Bases.[giver] then
                        let x, y = unpackX key, unpackY key
                        let mutable touchesRecv = false
                        let mutable d = 0
                        while not touchesRecv && d < offsets.Length do
                            let dx, dy = offsets.[d]
                            if recvBucket.Contains(packXY (x + dx) (y + dy)) then touchesRecv <- true
                            d <- d + 1
                        if touchesRecv then candBuf.Add(key)
                candBuf.Sort()
                let mutable ci = 0
                while not picked && ci < candBuf.Count do
                    let key = candBuf.[ci]
                    ci <- ci + 1
                    if transferLedgerCell offsets ledger giver receiver key then
                        moved.Add(giver, receiver, key)
                        picked <- true
                if not picked then
                    ok <- false
                hop <- hop + 1
            if not ok then
                // Rollback all earlier hops in reverse order (best-effort restore)
                for m = moved.Count - 1 downto 0 do
                    let giver, receiver, key = moved.[m]
                    if ledger.Buckets.[receiver].Contains(key) then
                        ledger.Buckets.[receiver].Remove(key) |> ignore
                        ledger.Buckets.[giver].Add(key) |> ignore
                        ledger.Owners.[key] <- giver
            ok

        let mutable chainsLeft = maxChains
        let mutable anyProgress = true
        while anyProgress && chainsLeft > 0 do
            anyProgress <- false
            let deficits =
                [| 0 .. n - 1 |]
                |> Array.filter (fun i -> countOf i < targets.[i])
                |> Array.sortBy (fun i -> countOf i, float (countOf i) / float (max 1 targets.[i]), i)
            if deficits.Length > 0 then
                let adj = buildAdj ()
                let mutable dIdx = 0
                while not anyProgress && dIdx < deficits.Length do
                    let defIdx = deficits.[dIdx]
                    dIdx <- dIdx + 1
                    let defCount = countOf defIdx
                    let defTarget = max 1 targets.[defIdx]
                    // BFS from defIdx to find the closest eligible surplus donor
                    let prev = Array.create n -1
                    let visited = Array.zeroCreate<bool> n
                    visited.[defIdx] <- true
                    let q = Queue<int>()
                    q.Enqueue(defIdx)
                    let mutable foundDonor = -1
                    while foundDonor = -1 && q.Count > 0 do
                        let cur = q.Dequeue()
                        let nbrs = adj.[cur] |> Seq.sort |> Seq.toArray
                        for nb in nbrs do
                            if not visited.[nb] then
                                visited.[nb] <- true
                                prev.[nb] <- cur
                                let cNb = countOf nb
                                let tNb = max 1 targets.[nb]
                                if cNb > 1 && (cNb - 1) * defTarget > (defCount + 1) * tNb then
                                    foundDonor <- nb
                                else
                                    q.Enqueue(nb)
                    if foundDonor <> -1 then
                        // Reconstruct path [| defIdx; ...; foundDonor |]
                        let pathList = ResizeArray<int>()
                        let mutable p = foundDonor
                        while p <> -1 do
                            pathList.Add(p)
                            p <- prev.[p]
                        pathList.Reverse()
                        if tryPushAlongPath (pathList.ToArray()) then
                            anyProgress <- true
                            chainsLeft <- chainsLeft - 1

    /// Deficit-pull BFS: instead of expanding adequately filled rooms into free space,
    /// routes free boundary hexels directly to under-target (inadequate) rooms by claiming
    /// one compact free hexel on the nearest frontier room and pushing one cell per hop along
    /// the adjacency path to the deficit room. Every intermediate and frontier room has net
    /// change 0 while the inadequate room gains +1, preserving connectivity and TreeLinks.
    let private pullFreeSpaceToDeficits (offsets: (int * int)[]) (hostSet: HashSet<int64>) (ledger: SpatialLedger) (targets: int[]) (allowBaseRelocate: bool) (maxPulls: int) : bool =
        let n = targets.Length
        let countOf i = ledgerCellCount ledger i
        let buildAdjAndFrontier () =
            let adj = Array.init n (fun _ -> HashSet<int>())
            let freeKeys = Array.init n (fun _ -> ResizeArray<int64>())
            let seenFree = Array.init n (fun _ -> HashSet<int64>())
            for kv in ledger.Owners do
                let k, owner = kv.Key, kv.Value
                let x, y = unpackX k, unpackY k
                for i = 0 to offsets.Length - 1 do
                    let dx, dy = offsets.[i]
                    let nk = packXY (x + dx) (y + dy)
                    let mutable nbOwner = -1
                    if ledger.Owners.TryGetValue(nk, &nbOwner) then
                        if nbOwner <> owner then
                            adj.[owner].Add(nbOwner) |> ignore
                    elif isCellFreeInLedger ledger hostSet nk && seenFree.[owner].Add(nk) then
                        freeKeys.[owner].Add(nk)
            adj, freeKeys

        let rankFreeCells (ownerIdx: int) (candidates: ResizeArray<int64>) : int64[] =
            let bucket = ledger.Buckets.[ownerIdx]
            let scored = Array.zeroCreate<int64 * int> candidates.Count
            for ci = 0 to candidates.Count - 1 do
                let nk = candidates.[ci]
                let nx, ny = unpackX nk, unpackY nk
                let mutable ownNbrs = 0
                let mutable otherNbrs = 0
                let mutable prevOwn = false
                let mutable firstOwn = false
                let mutable triangles = 0
                for d2 = 0 to offsets.Length - 1 do
                    let dx2, dy2 = offsets.[d2]
                    let adj = packXY (nx + dx2) (ny + dy2)
                    let isOwn = bucket.Contains(adj)
                    if d2 = 0 then firstOwn <- isOwn
                    if isOwn then
                        ownNbrs <- ownNbrs + 1
                        if prevOwn then triangles <- triangles + 1
                    elif ledger.Owners.ContainsKey(adj) then
                        otherNbrs <- otherNbrs + 1
                    prevOwn <- isOwn
                if prevOwn && firstOwn then triangles <- triangles + 1
                scored.[ci] <- nk, (ownNbrs * 10 + triangles * 6 - otherNbrs)
            System.Array.Sort(scored, fun (k1, s1) (k2, s2) ->
                let c = compare s2 s1
                if c <> 0 then c else compare k1 k2)
            scored |> Array.map fst

        // Push 1 cell per hop from path.[len-1] (which just claimed a free cell) back toward path.[0] (deficit).
        // Allows safe base-cell relocation when a giver's only cell touching receiver is its base cell,
        // verifying connectivity and every TreeLinks parent-child adjacency after the transfer.
        let tryPushFromFrontier (path: int[]) (freeKey: int64) : bool =
            let frontierIdx = path.[path.Length - 1]
            if not (claimLedgerCell ledger frontierIdx freeKey) then
                false
            else
                let moved = ResizeArray<int * int * int64 * int64>() // giver, receiver, key, oldGiverBase
                let mutable ok = true
                let mutable hop = path.Length - 1
                while ok && hop > 0 do
                    let giver = path.[hop]
                    let receiver = path.[hop - 1]
                    let giverBucket = ledger.Buckets.[giver]
                    let recvBucket = ledger.Buckets.[receiver]
                    let oldBase = ledger.Bases.[giver]
                    let candBuf = ResizeArray<int64>()
                    for key in giverBucket do
                        let x, y = unpackX key, unpackY key
                        let mutable touchesRecv = false
                        let mutable d = 0
                        while not touchesRecv && d < offsets.Length do
                            let dx, dy = offsets.[d]
                            if recvBucket.Contains(packXY (x + dx) (y + dy)) then touchesRecv <- true
                            d <- d + 1
                        if touchesRecv then candBuf.Add(key)
                    // Prefer non-base cells first, then deterministic key order.
                    candBuf.Sort(fun k1 k2 ->
                        let b1 = if k1 = oldBase then 1 else 0
                        let b2 = if k2 = oldBase then 1 else 0
                        let c = compare b1 b2
                        if c <> 0 then c else compare k1 k2)
                    let mutable picked = false
                    let mutable ci = 0
                    while not picked && ci < candBuf.Count do
                        let key = candBuf.[ci]
                        ci <- ci + 1
                        if key <> oldBase then
                            if transferLedgerCell offsets ledger giver receiver key then
                                moved.Add(giver, receiver, key, oldBase)
                                picked <- true
                        elif allowBaseRelocate && giverBucket.Count > 1 then
                            // Deterministically choose a replacement base in giverBucket adjacent to oldBase if possible.
                            let mutable newBase = 0L
                            let mutable hasNewBase = false
                            for alt in giverBucket do
                                if alt <> oldBase && (not hasNewBase || alt < newBase) then
                                    newBase <- alt
                                    hasNewBase <- true
                            if hasNewBase then
                                ledger.Bases.[giver] <- newBase
                                if transferLedgerCell offsets ledger giver receiver key then
                                    // Double-check giver connectivity and all TreeLinks touching giver.
                                    let mutable allLinksOk = isConnectedSet offsets newBase giverBucket
                                    if allLinksOk then
                                        let gLinks = ledger.TreeLinks.[giver]
                                        let mutable li = 0
                                        while allLinksOk && li < gLinks.Length do
                                            if not (bucketsAdjacent offsets giverBucket ledger.Buckets.[gLinks.[li]]) then
                                                allLinksOk <- false
                                            li <- li + 1
                                    if allLinksOk then
                                        moved.Add(giver, receiver, key, oldBase)
                                        picked <- true
                                    else
                                        ledger.Buckets.[receiver].Remove(key) |> ignore
                                        ledger.Buckets.[giver].Add(key) |> ignore
                                        ledger.Owners.[key] <- giver
                                        ledger.Bases.[giver] <- oldBase
                                else
                                    ledger.Bases.[giver] <- oldBase
                    if not picked then
                        ok <- false
                    hop <- hop - 1
                if not ok then
                    for m = moved.Count - 1 downto 0 do
                        let giver, receiver, key, oldBase = moved.[m]
                        if ledger.Buckets.[receiver].Contains(key) then
                            ledger.Buckets.[receiver].Remove(key) |> ignore
                            ledger.Buckets.[giver].Add(key) |> ignore
                            ledger.Owners.[key] <- giver
                            ledger.Bases.[giver] <- oldBase
                    if ledger.Buckets.[frontierIdx].Contains(freeKey) then
                        ledger.Buckets.[frontierIdx].Remove(freeKey) |> ignore
                        ledger.Owners.Remove(freeKey) |> ignore
                ok

        let mutable pullsLeft = maxPulls
        let mutable everPulled = false
        let mutable waveActive = true
        while waveActive && pullsLeft > 0 do
            waveActive <- false
            let deficits =
                [| 0 .. n - 1 |]
                |> Array.filter (fun i -> countOf i < targets.[i])
                // Redistribute strictly from low to high (cells == 1 first, then ratio, then index).
                |> Array.sortBy (fun i -> countOf i, float (countOf i) / float (max 1 targets.[i]), i)
            if deficits.Length > 0 then
                let adj, freeKeys = buildAdjAndFrontier ()
                let mutable dIdx = 0
                while pullsLeft > 0 && dIdx < deficits.Length do
                    let defIdx = deficits.[dIdx]
                    dIdx <- dIdx + 1
                    if countOf defIdx < targets.[defIdx] then
                        let mutable pulledForDef = false
                        let prev = Array.create n -1
                        let visited = Array.zeroCreate<bool> n
                        visited.[defIdx] <- true
                        let q = Queue<int>()
                        q.Enqueue(defIdx)
                        while not pulledForDef && q.Count > 0 do
                            let cur = q.Dequeue()
                            if cur <> defIdx && freeKeys.[cur].Count > 0 then
                                let pathList = ResizeArray<int>()
                                let mutable p = cur
                                while p <> -1 do
                                    pathList.Add(p)
                                    p <- prev.[p]
                                pathList.Reverse()
                                let path = pathList.ToArray()
                                let ranked = rankFreeCells cur freeKeys.[cur]
                                let limit = min ranked.Length 4
                                let mutable fi = 0
                                while not pulledForDef && fi < limit do
                                    let freeKey = ranked.[fi]
                                    fi <- fi + 1
                                    if isCellFreeInLedger ledger hostSet freeKey && tryPushFromFrontier path freeKey then
                                        freeKeys.[cur].Remove(freeKey) |> ignore
                                        pulledForDef <- true
                                        waveActive <- true
                                        everPulled <- true
                                        pullsLeft <- pullsLeft - 1
                            if not pulledForDef then
                                let nbrs = adj.[cur] |> Seq.sort |> Seq.toArray
                                for nb in nbrs do
                                    if not visited.[nb] then
                                        visited.[nb] <- true
                                        prev.[nb] <- cur
                                        q.Enqueue(nb)
        everPulled

    let private compactifyLedger (offsets: (int * int)[]) (occSet: HashSet<int64>) (ledger: SpatialLedger) (targets: int[]) (maxPasses: int) : bool =
        let neighborIds = Array.zeroCreate<int> 6
        let neighborCnts = Array.zeroCreate<int> 6

        let classifyCell (ownerIdx: int) (key: int64) =
            let x = unpackX key
            let y = unpackY key
            let mutable ownCnt = 0
            let mutable ownNbr = 0L
            let mutable distinct = 0
            for i = 0 to offsets.Length - 1 do
                let dx, dy = offsets.[i]
                let nk = packXY (x + dx) (y + dy)
                let mutable nOwner = -1
                if ledger.Owners.TryGetValue(nk, &nOwner) then
                    if nOwner = ownerIdx then
                        ownCnt <- ownCnt + 1
                        ownNbr <- nk
                    else
                        let mutable found = -1
                        let mutable j = 0
                        while j < distinct && found = -1 do
                            if neighborIds.[j] = nOwner then found <- j
                            j <- j + 1
                        if found >= 0 then
                            neighborCnts.[found] <- neighborCnts.[found] + 1
                        else
                            neighborIds.[distinct] <- nOwner
                            neighborCnts.[distinct] <- 1
                            distinct <- distinct + 1
            let mutable bestIdx = -1
            let mutable bestCnt = 0
            let mutable totalOtherCnt = 0
            for j = 0 to distinct - 1 do
                totalOtherCnt <- totalOtherCnt + neighborCnts.[j]
                if neighborCnts.[j] > bestCnt || (neighborCnts.[j] = bestCnt && (bestIdx = -1 || neighborIds.[j] < bestIdx)) then
                    bestCnt <- neighborCnts.[j]
                    bestIdx <- neighborIds.[j]
            ownCnt, ownNbr, bestIdx, bestCnt, totalOtherCnt

        let tryMajorityTransfer (fromIdx: int) (key: int64) : bool =
            let fromBucket = ledger.Buckets.[fromIdx]
            if fromBucket.Count <= 1 then
                false
            else
                let ownCnt, ownNbr, toIdx, toCnt, totalOtherCnt = classifyCell fromIdx key
                let canTransfer =
                    toIdx >= 0 &&
                    totalOtherCnt > ownCnt &&
                    (toCnt > ownCnt || (toCnt = ownCnt && toIdx < fromIdx)) &&
                    ledger.Buckets.[toIdx].Count < overgrowCap targets.[toIdx] &&
                    (ownCnt <= 1 ||
                     fromBucket.Count > targets.[fromIdx] ||
                     float fromBucket.Count / float (max 1 targets.[fromIdx]) > float ledger.Buckets.[toIdx].Count / float (max 1 targets.[toIdx]))
                if canTransfer then
                    if key = ledger.Bases.[fromIdx] then
                        if ownCnt = 1 && toCnt >= 3 then
                            let oldBase = ledger.Bases.[fromIdx]
                            ledger.Bases.[fromIdx] <- ownNbr
                            if transferLedgerCell offsets ledger fromIdx toIdx key then
                                true
                            else
                                ledger.Bases.[fromIdx] <- oldBase
                                false
                        else
                            false
                    else
                        transferLedgerCell offsets ledger fromIdx toIdx key
                else
                    false

        let snapshotBuf = ResizeArray<int64>()
        let runPass () =
            [| 0 .. ledger.Buckets.Length - 1 |]
            |> Array.fold (fun changed idx ->
                snapshotBuf.Clear()
                snapshotBuf.AddRange(ledger.Buckets.[idx])
                snapshotBuf.Sort()
                let rec scan i moved =
                    if i >= snapshotBuf.Count then
                        moved
                    else
                        let nextMoved = if tryMajorityTransfer idx snapshotBuf.[i] then true else moved
                        scan (i + 1) nextMoved
                let movedInRoom = scan 0 false
                changed || movedInRoom) false

        let rec pass (passesLeft: int) (everMoved: bool) =
            if passesLeft <= 0 then
                everMoved
            else
                if runPass () then
                    pass (passesLeft - 1) true
                else
                    everMoved

        pass maxPasses false

    let private fillEnclosedGaps (offsets: (int * int)[]) (hostSet: HashSet<int64>) (ledger: SpatialLedger) (targets: int[]) (maxPasses: int) : bool =
        let checkedFree = HashSet<int64>()
        let neighborIds = Array.zeroCreate<int> 6
        let neighborCnts = Array.zeroCreate<int> 6
        let toClaim = ResizeArray<int64 * int>()

        let tryPickOwner (nk: int64) =
            let x = unpackX nk
            let y = unpackY nk
            let mutable ownedCnt = 0
            let mutable occCnt = 0
            let mutable distinct = 0
            for i = 0 to offsets.Length - 1 do
                let dx, dy = offsets.[i]
                let adj = packXY (x + dx) (y + dy)
                let mutable nOwner = -1
                if ledger.Owners.TryGetValue(adj, &nOwner) then
                    ownedCnt <- ownedCnt + 1
                    let mutable found = -1
                    let mutable j = 0
                    while j < distinct && found = -1 do
                        if neighborIds.[j] = nOwner then found <- j
                        j <- j + 1
                    if found >= 0 then
                        neighborCnts.[found] <- neighborCnts.[found] + 1
                    else
                        neighborIds.[distinct] <- nOwner
                        neighborCnts.[distinct] <- 1
                        distinct <- distinct + 1
                elif ledger.OccSet.Contains(adj) || hostSet.Contains(adj) then
                    occCnt <- occCnt + 1

            if ownedCnt >= 4 || (ownedCnt >= 3 && ownedCnt + occCnt >= 5) then
                let mutable bestIdx = neighborIds.[0]
                let mutable bestCnt = neighborCnts.[0]
                let mutable bestRatio = float (ledgerCellCount ledger bestIdx) / float (max 1 targets.[bestIdx])
                for j = 1 to distinct - 1 do
                    let idx = neighborIds.[j]
                    let cnt = neighborCnts.[j]
                    let ratio = float (ledgerCellCount ledger idx) / float (max 1 targets.[idx])
                    if cnt > bestCnt || (cnt = bestCnt && (ratio < bestRatio || (ratio = bestRatio && idx < bestIdx))) then
                        bestIdx <- idx
                        bestCnt <- cnt
                        bestRatio <- ratio
                bestIdx
            else
                -1

        let rec pass (passesLeft: int) (everFilled: bool) =
            if passesLeft <= 0 then
                everFilled
            else
                checkedFree.Clear()
                toClaim.Clear()
                for kv in ledger.Owners do
                    let k = kv.Key
                    let x = unpackX k
                    let y = unpackY k
                    for i = 0 to offsets.Length - 1 do
                        let dx, dy = offsets.[i]
                        let nk = packXY (x + dx) (y + dy)
                        if isCellFreeInLedger ledger hostSet nk && checkedFree.Add(nk) then
                            let owner = tryPickOwner nk
                            if owner >= 0 then
                                toClaim.Add(nk, owner)
                if toClaim.Count = 0 then
                    everFilled
                else
                    for i = 0 to toClaim.Count - 1 do
                        let nk, owner = toClaim.[i]
                        claimLedgerCell ledger owner nk |> ignore
                    pass (passesLeft - 1) true

        pass maxPasses false

    /// Deterministic, exact-area-preserving pairwise boundary swap pass inspired by the
    /// Hamming-weight-preserving XY mixer in Hyquan (UnboundCoxel.qs).
    /// Swaps a frontier cell of room `i` with a frontier cell of adjacent room `j` only when:
    ///   1. Total intra-room shared edges strictly increases (better compactness),
    ///   2. Both rooms remain internally connected, and
    ///   3. All previously adjacent parent-child TreeLinks remain adjacent.
    let private xySwapCompactifyLedger (offsets: (int * int)[]) (ledger: SpatialLedger) (maxPasses: int) : bool =
        let n = ledger.Buckets.Length
        let countOwnerNbrs (ownerIdx: int) (key: int64) =
            let x = unpackX key
            let y = unpackY key
            let bucket = ledger.Buckets.[ownerIdx]
            let mutable cnt = 0
            for i = 0 to offsets.Length - 1 do
                let dx, dy = offsets.[i]
                if bucket.Contains(packXY (x + dx) (y + dy)) then
                    cnt <- cnt + 1
            cnt

        let areKeysAdjacent (a: int64) (b: int64) =
            let ax = unpackX a
            let ay = unpackY a
            let bx = unpackX b
            let by = unpackY b
            let mutable adj = false
            let mutable i = 0
            while not adj && i < offsets.Length do
                let dx, dy = offsets.[i]
                if ax + dx = bx && ay + dy = by then
                    adj <- true
                i <- i + 1
            adj

        let collectFrontier (fromIdx: int) (toIdx: int) (out: ResizeArray<int64>) =
            out.Clear()
            let fromBucket = ledger.Buckets.[fromIdx]
            let toBucket = ledger.Buckets.[toIdx]
            let fromBase = ledger.Bases.[fromIdx]
            for k in fromBucket do
                if k <> fromBase then
                    let x = unpackX k
                    let y = unpackY k
                    let mutable touches = false
                    let mutable d = 0
                    while not touches && d < offsets.Length do
                        let dx, dy = offsets.[d]
                        if toBucket.Contains(packXY (x + dx) (y + dy)) then
                            touches <- true
                        d <- d + 1
                    if touches then
                        out.Add(k)
            out.Sort()

        let bucketHasExterior (bucket: HashSet<int64>) =
            let mutable exposed = false
            let mutable e = bucket.GetEnumerator()
            while not exposed && e.MoveNext() do
                let k = e.Current
                let x = unpackX k
                let y = unpackY k
                let mutable d = 0
                while not exposed && d < offsets.Length do
                    let dx, dy = offsets.[d]
                    if not (ledger.Owners.ContainsKey(packXY (x + dx) (y + dy))) then
                        exposed <- true
                    d <- d + 1
            exposed

        let trySwapPair (i: int) (j: int) (ki: int64) (kj: int64) : bool =
            let bi = ledger.Buckets.[i]
            let bj = ledger.Buckets.[j]
            let ownIi = countOwnerNbrs i ki
            let ownIj = countOwnerNbrs j ki
            let ownJi = countOwnerNbrs i kj
            let ownJj = countOwnerNbrs j kj
            let crossPenalty = if areKeysAdjacent ki kj then 2 else 0
            let delta = (ownJi + ownIj) - (ownIi + ownJj) - crossPenalty
            if delta <= 0 then
                false
            else
                let iWasExposed = bucketHasExterior bi
                let jWasExposed = bucketHasExterior bj
                // Snapshot currently adjacent TreeLinks touching i or j
                let linkedPairs = ResizeArray<int * int>()
                let snapshotLinks a =
                    let links = ledger.TreeLinks.[a]
                    for t = 0 to links.Length - 1 do
                        let b = links.[t]
                        let pA, pB = if a < b then a, b else b, a
                        if not (linkedPairs.Contains(pA, pB)) && bucketsAdjacent offsets ledger.Buckets.[pA] ledger.Buckets.[pB] then
                            linkedPairs.Add(pA, pB)
                snapshotLinks i
                snapshotLinks j

                // Tentative swap
                bi.Remove(ki) |> ignore
                bj.Remove(kj) |> ignore
                bi.Add(kj) |> ignore
                bj.Add(ki) |> ignore
                ledger.Owners.[ki] <- j
                ledger.Owners.[kj] <- i

                let exposureOk =
                    (not iWasExposed || bucketHasExterior bi) &&
                    (not jWasExposed || bucketHasExterior bj)
                let connOk =
                    exposureOk &&
                    isConnectedSet offsets ledger.Bases.[i] bi &&
                    isConnectedSet offsets ledger.Bases.[j] bj
                let mutable linksOk = connOk
                let mutable li = 0
                while linksOk && li < linkedPairs.Count do
                    let pA, pB = linkedPairs.[li]
                    if not (bucketsAdjacent offsets ledger.Buckets.[pA] ledger.Buckets.[pB]) then
                        linksOk <- false
                    li <- li + 1

                if linksOk then
                    true
                else
                    // Roll back swap to preserve connectivity and parent-child invariants
                    bi.Remove(kj) |> ignore
                    bj.Remove(ki) |> ignore
                    bi.Add(ki) |> ignore
                    bj.Add(kj) |> ignore
                    ledger.Owners.[ki] <- i
                    ledger.Owners.[kj] <- j
                    false

        let frontierI = ResizeArray<int64>()
        let frontierJ = ResizeArray<int64>()
        let rec runPass (passesLeft: int) (everSwapped: bool) =
            if passesLeft <= 0 then
                everSwapped
            else
                let mutable swappedInPass = false
                for i = 0 to n - 2 do
                    if ledger.Buckets.[i].Count > 1 then
                        for j = i + 1 to n - 1 do
                            if ledger.Buckets.[j].Count > 1 && bucketsAdjacent offsets ledger.Buckets.[i] ledger.Buckets.[j] then
                                collectFrontier i j frontierI
                                collectFrontier j i frontierJ
                                let limitI = min frontierI.Count 12
                                let limitJ = min frontierJ.Count 12
                                let mutable a = 0
                                let mutable pairMoved = false
                                while a < limitI && not pairMoved do
                                    let ki = frontierI.[a]
                                    let mutable b = 0
                                    while b < limitJ && not pairMoved do
                                        let kj = frontierJ.[b]
                                        if trySwapPair i j ki kj then
                                            pairMoved <- true
                                            swappedInPass <- true
                                        b <- b + 1
                                    a <- a + 1
                if swappedInPass then
                    runPass (passesLeft - 1) true
                else
                    everSwapped

        runPass maxPasses false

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
        let offsets = neighborOffsets sqn
        let deduplicateOwnership (input: Cxl[]) =
            let seen = HashSet<int64>()
            input
            |> Array.map (fun cxl ->
                let (_, _, elv) = hxlCrd cxl.Base
                let baseKey = packHxl cxl.Base
                let uniqueHxls =
                    cxl.Hxls
                    |> Array.filter (fun h -> seen.Add(packHxl h))
                let finalHxls =
                    match Array.isEmpty uniqueHxls with
                    | true ->
                        match cxl.Base <> identity elv && seen.Add(baseKey) with
                        | true -> [| cxl.Base |]
                        | false -> [||]
                    | false -> uniqueHxls
                let newBase =
                    match finalHxls |> Array.tryFind (fun h -> packHxl h = baseKey) with
                    | Some h -> h
                    | None ->
                        match Array.tryHead finalHxls with
                        | Some h -> h
                        | None -> identity elv
                { cxl with Base = newBase; Hxls = finalHxls })

        let deduped = deduplicateOwnership cxls
        match Array.forall (isConnected sqn) deduped with
        | true -> deduped
        | false ->
            let componentsOf (cxl: Cxl) =
                let allSet = HashSet<int64>(cxl.Hxls.Length + 1)
                allSet.Add(packHxl cxl.Base) |> ignore
                cxl.Hxls |> Array.iter (fun h -> allSet.Add(packHxl h) |> ignore)
                let remaining = HashSet<int64>(allSet)

                let rec split (acc: HashSet<int64> list) =
                    match remaining.Count = 0 with
                    | true -> acc
                    | false ->
                        let seed = Seq.head remaining
                        let comp = bfsReachable offsets allSet seed None
                        remaining.ExceptWith(comp)
                        split (comp :: acc)

                split []
                |> List.sortByDescending (fun c -> c.Count)

            let keepMain, orphans =
                deduped
                |> Array.map (fun cxl ->
                    let (_, _, elv) = hxlCrd cxl.Base
                    match isConnected sqn cxl with
                    | true -> cxl, [||]
                    | false ->
                        match componentsOf cxl with
                        | [] -> cxl, [||]
                        | mainComp :: rest ->
                            let mainArr = mainComp |> Seq.map (unpackAV elv) |> Seq.toArray
                            let keptHxls = cxl.Hxls |> Array.filter (fun h -> mainComp.Contains(packHxl h))
                            let finalHxls =
                                match Array.isEmpty keptHxls with
                                | true -> mainArr
                                | false -> keptHxls
                            let baseKey = packHxl cxl.Base
                            let newBase =
                                match finalHxls |> Array.tryFind (fun h -> packHxl h = baseKey) with
                                | Some h -> h
                                | None -> finalHxls.[0]
                            let orphanCells = rest |> List.toArray |> Array.collect (fun s -> s |> Seq.map (unpackAV elv) |> Seq.toArray)
                            { cxl with Base = newBase; Hxls = finalHxls }, orphanCells)
                |> Array.unzip

            let allOrphans = orphans |> Array.concat
            let absorb (state: Cxl[]) (cell: Hxl) =
                let (_, _, elv) = hxlCrd cell
                let cellKey = packHxl cell
                let x = unpackX cellKey
                let y = unpackY cellKey
                let nbrs = HashSet<int64>(offsets |> Array.map (fun (dx, dy) -> packXY (x + dx) (y + dy)))
                let targetIdx =
                    state
                    |> Array.tryFindIndex (fun c ->
                        nbrs.Contains(packHxl c.Base) || (c.Hxls |> Array.exists (fun h -> nbrs.Contains(packHxl h))))
                match targetIdx with
                | None -> state
                | Some idx ->
                    let cellAv = unpackAV elv cellKey
                    state
                    |> Array.mapi (fun i c ->
                        match i = idx with
                        | true -> { c with Hxls = Array.append c.Hxls [| cellAv |] }
                        | false -> c)

            allOrphans |> Array.fold absorb keepMain

    let private runRebalanceCycles (offsets: (int * int)[]) (hostSet: HashSet<int64>) (ledger: SpatialLedger) (targets: int[]) (ratioMode: bool) (maxRebalanceSteps: int) (cycles: int) =
        let rec cycle (cyclesLeft: int) =
            if cyclesLeft > 0 then
                growLedgerToBudget offsets hostSet ledger targets false
                rebalanceLedger offsets ledger targets ratioMode maxRebalanceSteps
                if ratioMode then
                    chainRebalanceLedger offsets ledger targets (max 32 (targets.Length * 4))
                let deficitTotal =
                    [| 0 .. targets.Length - 1 |]
                    |> Array.sumBy (fun i -> max 0 (targets.[i] - ledgerCellCount ledger i))
                if deficitTotal > 0 then
                    pullFreeSpaceToDeficits offsets hostSet ledger targets ratioMode deficitTotal |> ignore
                growLedgerToBudget offsets hostSet ledger targets false
                cycle (cyclesLeft - 1)
        cycle cycles

    /// Deterministic post-rebalance trim: releases excess cells from rooms that exceed
    /// overgrowCap (target + max 1, round(15%)) while preserving internal connectivity,
    /// base cells, and all currently satisfied TreeLinks parent-child adjacencies.
    let private trimExcessToCap (offsets: (int * int)[]) (ledger: SpatialLedger) (targets: int[]) : bool =
        let mutable anyTrimmed = false
        let candBuf = ResizeArray<int64 * int>()
        for i = 0 to targets.Length - 1 do
            let cap = overgrowCap targets.[i]
            let bucket = ledger.Buckets.[i]
            let baseKey = ledger.Bases.[i]
            let links = ledger.TreeLinks.[i]
            let mutable keepGoing = bucket.Count > cap
            while keepGoing && bucket.Count > cap do
                candBuf.Clear()
                for k in bucket do
                    if k <> baseKey then
                        let x = unpackX k
                        let y = unpackY k
                        let mutable ownNbrs = 0
                        for d = 0 to offsets.Length - 1 do
                            let dx, dy = offsets.[d]
                            if bucket.Contains(packXY (x + dx) (y + dy)) then
                                ownNbrs <- ownNbrs + 1
                        candBuf.Add(k, ownNbrs)
                // Prefer removing peripheral cells (fewest own neighbors) to trim protrusions/tails first.
                candBuf.Sort(fun (k1, n1) (k2, n2) ->
                    let c = compare n1 n2
                    if c <> 0 then c else compare k1 k2)
                let mutable removed = false
                let mutable ci = 0
                while not removed && ci < candBuf.Count do
                    let k, ownNbrs = candBuf.[ci]
                    ci <- ci + 1
                    let connSafe = ownNbrs <= 1 || isConnectedWithout offsets baseKey bucket k
                    if connSafe then
                        let mutable linkSafe = true
                        if links.Length > 0 then
                            let x = unpackX k
                            let y = unpackY k
                            let wasTouching = ResizeArray<int>()
                            for li = 0 to links.Length - 1 do
                                let other = links.[li]
                                let otherBucket = ledger.Buckets.[other]
                                let mutable adjKey = false
                                let mutable d = 0
                                while not adjKey && d < offsets.Length do
                                    let dx, dy = offsets.[d]
                                    if otherBucket.Contains(packXY (x + dx) (y + dy)) then
                                        adjKey <- true
                                    d <- d + 1
                                if adjKey then
                                    wasTouching.Add(other)
                            if wasTouching.Count > 0 then
                                bucket.Remove(k) |> ignore
                                ledger.Owners.Remove(k) |> ignore
                                let mutable wi = 0
                                while linkSafe && wi < wasTouching.Count do
                                    if not (bucketsAdjacent offsets bucket ledger.Buckets.[wasTouching.[wi]]) then
                                        linkSafe <- false
                                    wi <- wi + 1
                                if not linkSafe then
                                    bucket.Add(k) |> ignore
                                    ledger.Owners.[k] <- i
                                else
                                    removed <- true
                            else
                                bucket.Remove(k) |> ignore
                                ledger.Owners.Remove(k) |> ignore
                                removed <- true
                        else
                            bucket.Remove(k) |> ignore
                            ledger.Owners.Remove(k) |> ignore
                            removed <- true
                if removed then
                    anyTrimmed <- true
                else
                    keepGoing <- false
        anyTrimmed

    let private normalizeCxls (offsets: (int * int)[]) (elv: int) (allOccKeys: HashSet<int64>) (cxls: Cxl[]) : Cxl[] =
        cxls
        |> Array.map (fun x ->
            let h2 = hxlChkKeys offsets elv allOccKeys x.Hxls
            let baseKey = packHxl x.Base
            let b2 =
                match h2 |> Array.tryFind (fun h -> packHxl h = baseKey) with
                | Some h -> h
                | None ->
                    match Array.tryHead h2 with
                    | Some h -> h
                    | None -> x.Base
            { x with Hxls = h2; Base = b2 })

    /// <summary>
    /// Optimizes a synthesized parent-children branch by repairing starved children,
    /// proportionally rebalancing cell counts, enforcing single-owner contiguity, and updating <paramref name="occSet"/>.
    /// </summary>
    let optimizeBranchWithKeys (sqn : Sqn) (elv : int) (initialHost : Cxl) (rawChildren : Cxl[]) (tre : (Prp*Prp*Prp)[]) (occSet : HashSet<int64>) =
        let offsets = neighborOffsets sqn
        let cnt = (Array.length tre) - 1
        let desiredHostCount = int (prpVlu (let (_, c, _) = tre.[0] in c))
        let desiredChildCounts = Array.tail tre |> Array.map (fun (_, c, _) -> max 1 (int (prpVlu c)))
        let desiredChildrenTotal = desiredChildCounts |> Array.sum

        let hostExtra = max 0 (initialHost.Hxls.Length - desiredHostCount)
        let hasMissingOrEmpty =
            rawChildren.Length < cnt ||
            (rawChildren |> Array.exists (fun c -> Array.isEmpty c.Hxls))

        let updatedBsCx, repaired =
            match hasMissingOrEmpty with
            | false -> initialHost, rawChildren
            | true ->
                let preTargets = computeProportionalTargets desiredChildCounts (max cnt (desiredChildrenTotal - hostExtra))
                let adjustedTre =
                    tre
                    |> Array.mapi (fun i (r, c, l) ->
                        match i = 0 with
                        | true -> (r, c, l)
                        | false -> (r, Count preTargets.[i - 1], l))
                repairMissingChildren sqn offsets elv initialHost rawChildren adjustedTre occSet

        let actualChildrenTotal = repaired |> Array.sumBy (fun c -> c.Hxls.Length)
        let postTargets = computeProportionalTargets desiredChildCounts (max actualChildrenTotal (desiredChildrenTotal - hostExtra))

        let allTargetsMet =
            repaired.Length = desiredChildCounts.Length &&
            (repaired |> Array.mapi (fun i c -> c.Hxls.Length >= postTargets.[i]) |> Array.forall id) &&
            isConnected sqn updatedBsCx &&
            (repaired |> Array.forall (isConnected sqn))

        let verifiedHost, verifiedChildren =
            match allTargetsMet with
            | true -> updatedBsCx, repaired
            | false ->
                let balanced =
                    match repaired.Length = desiredChildCounts.Length with
                    | false -> repaired
                    | true ->
                        let hostSet = HashSet<int64>(updatedBsCx.Hxls.Length + 1)
                        hostSet.Add(packHxl updatedBsCx.Base) |> ignore
                        updatedBsCx.Hxls |> Array.iter (fun h -> hostSet.Add(packHxl h) |> ignore)
                        let ledger = ledgerOfCxls occSet repaired
                        runRebalanceCycles offsets hostSet ledger postTargets false (repaired.Length * 3) 2
                        ledgerToCxls elv repaired ledger

                let chOcKeys = HashSet<int64>(occSet)
                chOcKeys.Add(packHxl updatedBsCx.Base) |> ignore
                updatedBsCx.Hxls |> Array.iter (fun h -> chOcKeys.Add(packHxl h) |> ignore)
                balanced |> Array.iter (fun cx ->
                    chOcKeys.Add(packHxl cx.Base) |> ignore
                    cx.Hxls |> Array.iter (fun h -> chOcKeys.Add(packHxl h) |> ignore))

                let finalCxc = normalizeCxls offsets elv chOcKeys balanced
                let allBranch = Array.append [| updatedBsCx |] finalCxc
                let verifiedAll =
                    match Array.forall (isConnected sqn) allBranch with
                    | true -> allBranch
                    | false -> ensureContiguous sqn allBranch
                verifiedAll.[0], Array.tail verifiedAll

        occSet.Add(packHxl verifiedHost.Base) |> ignore
        verifiedHost.Hxls |> Array.iter (fun h -> occSet.Add(packHxl h) |> ignore)
        verifiedChildren |> Array.iter (fun cx ->
            occSet.Add(packHxl cx.Base) |> ignore
            cx.Hxls |> Array.iter (fun h -> occSet.Add(packHxl h) |> ignore))

        verifiedHost, verifiedChildren

    /// <summary>
    /// Optimizes a synthesized parent-children branch and returns the updated occupied hexels.
    /// </summary>
    /// <example>
    /// <code>
    /// let sqn = Hexel.Sqn.VRCWEE
    /// let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
    /// let parentCxl = (Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 4, Coxel.Label "Living") |] [||]).[0]
    /// let branch = [| (Coxel.Refid "1", Coxel.Count 4, Coxel.Label "Living"); (Coxel.Refid "1.1", Coxel.Count 2, Coxel.Label "Balcony") |]
    /// let rawHost, rawChildren, _ = Coxel.coxelChildren sqn 0 parentCxl branch [||]
    /// let updatedParent, children, newOcc = Opxel.optimizeBranch sqn 0 rawHost rawChildren branch [||]
    /// </code>
    /// </example>
    let optimizeBranch (sqn : Sqn) (elv : int) (initialHost : Cxl) (rawChildren : Cxl[]) (tre : (Prp*Prp*Prp)[]) (occ : Hxl[]) =
        let occSet = hxlKeySet occ
        let verifiedHost, verifiedChildren = optimizeBranchWithKeys sqn elv initialHost rawChildren tre occSet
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
    /// High-performance variant of <see cref="redistributeLayout"/> accepting a pre-built <c>HashSet&lt;int64&gt;</c>
    /// of obstacle/boundary keys.
    /// </summary>
    let redistributeLayoutWithKeys (sqn: Sqn) (elv: int) (occSet: HashSet<int64>) (cxls: Cxl[]) : Cxl[] =
        match cxls.Length <= 1 with
        | true -> cxls
        | false ->
            let targets = cxls |> Array.map (fun c -> max 1 (int (prpVlu c.Size)))
            let totalTarget = Array.sum targets
            let actualTotal = cxls |> Array.sumBy (fun c -> c.Hxls.Length)
            let allBalanced = actualTotal >= totalTarget && Array.forall2 (fun c t -> c.Hxls.Length >= t) cxls targets
            let offsets = neighborOffsets sqn
            let emptyHost = HashSet<int64>()
            let ledger = ledgerOfCxls occSet cxls
            let changed =
                match allBalanced with
                | true ->
                    let filled = fillEnclosedGaps offsets emptyHost ledger targets 3
                    let trimmed = trimExcessToCap offsets ledger targets
                    let compacted = compactifyLedger offsets occSet ledger targets 10
                    let swapped = xySwapCompactifyLedger offsets ledger 4
                    filled || trimmed || compacted || swapped
                | false ->
                    runRebalanceCycles offsets emptyHost ledger targets true (max (cxls.Length * 8) (ledgerTotalCount ledger / 16)) 2
                    fillEnclosedGaps offsets emptyHost ledger targets 3 |> ignore
                    trimExcessToCap offsets ledger targets |> ignore
                    compactifyLedger offsets occSet ledger targets 10 |> ignore
                    xySwapCompactifyLedger offsets ledger 4 |> ignore
                    true
            match changed with
            | false -> cxls
            | true ->
                let final = ledgerToCxls elv cxls ledger
                let allOccKeys = HashSet<int64>(occSet)
                final |> Array.iter (fun cx -> cx.Hxls |> Array.iter (fun h -> allOccKeys.Add(packHxl h) |> ignore))
                let normalized = normalizeCxls offsets elv allOccKeys final
                match Array.forall (isConnected sqn) normalized with
                | true -> normalized
                | false -> ensureContiguous sqn normalized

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
        redistributeLayoutWithKeys sqn elv (hxlKeySet occ) cxls

    /// <summary>
    /// Nudges or carves consolidated lightwells/courts for landlocked rooms while protecting elevated circulation rooms
    /// and sizing each court proportionally from the larger served room and <paramref name="heightAbove"/>.
    /// </summary>
    let internal applyAutoCourts (sqn: Sqn) (elv: int) (occSet: HashSet<int64>) (protectedRfids: Set<string>) (heightAbove: float) (cxls: Cxl[]) : Cxl[] * Hxl[] =
        match cxls.Length = 0 with
        | true -> cxls, [||]
        | false ->
            let offsets = neighborOffsets sqn
            let isProtected (rfid: string) =
                protectedRfids |> Set.exists (fun p -> rfid = p || rfid.EndsWith("." + p))
            let ledger = ledgerOfCxls occSet cxls

            let cellHasExterior (key: int64) =
                let x = unpackX key
                let y = unpackY key
                offsets |> Array.exists (fun (dx, dy) -> not (ledger.Owners.ContainsKey(packXY (x + dx) (y + dy))))

            let exposedCount (bucket: HashSet<int64>) =
                let mutable cnt = 0
                for k in bucket do
                    if cellHasExterior k then cnt <- cnt + 1
                cnt

            let isLandlocked idx =
                not (isProtected (prpVlu cxls.[idx].Rfid)) &&
                ledger.Buckets.[idx].Count > 0 &&
                exposedCount ledger.Buckets.[idx] = 0

            // Step A: Try 1-cell boundary nudge/swap from an adjacent room that has spare exposure
            for idx = 0 to cxls.Length - 1 do
                if isLandlocked idx then
                    let mutable nudged = false
                    let candidates = ResizeArray<int64 * int>()
                    for k in ledger.Buckets.[idx] do
                        let x = unpackX k
                        let y = unpackY k
                        for dx, dy in offsets do
                            let nk = packXY (x + dx) (y + dy)
                            let mutable donIdx = -1
                            if ledger.Owners.TryGetValue(nk, &donIdx) && donIdx <> idx then
                                if not (isProtected (prpVlu cxls.[donIdx].Rfid)) && ledger.Buckets.[donIdx].Count > 2 && cellHasExterior nk && exposedCount ledger.Buckets.[donIdx] > 1 then
                                    candidates.Add(nk, donIdx)
                    let mutable ci = 0
                    while ci < candidates.Count && not nudged do
                        let nk, donIdx = candidates.[ci]
                        ci <- ci + 1
                        if transferLedgerCell offsets ledger donIdx idx nk then
                            nudged <- true

            // Step B: Carve proportional lightwell/court voids for any remaining landlocked rooms
            // Prefer sharing/bridging into an existing carved court before opening a second court.
            let carvedSet = HashSet<int64>()
            let carveCell (k: int64) (owner: int) =
                ledger.Owners.Remove(k) |> ignore
                ledger.Buckets.[owner].Remove(k) |> ignore
                carvedSet.Add(k) |> ignore

            let canCarveSafely (owner: int) (k: int64) =
                let bucket = ledger.Buckets.[owner]
                if k = ledger.Bases.[owner] || bucket.Count <= 2 || not (isConnectedWithout offsets ledger.Bases.[owner] bucket k) then
                    false
                else
                    let links = ledger.TreeLinks.[owner]
                    if links.Length = 0 then
                        true
                    else
                        let x = unpackX k
                        let y = unpackY k
                        let wasTouching = ResizeArray<int>()
                        for t = 0 to links.Length - 1 do
                            let other = links.[t]
                            let otherBucket = ledger.Buckets.[other]
                            let mutable adj = false
                            let mutable d = 0
                            while not adj && d < offsets.Length do
                                let dx, dy = offsets.[d]
                                if otherBucket.Contains(packXY (x + dx) (y + dy)) then
                                    adj <- true
                                d <- d + 1
                            if adj then
                                wasTouching.Add(other)
                        if wasTouching.Count = 0 then
                            true
                        else
                            let mutable ok = true
                            let mutable wi = 0
                            while ok && wi < wasTouching.Count do
                                let otherBucket = ledger.Buckets.[wasTouching.[wi]]
                                let mutable foundEdge = false
                                let mutable e = bucket.GetEnumerator()
                                while not foundEdge && e.MoveNext() do
                                    let bk = e.Current
                                    if bk <> k then
                                        let bx = unpackX bk
                                        let by = unpackY bk
                                        let mutable d = 0
                                        while not foundEdge && d < offsets.Length do
                                            let dx, dy = offsets.[d]
                                            if otherBucket.Contains(packXY (bx + dx) (by + dy)) then
                                                foundEdge <- true
                                            d <- d + 1
                                if not foundEdge then
                                    ok <- false
                                wi <- wi + 1
                            ok

            let tryBridgeToExistingCourt (idx: int) =
                if carvedSet.Count = 0 then
                    false
                else
                    let mutable bridged = false
                    for k in ledger.Buckets.[idx] do
                        if not bridged then
                            let x = unpackX k
                            let y = unpackY k
                            for dx, dy in offsets do
                                if not bridged then
                                    let nk = packXY (x + dx) (y + dy)
                                    let mutable donIdx = -1
                                    if ledger.Owners.TryGetValue(nk, &donIdx) && donIdx <> idx then
                                        if not (isProtected (prpVlu cxls.[donIdx].Rfid)) && canCarveSafely donIdx nk then
                                            let nx = unpackX nk
                                            let ny = unpackY nk
                                            let touchesCarved =
                                                offsets |> Array.exists (fun (dx2, dy2) -> carvedSet.Contains(packXY (nx + dx2) (ny + dy2)))
                                            if touchesCarved then
                                                carveCell nk donIdx
                                                bridged <- true
                    bridged

            for idx = 0 to cxls.Length - 1 do
                if isLandlocked idx && not (tryBridgeToExistingCourt idx) then
                    let tryFindCarveSeed () =
                        let mutable bestKey = 0L
                        let mutable bestScore = -1
                        for k in ledger.Buckets.[idx] do
                            if canCarveSafely idx k then
                                    let x = unpackX k
                                    let y = unpackY k
                                    let mutable otherRooms = 0
                                    let mutable landlockedNbrs = 0
                                    for dx, dy in offsets do
                                        let nk = packXY (x + dx) (y + dy)
                                        let mutable nOwner = -1
                                        if ledger.Owners.TryGetValue(nk, &nOwner) && nOwner <> idx then
                                            otherRooms <- otherRooms + 1
                                            if isLandlocked nOwner then
                                                landlockedNbrs <- landlockedNbrs + 1
                                    let score = landlockedNbrs * 10 + otherRooms
                                    if score > bestScore then
                                        bestScore <- score
                                        bestKey <- k
                        if bestScore >= 0 then Some bestKey else None

                    match tryFindCarveSeed () with
                    | None -> ()
                    | Some seedKey ->
                        let localCarved = ResizeArray<int64>()
                        let mutable maxServedCells = ledger.Buckets.[idx].Count
                        let updateMaxServed (ck: int64) =
                            let cx = unpackX ck
                            let cy = unpackY ck
                            for dx, dy in offsets do
                                let mutable nOwner = -1
                                if ledger.Owners.TryGetValue(packXY (cx + dx) (cy + dy), &nOwner) then
                                    if ledger.Buckets.[nOwner].Count > maxServedCells then
                                        maxServedCells <- ledger.Buckets.[nOwner].Count

                        carveCell seedKey idx
                        localCarved.Add(seedKey)
                        updateMaxServed seedKey

                        let totalLevelCells = max 1 (ledger.Owners.Count + carvedSet.Count)
                        let s = max 1.0 (heightAbove / 3.0)
                        let minCells = max 1 (int (System.Math.Round(s * s)))
                        let rawCells = max minCells (int (System.Math.Round(0.12 * float maxServedCells * sqrt s)))
                        let maxCells = max 1 (min (maxServedCells / 3) (totalLevelCells / 10))
                        let targetCourt = min rawCells maxCells

                        // Max-cut courtyard growth inspired by Hyquan's antiferromagnetic ApplyCourtyardCutCost:
                        // score each adjacent candidate by net daylighting cut edges (solidNbrs - courtNbrs)
                        // plus bonuses for serving other rooms and landlocked rooms, breaking ties deterministically.
                        let mutable growing = true
                        while localCarved.Count < targetCourt && growing do
                            growing <- false
                            let mutable nextCand = 0L
                            let mutable nextOwner = -1
                            let mutable bestGain = System.Int32.MinValue
                            let mutable found = false
                            for li = 0 to localCarved.Count - 1 do
                                let ck = localCarved.[li]
                                let cx = unpackX ck
                                let cy = unpackY ck
                                for oi = 0 to offsets.Length - 1 do
                                    let dx, dy = offsets.[oi]
                                    let nk = packXY (cx + dx) (cy + dy)
                                    let mutable owner = -1
                                    if ledger.Owners.TryGetValue(nk, &owner) && owner = idx then
                                        if canCarveSafely owner nk then
                                            let nx = unpackX nk
                                            let ny = unpackY nk
                                            let mutable solidNbrs = 0
                                            let mutable courtNbrs = 0
                                            let mutable otherNbrs = 0
                                            let mutable landlockedNbrs = 0
                                            for d2 = 0 to offsets.Length - 1 do
                                                let dx2, dy2 = offsets.[d2]
                                                let adj = packXY (nx + dx2) (ny + dy2)
                                                let mutable nOwner = -1
                                                if carvedSet.Contains(adj) then
                                                    courtNbrs <- courtNbrs + 1
                                                elif ledger.Owners.TryGetValue(adj, &nOwner) then
                                                    solidNbrs <- solidNbrs + 1
                                                    if nOwner <> idx then
                                                        otherNbrs <- otherNbrs + 1
                                                        if isLandlocked nOwner then
                                                            landlockedNbrs <- landlockedNbrs + 1
                                            let gain = (solidNbrs - courtNbrs) + otherNbrs * 2 + landlockedNbrs * 10
                                            if not found || gain > bestGain || (gain = bestGain && nk < nextCand) then
                                                bestGain <- gain
                                                nextCand <- nk
                                                nextOwner <- owner
                                                found <- true
                            if found then
                                carveCell nextCand nextOwner
                                localCarved.Add(nextCand)
                                updateMaxServed nextCand
                                growing <- true

            if carvedSet.Count = 0 then
                let res = ledgerToCxls elv cxls ledger
                let allOccKeys = HashSet<int64>(occSet)
                res |> Array.iter (fun cx -> cx.Hxls |> Array.iter (fun h -> allOccKeys.Add(packHxl h) |> ignore))
                normalizeCxls offsets elv allOccKeys res, [||]
            else
                let carvedHxls = carvedSet |> Seq.map (unpackAV elv) |> Seq.toArray
                let res = ledgerToCxls elv cxls ledger
                let allOccKeys = HashSet<int64>(occSet)
                allOccKeys.UnionWith(carvedSet)
                res |> Array.iter (fun cx -> cx.Hxls |> Array.iter (fun h -> allOccKeys.Add(packHxl h) |> ignore))
                let normalized = normalizeCxls offsets elv allOccKeys res
                let verified =
                    match Array.forall (isConnected sqn) normalized with
                    | true -> normalized
                    | false -> ensureContiguous sqn normalized
                verified, carvedHxls

    // --- 5. Joint Base-Selection Optimizer (Simulated Annealing) ---

    /// <summary>
    /// Options controlling simulated-annealing joint base-seed selection in <see cref="optimizeChildBases"/>.
    /// </summary>
    type BaseSelectionOptions = {
        /// <summary>Maximum number of candidate seed-vector evaluations.</summary>
        MaxEvaluations: int
        /// <summary>Required sibling adjacency pairs as 0-based indices into the generated children array.</summary>
        RequiredAdjacencies: (int * int)[]
        /// <summary>
        /// Optional custom layout-quality scorer <c>(host, children) -&gt; score</c> (0..100 scale recommended,
        /// e.g. forwarding to <c>Mexel.scoreLayout</c>). When <c>None</c>, a fast built-in area, compactness,
        /// and exposure heuristic is used.
        /// </summary>
        ScoreFn: (Cxl -> Cxl[] -> float) option
        /// <summary>Initial simulated annealing temperature.</summary>
        InitialTemperature: float
        /// <summary>Geometric cooling factor applied after each evaluation step.</summary>
        CoolingRate: float
        /// <summary>Deterministic PRNG seed for reproducible search.</summary>
        Seed: int
    }

    /// <summary>
    /// Default options for <see cref="optimizeChildBases"/> (80 evaluations, no extra sibling adjacency constraints,
    /// built-in lightweight quality heuristic).
    /// </summary>
    let defaultBaseSelectionOptions : BaseSelectionOptions = {
        MaxEvaluations = 80
        RequiredAdjacencies = [||]
        ScoreFn = None
        InitialTemperature = 15.0
        CoolingRate = 0.94
        Seed = 42
    }

    /// <summary>
    /// Result of running <see cref="optimizeChildBases"/> over parent-boundary candidate seeds.
    /// </summary>
    type BaseSelectionResult = {
        /// <summary>Updated parent host Coxel.</summary>
        Host: Cxl
        /// <summary>Synthesized child Coxels grown from <see cref="SelectedBases"/>.</summary>
        Children: Cxl[]
        /// <summary>Best parent-boundary base seeds discovered (aligned with child specs).</summary>
        SelectedBases: Hxl[]
        /// <summary>Number of requested sibling adjacency pairs physically realized.</summary>
        RequiredAdjacenciesMet: int
        /// <summary>Total number of requested sibling adjacency pairs.</summary>
        RequiredAdjacenciesTotal: int
        /// <summary>Total child hexels created across all children.</summary>
        TotalChildCells: int
        /// <summary>Total target child hexels requested in the branch specification.</summary>
        TotalTargetChildCells: int
        /// <summary>Quality score (from <c>ScoreFn</c> when provided, or built-in heuristic).</summary>
        QualityScore: float
        /// <summary>Scalar objective maximized by simulated annealing.</summary>
        Objective: float
        /// <summary>Number of candidate seed-vectors evaluated.</summary>
        Evaluations: int
    }

    let defaultQualityHeuristic (sqn: Sqn) (host: Cxl) (children: Cxl[]) (targets: int[]) : float =
        let offsets = neighborOffsets sqn
        let allRooms = Array.append [| host |] children
        let allKeys = HashSet<int64>()
        for r in allRooms do
            for h in r.Hxls do
                allKeys.Add(packHxl h) |> ignore
        let totalCells = allKeys.Count
        let totalPerim =
            let mutable p = 0
            for k in allKeys do
                let x = unpackX k
                let y = unpackY k
                for dx, dy in offsets do
                    if not (allKeys.Contains(packXY (x + dx) (y + dy))) then
                        p <- p + 1
            p
        let compactness =
            if totalPerim = 0 then 0.0
            else min 100.0 (((4.0 * System.Math.PI * float totalCells) / float (totalPerim * totalPerim)) / 0.75 * 100.0)
        let exposedRooms =
            children
            |> Array.filter (fun c ->
                c.Hxls |> Array.exists (fun h ->
                    let x, y, _ = hxlCrd h
                    offsets |> Array.exists (fun (dx, dy) -> not (allKeys.Contains(packXY (x + dx) (y + dy))))))
            |> Array.length
        let exposurePct =
            if children.Length = 0 then 100.0
            else (float exposedRooms / float children.Length) * 100.0
        let areaFit =
            if children.Length = 0 then 100.0
            else
                children
                |> Array.mapi (fun i c ->
                    let t = if i < targets.Length then max 1 targets.[i] else 1
                    min 1.0 (float c.Hxls.Length / float t))
                |> Array.average
                |> fun r -> r * 100.0
        areaFit * 0.30 + compactness * 0.25 + exposurePct * 0.45

    /// <summary>
    /// Runs simulated annealing over parent-boundary base seeds (from <see cref="Coxel.hostBoundaryCells"/>)
    /// to jointly place child Coxels, maximizing completeness, target cell fulfillment, required sibling adjacencies,
    /// and an optional quality scoring function (<see cref="BaseSelectionOptions.ScoreFn"/>).
    /// </summary>
    /// <param name="sqn">Traversal sequence defining lattice adjacency.</param>
    /// <param name="elv">Elevation layer.</param>
    /// <param name="bsCx">Parent host Coxel.</param>
    /// <param name="tre">Branch specification array: <c>[| parent; child0; child1; ... |]</c>.</param>
    /// <param name="occ">Already occupied obstacle hexels.</param>
    /// <param name="options">Simulated annealing configuration (see <see cref="defaultBaseSelectionOptions"/>).</param>
    /// <returns>A <see cref="BaseSelectionResult"/> containing the best host, children, bases, and scores.</returns>
    let optimizeChildBases
        (sqn: Sqn)
        (elv: int)
        (bsCx: Cxl)
        (tre: (Prp*Prp*Prp)[])
        (occ: Hxl[])
        (options: BaseSelectionOptions) : BaseSelectionResult =
        let childSpecs = if tre.Length > 1 then Array.tail tre else [||]
        let childCount = childSpecs.Length
        let targets = childSpecs |> Array.map (fun (_, c, _) -> max 1 (int (prpVlu c)))
        let targetChildCells = Array.sum targets
        let occSet = hxlKeySet occ

        // Normalize required adjacency pairs to valid distinct pairs within [0 .. childCount - 1]
        let reqPairs =
            options.RequiredAdjacencies
            |> Array.choose (fun (a, b) ->
                if a >= 0 && b >= 0 && a < childCount && b < childCount && a <> b then
                    Some (min a b, max a b)
                else
                    None)
            |> Array.distinct

        let countAdjMet (children: Cxl[]) =
            reqPairs
            |> Array.sumBy (fun (a, b) ->
                if a < children.Length && b < children.Length
                   && not (Array.isEmpty children.[a].Hxls)
                   && not (Array.isEmpty children.[b].Hxls)
                   && areAdjacent sqn children.[a] children.[b] then 1 else 0)

        let scoreCandidate (host: Cxl) (children: Cxl[]) =
            match options.ScoreFn with
            | Some fn -> fn host children
            | None -> defaultQualityHeuristic sqn host children targets

        let evaluate (host: Cxl) (children: Cxl[]) (bases: Hxl[]) =
            let quality = scoreCandidate host children
            let adjMet = countAdjMet children
            let totalCells = children |> Array.sumBy (fun c -> c.Hxls.Length)
            let nonEmpty = children |> Array.filter (fun c -> not (Array.isEmpty c.Hxls)) |> Array.length
            let parentAdjCount =
                children
                |> Array.filter (fun c -> not (Array.isEmpty c.Hxls) && areAdjacent sqn host c)
                |> Array.length
            let createdRatio = if childCount = 0 then 1.0 else float nonEmpty / float childCount
            let parentAdjRatio = if childCount = 0 then 1.0 else float parentAdjCount / float childCount
            let cellRatio = if targetChildCells = 0 then 1.0 else min 1.0 (float totalCells / float targetChildCells)
            let adjRatio = if reqPairs.Length = 0 then 1.0 else float adjMet / float reqPairs.Length
            let objective =
                createdRatio * 200.0
                + parentAdjRatio * 200.0
                + cellRatio * 150.0
                + adjRatio * 150.0
                + quality
            {
                Host = host
                Children = children
                SelectedBases = bases
                RequiredAdjacenciesMet = adjMet
                RequiredAdjacenciesTotal = reqPairs.Length
                TotalChildCells = totalCells
                TotalTargetChildCells = targetChildCells
                QualityScore = quality
                Objective = objective
                Evaluations = 1
            }

        if childCount = 0 then
            evaluate bsCx [||] [||]
        else
            let baseHost =
                let initialBoundary = hostBoundaryCells sqn bsCx.Hxls occSet
                if initialBoundary.Length >= childCount then
                    bsCx
                else
                    let expanded, _ = coxelChildrenWithKeys sqn elv bsCx tre (HashSet<int64>(occSet))
                    expanded

            let boundary = hostBoundaryCells sqn baseHost.Hxls occSet
            if boundary.Length <= childCount then
                let host, children = coxelChildrenFromSeedsWithKeys sqn elv baseHost tre boundary (HashSet<int64>(occSet))
                evaluate host children boundary
            else
                let m = boundary.Length
                let maxEvals = max 1 options.MaxEvaluations
                let rng = System.Random(options.Seed)

                let initialIdx =
                    Array.init childCount (fun i ->
                        let raw = (i * m) / childCount
                        raw % m)

                let pickNeighbor (state: int[]) =
                    let next = Array.copy state
                    let move = rng.Next(3)
                    if move = 0 && childCount >= 2 then
                        let i = rng.Next(childCount)
                        let mutable j = rng.Next(childCount - 1)
                        if j >= i then j <- j + 1
                        let tmp = next.[i]
                        next.[i] <- next.[j]
                        next.[j] <- tmp
                    else
                        let i = rng.Next(childCount)
                        let used = HashSet<int>(next)
                        used.Remove(next.[i]) |> ignore
                        if move = 1 then
                            let dir = if rng.Next(2) = 0 then 1 else -1
                            let step = 1 + rng.Next(max 1 (min 3 (m / max 2 childCount)))
                            let mutable cand = (next.[i] + dir * step + m * 2) % m
                            let mutable tries = 0
                            while used.Contains(cand) && tries < m do
                                cand <- (cand + dir + m) % m
                                tries <- tries + 1
                            if not (used.Contains(cand)) then
                                next.[i] <- cand
                        else
                            let free =
                                [| 0 .. m - 1 |]
                                |> Array.filter (fun idx -> not (used.Contains(idx)))
                            if free.Length > 0 then
                                next.[i] <- free.[rng.Next(free.Length)]
                    next

                let evalIndices (idxs: int[]) =
                    let seeds = idxs |> Array.map (fun i -> boundary.[i])
                    let host, children =
                        coxelChildrenFromSeedsWithKeys
                            sqn elv baseHost tre seeds
                            (HashSet<int64>(occSet))
                    evaluate host children seeds

                let initRes = evalIndices initialIdx
                let mutable curIdx = initialIdx
                let mutable curObj = initRes.Objective
                let mutable best = initRes
                let mutable temp = max 1e-6 options.InitialTemperature
                let mutable evals = 1

                while evals < maxEvals do
                    let candIdx = pickNeighbor curIdx
                    let candRes = evalIndices candIdx
                    evals <- evals + 1

                    let delta = candRes.Objective - curObj
                    let accept =
                        delta >= 0.0 || rng.NextDouble() < System.Math.Exp(delta / temp)
                    if accept then
                        curIdx <- candIdx
                        curObj <- candRes.Objective
                    if candRes.Objective > best.Objective then
                        best <- candRes

                    temp <- max 1e-6 (temp * options.CoolingRate)

                { best with Evaluations = evals }

    /// <summary>
    /// Deterministic, quantum-inspired joint base-seed selector (zero RNG, bit-identical across runs).
    /// </summary>
    /// <remarks>
    /// Combines two deterministic phases inspired by the <c>Hyquan</c> <c>BaseSelector</c> formulation:
    /// <list type="number">
    /// <item>Continuous mean-field coupling relaxation over <c>K × M</c> child-to-boundary assignment amplitudes,
    /// balancing cyclic separation repulsion, required sibling adjacency attraction, and host open-neighbor exposure.</item>
    /// <item>Fixed-order deterministic candidate rotations plus greedy pair-swap and cyclic perimeter-shift polish
    /// within <see cref="BaseSelectionOptions.MaxEvaluations"/>.</item>
    /// </list>
    /// </remarks>
    let selectChildBasesQuantumInspiredWithKeys
        (sqn: Sqn)
        (elv: int)
        (bsCx: Cxl)
        (tre: (Prp*Prp*Prp)[])
        (occSet: HashSet<int64>)
        (options: BaseSelectionOptions) : BaseSelectionResult =
        let offsets = neighborOffsets sqn
        let childSpecs = if tre.Length > 1 then Array.tail tre else [||]
        let childCount = childSpecs.Length
        let targets = childSpecs |> Array.map (fun (_, c, _) -> max 1 (int (prpVlu c)))
        let targetChildCells = Array.sum targets

        let reqPairs =
            options.RequiredAdjacencies
            |> Array.choose (fun (a, b) ->
                if a >= 0 && b >= 0 && a < childCount && b < childCount && a <> b then
                    Some (min a b, max a b)
                else
                    None)
            |> Array.distinct

        let countAdjMet (children: Cxl[]) =
            reqPairs
            |> Array.sumBy (fun (a, b) ->
                if a < children.Length && b < children.Length
                   && not (Array.isEmpty children.[a].Hxls)
                   && not (Array.isEmpty children.[b].Hxls)
                   && areAdjacent sqn children.[a] children.[b] then 1 else 0)

        let scoreCandidate (host: Cxl) (children: Cxl[]) =
            match options.ScoreFn with
            | Some fn -> fn host children
            | None -> defaultQualityHeuristic sqn host children targets

        let evaluate (host: Cxl) (children: Cxl[]) (bases: Hxl[]) =
            let quality = scoreCandidate host children
            let adjMet = countAdjMet children
            let totalCells = children |> Array.sumBy (fun c -> c.Hxls.Length)
            let nonEmpty = children |> Array.filter (fun c -> not (Array.isEmpty c.Hxls)) |> Array.length
            let parentAdjCount =
                children
                |> Array.filter (fun c -> not (Array.isEmpty c.Hxls) && areAdjacent sqn host c)
                |> Array.length
            let createdRatio = if childCount = 0 then 1.0 else float nonEmpty / float childCount
            let parentAdjRatio = if childCount = 0 then 1.0 else float parentAdjCount / float childCount
            let cellRatio = if targetChildCells = 0 then 1.0 else min 1.0 (float totalCells / float targetChildCells)
            let adjRatio = if reqPairs.Length = 0 then 1.0 else float adjMet / float reqPairs.Length
            let objective =
                createdRatio * 200.0
                + parentAdjRatio * 200.0
                + cellRatio * 150.0
                + adjRatio * 150.0
                + quality
            {
                Host = host
                Children = children
                SelectedBases = bases
                RequiredAdjacenciesMet = adjMet
                RequiredAdjacenciesTotal = reqPairs.Length
                TotalChildCells = totalCells
                TotalTargetChildCells = targetChildCells
                QualityScore = quality
                Objective = objective
                Evaluations = 1
            }

        if childCount = 0 then
            evaluate bsCx [||] [||]
        else
            let baseHost =
                let initialBoundary = hostBoundaryCells sqn bsCx.Hxls occSet
                if initialBoundary.Length >= childCount then
                    bsCx
                else
                    let expanded, _ = coxelChildrenWithKeys sqn elv bsCx tre (HashSet<int64>(occSet))
                    expanded

            let boundary = hostBoundaryCells sqn baseHost.Hxls occSet
            if boundary.Length <= childCount then
                let host, children = coxelChildrenFromSeedsWithKeys sqn elv baseHost tre boundary (HashSet<int64>(occSet))
                evaluate host children boundary
            else
                let m = boundary.Length
                let maxEvals = max 1 options.MaxEvaluations
                let hostSet = hxlKeySet baseHost.Hxls
                let openCounts =
                    boundary |> Array.map (fun h -> float (openNeighborCountKey offsets occSet hostSet (packHxl h)))
                let maxOpen = openCounts |> Array.max |> max 1.0
                let idealGap = float m / float childCount
                let minGap = max 1 (m / max 2 (childCount * 2))

                let cyclicDist a b =
                    let d = abs (a - b)
                    min d (m - d)

                // Phase 1: Deterministic mean-field coupling relaxation over K × M assignment weights
                let adjLists = Array.init childCount (fun _ -> ResizeArray<int>())
                for a, b in reqPairs do
                    adjLists.[a].Add(b)
                    adjLists.[b].Add(a)

                let weights =
                    Array.init childCount (fun i ->
                        let center = (float i * float m) / float childCount
                        Array.init m (fun slot ->
                            let raw = abs (float slot - center)
                            let d = min raw (float m - raw)
                            // Smooth deterministic bias around equidistant sector + host exposure
                            0.2 + System.Math.Exp(-0.18 * d * d) + 0.20 * (openCounts.[slot] / maxOpen)))

                let normalizeRows () =
                    for i = 0 to childCount - 1 do
                        let row = weights.[i]
                        let mutable s = 0.0
                        for slot = 0 to m - 1 do s <- s + row.[slot]
                        let inv = if s > 1e-12 then 1.0 / s else 1.0 / float m
                        for slot = 0 to m - 1 do row.[slot] <- row.[slot] * inv

                normalizeRows ()
                for step = 0 to 15 do
                    let beta = 1.2 + float step * 0.25
                    let nextW = Array.init childCount (fun _ -> Array.zeroCreate<float> m)
                    for i = 0 to childCount - 1 do
                        let nbrs = adjLists.[i]
                        for slot = 0 to m - 1 do
                            let mutable field = 0.55 * (openCounts.[slot] / maxOpen)
                            for j = 0 to childCount - 1 do
                                if j <> i then
                                    let isReqAdj = nbrs.Contains(j)
                                    let wj = weights.[j]
                                    for other = 0 to m - 1 do
                                        let d = cyclicDist slot other
                                        let coupling =
                                            if d = 0 then -3.5
                                            elif d < minGap then -1.2 * (1.0 - float d / float minGap)
                                            elif isReqAdj then
                                                // Pull required siblings toward ideal-sector separation along the ring
                                                let dev = abs (float d - idealGap)
                                                0.9 * System.Math.Exp(-0.25 * dev * dev)
                                            else
                                                0.25 * (float d / (float m * 0.5))
                                        field <- field + coupling * wj.[other]
                            nextW.[i].[slot] <- System.Math.Exp(max -20.0 (min 20.0 (beta * field)))
                        let row = nextW.[i]
                        let mutable rowSum = 0.0
                        for slot = 0 to m - 1 do rowSum <- rowSum + row.[slot]
                        let inv = if rowSum > 1e-12 then 1.0 / rowSum else 1.0 / float m
                        for slot = 0 to m - 1 do row.[slot] <- row.[slot] * inv
                    for i = 0 to childCount - 1 do
                        Array.blit nextW.[i] 0 weights.[i] 0 m

                // Greedy deterministic decoding of mean-field amplitudes into distinct slots
                let meanFieldIdx = Array.create childCount -1
                let usedMf = HashSet<int>()
                for _ = 0 to childCount - 1 do
                    let mutable bestI = -1
                    let mutable bestSlot = -1
                    let mutable bestVal = -1.0
                    for i = 0 to childCount - 1 do
                        if meanFieldIdx.[i] = -1 then
                            for slot = 0 to m - 1 do
                                if not (usedMf.Contains(slot)) && weights.[i].[slot] > bestVal then
                                    bestVal <- weights.[i].[slot]
                                    bestI <- i
                                    bestSlot <- slot
                    if bestI >= 0 then
                        meanFieldIdx.[bestI] <- bestSlot
                        usedMf.Add(bestSlot) |> ignore

                // Phase 2: Fixed-order evaluation with budget tracking
                let evalCache = HashSet<string>()
                let mutable evals = 0
                let mutable bestOpt : BaseSelectionResult option = None

                let tryEval (idxs: int[]) =
                    if evals >= maxEvals then
                        None
                    else
                        let key = idxs |> Array.map string |> String.concat ","
                        if not (evalCache.Add(key)) then
                            None
                        else
                            let seeds = idxs |> Array.map (fun i -> boundary.[i])
                            let host, children =
                                coxelChildrenFromSeedsWithKeys
                                    sqn elv baseHost tre seeds
                                    (HashSet<int64>(occSet))
                            let res = evaluate host children seeds
                            evals <- evals + 1
                            match bestOpt with
                            | None -> bestOpt <- Some res
                            | Some b when res.Objective > b.Objective -> bestOpt <- Some res
                            | _ -> ()
                            Some res

                let mutable curIdx = Array.copy meanFieldIdx
                let mutable curRes = tryEval curIdx

                // Seed candidates: equidistant angular rotations + shifted asymmetric spacing
                let seedCandidates = ResizeArray<int[]>()
                let rotationStep = max 1 (m / max 1 (min m 8))
                for rot = 0 to m - 1 do
                    if rot % rotationStep = 0 then
                        seedCandidates.Add(Array.init childCount (fun i -> (rot + (i * m) / childCount) % m))
                // Asymmetric contraction/expansion pattern around ring (captures non-equidistant gains like [7;0;3])
                if childCount >= 3 && m >= childCount * 2 then
                    let tightStep = max 2 ((m / (childCount + 1)))
                    for rot = 0 to min 3 (m - 1) do
                        let baseShift = (rot * max 1 (m / 4)) % m
                        let cand = Array.init childCount (fun i -> (baseShift + i * tightStep) % m)
                        if (cand |> Array.distinct |> Array.length) = childCount then
                            seedCandidates.Add(cand)

                for cand in seedCandidates do
                    if evals < maxEvals then
                        match tryEval cand, curRes with
                        | Some r, Some cr when r.Objective > cr.Objective ->
                            curIdx <- Array.copy cand
                            curRes <- Some r
                        | Some r, None ->
                            curIdx <- Array.copy cand
                            curRes <- Some r
                        | _ -> ()

                // Phase 3: Deterministic fixed-order polish (pair swaps, then ±1/±2 perimeter shifts)
                let mutable improved = true
                while improved && evals < maxEvals do
                    improved <- false
                    // Pair swaps
                    for i = 0 to childCount - 2 do
                        for j = i + 1 to childCount - 1 do
                            if evals < maxEvals then
                                let cand = Array.copy curIdx
                                let tmp = cand.[i]
                                cand.[i] <- cand.[j]
                                cand.[j] <- tmp
                                match tryEval cand, curRes with
                                | Some r, Some cr when r.Objective > cr.Objective ->
                                    curIdx <- cand
                                    curRes <- Some r
                                    improved <- true
                                | _ -> ()
                    // Perimeter shifts
                    let used = HashSet<int>(curIdx)
                    for i = 0 to childCount - 1 do
                        for delta in [| 1; -1; 2; -2 |] do
                            if evals < maxEvals then
                                let targetSlot = (curIdx.[i] + delta + m * 2) % m
                                if not (used.Contains(targetSlot)) then
                                    let cand = Array.copy curIdx
                                    cand.[i] <- targetSlot
                                    match tryEval cand, curRes with
                                    | Some r, Some cr when r.Objective > cr.Objective ->
                                        used.Remove(curIdx.[i]) |> ignore
                                        used.Add(targetSlot) |> ignore
                                        curIdx <- cand
                                        curRes <- Some r
                                        improved <- true
                                    | _ -> ()

                let finalBest =
                    match bestOpt with
                    | Some b -> b
                    | None ->
                        let seeds = meanFieldIdx |> Array.map (fun i -> boundary.[i])
                        let host, children =
                            coxelChildrenFromSeedsWithKeys
                                sqn elv baseHost tre seeds
                                (HashSet<int64>(occSet))
                        evaluate host children seeds
                { finalBest with Evaluations = evals }

    /// <summary>
    /// Deterministic quantum-inspired base selector accepting an occupied-hexel array.
    /// </summary>
    let selectChildBasesQuantumInspired
        (sqn: Sqn)
        (elv: int)
        (bsCx: Cxl)
        (tre: (Prp*Prp*Prp)[])
        (occ: Hxl[])
        (options: BaseSelectionOptions) : BaseSelectionResult =
        selectChildBasesQuantumInspiredWithKeys sqn elv bsCx tre (hxlKeySet occ) options

    /// <summary>
    /// Refines a parent-children branch using <see cref="selectChildBasesQuantumInspiredWithKeys"/>
    /// followed by <see cref="optimizeBranchWithKeys"/>, mutating <paramref name="occSet"/> with the final cells.
    /// </summary>
    let refineBranchWithKeys
        (sqn: Sqn)
        (elv: int)
        (host: Cxl)
        (tre: (Prp*Prp*Prp)[])
        (occSet: HashSet<int64>)
        (maxEvals: int) =
        let res =
            selectChildBasesQuantumInspiredWithKeys
                sqn elv host tre
                (HashSet<int64>(occSet))
                { defaultBaseSelectionOptions with MaxEvaluations = maxEvals }
        optimizeBranchWithKeys sqn elv res.Host res.Children tre occSet

    // --- Orthogonal-Grid Frontier Cell-Exchange Optimizer ---

    let private isOddParity (sqn: Sqn) (x: int) (y: int) : bool =
        match sqn with
        | Vertical -> abs (y % 4) = 2
        | Horizontal -> abs (x % 4) = 2

    let private computeOrthoShift (sqn: Sqn) (keys: int64[]) : int =
        let primary k =
            match sqn with
            | Vertical -> unpackX k
            | Horizontal -> unpackY k
        let odd, even =
            keys |> Array.partition (fun k -> isOddParity sqn (unpackX k) (unpackY k))
        match odd, even with
        | [||], _ | _, [||] -> -1
        | oddArr, evenArr ->
            let evenMin = evenArr |> Array.minBy primary |> primary
            let oddMin = oddArr |> Array.minBy primary |> primary
            match oddMin < evenMin with
            | true -> 1
            | false -> -1

    let private toRectKey (sqn: Sqn) (shift: int) (k: int64) : int64 =
        let x, y = unpackX k, unpackY k
        match sqn, isOddParity sqn x y with
        | Vertical, true -> packXY (x + shift) y
        | Horizontal, true -> packXY x (y + shift)
        | _ -> k

    let private fromRectKey (sqn: Sqn) (shift: int) (rk: int64) : int64 =
        let rx, ry = unpackX rk, unpackY rk
        match sqn, isOddParity sqn rx ry with
        | Vertical, true -> packXY (rx - shift) ry
        | Horizontal, true -> packXY rx (ry - shift)
        | _ -> rk

    let private orthoSteps = [| (2, 0); (-2, 0); (0, 2); (0, -2) |]
    let private orthoQuadDirs = [| (-1, -1); (1, -1); (1, 1); (-1, 1) |]

    let private rectPerimeter (rectSet: Set<int64>) : int =
        rectSet
        |> Seq.sumBy (fun rk ->
            let rx, ry = unpackX rk, unpackY rk
            orthoSteps
            |> Array.sumBy (fun (dx, dy) ->
                match Set.contains (packXY (rx + dx) (ry + dy)) rectSet with
                | true -> 0
                | false -> 1))

    let private rectCorners (rectSet: Set<int64>) : int =
        rectSet
        |> Seq.sumBy (fun rk ->
            let rx, ry = unpackX rk, unpackY rk
            orthoQuadDirs
            |> Array.sumBy (fun (sx, sy) ->
                let hasX = Set.contains (packXY (rx + 2 * sx) ry) rectSet
                let hasY = Set.contains (packXY rx (ry + 2 * sy)) rectSet
                let hasDiag = Set.contains (packXY (rx + 2 * sx) (ry + 2 * sy)) rectSet
                match hasX, hasY, hasDiag with
                | false, false, _ -> 1
                | true, true, false -> 1
                | _ -> 0))

    let private rectNotches (rectSet: Set<int64>) : int =
        rectSet
        |> Seq.sumBy (fun rk ->
            let rx, ry = unpackX rk, unpackY rk
            let hasL = Set.contains (packXY (rx - 2) ry) rectSet
            let hasR = Set.contains (packXY (rx + 2) ry) rectSet
            let hasU = Set.contains (packXY rx (ry - 2)) rectSet
            let hasD = Set.contains (packXY rx (ry + 2)) rectSet
            let count =
                (match hasL with true -> 1 | false -> 0) +
                (match hasR with true -> 1 | false -> 0) +
                (match hasU with true -> 1 | false -> 0) +
                (match hasD with true -> 1 | false -> 0)
            // Penalize 1-cell protruding tabs (<= 1 orthogonal neighbor) and narrow bridges
            match count <= 1, (not hasL && not hasR && hasU && hasD), (not hasU && not hasD && hasL && hasR) with
            | true, _, _ -> 2
            | _, true, _ | _, _, true -> 1
            | _ -> 0)

    let private rectForeignPocketCount (ownRect: Set<int64>) (otherRect: Set<int64>) : int =
        ownRect
        |> Seq.sumBy (fun rk ->
            let rx, ry = unpackX rk, unpackY rk
            let foreignNbrs =
                orthoSteps
                |> Array.sumBy (fun (dx, dy) ->
                    match Set.contains (packXY (rx + dx) (ry + dy)) otherRect with
                    | true -> 1
                    | false -> 0)
            // Penalize a cell deeply embedded inside a single neighbor (2+ or 3+ sides enclosed)
            match foreignNbrs >= 3, foreignNbrs = 2 with
            | true, _ -> 3
            | _, true -> 1
            | _ -> 0)
    let private isConnectedImmutable (offsets: (int * int)[]) (cells: Set<int64>) : bool =
        match Set.isEmpty cells || Set.count cells = 1 with
        | true -> true
        | false ->
            let start = Set.minElement cells
            let rec bfs visited frontier =
                match Set.isEmpty frontier with
                | true -> Set.count visited = Set.count cells
                | false ->
                    let nextFrontier =
                        frontier
                        |> Seq.collect (fun k ->
                            let x, y = unpackX k, unpackY k
                            offsets |> Seq.map (fun (dx, dy) -> packXY (x + dx) (y + dy)))
                        |> Seq.filter (fun nk -> Set.contains nk cells && not (Set.contains nk visited))
                        |> Set.ofSeq
                    bfs (Set.union visited nextFrontier) nextFrontier
            bfs (Set.singleton start) (Set.singleton start)

    let private setsAdjacentHex (offsets: (int * int)[]) (a: Set<int64>) (b: Set<int64>) : bool =
        let small, large =
            match Set.count a <= Set.count b with
            | true -> a, b
            | false -> b, a
        small
        |> Seq.exists (fun k ->
            let x, y = unpackX k, unpackY k
            offsets |> Array.exists (fun (dx, dy) -> Set.contains (packXY (x + dx) (y + dy)) large))

    let private frontierToward (toRect: int64 -> int64) (src: Set<int64>) (dstRect: Set<int64>) : int64[] =
        src
        |> Seq.filter (fun k ->
            let rk = toRect k
            let rx, ry = unpackX rk, unpackY rk
            orthoSteps |> Array.exists (fun (dx, dy) -> Set.contains (packXY (rx + dx) (ry + dy)) dstRect))
        |> Seq.toArray

    let private uniqueRoomKeys (cxl: Cxl) : Set<int64> =
        match cxl.Hxls with
        | [||] -> Set.empty
        | hxls ->
            Array.append [| cxl.Base |] hxls
            |> Array.map packHxl
            |> Set.ofArray

    /// <summary>
    /// Objective summary for an orthogonalized layout: total rectilinear corners/notches and
    /// total exposed perimeter edges across all rooms.
    /// </summary>
    type OrthogonalMetrics = {
        Corners: int
        Perimeter: int
    }

    /// <summary>
    /// Evaluates the aggregate <see cref="OrthogonalMetrics"/> of a layout on its bijective
    /// rectified orthogonal square grid (4-connected).
    /// </summary>
    let measureOrthogonalMetrics (sqn: Sqn) (cxls: Cxl[]) : OrthogonalMetrics =
        let roomKeys = cxls |> Array.map uniqueRoomKeys
        let allKeys = roomKeys |> Array.collect Set.toArray
        let shift = computeOrthoShift sqn allKeys
        let toRect = toRectKey sqn shift
        let rectSets = roomKeys |> Array.map (Set.map toRect)
        {
            Corners = rectSets |> Array.sumBy rectCorners
            Perimeter = rectSets |> Array.sumBy rectPerimeter
        }

    let private tryBestPairSwapWith
        (scorer: Set<int64> -> Set<int64> -> int * int * int)
        (offsets: (int * int)[])
        (toRect: int64 -> int64)
        (treeLinks: int[][])
        (rooms: Set<int64>[])
        (rectRooms: Set<int64>[])
        (i: int)
        (j: int) : (int64 * int64 * (int * int * int)) option =
        let setA, setB = rooms.[i], rooms.[j]
        let rectA, rectB = rectRooms.[i], rectRooms.[j]
        let frontA = frontierToward toRect setA rectB
        let frontB = frontierToward toRect setB rectA
        let baseScore = scorer rectA rectB

        let checkLinks roomIdx newRoomSet otherIdx otherSet =
            treeLinks.[roomIdx]
            |> Array.forall (fun nbrIdx ->
                match nbrIdx = otherIdx with
                | true -> setsAdjacentHex offsets newRoomSet otherSet
                | false -> setsAdjacentHex offsets newRoomSet rooms.[nbrIdx])

        match Set.count setA <= 1 || Set.count setB <= 1 || Array.isEmpty frontA || Array.isEmpty frontB with
        | true -> None
        | false ->
            frontA
            |> Seq.collect (fun ka -> frontB |> Seq.map (fun kb -> ka, kb))
            |> Seq.fold (fun bestOpt (ka, kb) ->
                let newA = setA |> Set.remove ka |> Set.add kb
                let newB = setB |> Set.remove kb |> Set.add ka
                let newRectA = rectA |> Set.remove (toRect ka) |> Set.add (toRect kb)
                let newRectB = rectB |> Set.remove (toRect kb) |> Set.add (toRect ka)
                let newScore = scorer newRectA newRectB
                let curBest =
                    match bestOpt with
                    | Some (_, _, bs) -> bs
                    | None -> baseScore
                match newScore < curBest &&
                      isConnectedImmutable offsets newA &&
                      isConnectedImmutable offsets newB &&
                      checkLinks i newA j newB &&
                      checkLinks j newB i newA with
                | true -> Some (ka, kb, newScore)
                | false -> bestOpt) None

    /// <summary>
    /// Deterministically optimizes room boundaries via three layered rounds of multi-pass
    /// 1-for-1 frontier cell exchanges between neighboring Coxels, evaluated on the intermediate
    /// rectified 4-connected orthogonal square grid:
    /// <list type="number">
    /// <item><description>Corner &amp; perimeter reduction: collapses staggered staircases into clean blocks.</description></item>
    /// <item><description>Notch &amp; pocket elimination: removes 1-cell protruding tabs and battlement teeth.</description></item>
    /// <item><description>Final corner polish: straightens any steps opened by round 2.</description></item>
    /// </list>
    /// Strictly preserves every room's cell count, hexel connectivity, and required tree-link adjacencies.
    /// </summary>
    /// <param name="maxPasses">Maximum number of refinement passes per round (stops early at a fixed point).</param>
    /// <param name="sqn">Traversal sequence defining lattice orientation and adjacency.</param>
    /// <param name="cxls">Input Coxels to optimize.</param>
    /// <returns>Optimized Coxel array with updated <c>Base</c> and <c>Hxls</c> ownership.</returns>
    let optimizeOrthogonalExchange (maxPasses: int) (sqn: Sqn) (cxls: Cxl[]) : Cxl[] =
        match cxls.Length <= 1 || maxPasses <= 0 with
        | true -> cxls
        | false ->
            let offsets = neighborOffsets sqn
            let treeLinks = buildTreeLinks cxls
            let initialRooms = cxls |> Array.map uniqueRoomKeys
            let shift = initialRooms |> Array.collect Set.toArray |> computeOrthoShift sqn
            let toRect = toRectKey sqn shift
            let initialRects = initialRooms |> Array.map (Set.map toRect)
            let pairs =
                seq {
                    for i = 0 to cxls.Length - 2 do
                        for j = i + 1 to cxls.Length - 1 do
                            yield i, j
                }
                |> Seq.toArray

            // Round 1 & 3 scorer: minimize total corners, then perimeter
            let cornerScorer (a: Set<int64>) (b: Set<int64>) =
                rectCorners a + rectCorners b, rectPerimeter a + rectPerimeter b, rectNotches a + rectNotches b

            // Round 2 scorer: eliminate 1-cell battlement tabs and enclosed pockets, then corners & perimeter
            let notchScorer (a: Set<int64>) (b: Set<int64>) =
                let pockets = rectForeignPocketCount a b + rectForeignPocketCount b a
                rectNotches a + rectNotches b + pockets, rectCorners a + rectCorners b, rectPerimeter a + rectPerimeter b

            let runSinglePass scorer (rooms: Set<int64>[]) (rects: Set<int64>[]) =
                pairs
                |> Array.fold (fun (curRooms, curRects, changed) (i, j) ->
                    match tryBestPairSwapWith scorer offsets toRect treeLinks curRooms curRects i j with
                    | None -> curRooms, curRects, changed
                    | Some (ka, kb, _) ->
                        let newA = curRooms.[i] |> Set.remove ka |> Set.add kb
                        let newB = curRooms.[j] |> Set.remove kb |> Set.add ka
                        let newRectA = curRects.[i] |> Set.remove (toRect ka) |> Set.add (toRect kb)
                        let newRectB = curRects.[j] |> Set.remove (toRect kb) |> Set.add (toRect ka)
                        let nextRooms =
                            curRooms |> Array.mapi (fun idx s ->
                                match idx = i, idx = j with
                                | true, _ -> newA
                                | _, true -> newB
                                | _ -> s)
                        let nextRects =
                            curRects |> Array.mapi (fun idx s ->
                                match idx = i, idx = j with
                                | true, _ -> newRectA
                                | _, true -> newRectB
                                | _ -> s)
                        nextRooms, nextRects, true) (rooms, rects, false)

            let rec runRound scorer remaining rooms rects =
                match remaining <= 0 with
                | true -> rooms, rects
                | false ->
                    let nextRooms, nextRects, changed = runSinglePass scorer rooms rects
                    match changed with
                    | true -> runRound scorer (remaining - 1) nextRooms nextRects
                    | false -> nextRooms, nextRects

            let tryBestExteriorSlide
                (roomIdx: int)
                (rooms: Set<int64>[])
                (rects: Set<int64>[])
                (occupiedRect: Set<int64>) : (int64 * int64) option =
                let setR = rooms.[roomIdx]
                let rectR = rects.[roomIdx]
                let scoreR r = rectNotches r, rectCorners r, rectPerimeter r
                let baseScore = scoreR rectR

                let teeth =
                    setR
                    |> Seq.filter (fun k ->
                        let rk = toRect k
                        let rx, ry = unpackX rk, unpackY rk
                        let hasL = Set.contains (packXY (rx - 2) ry) rectR
                        let hasR = Set.contains (packXY (rx + 2) ry) rectR
                        let hasU = Set.contains (packXY rx (ry - 2)) rectR
                        let hasD = Set.contains (packXY rx (ry + 2)) rectR
                        let ownCnt =
                            (match hasL with true -> 1 | false -> 0) +
                            (match hasR with true -> 1 | false -> 0) +
                            (match hasU with true -> 1 | false -> 0) +
                            (match hasD with true -> 1 | false -> 0)
                        let touchesVoid =
                            orthoSteps
                            |> Array.exists (fun (dx, dy) ->
                                not (Set.contains (packXY (rx + dx) (ry + dy)) occupiedRect))
                        touchesVoid && ownCnt <= 2)
                    |> Seq.toArray

                let pockets =
                    rectR
                    |> Seq.collect (fun rk ->
                        let rx, ry = unpackX rk, unpackY rk
                        orthoSteps |> Seq.map (fun (dx, dy) -> packXY (rx + dx) (ry + dy)))
                    |> Seq.distinct
                    |> Seq.filter (fun pk ->
                        not (Set.contains pk occupiedRect) &&
                        (let px, py = unpackX pk, unpackY pk
                         let ownNbrs =
                             orthoSteps
                             |> Array.sumBy (fun (dx, dy) ->
                                 match Set.contains (packXY (px + dx) (py + dy)) rectR with
                                 | true -> 1
                                 | false -> 0)
                         ownNbrs >= 2))
                    |> Seq.toArray

                let checkLinks newRoomSet =
                    treeLinks.[roomIdx]
                    |> Array.forall (fun nbrIdx -> setsAdjacentHex offsets newRoomSet rooms.[nbrIdx])

                match Set.count setR <= 1 || Array.isEmpty teeth || Array.isEmpty pockets with
                | true -> None
                | false ->
                    teeth
                    |> Seq.collect (fun tk -> pockets |> Seq.map (fun pk -> tk, pk))
                    |> Seq.fold (fun bestOpt (tk, pk) ->
                        let newHexK = fromRectKey sqn shift pk
                        let newRoom = setR |> Set.remove tk |> Set.add newHexK
                        let newRect = rectR |> Set.remove (toRect tk) |> Set.add pk
                        let newScore = scoreR newRect
                        let curBest =
                            match bestOpt with
                            | Some (_, _, bs) -> bs
                            | None -> baseScore
                        match newScore < curBest &&
                              isConnectedImmutable offsets newRoom &&
                              checkLinks newRoom with
                        | true -> Some (tk, pk, newScore)
                        | false -> bestOpt) None
                    |> Option.map (fun (tk, pk, _) -> tk, pk)

            let runExteriorPass (rooms: Set<int64>[]) (rects: Set<int64>[]) =
                [| 0 .. cxls.Length - 1 |]
                |> Array.fold (fun (curRooms, curRects, changed) idx ->
                    let occRect = curRects |> Array.fold Set.union Set.empty
                    match tryBestExteriorSlide idx curRooms curRects occRect with
                    | None -> curRooms, curRects, changed
                    | Some (tk, pk) ->
                        let newHexK = fromRectKey sqn shift pk
                        let newRoom = curRooms.[idx] |> Set.remove tk |> Set.add newHexK
                        let newRect = curRects.[idx] |> Set.remove (toRect tk) |> Set.add pk
                        let nextRooms = curRooms |> Array.mapi (fun k s -> match k = idx with true -> newRoom | false -> s)
                        let nextRects = curRects |> Array.mapi (fun k s -> match k = idx with true -> newRect | false -> s)
                        nextRooms, nextRects, true) (rooms, rects, false)

            let rec runExteriorRound remaining rooms rects =
                match remaining <= 0 with
                | true -> rooms, rects
                | false ->
                    let nextRooms, nextRects, changed = runExteriorPass rooms rects
                    match changed with
                    | true -> runExteriorRound (remaining - 1) nextRooms nextRects
                    | false -> nextRooms, nextRects

            // Layered 4-round refinement: corners -> notches/pockets -> exterior tooth slides -> final polish
            let r1Rooms, r1Rects = runRound cornerScorer maxPasses initialRooms initialRects
            let r2Rooms, r2Rects = runRound notchScorer maxPasses r1Rooms r1Rects
            let r3Rooms, r3Rects = runExteriorRound maxPasses r2Rooms r2Rects
            let finalRooms, _ = runRound cornerScorer maxPasses r3Rooms r3Rects

            Array.map2 (fun (cxl: Cxl) (keys: Set<int64>) ->
                let _, _, elv = hxlCrd cxl.Base
                let hxls = keys |> Set.toArray |> Array.map (unpackAV elv)
                let newBase =
                    match Set.contains (packHxl cxl.Base) keys, Array.tryHead hxls with
                    | true, _ -> cxl.Base
                    | false, Some h -> h
                    | false, None -> cxl.Base
                { cxl with Base = newBase; Hxls = hxls }) cxls finalRooms
