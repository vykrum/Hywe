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

    // --- 2. Host Expansion & Branch Seed Selection ---

    let private isBlocked (occSet: HashSet<int64>) (localSet: HashSet<int64>) (k: int64) =
        occSet.Contains(k) || localSet.Contains(k)

    let private openNeighborCountKey (offsets: (int * int)[]) (occSet: HashSet<int64>) (localSet: HashSet<int64>) (k: int64) =
        let x = unpackX k
        let y = unpackY k
        offsets
        |> Array.filter (fun (dx, dy) -> not (isBlocked occSet localSet (packXY (x + dx) (y + dy))))
        |> Array.length

    let private viableHostCells (offsets: (int * int)[]) (hostHxls: Hxl[]) (occSet: HashSet<int64>) =
        let localSet = hxlKeySet hostHxls
        hostHxls
        |> Array.filter (fun x -> AV(hxlCrd x) = x && openNeighborCountKey offsets occSet localSet (packHxl x) > 0)
        |> Array.sortByDescending (fun x -> openNeighborCountKey offsets occSet localSet (packHxl x))

    let private expandHostForChildren (offsets: (int * int)[]) (elv: int) (bsCx: Cxl) (needed: int) (occSet: HashSet<int64>) =
        let initial =
            match Array.isEmpty bsCx.Hxls with
            | true -> [| unpackAV elv (packHxl bsCx.Base) |]
            | false -> bsCx.Hxls
        let maxSteps = max 12 (needed * 4)

        let checkCur (cur: Hxl[]) =
            let chkSet = HashSet<int64>(occSet)
            cur |> Array.iter (fun h -> chkSet.Add(packHxl h) |> ignore)
            hxlChkKeys offsets elv chkSet cur

        let rec grow (cur: Hxl[]) (stepsLeft: int) =
            let viable = viableHostCells offsets cur occSet
            match viable.Length >= needed || stepsLeft <= 0 with
            | true ->
                let checkedHxls = checkCur cur
                checkedHxls, viableHostCells offsets checkedHxls occSet
            | false ->
                let localSet = hxlKeySet cur
                let candidates =
                    cur
                    |> Array.collect (fun h ->
                        let k = packHxl h
                        let x = unpackX k
                        let y = unpackY k
                        offsets |> Array.map (fun (dx, dy) -> packXY (x + dx) (y + dy)))
                    |> Array.distinct
                    |> Array.filter (fun nk -> not (isBlocked occSet localSet nk))

                match Array.isEmpty candidates with
                | true ->
                    let checkedHxls = checkCur cur
                    checkedHxls, viableHostCells offsets checkedHxls occSet
                | false ->
                    let bestKey = candidates |> Array.maxBy (openNeighborCountKey offsets occSet localSet)
                    let nextCur = checkCur (Array.append cur [| unpackAV elv bestKey |])
                    grow nextCur (stepsLeft - 1)

        grow initial maxSteps

    let private selectChildSeeds (offsets: (int * int)[]) (viableSeeds: Hxl[]) (needed: int) (occSet: HashSet<int64>) =
        let emptyLocal = HashSet<int64>()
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
                |> Array.map (fun chunk -> chunk |> Array.maxBy (fun h -> openNeighborCountKey offsets occSet emptyLocal (packHxl h)))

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
        OccSet: HashSet<int64>
        Owners: Dictionary<int64, int>
        Buckets: HashSet<int64>[]
        Bases: int64[]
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
        { OccSet = occSet; Owners = owners; Buckets = buckets; Bases = bases }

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
                        let rec collectCells (cells: int64 list) =
                            match cells with
                            | [] -> ()
                            | k :: rest ->
                                let x = unpackX k
                                let y = unpackY k
                                offsets
                                |> Array.iter (fun (dx, dy) ->
                                    match candidates.Count < need with
                                    | false -> ()
                                    | true ->
                                        let nk = packXY (x + dx) (y + dy)
                                        match isCellFreeInLedger ledger hostSet nk with
                                        | true ->
                                            claimLedgerCell ledger i nk |> ignore
                                            candidates.Add(nk)
                                        | false -> ())
                                match candidates.Count >= need with
                                | true -> ()
                                | false -> collectCells rest
                        collectCells (Seq.toList bucket))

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
        let rec step (stepsLeft: int) =
            match stepsLeft <= 0 with
            | true -> ()
            | false ->
                let deficits =
                    [| 0 .. targets.Length - 1 |]
                    |> Array.filter (fun i -> countOf i < targets.[i])
                    |> fun arr ->
                        match ratioMode with
                        | true -> arr |> Array.sortBy (fun i -> float (countOf i) / float targets.[i])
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
                    deficits
                    |> Array.exists (fun defIdx ->
                        let la = countOf defIdx
                        let ta = targets.[defIdx]
                        let defBucket = ledger.Buckets.[defIdx]
                        defRing.Clear()
                        for k in defBucket do
                            let x = unpackX k
                            let y = unpackY k
                            offsets |> Array.iter (fun (dx, dy) -> defRing.Add(packXY (x + dx) (y + dy)) |> ignore)
                        donors
                        |> Array.filter (fun donIdx ->
                            donIdx <> defIdx &&
                            (not ratioMode || (countOf donIdx - 1) * ta > (la + 1) * targets.[donIdx]))
                        |> Array.exists (fun donIdx ->
                            let donBucket = ledger.Buckets.[donIdx]
                            let candidate =
                                donBucket
                                |> Seq.tryFind (fun key ->
                                    defRing.Contains(key) &&
                                    transferLedgerCell offsets ledger donIdx defIdx key)
                            candidate.IsSome))

                match transferred with
                | false -> ()
                | true -> step (stepsLeft - 1)
        step maxSteps

    let private compactifyLedger (offsets: (int * int)[]) (occSet: HashSet<int64>) (ledger: SpatialLedger) (targets: int[]) (maxPasses: int) : bool =
        let neighborIds = Array.zeroCreate<int> 6
        let neighborCnts = Array.zeroCreate<int> 6

        let classifyCell (ownerIdx: int) (key: int64) =
            let x = unpackX key
            let y = unpackY key
            let mutable ownCnt = 0
            let mutable distinct = 0
            for i = 0 to offsets.Length - 1 do
                let dx, dy = offsets.[i]
                let nk = packXY (x + dx) (y + dy)
                let mutable nOwner = -1
                if ledger.Owners.TryGetValue(nk, &nOwner) then
                    if nOwner = ownerIdx then
                        ownCnt <- ownCnt + 1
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
            for j = 0 to distinct - 1 do
                if neighborCnts.[j] > bestCnt then
                    bestCnt <- neighborCnts.[j]
                    bestIdx <- neighborIds.[j]
            ownCnt, bestIdx, bestCnt, distinct

        let countNeighborsOf (targetIdx: int) (key: int64) (excludeKey: int64) =
            let x = unpackX key
            let y = unpackY key
            let mutable cnt = 0
            for i = 0 to offsets.Length - 1 do
                let dx, dy = offsets.[i]
                let nk = packXY (x + dx) (y + dy)
                if nk <> excludeKey then
                    let mutable nOwner = -1
                    if ledger.Owners.TryGetValue(nk, &nOwner) && nOwner = targetIdx then
                        cnt <- cnt + 1
            cnt

        let tryRelocateOuterTail (fromIdx: int) (key: int64) : bool =
            let fromBucket = ledger.Buckets.[fromIdx]
            let mutable bestEmpty = 0L
            let mutable bestCnt = 2
            for bKey in fromBucket do
                if bKey <> key then
                    let bx = unpackX bKey
                    let by = unpackY bKey
                    for i = 0 to offsets.Length - 1 do
                        let dx, dy = offsets.[i]
                        let ek = packXY (bx + dx) (by + dy)
                        if not (occSet.Contains(ek)) && not (ledger.Owners.ContainsKey(ek)) then
                            let c = countNeighborsOf fromIdx ek key
                            if c > bestCnt then
                                bestCnt <- c
                                bestEmpty <- ek
            if bestEmpty <> 0L then
                fromBucket.Remove(key) |> ignore
                ledger.Owners.Remove(key) |> ignore
                fromBucket.Add(bestEmpty) |> ignore
                ledger.Owners.[bestEmpty] <- fromIdx
                true
            else
                false

        let trySwapOrAbsorb (allowOuterReloc: bool) (fromIdx: int) (key: int64) : bool =
            let fromBucket = ledger.Buckets.[fromIdx]
            if key = ledger.Bases.[fromIdx] || fromBucket.Count <= 1 then
                false
            else
                let ownCnt, toIdx, toCnt, _ = classifyCell fromIdx key
                let isTailCandidate =
                    toIdx >= 0 &&
                    ((ownCnt = 1 && toCnt >= 2) ||
                     (ownCnt = 2 && toCnt >= 4 && isConnectedWithout offsets ledger.Bases.[fromIdx] fromBucket key))
                if isTailCandidate then
                    let toBucket = ledger.Buckets.[toIdx]
                    let swapOpt =
                        toBucket
                        |> Seq.tryFind (fun sk ->
                            if sk = ledger.Bases.[toIdx] || toBucket.Count <= 1 || sk = key then
                                false
                            else
                                let sOwnCnt = countNeighborsOf toIdx sk -1L
                                let sFromCnt = countNeighborsOf fromIdx sk -1L
                                sFromCnt >= 2 &&
                                sFromCnt >= sOwnCnt &&
                                (sOwnCnt <= 1 || isConnectedWithout offsets ledger.Bases.[toIdx] toBucket sk))
                    match swapOpt with
                    | Some sk ->
                        if transferLedgerCell offsets ledger fromIdx toIdx key then
                            transferLedgerCell offsets ledger toIdx fromIdx sk |> ignore
                            true
                        else
                            false
                    | None ->
                        if toCnt >= 4 || (toCnt >= 3 && fromBucket.Count > targets.[fromIdx]) then
                            transferLedgerCell offsets ledger fromIdx toIdx key
                        elif allowOuterReloc && ownCnt = 1 then
                            tryRelocateOuterTail fromIdx key
                        else
                            false
                elif allowOuterReloc && ownCnt = 1 then
                    tryRelocateOuterTail fromIdx key
                else
                    false

        let snapshotBuf = ResizeArray<int64>()
        let runPass (allowOuterReloc: bool) =
            [| 0 .. ledger.Buckets.Length - 1 |]
            |> Array.fold (fun changed idx ->
                snapshotBuf.Clear()
                snapshotBuf.AddRange(ledger.Buckets.[idx])
                let rec scan i moved =
                    if i >= snapshotBuf.Count then
                        moved
                    else
                        let nextMoved = if trySwapOrAbsorb allowOuterReloc idx snapshotBuf.[i] then true else moved
                        scan (i + 1) nextMoved
                let movedInRoom = scan 0 false
                changed || movedInRoom) false

        let rec pass (passesLeft: int) (everMoved: bool) =
            if passesLeft <= 0 then
                everMoved
            else
                if runPass false then
                    pass (passesLeft - 1) true
                else
                    everMoved

        let movedNeighbors = pass (max 0 (maxPasses - 1)) false
        let movedOuter = if maxPasses > 0 then runPass true else false
        movedNeighbors || movedOuter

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
                let uniqueHxls =
                    cxl.Hxls
                    |> Array.filter (fun h -> seen.Add(packHxl h))
                let baseKey = packHxl cxl.Base
                let finalHxls =
                    match Array.isEmpty uniqueHxls && seen.Add(baseKey) with
                    | true -> [| cxl.Base |]
                    | false -> uniqueHxls
                let newBase =
                    match seen.Contains(baseKey) || not (Array.contains cxl.Base finalHxls) with
                    | true ->
                        match Array.tryHead finalHxls with
                        | Some h -> h
                        | None -> cxl.Base
                    | false -> cxl.Base
                seen.Add(packHxl newBase) |> ignore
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
                            let newBase =
                                match mainComp.Contains(packHxl cxl.Base) with
                                | true -> cxl.Base
                                | false -> mainArr.[0]
                            let keptHxls = cxl.Hxls |> Array.filter (fun h -> mainComp.Contains(packHxl h))
                            let finalHxls =
                                match Array.isEmpty keptHxls with
                                | true -> mainArr
                                | false -> keptHxls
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

    /// <summary>
    /// High-performance variant of <see cref="coxelChildren"/> that threads a caller-owned <c>HashSet&lt;int64&gt;</c>
    /// of occupied keys in place, avoiding per-branch array deduplication and set reconstruction.
    /// </summary>
    let coxelChildrenWithKeys (sqn : Sqn) (elv : int) (bsCx : Cxl) (tre : (Prp*Prp*Prp)[]) (occSet : HashSet<int64>) =
        let offsets = neighborOffsets sqn
        let cnt = (Array.length tre) - 1
        let desiredHostCount = int (prpVlu (let (_, c, _) = tre.[0] in c))
        let desiredChildCounts = Array.tail tre |> Array.map (fun (_, c, _) -> max 1 (int (prpVlu c)))
        let desiredChildrenTotal = desiredChildCounts |> Array.sum

        let finalParentHxls, chHx = expandHostForChildren offsets elv bsCx cnt occSet
        let initialHost = { bsCx with Hxls = finalParentHxls }

        let hostExtra = max 0 (finalParentHxls.Length - desiredHostCount)
        let preTargets = computeProportionalTargets desiredChildCounts (max cnt (desiredChildrenTotal - hostExtra))
        let adjustedTre =
            tre
            |> Array.mapi (fun i (r, c, l) ->
                match i = 0 with
                | true -> (r, c, l)
                | false -> (r, Count preTargets.[i - 1], l))

        let chBs = selectChildSeeds offsets chHx cnt occSet
        let ini = Array.map2 (fun a (b, c, d) -> a, b, c, d) chBs (Array.tail adjustedTre |> Array.take chBs.Length)
        let cxc1 = coxelWithKeys sqn elv ini occSet
        let updatedBsCx, repaired = repairMissingChildren sqn offsets elv initialHost cxc1 adjustedTre occSet

        let actualChildrenTotal = repaired |> Array.sumBy (fun c -> c.Hxls.Length)
        let postTargets = computeProportionalTargets desiredChildCounts (max actualChildrenTotal (desiredChildrenTotal - hostExtra))

        let rec pumpAndRebalance (cur: Cxl[]) (cyclesLeft: int) =
            match cyclesLeft <= 0 with
            | true -> cur
            | false ->
                let hostSet = HashSet<int64>(updatedBsCx.Hxls.Length + 1)
                hostSet.Add(packHxl updatedBsCx.Base) |> ignore
                updatedBsCx.Hxls |> Array.iter (fun h -> hostSet.Add(packHxl h) |> ignore)
                let ledger = ledgerOfCxls occSet cur
                growLedgerToBudget offsets hostSet ledger postTargets false
                growLedgerToBudget offsets hostSet ledger postTargets true
                rebalanceLedger offsets ledger postTargets false (cur.Length * 3)
                growLedgerToBudget offsets hostSet ledger postTargets false
                let refilled = ledgerToCxls elv cur ledger
                match refilled = cur with
                | true -> refilled
                | false -> pumpAndRebalance refilled (cyclesLeft - 1)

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
                    | true -> pumpAndRebalance repaired 2
                    | false -> repaired

                let chOcKeys = HashSet<int64>(occSet)
                chOcKeys.Add(packHxl updatedBsCx.Base) |> ignore
                updatedBsCx.Hxls |> Array.iter (fun h -> chOcKeys.Add(packHxl h) |> ignore)
                balanced |> Array.iter (fun cx ->
                    chOcKeys.Add(packHxl cx.Base) |> ignore
                    cx.Hxls |> Array.iter (fun h -> chOcKeys.Add(packHxl h) |> ignore))

                let finalCxc =
                    balanced |> Array.map (fun x -> 
                        let h2 = hxlChkKeys offsets elv chOcKeys x.Hxls
                        let baseCheck = hxlChkKeys offsets elv chOcKeys [|x.Base|]
                        let b2 = match baseCheck with | [||] -> x.Base | _ -> baseCheck.[0]
                        { x with Hxls = h2; Base = b2 })

                let verifiedAll = ensureContiguous sqn (Array.append [| updatedBsCx |] finalCxc)
                verifiedAll.[0], Array.tail verifiedAll

        occSet.Add(packHxl verifiedHost.Base) |> ignore
        verifiedHost.Hxls |> Array.iter (fun h -> occSet.Add(packHxl h) |> ignore)
        verifiedChildren |> Array.iter (fun cx ->
            occSet.Add(packHxl cx.Base) |> ignore
            cx.Hxls |> Array.iter (fun h -> occSet.Add(packHxl h) |> ignore))

        verifiedHost, verifiedChildren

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
        let occSet = hxlKeySet occ
        let verifiedHost, verifiedChildren = coxelChildrenWithKeys sqn elv bsCx tre occSet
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
                    compactifyLedger offsets occSet ledger targets 6
                | false ->
                    let rec cycle (cyclesLeft: int) =
                        match cyclesLeft <= 0 with
                        | true -> ()
                        | false ->
                            growLedgerToBudget offsets emptyHost ledger targets false
                            growLedgerToBudget offsets emptyHost ledger targets true
                            rebalanceLedger offsets ledger targets true (cxls.Length * 6)
                            growLedgerToBudget offsets emptyHost ledger targets false
                            cycle (cyclesLeft - 1)
                    cycle 2
                    compactifyLedger offsets occSet ledger targets 6 |> ignore
                    true
            match changed with
            | false -> cxls
            | true ->
                let final = ledgerToCxls elv cxls ledger
                let allOccKeys = HashSet<int64>(occSet)
                final |> Array.iter (fun cx -> cx.Hxls |> Array.iter (fun h -> allOccKeys.Add(packHxl h) |> ignore))
                let normalized =
                    final
                    |> Array.map (fun x ->
                        let h2 = hxlChkKeys offsets elv allOccKeys x.Hxls
                        let baseCheck = hxlChkKeys offsets elv allOccKeys [| x.Base |]
                        let b2 = match baseCheck with | [||] -> x.Base | _ -> baseCheck.[0]
                        { x with Hxls = h2; Base = b2 })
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
