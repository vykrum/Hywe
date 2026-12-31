namespace Hywe.Core

/// <summary> 
/// Coxel (Collection of Hexels) 
/// Defines the primary building blocks of the Hygrid Woven Ensemble. 
/// Orchestrates spatial configurations as the second stage in the hierarchy: Hexel-Coxel-Xyxel-Zaxel.
/// </summary>

module Coxel =
    open Hexel
    open System.Collections.Frozen

    /// <summary> Coxels are primarily a collections of unique hexels </summary>
    /// <summary> Coxel type properties </summary>
    type Prp = 
        | Label of string
        | Refid of string
        | Count of int

    /// <summary> Coxel type consists of hexels and properties. </summary>
    type Cxl = 
        {
            Name : Prp
            Rfid : Prp
            Size : Prp
            Seqn : Sqn
            Base : Hxl
            Hxls : Hxl[]
        }
        /// <summary>Total unique lattice cells occupied by this Coxel (combining <c>Base</c> and <c>Hxls</c>).</summary>
        member this.CellCount =
            match Array.isEmpty this.Hxls with
            | true -> 0
            | false ->
                let hs = System.Collections.Generic.HashSet<int64>(this.Hxls.Length + 1)
                hs.Add(packHxl this.Base) |> ignore
                this.Hxls |> Array.iter (fun h -> hs.Add(packHxl h) |> ignore)
                hs.Count

    /// <summary>
    /// Extracts the string value from any Coxel property (Prp) tag (Label, Refid, or Count).
    /// </summary>
    /// <example>
    /// <code>
    /// let label = Coxel.prpVlu (Coxel.Label "Lobby") // "Lobby"
    /// let count = Coxel.prpVlu (Coxel.Count 15)      // "15"
    /// </code>
    /// </example>
    let prpVlu = function 
        | Label s | Refid s -> s
        | Count i -> string i

    /// <summary>
    /// Serializes all cell coordinates of a Coxel into space-separated Base34 coordinate pairs (e.g. "0.0 2.0 1.-2").
    /// </summary>
    /// <example>
    /// <code>
    /// let coordsStr = Coxel.getCxlCoordsString room
    /// </code>
    /// </example>
    let getCxlCoordsString (cxl: Cxl) =
        Array.append [|cxl.Base|] cxl.Hxls 
        |> Array.map (fun h -> 
            let (x, y, _) = hxlCrd h
            sprintf "%s.%s" (toBase34 (int64 x)) (toBase34 (int64 y)))
        |> String.concat " "

    /// <summary>
    /// Serializes only the anchor base coordinate of a Coxel into a single Base34 coordinate pair (e.g. "0.0").
    /// </summary>
    /// <example>
    /// <code>
    /// let baseStr = Coxel.getBaseCoordString room
    /// </code>
    /// </example>
    let getBaseCoordString (cxl: Cxl) =
        let (x, y, _) = hxlCrd cxl.Base
        sprintf "%s.%s" (toBase34 (int64 x)) (toBase34 (int64 y))

    /// <summary>
    /// The primary deterministic spatial clustering engine. Concurrently grows multiple room clusters from their respective seed bases up to their target capacities while avoiding collisions and obstacles.
    /// </summary>
    /// <example>
    /// <code>
    /// let livingBase = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld Hexel.Sqn.VRCWEE
    /// let program = [| (livingBase, Coxel.Refid "1.0", Coxel.Count 15, Coxel.Label "Living") |]
    /// let rooms = Coxel.coxel Hexel.Sqn.VRCWEE 0 program [||]
    /// </code>
    /// </example>
    /// <summary>
    /// Internal/high-performance variant of <see cref="coxel"/> accepting a pre-built <c>HashSet&lt;int64&gt;</c> of occupied keys.
    /// </summary>
    let coxelWithKeys (sqn : Sqn) (elv : int) (ini : (Hxl*Prp*Prp*Prp)[]) (occBaseKeys : System.Collections.Generic.HashSet<int64>) = 
        let offsets = neighborOffsets sqn
        let bas = ini |> Array.map (fun (h, _, p, _) -> h, int (prpVlu p))
        let szn = ini |> Array.map (fun (_, _, y, z) -> y, z)
        let idn = ini |> Array.map (fun (h, r, _, _) -> h, r)

        let cnt = bas |> Array.map snd |> function [||] -> 0 | x -> Array.max x
        
        let acc = bas |> Array.map (fun (h, w) -> 
            let list = System.Collections.Generic.List<int64 * int>()
            list.Add(packHxl h, w)
            list)
        let ownSets = bas |> Array.map (fun (h, _) ->
            let s = System.Collections.Generic.HashSet<int64>()
            s.Add(packHxl h) |> ignore
            s)
        
        let occKeys = System.Collections.Generic.HashSet<int64>(occBaseKeys)
        bas |> Array.iter (fun (h, _) -> occKeys.Add(packHxl h) |> ignore)
        let baseKeys = bas |> Array.map (fun (h, w) -> packHxl h, w)
        let invalidKey = packXY 0 0
        let cursors = Array.zeroCreate<int> acc.Length
        let localBatchSet = System.Collections.Generic.HashSet<int64>()
            
        let rec clsts (hxo : (int64 * int)[]) (occKeys : System.Collections.Generic.HashSet<int64>) (acc : System.Collections.Generic.List<int64 * int>[]) (cnt : int) = 
            match cnt with 
            | c when c < 1 -> acc
            | _ -> 
                localBatchSet.Clear()
                let hx1 = Array.zeroCreate<int64 * int> acc.Length
                let inc = Array.zeroCreate<int64 * int> acc.Length
                for i = 0 to acc.Length - 1 do
                    let (_, count) = hxo.[i]
                    let nextWeight = count - 1
                    if nextWeight < 0 then
                        hx1.[i] <- (invalidKey, -1)
                        inc.[i] <- (invalidKey, -1)
                    else
                        let row = acc.[i]
                        let ownSet = ownSets.[i]
                        let mutable j = cursors.[i]
                        let mutable firstOpenJ = -1
                        let mutable scanLimit = row.Count
                        let mutable fbJ = -1
                        let mutable fbNk = 0L
                        let mutable fbScore = System.Int32.MinValue
                        let mutable chosenJ = -1
                        let mutable chosenNk = 0L
                        while j < scanLimit && chosenJ = -1 do
                            let k, _ = row.[j]
                            let kx = unpackX k
                            let ky = unpackY k
                            let mutable hasFree = false
                            let mutable foundLocal = false
                            let mutable bestLocalNk = 0L
                            let mutable bestLocalScore = System.Int32.MinValue
                            let mutable d = 0
                            while d < offsets.Length && bestLocalScore < 3 do
                                let dx, dy = offsets.[d]
                                let nk = packXY (kx + dx) (ky + dy)
                                if nk <> k && not (occKeys.Contains(nk)) && not (localBatchSet.Contains(nk)) then
                                    hasFree <- true
                                    let nx = unpackX nk
                                    let ny = unpackY nk
                                    let mutable ownNbrs = 0
                                    let mutable otherNbrs = 0
                                    let mutable d2 = 0
                                    while d2 < offsets.Length && otherNbrs <= 3 do
                                        let dx2, dy2 = offsets.[d2]
                                        let adj = packXY (nx + dx2) (ny + dy2)
                                        if ownSet.Contains(adj) then
                                            ownNbrs <- ownNbrs + 1
                                        elif occKeys.Contains(adj) then
                                            otherNbrs <- otherNbrs + 1
                                        d2 <- d2 + 1
                                    let score = ownNbrs - otherNbrs
                                    if ownNbrs >= otherNbrs && (not foundLocal || score > bestLocalScore) then
                                        foundLocal <- true
                                        bestLocalScore <- score
                                        bestLocalNk <- nk
                                    if fbJ = -1 || score > fbScore then
                                        fbScore <- score
                                        fbNk <- nk
                                        fbJ <- j
                                d <- d + 1
                            if hasFree && firstOpenJ = -1 then
                                firstOpenJ <- j
                                let bounded = j + 16
                                if bounded < scanLimit then scanLimit <- bounded
                            if foundLocal then
                                chosenJ <- j
                                chosenNk <- bestLocalNk
                            j <- j + 1
                        if chosenJ >= 0 then
                            cursors.[i] <- firstOpenJ
                            localBatchSet.Add(chosenNk) |> ignore
                            occKeys.Add(chosenNk) |> ignore
                            hx1.[i] <- (fst row.[chosenJ], nextWeight)
                            inc.[i] <- (chosenNk, nextWeight)
                        elif fbJ >= 0 then
                            cursors.[i] <- firstOpenJ
                            localBatchSet.Add(fbNk) |> ignore
                            occKeys.Add(fbNk) |> ignore
                            hx1.[i] <- (fst row.[fbJ], nextWeight)
                            inc.[i] <- (fbNk, nextWeight)
                        else
                            cursors.[i] <- row.Count
                            hx1.[i] <- (invalidKey, -1)
                            inc.[i] <- (invalidKey, -1)

                let rec updateAcc i =
                    match i < acc.Length with
                    | false -> ()
                    | true ->
                        let newEl = inc.[i]
                        let k, w = newEl
                        if w >= 0 then
                            acc.[i].Add(newEl)
                            ownSets.[i].Add(k) |> ignore
                        updateAcc (i + 1)
                updateAcc 0
                
                clsts hx1 occKeys acc (cnt - 1)

        let cls = 
            clsts baseKeys occKeys acc cnt
            |> Array.map (fun row -> 
                row.ToArray()
                |> Array.filter (fun (_, z) -> z >= 0)
                |> Array.map (fun (k, _) -> unpackAV elv k))

        Array.map3 (fun (y, z) (h, r) (cluster: Hxl[]) ->
                let clusterOcc = System.Collections.Generic.HashSet<int64>(occBaseKeys)
                cluster |> Array.iter (fun c -> clusterOcc.Add(packHxl c) |> ignore)
                let hx1 = hxlChkKeys offsets elv clusterOcc cluster

                match hx1 with
                | [||] ->
                    {
                        Name = z; Rfid = r; Size = y; Seqn = sqn
                        Base = identity elv; Hxls = [||]
                    }
                | _ ->
                    let head = hx1.[0]
                    let rest = hx1 |> Array.filter (fun x -> x <> head && x <> identity elv)
                    {
                        Name = z; Rfid = r; Size = y; Seqn = sqn
                        Base = head; Hxls = rest
                    }
            ) szn idn cls

    let coxel (sqn : Sqn) (elv : int) (ini : (Hxl*Prp*Prp*Prp)[]) (occ : Hxl[]) = 
        coxelWithKeys sqn elv ini (hxlKeySet occ)

    let internal computeProportionalTargets (desired: int[]) (totalBudget: int) =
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

    let internal isBlocked (occSet: System.Collections.Generic.HashSet<int64>) (localSet: System.Collections.Generic.HashSet<int64>) (k: int64) =
        occSet.Contains(k) || localSet.Contains(k)

    let internal openNeighborCountKey (offsets: (int * int)[]) (occSet: System.Collections.Generic.HashSet<int64>) (localSet: System.Collections.Generic.HashSet<int64>) (k: int64) =
        let x = unpackX k
        let y = unpackY k
        offsets
        |> Array.filter (fun (dx, dy) -> not (isBlocked occSet localSet (packXY (x + dx) (y + dy))))
        |> Array.length

    let private viableHostCells (offsets: (int * int)[]) (hostHxls: Hxl[]) (occSet: System.Collections.Generic.HashSet<int64>) =
        let localSet = hxlKeySet hostHxls
        hostHxls
        |> Array.filter (fun x -> AV(hxlCrd x) = x && openNeighborCountKey offsets occSet localSet (packHxl x) > 0)
        |> Array.sortByDescending (fun x -> openNeighborCountKey offsets occSet localSet (packHxl x))

    let private expandHostForChildren (offsets: (int * int)[]) (elv: int) (bsCx: Cxl) (needed: int) (occSet: System.Collections.Generic.HashSet<int64>) =
        let initial =
            match Array.isEmpty bsCx.Hxls with
            | true -> [| unpackAV elv (packHxl bsCx.Base) |]
            | false -> bsCx.Hxls
        let maxSteps = max 12 (needed * 4)

        let checkCur (cur: Hxl[]) =
            let chkSet = System.Collections.Generic.HashSet<int64>(occSet)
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

    let private sortAngularly (cells: Hxl[]) =
        match cells.Length <= 1 with
        | true -> cells
        | false ->
            let coords = cells |> Array.map hxlCrd
            let cx = (coords |> Array.sumBy (fun (x, _, _) -> float x)) / float coords.Length
            let cy = (coords |> Array.sumBy (fun (_, y, _) -> float y)) / float coords.Length
            cells
            |> Array.sortBy (fun h ->
                let x, y, _ = hxlCrd h
                System.Math.Atan2(float y - cy, float x - cx))

    let private selectChildSeeds
        (offsets: (int * int)[])
        (hostHxls: Hxl[])
        (viableSeeds: Hxl[])
        (needed: int)
        (occSet: System.Collections.Generic.HashSet<int64>) =
        match needed <= 0 || Array.isEmpty viableSeeds with
        | true -> [||]
        | false ->
            let hostSet = hxlKeySet hostHxls
            let ordered = sortAngularly viableSeeds
            match ordered.Length <= needed with
            | true -> ordered
            | false ->
                let m = ordered.Length
                Array.init needed (fun i ->
                    let startIdx = (i * m) / needed
                    let endIdx = ((i + 1) * m) / needed
                    let mutable best = ordered.[startIdx]
                    let mutable bestOpen = openNeighborCountKey offsets occSet hostSet (packHxl best)
                    for idx = startIdx + 1 to endIdx - 1 do
                        let cand = ordered.[idx]
                        let openCnt = openNeighborCountKey offsets occSet hostSet (packHxl cand)
                        if openCnt > bestOpen then
                            bestOpen <- openCnt
                            best <- cand
                    best)

    /// <summary>
    /// Returns viable parent-boundary cells on <paramref name="hostHxls"/> that have at least one open
    /// (unoccupied) neighbor on the lattice, ordered angularly around the host centroid for clean perimeter indexing.
    /// </summary>
    let hostBoundaryCells (sqn : Sqn) (hostHxls : Hxl[]) (occSet : System.Collections.Generic.HashSet<int64>) : Hxl[] =
        let offsets = neighborOffsets sqn
        viableHostCells offsets hostHxls occSet |> sortAngularly

    let private synthesizeChildrenWithSeeds
        (sqn : Sqn)
        (elv : int)
        (initialHost : Cxl)
        (tre : (Prp*Prp*Prp)[])
        (occSet : System.Collections.Generic.HashSet<int64>)
        (chBs : Hxl[]) =
        let cnt = (Array.length tre) - 1
        let desiredHostCount = int (prpVlu (let (_, c, _) = tre.[0] in c))
        let desiredChildCounts = Array.tail tre |> Array.map (fun (_, c, _) -> max 1 (int (prpVlu c)))
        let desiredChildrenTotal = desiredChildCounts |> Array.sum

        let hostExtra = max 0 (initialHost.Hxls.Length - desiredHostCount)
        let preTargets = computeProportionalTargets desiredChildCounts (max cnt (desiredChildrenTotal - hostExtra))
        let adjustedTre =
            tre
            |> Array.mapi (fun i (r, c, l) ->
                match i = 0 with
                | true -> (r, c, l)
                | false -> (r, Count preTargets.[i - 1], l))

        let seedCount = min chBs.Length (Array.length tre - 1)
        let ini = Array.map2 (fun a (b, c, d) -> a, b, c, d) (chBs |> Array.take seedCount) (Array.tail adjustedTre |> Array.take seedCount)
        let childOccSet = System.Collections.Generic.HashSet<int64>(occSet)
        childOccSet.Add(packHxl initialHost.Base) |> ignore
        initialHost.Hxls |> Array.iter (fun h -> childOccSet.Add(packHxl h) |> ignore)
        let origSizes = Array.tail tre |> Array.map (fun (_, c, _) -> c)
        let cxc1 =
            coxelWithKeys sqn elv ini childOccSet
            |> Array.mapi (fun i cx ->
                match cx.Hxls with
                | [||] -> { cx with Size = origSizes.[i]; Base = identity elv; Hxls = [||] }
                | hs -> { cx with Size = origSizes.[i]; Base = hs.[0] })
        initialHost, cxc1

    /// <summary>
    /// High-performance variant of <see cref="coxelChildrenFromSeeds"/> that grows child Coxels from caller-supplied
    /// parent-boundary base seeds using a pre-built <c>HashSet&lt;int64&gt;</c> of occupied keys.
    /// </summary>
    let coxelChildrenFromSeedsWithKeys
        (sqn : Sqn)
        (elv : int)
        (bsCx : Cxl)
        (tre : (Prp*Prp*Prp)[])
        (childSeeds : Hxl[])
        (occSet : System.Collections.Generic.HashSet<int64>) =
        synthesizeChildrenWithSeeds sqn elv bsCx tre occSet childSeeds

    /// <summary>
    /// Generates child Coxels around a parent host Coxel using explicitly chosen parent-boundary base seeds.
    /// Useful for joint base-selection optimizers that search over seed placements.
    /// </summary>
    let coxelChildrenFromSeeds
        (sqn : Sqn)
        (elv : int)
        (bsCx : Cxl)
        (tre : (Prp*Prp*Prp)[])
        (childSeeds : Hxl[])
        (occ : Hxl[]) =
        let occSet = hxlKeySet occ
        let updatedHost, children = coxelChildrenFromSeedsWithKeys sqn elv bsCx tre childSeeds occSet
        let verifiedOcc =
            Array.concat [|
                occ
                [| updatedHost.Base |]
                updatedHost.Hxls
                children |> Array.collect (fun cx -> Array.append [| cx.Base |] cx.Hxls)
            |]
            |> hxlUni 2
        updatedHost, children, verifiedOcc

    /// <summary>
    /// Selects <paramref name="needed"/> perimeter seed cells around the host centroid,
    /// optionally steering the child with the largest descendant subtree into the most open angular sector.
    /// Zero RNG: identical inputs always produce bit-identical outputs.
    /// </summary>
    let private selectChildSeedsWeighted
        (offsets: (int * int)[])
        (hostHxls: Hxl[])
        (viableSeeds: Hxl[])
        (needed: int)
        (childWeights: int[])
        (occSet: System.Collections.Generic.HashSet<int64>) =
        let baseSeeds = selectChildSeeds offsets hostHxls viableSeeds needed occSet
        if baseSeeds.Length <= 1 || childWeights.Length <> baseSeeds.Length then
            baseSeeds
        else
            let maxW = childWeights |> Array.max
            let minW = childWeights |> Array.min
            // Only rotate sectors for genuine multi-room hubs (descendant count >= 3)
            if maxW < 3 || maxW <= minW then
                baseSeeds
            else
                // Compute open-neighbor score for each chosen sector seed and rotate/assign deterministically
                // so the highest-weight hub child gets the seed facing the widest open frontier.
                let hostSet = hxlKeySet hostHxls
                let seedScores =
                    baseSeeds |> Array.map (fun h -> openNeighborCountKey offsets occSet hostSet (packHxl h))
                let bestSectorIdx =
                    [| 0 .. seedScores.Length - 1 |]
                    |> Array.maxBy (fun i -> seedScores.[i], -i)
                let hubChildIdx =
                    [| 0 .. childWeights.Length - 1 |]
                    |> Array.maxBy (fun i -> childWeights.[i], -i)
                if hubChildIdx = bestSectorIdx then
                    baseSeeds
                else
                    // Rotate sector ring deterministically so hubChildIdx lands on bestSectorIdx
                    // while preserving contiguous sibling angular ordering.
                    let m = baseSeeds.Length
                    let shift = (bestSectorIdx - hubChildIdx + m) % m
                    Array.init m (fun i -> baseSeeds.[(i + shift) % m])

    /// <summary>
    /// High-performance variant of <see cref="coxelChildrenWithKeys"/> that accepts per-child subtree
    /// descendant weights so hub children (parents of many descendants) claim the most open frontier sector.
    /// </summary>
    let coxelChildrenWithKeysWeighted (sqn : Sqn) (elv : int) (bsCx : Cxl) (tre : (Prp*Prp*Prp)[]) (childWeights : int[]) (occSet : System.Collections.Generic.HashSet<int64>) =
        let offsets = neighborOffsets sqn
        let cnt = (Array.length tre) - 1
        let finalParentHxls, chHx = expandHostForChildren offsets elv bsCx cnt occSet
        let initialHost = { bsCx with Hxls = finalParentHxls }
        let chBs = selectChildSeedsWeighted offsets finalParentHxls chHx cnt childWeights occSet
        synthesizeChildrenWithSeeds sqn elv initialHost tre occSet chBs

    /// <summary>
    /// High-performance variant of <see cref="coxelChildren"/> that threads a caller-owned <c>HashSet&lt;int64&gt;</c>
    /// of occupied keys, expanding the host if needed, selecting child seeds, and synthesizing child Coxels.
    /// </summary>
    let coxelChildrenWithKeys (sqn : Sqn) (elv : int) (bsCx : Cxl) (tre : (Prp*Prp*Prp)[]) (occSet : System.Collections.Generic.HashSet<int64>) =
        let offsets = neighborOffsets sqn
        let cnt = (Array.length tre) - 1
        let finalParentHxls, chHx = expandHostForChildren offsets elv bsCx cnt occSet
        let initialHost = { bsCx with Hxls = finalParentHxls }
        let chBs = selectChildSeeds offsets finalParentHxls chHx cnt occSet
        synthesizeChildrenWithSeeds sqn elv initialHost tre occSet chBs

    /// <summary>
    /// Generates child Coxels hierarchically grown around a parent Coxel host according to a branch specification.
    /// </summary>
    /// <param name="sqn">Traversal sequence.</param>
    /// <param name="elv">Elevation layer.</param>
    /// <param name="bsCx">Parent host Coxel.</param>
    /// <param name="tre">Array of (RefId, Count, Label) specifications for the branch.</param>
    /// <param name="occ">Already occupied hexels.</param>
    /// <returns>Updated parent Coxel, generated child Coxels, and updated occupied hexels.</returns>
    /// <example>
    /// <code>
    /// let branch = [| (Refid "1", Count 4, Label "Living"); (Refid "1.1", Count 2, Label "Balcony") |]
    /// let updatedParent, children, newOcc = Coxel.coxelChildren Hexel.Sqn.VRCWEE 0 parentCxl branch occ
    /// </code>
    /// </example>
    let coxelChildren (sqn : Sqn) (elv : int) (bsCx : Cxl) (tre : (Prp*Prp*Prp)[]) (occ : Hxl[]) =
        let occSet = hxlKeySet occ
        let updatedHost, children = coxelChildrenWithKeys sqn elv bsCx tre occSet
        let verifiedOcc =
            Array.concat [|
                occ
                [| updatedHost.Base |]
                updatedHost.Hxls
                children |> Array.collect (fun cx -> Array.append [| cx.Base |] cx.Hxls)
            |]
            |> hxlUni 2
        updatedHost, children, verifiedOcc

    /// <summary>
    /// Creates the base/root Coxel for a layout, either initialized from entry point coordinates or inherited from a parent Coxel.
    /// </summary>
    /// <param name="sqn">Traversal sequence.</param>
    /// <param name="elv">Elevation layer.</param>
    /// <param name="bsAtr">Base coordinate string (e.g. "0" or "10,20").</param>
    /// <param name="entryFallback">Fallback coordinate hexel if bsAtr is "0".</param>
    /// <param name="id">Property identifier for the root.</param>
    /// <param name="ct">Property count / cell capacity.</param>
    /// <param name="lb">Property label.</param>
    /// <param name="occ">Already occupied hexels.</param>
    /// <param name="bsHxSetOverride">Optional parent Coxel to inherit footprint from.</param>
    /// <returns>Tuple of the constructed root Coxel and the updated occupied hexel array.</returns>
    /// <example>
    /// <code>
    /// let rootCxl, occ =
    ///     Coxel.createBaseCoxel
    ///         Hexel.Sqn.VRCWEE
    ///         0
    ///         "0"
    ///         (Hexel.identity 0)
    ///         (Refid "1")
    ///         (Count 6)
    ///         (Label "Hall")
    ///         [||]
    ///         None
    /// </code>
    /// </example>
    let createBaseCoxel (sqn : Sqn) (elv : int) (bsAtr : string) (entryFallback : Hxl) (id : Prp) (ct : Prp) (lb : Prp) (occ : Hxl[]) (bsHxSetOverride : Cxl option) =
        match bsHxSetOverride with
        | Some parentCxl ->
            let updatedHxls = 
                parentCxl.Hxls 
                |> Array.map (fun h -> 
                    let (x, y, _) = hxlCrd h
                    AV(x, y, elv))
            
            let (bx, by, _) = hxlCrd parentCxl.Base
            let baseHx = AV(bx, by, elv)
            let hxlsWithStatus = hxlChk sqn elv occ updatedHxls

            let rootCxl = {
                Name = parentCxl.Name
                Rfid = id 
                Size = parentCxl.Size
                Seqn = sqn
                Base = baseHx
                Hxls = hxlsWithStatus
            }
            let updatedOcc = Array.append occ (Array.append [|baseHx|] updatedHxls) |> hxlUni 1
            rootCxl, updatedOcc
        | None ->
            let bsHx = 
                match bsAtr with
                | "0" -> entryFallback
                | _ ->
                    let parts = bsAtr.Split ','
                    match parts with
                    | [| xStr; yStr |] ->
                        match System.Int32.TryParse(xStr.Trim()), System.Int32.TryParse(yStr.Trim()) with
                        | (true, x), (true, y) -> AV(x, y, elv)
                        | _ -> entryFallback
                    | _ -> entryFallback
            
            let cti = match ct with | Count x when x > 0 -> Count (x - 1) | _ -> Count 0
            let ac0 = coxel sqn elv [| bsHx, id, cti, lb |] occ
            match Array.tryHead ac0 with
            | None -> 
                let emptyCxl = { Name = lb; Rfid = id; Size = ct; Seqn = sqn; Base = bsHx; Hxls = [||] }
                emptyCxl, occ
            | Some firstCxl ->
                let refinedHxls = Array.except occ (Array.append [| firstCxl.Base |] firstCxl.Hxls)
                let rootCxl = { firstCxl with Hxls = refinedHxls }
                let updatedOcc = Array.concat [| occ; [|bsHx|]; refinedHxls |] |> hxlUni 1
                rootCxl, updatedOcc

    /// <summary>
    /// Calculates the number of exposed, unblocked perimeter hexels for each room in an array of Coxels.
    /// </summary>
    /// <example>
    /// <code>
    /// let exposures = Coxel.cxlExp rooms Hexel.Sqn.VRCWEE 0
    /// </code>
    /// </example>
    let cxlExp (cxl : Cxl[]) (sqn : Sqn) (elv : int)= 
        let offsets = neighborOffsets sqn
        let occKeys = System.Collections.Generic.HashSet<int64>()
        cxl |> Array.iter (fun x -> x.Hxls |> Array.iter (fun h -> occKeys.Add(packHxl h) |> ignore))
        let cxlAvl (cx:Cxl) =
            let seen = System.Collections.Generic.HashSet<int64>()
            cx.Hxls
            |> Array.filter (fun x ->
                let k = packHxl x
                seen.Add(k) && availableKeys offsets occKeys k > 0)
            |> Array.length
        cxl |> Array.map cxlAvl

    /// <summary> Coxel Offseted Boundary Wrap </summary>
    let (|Collinear|Turning|) (p1: int * int, p2: int * int, p3: int * int) =
        let (x1, y1), (x2, y2), (x3, y3) = p1, p2, p3
        let crossProduct = (y2 - y1) * (x3 - x2) - (y3 - y2) * (x2 - x1)
        match crossProduct = 0 with | true -> Collinear | false -> Turning

    let private loopAbsArea2 (pts: (int * int)[]) =
        let n = pts.Length
        match n < 3 with
        | true -> 0L
        | false ->
            [| 0 .. n - 1 |]
            |> Array.sumBy (fun i ->
                let x1, y1 = pts.[i]
                let x2, y2 = pts.[(i + 1) % n]
                int64 x1 * int64 y2 - int64 x2 * int64 y1)
            |> abs

    let private cxlPrmLoopsWith (divisor : int) (cxl : Cxl) (elv : int) : (int * int)[][] =
        let rec clean points =
            match points with
            | p1 :: p2 :: p3 :: rest ->
                match (p1, p2, p3) with
                | Collinear -> clean (p1 :: p3 :: rest)
                | Turning   -> p1 :: clean (p2 :: p3 :: rest)
            | _ -> points

        match Array.isEmpty cxl.Hxls with
        | true -> [||]
        | false ->
            let offsets = neighborOffsets cxl.Seqn
            let inside = hxlKeySet cxl.Hxls
            let visited = System.Collections.Generic.Dictionary<int64, int>()
            let maxSteps = inside.Count * 6 + 6

            let isVisited k d =
                let mutable mask = 0
                visited.TryGetValue(k, &mask) && (mask &&& (1 <<< d)) <> 0

            let markVisited k d =
                let mutable mask = 0
                visited.TryGetValue(k, &mask) |> ignore
                let bit = 1 <<< d
                match (mask &&& bit) <> 0 with
                | true -> false
                | false ->
                    visited.[k] <- mask ||| bit
                    true

            let nextEdge (k: int64) (d: int) =
                let x = unpackX k
                let y = unpackY k
                let d1 = (d + 1) % 6
                let dx1, dy1 = offsets.[d1]
                let k1 = packXY (x + dx1) (y + dy1)
                match inside.Contains(k1) with
                | false -> k, d1
                | true -> k1, (d + 5) % 6

            let traceLoop (startK: int64) (startD: int) =
                let pts = System.Collections.Generic.List<int * int>()
                let rec walk k d rem =
                    match rem <= 0 || not (markVisited k d) with
                    | true -> ()
                    | false ->
                        let x = unpackX k
                        let y = unpackY k
                        let dx, dy = offsets.[d]
                        pts.Add((2 * x + dx) / divisor, (2 * y + dy) / divisor)
                        let nk, nd = nextEdge k d
                        walk nk nd (rem - 1)
                walk startK startD maxSteps
                pts |> Seq.distinct |> Seq.toList |> clean |> List.toArray

            let loops = System.Collections.Generic.List<(int * int)[]>()
            inside
            |> Seq.iter (fun k ->
                let x = unpackX k
                let y = unpackY k
                [| 0 .. 5 |]
                |> Array.iter (fun d ->
                    let dx, dy = offsets.[d]
                    let nk = packXY (x + dx) (y + dy)
                    match not (inside.Contains(nk)) && not (isVisited k d) with
                    | true ->
                        let loopPts = traceLoop k d
                        match loopPts.Length >= 3 with
                        | true -> loops.Add(loopPts)
                        | false -> ()
                    | false -> ()))

            loops.ToArray()
            |> Array.sortByDescending loopAbsArea2

    /// <summary>
    /// Computes all closed 2D perimeter boundary loops of a room cluster (outer perimeter first, followed by any interior island hole loops).
    /// </summary>
    /// <param name="cxl">The room cluster Coxel.</param>
    /// <param name="elv">The elevation layer index.</param>
    /// <returns>Array of boundary loops, sorted largest-area-first (outer loop at index 0, holes thereafter).</returns>
    /// <example>
    /// <code>
    /// let loops = Coxel.cxlPrmLoops room 0
    /// </code>
    /// </example>
    let cxlPrmLoops (cxl : Cxl) (elv : int) =
        cxlPrmLoopsWith 2 cxl elv

    /// <summary>
    /// Computes all closed 2D perimeter boundary loops of a room cluster in 2x half-unit integer coordinates (outer perimeter first, followed by any interior island hole loops).
    /// </summary>
    /// <param name="cxl">The room cluster Coxel.</param>
    /// <param name="elv">The elevation layer index.</param>
    /// <returns>Array of 2x-scaled boundary loops, sorted largest-area-first (outer loop at index 0, holes thereafter).</returns>
    /// <example>
    /// <code>
    /// let loops2x = Coxel.cxlPrmLoops2x room 0
    /// </code>
    /// </example>
    let cxlPrmLoops2x (cxl : Cxl) (elv : int) =
        cxlPrmLoopsWith 1 cxl elv

    /// <summary>
    /// Computes the continuous 2D outer perimeter boundary coordinates along the outer edge of a room cluster.
    /// </summary>
    /// <example>
    /// <code>
    /// let perimeterCoords = Coxel.cxlPrm room 0
    /// </code>
    /// </example>
    let cxlPrm (cxl : Cxl) (elv : int) =
        cxlPrmLoopsWith 2 cxl elv |> Array.tryHead |> Option.defaultValue [||]

    /// <summary>
    /// Computes the continuous 2D outer perimeter boundary coordinates along the outer edge of a room cluster in 2x half-unit integer coordinates (preserving .5 midpoints without truncation).
    /// </summary>
    /// <param name="cxl">The room cluster Coxel.</param>
    /// <param name="elv">The elevation layer index.</param>
    /// <returns>Array of 2x-scaled (x, y) integer boundary coordinates.</returns>
    /// <example>
    /// <code>
    /// let perimeter2x = Coxel.cxlPrm2x room 0
    /// </code>
    /// </example>
    let cxlPrm2x (cxl : Cxl) (elv : int) =
        cxlPrmLoopsWith 1 cxl elv |> Array.tryHead |> Option.defaultValue [||]

    /// <summary>
    /// Computes the geometric centroid cell coordinate (x, y) of a room cluster, finding the nearest member hexel to the true mathematical center.
    /// </summary>
    /// <example>
    /// <code>
    /// let (cx, cy) = Coxel.cxlCnt room
    /// </code>
    /// </example>
    let cxlCnt (cxl : Cxl): int * int = 
        match cxl.Hxls with
        | [||] -> (-10, -10) 
        | hxls ->
            let hxXY = hxls |> Array.map (fun a -> let x, y, _ = hxlCrd a in x, y)
            let numPoints = float hxXY.Length
            let sumX = hxXY |> Array.sumBy (fst >> float)
            let sumY = hxXY |> Array.sumBy (snd >> float)
            let centerX = sumX / numPoints
            let centerY = sumY / numPoints
            
            let closestHxl = hxls |> Array.minBy (fun hxl ->
                let x, y, _ = hxlCrd hxl
                let dx = float x - centerX
                let dy = float y - centerY
                dx*dx + dy*dy)
            let finalX, finalY, _ = hxlCrd closestHxl
            (finalX, finalY)

    /// <summary>
    /// Computes the topological spatial adjacency matrix across all room clusters, determining which spaces share common boundary walls.
    /// </summary>
    /// <example>
    /// <code>
    /// let names, adjacencyMatrix = Coxel.cxlAdj rooms
    /// </code>
    /// </example>
    let cxlAdj (cxls: Cxl[]) =
        match cxls with
        | [||] -> [||], [||]
        | _ ->
            let sqn = cxls.[0].Seqn
            let elv = 0 
            let getFullHxls (c: Cxl) = Array.append [|c.Base|] c.Hxls |> hxlUni 1
            let coxelSets = cxls |> Array.map (fun c -> (getFullHxls c).ToFrozenSet())
            let allHalos = cxls |> Array.map (fun c ->
                let roomHxls = getFullHxls c
                roomHxls 
                |> Array.collect (adjacent sqn)
                |> Array.map (fun h -> AV(hxlCrd h))
                |> Array.distinct
                |> Array.filter (fun h -> not (Array.contains h roomHxls)))

            let names = cxls |> Array.map (fun c -> prpVlu c.Name)
            let matrix = allHalos |> Array.mapi (fun i halo ->
                coxelSets |> Array.mapi (fun j otherSet ->
                    match i = j with | true -> false | false -> halo |> Array.exists (fun h -> otherSet.Contains(h))))
            names, matrix
