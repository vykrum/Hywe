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
    let coxel (sqn : Sqn) (elv : int) (ini : (Hxl*Prp*Prp*Prp)[]) (occ : Hxl[]) = 
        let bas = ini |> Array.map (fun (h, _, p, _) -> h, int (prpVlu p))
        let szn = ini |> Array.map (fun (_, _, y, z) -> y, z)
        let idn = ini |> Array.map (fun (h, r, _, _) -> h, r)

        let cnt = bas |> Array.map snd |> function [||] -> 0 | x -> Array.max x
        
        let acc = bas |> Array.map (fun x -> 
            let list = System.Collections.Generic.List<Hxl * int>()
            list.Add(x)
            list)
        
        let initialOcc = Array.append occ (getHxls bas)
        let occSet = hxlSet initialOcc
            
        let rec clsts (hxo : (Hxl * int)[]) (elv : int) (occSet : System.Collections.Generic.HashSet<Hxl>) (acc : System.Collections.Generic.List<Hxl * int>[]) (cnt : int) = 
            match cnt with 
            | c when c < 1 -> acc
            | _ -> 
                let hx1 = 
                    acc |> Array.mapi (fun i row ->
                        let (_, count) = hxo.[i]
                        
                        let rec findPoint j =
                            match j < row.Count with
                            | false -> None
                            | true ->
                                let h, _ = row.[j]
                                match availableSet sqn elv h occSet > 0 with
                                | true -> Some h
                                | false -> findPoint (j + 1)
                        
                        match findPoint 0 with
                        | Some h -> (h, count - 1)
                        | None   -> (hxlVld sqn (RV(0,0,elv)), 0xFFFFFFFF)
                    )

                let inc = incrementsSet sqn elv hx1 occSet
                                
                let rec updateAcc i =
                    match i < acc.Length with
                    | false -> ()
                    | true ->
                        let newEl = inc.[i]
                        acc.[i].Add(newEl)
                        let h, _ = newEl
                        let x, y, z = hxlCrd h
                        occSet.Add(AV(x, y, z)) |> ignore
                        updateAcc (i + 1)
                updateAcc 0
                
                clsts hx1 elv occSet acc (cnt - 1)

        let cls = 
            clsts bas elv occSet acc cnt
            |> Array.map (fun row -> 
                row.ToArray() |> Array.filter (fun (_, z) -> z >= 0))
            
        let cl1 = cls |> Array.map getHxls

        Array.map3 (fun (y, z) (h, r) (cluster: Hxl[]) ->
                let clusterOcc = hxlSet (Array.append occ cluster)
                let hx1 = hxlChkSet sqn elv clusterOcc cluster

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
            ) szn idn cl1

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
    let private normalizeAV elv h =
        let (x, y, _) = hxlCrd h
        AV(x, y, elv)

    let private toAVSet elv (hxls: Hxl[]) =
        hxls |> Array.map (normalizeAV elv) |> Set.ofArray

    let private toFrozenAVSet elv (hxls: Hxl[]) =
        System.Collections.Frozen.FrozenSet.ToFrozenSet(hxls |> Array.map (normalizeAV elv))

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
    /// let connected = Coxel.isConnected sqn rooms.[0]
    /// </code>
    /// </example>
    let isConnected (sqn: Sqn) (cxl: Cxl) : bool =
        let (_, _, elv) = hxlCrd cxl.Base
        let all = Array.append [| cxl.Base |] cxl.Hxls |> Array.map (normalizeAV elv) |> Array.distinct
        match all.Length <= 1 with
        | true -> true
        | false ->
            let cellSet = toFrozenAVSet elv all
            let rec bfs (frontier: Hxl[]) (visited: Set<Hxl>) =
                match Array.isEmpty frontier with
                | true -> visited.Count = cellSet.Count
                | false ->
                    let nextFrontier =
                        frontier
                        |> Array.collect (fun curr -> (adjacent sqn curr) |> Array.tail)
                        |> Array.map (normalizeAV elv)
                        |> Array.distinct
                        |> Array.filter (fun n -> cellSet.Contains(n) && not (Set.contains n visited))
                    let nextVisited = nextFrontier |> Array.fold (fun acc n -> Set.add n acc) visited
                    bfs nextFrontier nextVisited

            let start = normalizeAV elv cxl.Base
            bfs [| start |] (Set.singleton start)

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
    /// let touching = Coxel.areAdjacent sqn rooms.[0] rooms.[1]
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

    let private isBlocked (occSet: System.Collections.Frozen.FrozenSet<Hxl>) (localSet: Set<Hxl>) (h: Hxl) =
        occSet.Contains(h) || Set.contains h localSet

    let private openNeighborCount (sqn: Sqn) (elv: int) (occSet: System.Collections.Frozen.FrozenSet<Hxl>) (localSet: Set<Hxl>) (h: Hxl) =
        let av = normalizeAV elv h
        (adjacent sqn av)
        |> Array.tail
        |> Array.filter (fun n -> not (isBlocked occSet localSet (normalizeAV elv n)))
        |> Array.length

    let private viableHostCells (sqn: Sqn) (elv: int) (hostHxls: Hxl[]) (occSet: System.Collections.Frozen.FrozenSet<Hxl>) =
        let localSet = toAVSet elv hostHxls
        hostHxls
        |> Array.filter (fun x -> AV(hxlCrd x) = x && openNeighborCount sqn elv occSet localSet x > 0)
        |> Array.sortByDescending (fun x -> openNeighborCount sqn elv occSet localSet x)

    let private expandHostForChildren (sqn: Sqn) (elv: int) (bsCx: Cxl) (needed: int) (occ: Hxl[]) (occSet: System.Collections.Frozen.FrozenSet<Hxl>) =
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

    let private selectChildSeeds (sqn: Sqn) (elv: int) (viableSeeds: Hxl[]) (needed: int) (occSet: System.Collections.Frozen.FrozenSet<Hxl>) =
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

    let private repairMissingChildren (sqn: Sqn) (elv: int) (updatedHost: Cxl) (children: Cxl[]) (tre: (Prp*Prp*Prp)[]) (occ: Hxl[]) (occSet: System.Collections.Frozen.FrozenSet<Hxl>) =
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
        OccSet: System.Collections.Frozen.FrozenSet<Hxl>
        Owners: Map<Hxl, int>
        Buckets: Map<int, Set<Hxl>>
        Bases: Map<int, Hxl>
    }

    let private isConnectedSet (sqn: Sqn) (elv: int) (start: Hxl) (cellSet: Set<Hxl>) : bool =
        match Set.count cellSet <= 1 with
        | true -> true
        | false ->
            let rec bfs (frontier: Hxl[]) (visited: Set<Hxl>) =
                match Array.isEmpty frontier with
                | true -> visited.Count = cellSet.Count
                | false ->
                    let next =
                        frontier
                        |> Array.collect (fun h -> (adjacent sqn h) |> Array.tail)
                        |> Array.map (normalizeAV elv)
                        |> Array.distinct
                        |> Array.filter (fun n -> Set.contains n cellSet && not (Set.contains n visited))
                    bfs next (next |> Array.fold (fun acc n -> Set.add n acc) visited)
            let anchor = match Set.contains start cellSet with true -> start | false -> Set.minElement cellSet
            bfs [| anchor |] (Set.singleton anchor)

    let private ledgerOfCxls (elv: int) (occSet: System.Collections.Frozen.FrozenSet<Hxl>) (cxls: Cxl[]) : SpatialLedger =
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

    /// <summary>
    /// Ensures every Coxel in an array is unfragmented with contiguous hexels, keeping the largest
    /// connected component per Coxel and reassigning any orphaned cells to adjacent Coxels.
    /// </summary>
    /// <param name="sqn">Traversal sequence defining lattice adjacency.</param>
    /// <param name="cxls">Array of Coxel clusters to validate and defragment.</param>
    /// <returns>Array of contiguous, single-component Coxels.</returns>
    /// <example>
    /// <code>
    /// let sqn = Hexel.Sqn.VRCWEE
    /// let seed = Hexel.Hxl.AV(0, 0, 0) |> Hexel.hxlVld sqn
    /// let rooms = Coxel.coxel sqn 0 [| (seed, Coxel.Refid "1", Coxel.Count 8, Coxel.Label "Hall") |] [||]
    /// let contiguous = Coxel.ensureContiguous sqn rooms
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

                let rec bfs (frontier: Hxl[]) (visited: Set<Hxl>) =
                    match Array.isEmpty frontier with
                    | true -> visited
                    | false ->
                        let next =
                            frontier
                            |> Array.collect (fun h -> (adjacent sqn h) |> Array.tail)
                            |> Array.map (normalizeAV elv)
                            |> Array.distinct
                            |> Array.filter (fun n -> Set.contains n allSet && not (Set.contains n visited))
                        bfs next (next |> Array.fold (fun acc n -> Set.add n acc) visited)

                let rec split (remaining: Set<Hxl>) (acc: Set<Hxl> list) =
                    match Set.isEmpty remaining with
                    | true -> acc
                    | false ->
                        let seed = Set.minElement remaining
                        let comp = bfs [| seed |] (Set.singleton seed)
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
    /// let balanced = Coxel.redistributeLayout sqn 0 [||] rooms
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
        let occ = cxl |> Array.map (fun x -> x.Hxls) |> Array.concat |> hxlUni 1 
        let occSet = hxlSet occ
        let cxlAvl (cx:Cxl) (sq:Sqn) (oc : System.Collections.Generic.HashSet<Hxl>) =
            let hx = cx.Hxls |> hxlUni 1 
            hx |> Array.filter(fun x -> (availableSet sq elv x oc) > 0) |> Array.length
        cxl |> Array.map (fun a -> cxlAvl a sqn occSet)

    /// <summary>
    /// Categorizes and extracts all constituent cells of a Coxel into structural zones (Core, Periphery, Border, Available).
    /// </summary>
    /// <example>
    /// <code>
    /// let breakdown = Coxel.cxlHxl room 0
    /// </code>
    /// </example>
    let cxlHxl (cxl : Cxl) (elv : int) = 
        let bndSqn (sqn : Sqn) (elv : int) (hxo : Hxl[]) = 
            let arr (hxl : Hxl[]) (opt : bool) = 
                let availableSet = System.Collections.Generic.HashSet<Hxl>(hxl)
                let startNode = Array.last hxl
                let acc = System.Collections.Generic.List<Hxl>()
                acc.Add(startNode)
                availableSet.Remove(startNode) |> ignore
                
                let rec loop current cnt =
                    match cnt with
                    | c when c <= 1 -> ()
                    | _ ->
                        let adj = adjacent sqn current
                        let validAdj = adj |> Array.filter (fun x -> availableSet.Contains(x))
                        let nextOpt = match opt with | true -> Array.tryLast validAdj | false -> Array.tryHead validAdj
                        match nextOpt with
                        | Some nxt ->
                            acc.Add(nxt)
                            availableSet.Remove(nxt) |> ignore
                            loop nxt (cnt - 1)
                        | None -> ()

                loop startNode hxl.Length
                acc.ToArray()

            let hxl = hxo |> Array.sortByDescending (fun x -> available sqn elv x hxo)
            let a1 = match hxl with | [||] -> [||] | _ -> arr hxl true
            let ar1 = match Array.length a1 = Array.length hxl with | true -> a1 | false -> arr hxl false

            match hxo with
            | [||] -> [||]
            | _ ->
                match (Array.head hxo) = (AV(hxlCrd (Array.head hxo))) with
                | true -> Array.rev ar1
                | false -> Array.rev (hxlUni 1 ar1)

        let cntSqn (sqn : Sqn) (elv : int) (hxo : Hxl[]) =      
            let hxl = hxlUni 1 hxo
            let ctSq (hxlArr : Hxl[]) = 
                let availableSet = System.Collections.Generic.HashSet<Hxl>(hxlArr)
                let startNode = Array.head hxlArr
                let acc = System.Collections.Generic.List<Hxl>()
                acc.Add(startNode)
                availableSet.Remove(startNode) |> ignore
                
                let rec loop current cnt =
                    match cnt with
                    | c when c <= 1 -> ()
                    | _ ->
                        let d = (adjacent sqn current) |> Array.tail
                        let e = d |> Array.tryFind (fun x -> availableSet.Contains(x))
                        match e with
                        | Some nxt ->
                            acc.Add(nxt)
                            availableSet.Remove(nxt) |> ignore
                            loop nxt (cnt - 1)
                        | None -> ()

                loop startNode hxlArr.Length
                acc.ToArray()

            let hxl = hxl |> Array.sortByDescending (fun x -> available sqn elv x hxl)
            let cnt = Array.length(hxl)
            let arr = match hxl with | [||] -> [||] | _ -> ctSq hxl
            let ar1 = match cnt = Array.length(arr) with | true -> arr | false -> ctSq (Array.rev hxl)

            match hxo with
            | [||] -> [||]
            | _ ->
                match (Array.head hxo) = (AV(hxlCrd (Array.head hxo))) with
                | true -> ar1
                | false -> hxlUni 1 ar1

        let allHxlsAV = cxl.Hxls |> hxlUni 1
        let innerOccSet = hxlSet allHxlsAV
        let avrv = cxl.Hxls |> Array.partition (fun x -> x = AV(hxlCrd x))
        let rv01 = (snd avrv) |> Array.partition (fun x -> availableSet cxl.Seqn elv (AV(hxlCrd x)) innerOccSet < 1)
        let av01 = match snd rv01 with | [||] -> avrv |> fst |> bndSqn cxl.Seqn elv | _ -> avrv |> fst |> cntSqn cxl.Seqn elv
        let br01 = match fst rv01 with | [||] -> rv01 |> snd |> bndSqn cxl.Seqn elv | _ -> rv01 |> snd |> cntSqn cxl.Seqn elv
             
        let pr01 = 
            match av01 with
            | [||] -> br01
            | _ ->
                match br01 with
                | [||] -> av01
                | _ -> 
                    let isAdj = adjacent cxl.Seqn (Array.last av01) |> hxlUni 2 |> Array.contains (Array.head br01)
                    match isAdj with | true -> Array.append av01 br01 | false -> Array.append av01 (Array.rev br01)

        let pr02 = 
            match pr01 with
            | [| |] | [| _ |] | [| _; _ |] -> pr01 
            | _ ->
                let (x1, y1, _) = hxlCrd (Array.last pr01)
                let (x2, y2, _) = hxlCrd (Array.head pr01)
                let (x3, y3, _) = hxlCrd pr01.[1]
                let gs = (x2 - x1) * (y3 - y1) - (y2 - y1) * (x3 - x1)
                match sign gs with
                | -1 -> pr01
                | 0  -> match x2 > x1 with | true -> pr01 | false -> Array.rev pr01
                | _  -> Array.rev pr01

        {| Base = cxl.Base; Hxls = cxl.Hxls; Core = rv01 |> fst; Prph = pr02; Brdr = br01; Avbl = av01 |}  

    /// <summary> Coxel Offseted Boundary Wrap </summary>
    let (|Collinear|Turning|) (p1: int * int, p2: int * int, p3: int * int) =
        let (x1, y1), (x2, y2), (x3, y3) = p1, p2, p3
        let crossProduct = (y2 - y1) * (x3 - x2) - (y3 - y2) * (x2 - x1)
        match crossProduct = 0 with | true -> Collinear | false -> Turning

    let private cxlPrmWith (divisor : int) (cxl : Cxl) (elv : int) =
        let rec clean points =
            match points with
            | p1 :: p2 :: p3 :: rest ->
                match (p1, p2, p3) with
                | Collinear -> clean (p1 :: p3 :: rest)
                | Turning   -> p1 :: clean (p2 :: p3 :: rest)
            | _ -> points

        let outside = hxlOfs cxl.Seqn elv cxl.Hxls
        let insideSet = (hxlSet cxl.Hxls).ToFrozenSet()
        
        outside 
        |> Array.collect (fun hout ->
            let (ox, oy, _) = hxlCrd hout
            adjacent cxl.Seqn hout 
            |> Array.choose (fun n -> 
                let (ix, iy, _) = hxlCrd n
                match insideSet.Contains(AV(ix, iy, elv)) with
                | true -> Some ( (ox + ix) / divisor, (oy + iy) / divisor )
                | false -> None)
        )
        |> Array.distinct
        |> Array.toList
        |> clean
        |> List.toArray

    /// <summary>
    /// Computes the continuous 2D perimeter boundary coordinates along the outer edge of a room cluster.
    /// </summary>
    /// <example>
    /// <code>
    /// let perimeterCoords = Coxel.cxlPrm room 0
    /// </code>
    /// </example>
    let cxlPrm (cxl : Cxl) (elv : int) =
        cxlPrmWith 2 cxl elv

    /// <summary>
    /// Computes the continuous 2D perimeter boundary coordinates along the outer edge of a room cluster in 2x half-unit integer coordinates (preserving .5 midpoints without truncation).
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
        cxlPrmWith 1 cxl elv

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
