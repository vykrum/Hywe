module Cache

    open System
    open ModelTypes
    open Hywe.Core
    open Hywe.Core.Coxel
    open System.Text.RegularExpressions
    
    /// <summary>
    /// Populates the O= attribute in the source string for any N-blocks using the computed footprint.
    /// </summary>
    let populateNestBoundaries (src: string) (cxls: Cxl[]) =
        let regex = Regex(@"N(\d+)\(([^)]*)\)")
        regex.Replace(src, fun (m: Match) ->
            let idStr = m.Groups.[1].Value
            let attrsStr = m.Groups.[2].Value
            let attrs = Lexel.parseAttributes ("(" + attrsStr + ")")
            let bVal = attrs.Base
            
            match cxls |> Array.tryFind (fun c -> let id = Coxel.prpVlu c.Rfid in id = bVal || id.EndsWith("." + bVal)) with
            | Some hostCxl ->
                let _, _, z = Hexel.hxlCrd hostCxl.Base
                let pts, w, h = Asxel.outerBoundaryWithSize z hostCxl
                let oStr = pts |> Array.map (fun (x,y) -> $"{x},{y}") |> String.concat ","
                
                let replaceOrAppend pattern (replacement: string) (str: string) =
                    match Regex.IsMatch(str, pattern) with
                    | true -> Regex.Replace(str, pattern, replacement)
                    | false -> str + "/" + replacement

                let s1 = replaceOrAppend @"O=[^/]*" ("O=" + oStr) attrsStr
                let s2 = replaceOrAppend @"W=[^/]*" ("W=" + string w) s1
                let s3 = replaceOrAppend @"H=[^/]*" ("H=" + string h) s2
                let s4 = replaceOrAppend @"X=[^/]*" "X=0" s3
                
                $"N{idStr}({s4})"
            | None -> 
                m.Value
        )

    /// <summary>
    /// Computes the full layout data for all levels recursively until nested dependencies are resolved.
    /// </summary>
    let rec computeFullLayoutWithOverride (overrideAllLevels: bool) (src: string) (sqn: Hexel.Sqn) (polyExport: PolygonExportData) (elv: int) =
        let ouOpt = match String.IsNullOrWhiteSpace polyExport.OuterStr with true -> None | false -> Some polyExport.OuterStr
        let ilOpt = match String.IsNullOrWhiteSpace polyExport.IslandsStr with true -> None | false -> Some polyExport.IslandsStr
        let effectiveSrc =
            match polyExport.AutoCourts with
            | false -> src
            | true -> Regex.Replace(src, @"(L0\([^)]*)\)", fun m -> if m.Value.Contains("/C=") || m.Value.Contains("(C=") then m.Value else m.Groups.[1].Value + "/C=1)")
        let seqOverride = if overrideAllLevels then Some (elv, sqn) else None
        let fullData = 
            Zaxel.generateMultiLevelLayout 
                effectiveSrc 
                polyExport.EntryStr 
                [||] 
                seqOverride 
                ouOpt 
                ilOpt
        let cxls, _, _, _ = fullData
        let newSrc = populateNestBoundaries src cxls
        match newSrc <> src with
        | true -> computeFullLayoutWithOverride overrideAllLevels newSrc sqn polyExport elv
        | false -> fullData

    /// <summary>
    /// Computes the full layout data for all levels recursively, overriding all levels with <paramref name="sqn"/>.
    /// </summary>
    let computeFullLayout (src: string) (sqn: Hexel.Sqn) (polyExport: PolygonExportData) (elv: int) =
        computeFullLayoutWithOverride true src sqn polyExport elv

    /// <summary>
    /// Extracts level-specific configuration from full layout data.
    /// Applies bounded orthogonal corner/notch/tooth smoothing once at cache time
    /// so UI re-renders and strategy switches stay instant.
    /// </summary>
    let fromFullLayout (data: Cxl[] * (int * int)[][][] * float[] * float[]) (sqn: Hexel.Sqn) (elv: int) (polyExport: PolygonExportData) : BatchConfgrtns =
        let rawCxls, allBounds, cxElv1, cxRto1 = data
        let totalCells = rawCxls |> Array.sumBy (fun c -> c.CellCount)
        let cxls =
            match rawCxls.Length > 1 && totalCells <= 400 with
            | true -> Opxel.optimizeOrthogonalExchange 4 sqn rawCxls
            | false -> rawCxls
        let cxOuIl = match elv >= 0 && elv < allBounds.Length with | true -> allBounds.[elv] | false -> [||]
        let sqnStr = Hexel.sqnToString sqn
        let derived = deriveDataFromLayout cxls cxOuIl cxElv1 cxRto1 elv polyExport.Latitude
        let d = Layout.getStaticGeometry cxls derived.cxClr1 elv 1
        
        {| sqnName = sqnStr
           shapes = d.shapes |> Array.map (fun s -> 
             {| color = s.color; points = s.points; name = s.name; lx = s.lx; ly = s.ly |}) 
           wtmkShapes = None
           w = d.w; h = d.h; mapScale = polyExport.MapScale
           cxCxl1 = cxls
           cxElv1 = cxElv1
           cxlAvl = derived.cxlAvl
           cxOuIl = cxOuIl
           cxAdj1 = derived.cxAdj1
           cxB36 = derived.cxB36
           cxRto1 = cxRto1
           cxClr1 = derived.cxClr1
           cxSol1 = derived.cxSol1 |}

    /// <summary>
    /// Generates a single configuration for a specific level and orientation.
    /// This is the "single source" of processing.
    /// </summary>
    let generateSingleConfig (src: string) (sqn: Hexel.Sqn) (polyExport: PolygonExportData) (elv: int) =
        let data = computeFullLayoutWithOverride polyExport.AutoCourts src sqn polyExport elv
        fromFullLayout data sqn elv polyExport

    /// <summary>
    /// Initializes an empty cache for all current levels/markers.
    /// </summary>
    let init (markers: string list) : LayoutCache =
        markers |> List.map (fun m -> m, Array.replicate 24 None) |> Map.ofList

    /// <summary>
    /// Gets a specific configuration from the cache.
    /// </summary>
    let get (marker: string) (sqnIdx: int) (cache: LayoutCache) : BatchConfgrtns option =
        cache |> Map.tryFind marker |> Option.bind (fun arr -> match sqnIdx >= 0 && sqnIdx < 24 with | true -> arr.[sqnIdx] | false -> None)

    /// <summary>
    /// Checks if a level has any generated configuration.
    /// </summary>
    let hasAny (marker: string) (cache: LayoutCache) : bool =
        cache |> Map.tryFind marker |> Option.map (Array.exists Option.isSome) |> Option.defaultValue false

    /// <summary>
    /// Updates the cache with a new configuration.
    /// </summary>
    let update (marker: string) (sqnIdx: int) (data: BatchConfgrtns) (cache: LayoutCache) : LayoutCache =
        let targetArr = 
            match cache |> Map.tryFind marker with
            | Some arr -> arr
            | None -> Array.replicate 24 None
        let updatedArr =
            targetArr |> Array.mapi (fun i item -> match i = sqnIdx with true -> Some data | false -> item)
        cache |> Map.add marker updatedArr

    /// <summary>
    /// Finds the first missing configuration for a specific level.
    /// </summary>
    let nextMissingInMarker (marker: string) (cache: LayoutCache) : int option =
        match cache |> Map.tryFind marker with
        | Some arr -> arr |> Array.tryFindIndex Option.isNone
        | None -> Some 0

    /// <summary>
    /// Finds the next missing configuration across all levels.
    /// </summary>
    let nextMissingGlobal (cache: LayoutCache) : (string * int) option =
        cache 
        |> Map.toList 
        |> List.sortBy (fun (m, _) -> 
            let isN = m.StartsWith("N")
            let num = match Int32.TryParse(match m.Length > 1 with | true -> m.Substring(1) | false -> "0") with true, v -> v | _ -> 0
            (match isN with | true -> 1 | false -> 0), num)
        |> List.tryPick (fun (marker, arr) -> 
            arr |> Array.tryFindIndex Option.isNone |> Option.map (fun idx -> marker, idx))

    /// <summary>
    /// Reconstructs DerivedData from a cached configuration.
    /// </summary>
    let toDerived (config: BatchConfgrtns) : DerivedData =
        { cxCxl1 = config.cxCxl1
          cxlAvl = config.cxlAvl
          cxClr1 = config.cxClr1
          cxOuIl = config.cxOuIl
          cxElv1 = config.cxElv1
          cxRto1 = config.cxRto1
          cxAdj1 = config.cxAdj1
          cxB36 = config.cxB36
          cxSol1 = config.cxSol1 }

    /// <summary>
    /// Returns all cached variations for a specific marker.
    /// </summary>
    let getAllVariations (marker: string) (cache: LayoutCache) =
        [0..23] |> List.choose (fun i -> get marker i cache) |> List.toArray

    /// <summary>
    /// Generates DerivedData directly from source strings and sequences (convenience helper).
    /// </summary>
    let deriveFromSource (src: string) (sqns: Map<int, string>) (poly: PolygonExportData) (lvl: int) =
        let sqnIdx = 
            sqns 
            |> Map.tryFind lvl 
            |> Option.bind (fun s -> Hexel.sqnArray |> Array.tryFindIndex (fun x -> (Hexel.sqnToString x).Equals(s, StringComparison.OrdinalIgnoreCase))) 
            |> Option.defaultValue 11
        generateSingleConfig src Hexel.sqnArray.[sqnIdx] poly lvl |> toDerived
