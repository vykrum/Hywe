/// <summary>
/// Root application state management and Elmish MVU (Model-View-Update) orchestrator.
/// Coordinates bidirectional synchronization between the source-of-truth AST string,
/// hierarchical tree structure, polygon boundary editor, and cached spatial derivations.
/// </summary>
module AppState

open System
open Microsoft.JSInterop
open Elmish
open PageElements
open Types
open ModelTypes
open Hywe.Core
open Hywe.Web
open StateHelpers
open TutorialState

type DescribeProgressBridge(onProgress: int option -> unit) =
    [<JSInvokable>]
    member _.OnDownloadProgress(pct: Nullable<int>) =
        if pct.HasValue then onProgress (Some pct.Value) else onProgress None

// Defaults / init 

/// <summary>
/// Initial hierarchical node tree parsed from default canonical syntax (<c>beeyond</c>).
/// </summary>
let initialTree = Serialization.initModel beeyond

/// <summary>
/// Default sequence operator token assigned to base level 0 (<c>VRCCNE</c>).
/// </summary>
let initialSequence = allSqns.[11]

/// <summary>
/// Initial polygon export data synchronized from default boundary state.
/// </summary>
let initialPolygonExport = syncPolygonState State.initModel

/// <summary>
/// Initial serialized domain-specific language output string.
/// </summary>
let initialOutput = serializeModelTree initialTree (Map.ofList [0, initialSequence]) initialPolygonExport

/// <summary>
/// Default root application state model initialized with default canonical presets,
/// empty layout caches, and initial navigation states.
/// </summary>
let initModel =
    {
        Sequences = Map.ofList [0, initialSequence]
        Elevation = 0
        BaseStr = ""
        SrcOfTrth = beeyond
        Tree = initialTree
        ParseError = false
        LastValidTree = initialTree
        Derived = {
            cxCxl1 = [||]; cxlAvl = [||]; cxClr1 = [||]; cxOuIl = [||]
            cxElv1 = [||]; cxRto1 = [||]; cxAdj1 = ([||], [||]); cxB36 = [||]; cxSol1 = None
        }
        LayoutCache = Map.empty
        NeedsHyweave = false
        IsHyweaving = false
        IsCancelling = false
        CancelToken = None
        PolygonEditor = Stable State.initModel
        ActivePanel = HomePanel 
        EditorMode = Interactive
        LastBatchSrc = None
        SelectedPreviewIndex = None
        UserDescription = ""
        TeachMetadata = {
            Author = ""
            ExplorationDescription = ""
            SessionId = System.Guid.NewGuid().ToString()
            Scale = ""
            Typology = ""
            Flow = ""
            Ambience = ""
            Stage = ""
            ThumbnailLevel = ""
            ThumbnailVariation = 11
        }
        ReportOptions = {
            ProjectTitle = ""
            Author = ""
            IncludeCover = true
            LevelSections = Map.empty
            Captured3DImage = None
        }
        Captured3DImage = None
        ReportBatch = Map.empty
        IsGeneratingReport = false
        SelectedPreset = None
        HoveredInfo = None
        IsSavingToHynteract = false
        ShowSuccessMessage = false
        TeachErrorMessage = None
        IsRecording = false
        DescribePrompt = ""
        IsGeneratingSyntax = false
        IsDescribeRecording = false
        IsTreeVoiceRecording = false
        TreeVoiceStatus = None
        DescribeDownloadProgress = None
        DescribeError = None
        BotReply = None
        BotSuggestedTitle = None
        HasSavedSession = false
        PolygonExport = initialPolygonExport
        BatchProgress = 0
        ViewLocked = false
        IsolateActiveLevel3D = false
        DodecaMode3D = false
        SortBatchByScore = false
        StayOnPanelAfterBatch = false
        EditsCount = 0
        IsWorkspaceCollapsed = true
        IsTreeCollapsed = false
        PendingConfirm = None
        UndoStack = []
        RedoStack = []
        PreDragSnapshot = None
        InstallPromptAvailable = false
        ShowPrivacyAlert = false
        IsStandalone = false
        IsCoordsVisible = false
        AsxelStrategyId = Hywe.Core.Asxel.perimeterLoops.Id
        ShowAsxelDropdown = false
        Language = "en"
        LabelTranslations = Map.empty
        EnBaselineTitle = None
        EnBaselineAuthor = None
        IsIndianLocale = false
        ShowLangDropdown = false
        ShowAllLanguages = false
        CustomLocales = []
        ShowLangModal = false
        ShowLangUnsupportedModal = false
        CustomLangInput = ""
        CustomLangError = None
        AvailableLangPrompts = []
        IsTranslatingUi = false
        Translations = Map.empty
        GalleryTranslatedTitles = Map.empty
        ShowLinkCopied = false
        ShowGallery = false
        ShowAboutModal = false
        ShowHarvestModal = false
        IsLoadingGallery = false
        GalleryEntries = None
        GalleryOffset = 0
        GalleryFilter = ""
        LoadedCommunityAuthor = None
        CachedAuthor = None
        HasAppendedModSuffix = false
        TutorialLevel = Basic
        TutorialStep = None
        TutorialAutoPlay = false
        PreTutorialSnapshot = None
    }



/// <summary>
/// Updates HTML article metadata (<c>article:published_time</c> and <c>article:modified_time</c>)
/// in the document head via JavaScript interop.
/// </summary>
/// <param name="js">JavaScript runtime interop instance.</param>
let updateMetadata (js: IJSRuntime) =
    async {
        do! js.InvokeVoidAsync("document.querySelector('meta[property=\"article:published_time\"]').setAttribute", "content", PUBLISHED_DATE).AsTask() |> Async.AwaitTask
        do! js.InvokeVoidAsync("document.querySelector('meta[property=\"article:modified_time\"]').setAttribute", "content", MODIFIED_DATE).AsTask() |> Async.AwaitTask
        return ()
    } |> Async.StartImmediate

/// <summary>
/// Main Elmish update loop processing all application-level messages.
/// Coordinates bidirectional synchronization across AST text syntax, hierarchical node trees,
/// polygon boundary editing, layout caching, multi-container batch synthesis, and undo/redo stacks.
/// </summary>
let private ensureGroupsCmd (lang: string) (groups: string list) =
    if lang <> "en" && not (I18n.areGroupsLoaded lang groups) then
        Cmd.ofMsg (LoadLocaleGroups groups)
    else
        Cmd.none

let update (js: IJSRuntime) (message: Message) (model: Model) : Model * Cmd<Message> =

    match message with
    | NoOp -> model, Cmd.none

    | SetTutorialLevel _ | SetTutorialStep _ | TutorialNext | TutorialBack
    | DismissTutorial | ToggleTutorialAutoPlay | TutorialAutoAdvance _ | TutorialTranslated ->
        TutorialState.tryHandle js message model |> Option.defaultValue (model, Cmd.none)

    | SetSqnIndex i ->
        let model = pushUndo model
        let newSqn = indexToSqn i
        let currentLevel = model.Tree.ActiveLevel
        let targetIsVR = i < 12
        let autoCourts = model.PolygonExport.AutoCourts

        // When AutoCourts is enabled, keep lower/matching levels aligned to preserve core/court alignment.
        // When AutoCourts is off, alter only the active level's configuration (keeping V/H category consistent).
        let newSqns = 
            model.Sequences 
            |> Map.map (fun lvl sqn ->
                match lvl, sqnToIndex sqn < 12 with
                | l, _ when l = currentLevel -> newSqn
                | l, _ when autoCourts && currentLevel > 0 && l < currentLevel -> newSqn
                | _, isVR when isVR <> targetIsVR -> newSqn
                | _ -> sqn)

        let baseSrc = 
            match model.EditorMode with
            | Interactive -> serializeModelTree model.Tree newSqns model.PolygonExport
            | Syntax | Describe -> 
                (model.SrcOfTrth, newSqns)
                ||> Map.fold (fun s lvl sqn ->
                    match model.Sequences |> Map.tryFind lvl with
                    | Some oldSqn when oldSqn = sqn -> s
                    | _ -> Lexel.injectSqn s lvl sqn)

        let updatedSrc = if autoCourts then ensureCategory baseSrc i else baseSrc
        let finalSqns = Lexel.extractSequences updatedSrc
        let hasMixedLevelSqns = (finalSqns |> Map.values |> Seq.distinct |> Seq.length) > 1

        FileManager.sync js updatedSrc model.ActivePanel

        let cachedConfig =
            if not autoCourts && hasMixedLevelSqns then None
            else Cache.get (toMarker currentLevel) i model.LayoutCache

        match cachedConfig with
        | Some config ->
            { model with 
                Sequences = finalSqns
                SrcOfTrth = updatedSrc
                Derived = Cache.toDerived config
                SelectedPreviewIndex = None 
            }, Cmd.none
        | None ->
            { model with 
                Sequences = finalSqns
                SrcOfTrth = updatedSrc
                IsHyweaving = true 
                SelectedPreviewIndex = None 
            }, Cmd.OfAsync.perform (fun () -> async {
                let config = Cache.generateSingleConfig updatedSrc Hexel.sqnArray.[i] model.PolygonExport currentLevel
                return toMarker currentLevel, currentLevel, i, config
            }) () CacheResult

    | SetSrcOfTrth value ->
        let m = pushUndo model |> applyAlterationSuffix js
        let nextCount = m.EditsCount + 1
        let isSecondEdit = nextCount = 2
        let nextWorkspaceCollapse = isSecondEdit || model.IsWorkspaceCollapsed

        let synced = PageHelpers.syncSyntaxToModel value m
        let currentLevel = max 0 synced.Tree.ActiveLevel
        let newDerived =
            try Cache.deriveFromSource value synced.Sequences synced.PolygonExport currentLevel
            with _ -> m.Derived

        { synced with 
            SrcOfTrth = value
            Derived = newDerived
            LayoutCache = Map.empty
            NeedsHyweave = true
            EditsCount = nextCount 
            IsWorkspaceCollapsed = nextWorkspaceCollapse
        }, Cmd.OfAsync.perform (fun () -> async { FileManager.sync js value m.ActivePanel }) () (fun _ -> NoOp)

    | StartHyweave ->
        let modelWithSyntax =
            match model.EditorMode with
            | Syntax | Describe -> PageHelpers.syncSyntaxToModel model.SrcOfTrth model
            | Interactive -> model

        let markers = modelWithSyntax.Tree.Levels.Keys |> Seq.map toMarker |> Seq.toList
        let newCache = Cache.init markers
        let model2 = { modelWithSyntax with 
                        ActivePanel = LayoutPanel
                        IsHyweaving = true
                        NeedsHyweave = false
                        LayoutCache = newCache
                        IsTreeCollapsed = (if model.TutorialStep.IsSome then model.IsTreeCollapsed else true) }
        model2,
        Cmd.batch [
            Cmd.map TreeMsg (Cmd.ofMsg CancelAction)
            Cmd.OfAsync.perform (fun () -> async { do! Async.Sleep 50 }) () (fun _ -> RunHyweave)
        ]

    | RunHyweave ->
        let modelWithSyntax, updatedSrcOfTrth =
            match model.EditorMode with
            | Syntax | Describe ->
                let synced = PageHelpers.syncSyntaxToModel model.SrcOfTrth model
                synced, synced.SrcOfTrth
            | Interactive ->
                model, serializeModelTree model.Tree model.Sequences model.PolygonExport

        FileManager.sync js updatedSrcOfTrth modelWithSyntax.ActivePanel

        let currentExport = modelWithSyntax.PolygonExport
        let currentLevel = max 0 modelWithSyntax.Tree.ActiveLevel
        let currentSqnIdx = getSequenceIndex currentLevel modelWithSyntax.Sequences
        let currentSqn = Hexel.sqnArray.[currentSqnIdx]
        
        let populateLevelsCache orientationIdx sqn layoutLevel cache =
            let src = if currentExport.AutoCourts then ensureCategory updatedSrcOfTrth orientationIdx else updatedSrcOfTrth
            let fullData = Cache.computeFullLayoutWithOverride currentExport.AutoCourts src sqn currentExport layoutLevel
            (cache, modelWithSyntax.Tree.Levels.Keys)
            ||> Seq.fold (fun acc lvl ->
                let config = Cache.fromFullLayout fullData sqn lvl currentExport
                Cache.update (toMarker lvl) orientationIdx config acc)

        modelWithSyntax, Cmd.OfAsync.perform (fun () -> async {
            let initialCache = Map.empty // Clear cache because source text or boundary changed
            let cacheWithCurrent = populateLevelsCache currentSqnIdx currentSqn currentLevel initialCache
            let finalCache =
                match currentSqnIdx with
                | 11 -> cacheWithCurrent
                | _ -> populateLevelsCache 11 Hexel.sqnArray.[11] 0 cacheWithCurrent

            return updatedSrcOfTrth, finalCache
        }) () HyweaveResult

    | HyweaveResult (src, cache) ->
        let currentLevel = max 0 model.Tree.ActiveLevel
        let currentSqnIdx = getSequenceIndex currentLevel model.Sequences
        let activeConfig = Cache.get (toMarker currentLevel) currentSqnIdx cache |> Option.get
        let finalSrc = Cache.populateNestBoundaries src activeConfig.cxCxl1

        { model with 
            SrcOfTrth = finalSrc
            LayoutCache = cache
            Derived = Cache.toDerived activeConfig
            IsHyweaving = false
            NeedsHyweave = false
        }, Cmd.OfAsync.perform (fun () -> async { FileManager.sync js finalSrc model.ActivePanel }) () (fun _ -> NoOp)

    | CacheResult (marker, lvl, idx, data) ->
        let newCache = Cache.update marker idx data model.LayoutCache
        let newModel = { model with LayoutCache = newCache }
        let currentLevel = max 0 model.Tree.ActiveLevel
        let currentSqnIdx = getSequenceIndex lvl model.Sequences

        match lvl, idx with
        | l, i when l = currentLevel && i = currentSqnIdx ->
            let finalSrc = Cache.populateNestBoundaries newModel.SrcOfTrth data.cxCxl1
            { newModel with 
                Derived = Cache.toDerived data
                SrcOfTrth = finalSrc
                IsHyweaving = false 
            }, Cmd.OfAsync.perform (fun () -> async { FileManager.sync js finalSrc model.ActivePanel }) () (fun _ -> NoOp)
        | _ -> newModel, Cmd.none

    | FinishHyweave ->
        { model with 
            IsHyweaving = false
            NeedsHyweave = false
        }, Cmd.none

    | NodeLabelLocalized (enName, locName) ->
        if model.Language = "en" || String.IsNullOrWhiteSpace enName || String.IsNullOrWhiteSpace locName then
            model, Cmd.none
        else
            let nextLabels = model.LabelTranslations |> Map.add enName locName
            I18n.setActiveLabels nextLabels
            { model with LabelTranslations = nextLabels }, Cmd.none

    | NodeNameCommittedToEn (nodeId, enName, locName) ->
        if model.Language = "en" then
            model, Cmd.ofMsg (TreeMsg (SubMsg.UpdateName (nodeId, enName)))
        else
            let nextLabels = model.LabelTranslations |> Map.add enName locName
            I18n.setActiveLabels nextLabels
            { model with LabelTranslations = nextLabels }, Cmd.ofMsg (TreeMsg (SubMsg.UpdateName (nodeId, enName)))

    | LocalizeNodeLabel enName ->
        if model.Language = "en" || String.IsNullOrWhiteSpace enName || model.LabelTranslations.ContainsKey enName then
            model, Cmd.none
        else
            let lang = model.Language
            let cleanEn = enName.Trim()
            let cmd =
                Cmd.OfAsync.perform (fun () -> async {
                    let! trMap = I18n.translateDynamicMapFromAsync js "en" lang (Map [ "n", cleanEn ])
                    return
                        trMap
                        |> Map.tryFind "n"
                        |> Option.map (fun s -> s.Replace("/", " ").Replace("(", "").Replace(")", "").Trim())
                        |> Option.filter (fun s -> not (String.IsNullOrWhiteSpace s))
                }) () (Option.map (fun locName -> NodeLabelLocalized (cleanEn, locName)) >> Option.defaultValue NoOp)
            model, cmd

    | TreeMsg (SubMsg.CommitNodeName (nodeId, rawName)) ->
        let cleanOrig = if isNull rawName then "" else rawName.Trim()
        let sanitize (s: string) = s.Replace("/", " ").Replace("(", "").Replace(")", "").Trim()
        let translateLabel srcLang dstLang toMsg =
            Cmd.OfAsync.perform (fun () -> async {
                let! trMap = I18n.translateDynamicMapFromAsync js srcLang dstLang (Map [ "n", cleanOrig ])
                return
                    trMap
                    |> Map.tryFind "n"
                    |> Option.map sanitize
                    |> Option.filter (fun s -> not (String.IsNullOrWhiteSpace s))
            }) () toMsg
        match model.Language, String.IsNullOrWhiteSpace cleanOrig, I18n.containsNonAscii cleanOrig with
        | _, true, _ -> model, Cmd.none
        | "en", false, false -> model, Cmd.none
        | "en", false, true ->
            model, translateLabel "auto" "en" (Option.map (fun tr -> TreeMsg (SubMsg.UpdateName (nodeId, tr))) >> Option.defaultValue NoOp)
        | lang, false, true ->
            model, translateLabel lang "en" (Option.map (fun enName -> NodeNameCommittedToEn (nodeId, enName, cleanOrig)) >> Option.defaultValue NoOp)
        | lang, false, false ->
            let toMsg = function
                | Some locName when not (String.Equals(locName, cleanOrig, StringComparison.OrdinalIgnoreCase)) ->
                    NodeLabelLocalized (cleanOrig, locName)
                | _ -> NoOp
            model, translateLabel "en" lang toMsg

    | TreeMsg subMsg ->
        let modelToUse, nextCount =
            match subMsg with
            | SubMsg.ExecuteAction _ 
            | SubMsg.AddChild _ 
            | SubMsg.UpdateName _ 
            | SubMsg.UpdateWeight _ 
            | SubMsg.UpdateExtrusion _ 
            | SubMsg.SetTopExtrusion _ ->
                let m = pushUndo model |> applyAlterationSuffix js
                m, m.EditsCount + 1
            | SubMsg.PointerUp when model.Tree.DraggingId.IsSome ->
                let m = pushUndo model |> applyAlterationSuffix js
                m, m.EditsCount + 1
            | _ ->
                model, model.EditsCount

        let updatedTree, treeCmd = NodeTree.updateSub js subMsg modelToUse.Tree 
    
        // Synchronize sequences map with all levels in the tree
        let newSqns = 
            (modelToUse.Sequences, updatedTree.Levels.Keys)
            ||> Seq.fold (fun m lvl ->
                match Map.tryFind lvl m with
                | Some _ -> m
                | None -> 
                    // Inherit from parent (lvl-1) if possible, else default to 11 (VRCCNE)
                    let parentSqn = m |> Map.tryFind (lvl - 1) |> Option.defaultValue "VRCCNE"
                    Map.add lvl parentSqn m
            )

        let newOutput = serializeModelTree updatedTree newSqns modelToUse.PolygonExport

        let isSecondEdit = nextCount = 2
        let nextWorkspaceCollapse = isSecondEdit || modelToUse.IsWorkspaceCollapsed
        
        let derivedData =
            if newOutput = modelToUse.SrcOfTrth && updatedTree.ActiveLevel = modelToUse.Tree.ActiveLevel then
                modelToUse.Derived
            else
                Cache.deriveFromSource newOutput newSqns modelToUse.PolygonExport updatedTree.ActiveLevel

        let modelWithTree = 
            { modelToUse with 
                Tree = updatedTree 
                Sequences = newSqns
                SrcOfTrth = newOutput 
                Derived = derivedData
                NeedsHyweave = false
                EditsCount = nextCount
                IsWorkspaceCollapsed = nextWorkspaceCollapse }

        match subMsg with
        | SubMsg.ExecuteAction _ | SubMsg.AddChild _ | SubMsg.UpdateName _ 
        | SubMsg.UpdateWeight _ | SubMsg.UpdateExtrusion _ | SubMsg.SetTopExtrusion _ ->
            FileManager.sync js newOutput modelToUse.ActivePanel
        | SubMsg.PointerUp when model.Tree.DraggingId.IsSome ->
            FileManager.sync js newOutput modelToUse.ActivePanel
        | _ -> ()

        match subMsg with
        | SubMsg.AddChild _ when model.Language <> "en" ->
            let extraCmd =
                match updatedTree.SelectedNodeId with
                | Some newId ->
                    let newNodeName =
                        updatedTree.Levels
                        |> Map.tryPick (fun _ root -> TreeOps.findNodeById newId root)
                        |> Option.map (fun n -> n.Name)
                        |> Option.defaultValue ""
                    if String.IsNullOrWhiteSpace newNodeName then Cmd.none
                    else Cmd.ofMsg (LocalizeNodeLabel newNodeName)
                | None -> Cmd.none
            modelWithTree, Cmd.batch [ Cmd.map TreeMsg treeCmd; extraCmd ]
        | SubMsg.SetLevel _ | SubMsg.SetNest _ | SubMsg.ExecuteAction _ ->
            match modelWithTree.ActivePanel with
            | BatchPanel ->
                { modelWithTree with 
                    IsHyweaving = true
                    BatchProgress = 0
                }, Cmd.batch [ Cmd.map TreeMsg treeCmd; Cmd.ofMsg (GenerateNextBatchItem 0) ]
            | _ ->
                modelWithTree, Cmd.map TreeMsg treeCmd
        | SubMsg.SelectNode (Some _) ->
            modelWithTree, Cmd.batch [ Cmd.map TreeMsg treeCmd; ensureGroupsCmd modelWithTree.Language [ "nodeProps" ] ]
        | _ ->
            modelWithTree, Cmd.map TreeMsg treeCmd

    | PolygonEditorMsg subMsg ->
        let currentInnerModel = getInnerPolygonEditor model.PolygonEditor
        let isDraggingAny = currentInnerModel.Dragging.IsSome || currentInnerModel.DraggingEntry || currentInnerModel.DraggingIsland.IsSome

        match subMsg with
        | PointerDown _ | StartDragEntry _ ->
            let cleanPolyInner = currentInnerModel |> State.snapshot |> State.refreshCachedStrings
            let preSnap = {
                SrcOfTrth     = model.SrcOfTrth
                Tree          = model.Tree
                PolygonEditor = Stable cleanPolyInner
                Sequences     = model.Sequences
            }
            let modelWithSnap = 
                match model.PreDragSnapshot with
                | None -> { model with PreDragSnapshot = Some preSnap }
                | Some _ -> model
            modelWithSnap,
            Cmd.OfAsync.perform
                (State.update js subMsg)
                currentInnerModel
                PolygonEditorUpdated

        | PointerMove _ ->
            match State.updateSync subMsg currentInnerModel with
            | Some updatedInner ->
                // Fast path: synchronous move update during dragging.
                // Do NOT push undo, do NOT run heavy FileManager.sync/LZString, do NOT re-serialize.
                let newExport = syncPolygonState updatedInner
                let modelSnap =
                    match model.PreDragSnapshot with
                    | None when isDraggingAny ->
                        let cleanPolyInner = currentInnerModel |> State.snapshot |> State.refreshCachedStrings
                        Some {
                            SrcOfTrth     = model.SrcOfTrth
                            Tree          = model.Tree
                            PolygonEditor = Stable cleanPolyInner
                            Sequences     = model.Sequences
                        }
                    | existing -> existing
                { model with
                    PolygonEditor   = Stable updatedInner
                    PolygonExport   = newExport
                    PreDragSnapshot = modelSnap }, Cmd.none
            | None -> model, Cmd.none

        | PointerUp ->
            match State.updateSync subMsg currentInnerModel with
            | Some updatedInner ->
                // Drag completed! Check if an actual drag occurred.
                let newExport = syncPolygonState updatedInner
                let hasChanged (preSnap: UndoSnapshot) =
                    let preExport = syncPolygonState (getInnerPolygonEditor preSnap.PolygonEditor)
                    hasBoundaryChanged newExport preExport || 
                    newExport.Width <> preExport.Width || 
                    newExport.Height <> preExport.Height

                match model.PreDragSnapshot with
                | Some preSnap when isDraggingAny && hasChanged preSnap ->
                    Haptics.trigger js HapticPattern.Drop
                    let m =
                        match model.EditsCount with
                        | 0 -> model
                        | _ -> applyAlterationSuffix js model
                    let newUndoStack = preSnap :: m.UndoStack |> List.truncate maxUndoDepth
                    let newOutput = serializeModelTree m.Tree m.Sequences newExport
                    let syncCmd = Cmd.OfAsync.perform (fun () -> async { FileManager.sync js newOutput m.ActivePanel }) () (fun _ -> NoOp)

                    { m with 
                        PolygonEditor   = Stable (updatedInner |> State.snapshot |> State.refreshCachedStrings)
                        PolygonExport   = newExport
                        SrcOfTrth       = newOutput
                        UndoStack       = newUndoStack
                        RedoStack       = []
                        PreDragSnapshot = None
                        NeedsHyweave    = true }, syncCmd
                | _ ->
                    let newOutput = serializeModelTree model.Tree model.Sequences newExport
                    { model with 
                        PolygonEditor   = Stable (updatedInner |> State.snapshot |> State.refreshCachedStrings)
                        PolygonExport   = newExport
                        SrcOfTrth       = newOutput
                        PreDragSnapshot = None }, Cmd.none
            | None -> { model with PreDragSnapshot = None }, Cmd.none

        | CommitGhostVertex ->
            match State.updateSync subMsg currentInnerModel with
            | Some updatedInner ->
                Haptics.trigger js HapticPattern.Success
                let model = pushUndo model
                let newExport = syncPolygonState updatedInner
                let model = applyAlterationSuffix js model
                let newOutput = serializeModelTree model.Tree model.Sequences newExport
                let syncCmd = Cmd.OfAsync.perform (fun () -> async { FileManager.sync js newOutput model.ActivePanel }) () (fun _ -> NoOp)
                { model with
                    PolygonEditor   = Stable (updatedInner |> State.snapshot |> State.refreshCachedStrings)
                    PolygonExport   = newExport
                    SrcOfTrth       = newOutput
                    PreDragSnapshot = None
                    NeedsHyweave    = true }, syncCmd
            | None -> model, Cmd.none

        | SelectVertex sel ->
            if sel.IsSome && currentInnerModel.SelectedVertex <> sel then
                Haptics.trigger js HapticPattern.Select
            { model with PolygonEditor = Stable { currentInnerModel with SelectedVertex = sel } }, Cmd.none

        | ToggleInstructions ->
            { model with PolygonEditor = Stable { currentInnerModel with ShowInstructions = not currentInnerModel.ShowInstructions } }, Cmd.none

        | ToggleLock ->
            Haptics.trigger js HapticPattern.Tick
            { model with PolygonEditor = Stable { currentInnerModel with IsLocked = not currentInnerModel.IsLocked; SelectedVertex = None; GhostVertex = None } }, Cmd.none

        | RequestResetBoundary ->
            Haptics.trigger js HapticPattern.Warning
            { model with PendingConfirm = Some ConfirmAction.ResetBoundaryAction }, ensureGroupsCmd model.Language [ "confirm" ]

        | DeleteSelectedVertex ->
            Haptics.trigger js HapticPattern.Delete
            model,
            Cmd.OfAsync.perform
                (State.update js subMsg)
                currentInnerModel
                PolygonEditorUpdated

        | RemoveVertex _ ->
            Haptics.trigger js HapticPattern.Delete
            model,
            Cmd.OfAsync.perform
                (State.update js subMsg)
                currentInnerModel
                PolygonEditorUpdated

        | ResetBoundary ->
            Haptics.trigger js HapticPattern.Warning
            model,
            Cmd.OfAsync.perform
                (State.update js subMsg)
                currentInnerModel
                PolygonEditorUpdated

        | UndoBoundary ->
            performUndo js model

        | RedoBoundary ->
            performRedo js model

        | _ ->
            model,
            Cmd.OfAsync.perform
                (State.update js subMsg)
                currentInnerModel
                PolygonEditorUpdated

    | PolygonEditorUpdated newModel ->
        let newExport = syncPolygonState newModel
        let geomChanged = hasGeometryChanged newExport model.PolygonExport
        let boundaryChanged = hasBoundaryChanged newExport model.PolygonExport

        match geomChanged, boundaryChanged, model.EditsCount with
        | false, _, _ ->
            { model with 
                PolygonEditor = Stable newModel
                PolygonExport = newExport },
                Cmd.none
        | true, true, edits when edits > 0 ->
            let m = pushUndo model |> applyAlterationSuffix js
            let newOutput = serializeModelTree m.Tree m.Sequences newExport
            let syncCmd = Cmd.OfAsync.perform (fun () -> async { FileManager.sync js newOutput m.ActivePanel }) () (fun _ -> NoOp)

            { m with 
                PolygonEditor   = Stable (newModel |> State.snapshot |> State.refreshCachedStrings)
                PolygonExport   = newExport
                SrcOfTrth       = newOutput
                PreDragSnapshot = None
                NeedsHyweave    = true },
                syncCmd
        | true, _, _ ->
            let m = pushUndo model
            let newOutput = serializeModelTree m.Tree m.Sequences newExport
            let syncCmd = Cmd.OfAsync.perform (fun () -> async { FileManager.sync js newOutput m.ActivePanel }) () (fun _ -> NoOp)

            { m with 
                PolygonEditor   = Stable (newModel |> State.snapshot |> State.refreshCachedStrings)
                PolygonExport   = newExport
                SrcOfTrth       = newOutput
                PreDragSnapshot = None
                NeedsHyweave    = true },
                syncCmd

    | ToggleIsolateLevel3D ->
        { model with IsolateActiveLevel3D = not model.IsolateActiveLevel3D }, Cmd.none

    | ToggleDodecaMode3D ->
        { model with DodecaMode3D = not model.DodecaMode3D }, Cmd.none

    | ToggleBatchSort ->
        { model with SortBatchByScore = not model.SortBatchByScore }, Cmd.none

    | SelectBatchVariation idx ->
        { model with ActivePanel = LayoutPanel; SelectedPreviewIndex = None }, Cmd.ofMsg (SetSqnIndex idx)

    | ComputeBatchRanks ->
        { model with IsHyweaving = true; IsCancelling = false; BatchProgress = 0; StayOnPanelAfterBatch = true }, Cmd.ofMsg (GenerateNextBatchItem 0)

    | SetActivePanel panel ->
        let leavingHome = model.ActivePanel = HomePanel && panel <> HomePanel
        let nextModel, nextCmd = handlePageHelperUpdate js (SetActivePanel panel) model
        let groups =
            match panel with
            | HomePanel -> [ "describe" ]
            | TreePanel -> [ "describe" ]
            | BoundaryPanel -> [ "boundary" ]
            | AnalyzePanel -> [ "analyze" ]
            | ViewPanel | LayoutPanel -> [ "threeD" ]
            | BatchPanel -> [ "batch" ]
            | TeachPanel -> [ "teach" ]
            | ReportPanel -> [ "report"; "analyze" ]
        let workspaceGroups =
            if leavingHome && nextModel.Language <> "en" then [ "priority"; "chrome" ] @ groups
            else groups
        let groupCmd =
            if not workspaceGroups.IsEmpty then ensureGroupsCmd nextModel.Language workspaceGroups
            else Cmd.none
        let treeTrCmd =
            if leavingHome && nextModel.Language <> "en" then Cmd.ofMsg TranslateActiveTree
            else Cmd.none
        nextModel, Cmd.batch [ nextCmd; groupCmd; treeTrCmd ]

    | ToggleEditorMode | SetEditorMode _ as msg ->
        let nextModel, nextCmd = handlePageHelperUpdate js msg model
        let grpCmd = if nextModel.EditorMode = Describe then ensureGroupsCmd nextModel.Language [ "describe" ] else Cmd.none
        nextModel, Cmd.batch [ nextCmd; grpCmd ]

    | FileImported _ | SelectPreset _ as msg ->
        let nextModel, nextCmd = handlePageHelperUpdate js msg model
        let trCmd = if nextModel.Language <> "en" then Cmd.ofMsg TranslateActiveTree else Cmd.none
        nextModel, Cmd.batch [ nextCmd; trCmd ]

    | ReportGenerated _ | UpdateReportOptions _ 
    | DownloadCoordCsv | DownloadMetricsCsv | DownloadAdjCsv | DownloadBatchCoordCsv 
    | DownloadBatchMetricsCsv | DownloadBatchAdjCsv | ToggleCoords | SetAsxelStrategy _ | ToggleAsxelDropdown
    | ExportPdfRequested | ToggleBoundary | ToggleViewLock | Download3DPng 
    | Download3DSvg | DownloadBatchSvg | DownloadBatchPng | DownloadTreeSvg | DownloadTreePng 
    | DownloadLayoutSvg | DownloadLayoutPng | DownloadMapImage | DownloadTerrainGrid | GenerateReport as msg ->
        handlePageHelperUpdate js msg model

    | ToggleLangDropdown ->
        let nextOpen = not model.ShowLangDropdown
        let cmd = if nextOpen then Cmd.ofMsg CheckLangSupport else Cmd.none
        { model with ShowLangDropdown = nextOpen }, cmd

    | CloseLangDropdown ->
        { model with ShowLangDropdown = false }, Cmd.none

    | ShowAllLanguages ->
        { model with ShowAllLanguages = true }, Cmd.none

    | OpenLangModal ->
        let cmd = Cmd.OfAsync.perform (fun () -> I18n.getLanguagePromptsAsync js) () LangPromptsLoaded
        let grpCmd = ensureGroupsCmd model.Language [ "confirm" ]
        { model with ShowLangDropdown = false; ShowLangModal = true; CustomLangInput = ""; CustomLangError = None }, Cmd.batch [ cmd; grpCmd ]

    | CheckLangSupport ->
        let cmd = Cmd.OfAsync.perform (fun () -> I18n.isTranslationSupportedAsync js) () LangSupportChecked
        model, cmd

    | LangSupportChecked supported ->
        if supported then model, Cmd.none
        else { model with ShowLangUnsupportedModal = true }, Cmd.none

    | CloseLangUnsupportedModal ->
        { model with ShowLangUnsupportedModal = false }, Cmd.none

    | LangPromptsLoaded prompts ->
        { model with AvailableLangPrompts = prompts }, Cmd.none

    | CloseLangModal ->
        { model with ShowLangModal = false; CustomLangInput = ""; CustomLangError = None }, Cmd.none

    | SetCustomLangInput s ->
        { model with CustomLangInput = s; CustomLangError = None }, Cmd.none

    | ApplyCustomLang ->
        match I18n.resolveLanguageInput model.CustomLangInput with
        | None ->
            { model with CustomLangError = Some "Please enter a language name or BCP-47 code." }, Cmd.none
        | Some loc ->
            let cmd = Cmd.OfAsync.perform (fun () -> I18n.validateLanguageAsync js loc) () CustomLangValidated
            { model with CustomLangError = None }, cmd

    | CustomLangValidated (Error err) ->
        { model with CustomLangError = Some err }, Cmd.none

    | CustomLangValidated (Ok loc) ->
        let existsInPrimary = I18n.primaryLocales |> List.exists (fun l -> l.Code = loc.Code)
        let existsInCustom = model.CustomLocales |> List.exists (fun l -> l.Code = loc.Code)
        let nextCustom = if existsInPrimary || existsInCustom then model.CustomLocales else model.CustomLocales @ [ loc ]
        { model with ShowLangModal = false; CustomLangInput = ""; CustomLangError = None; CustomLocales = nextCustom }, Cmd.ofMsg (SetLanguage loc.Code)

    | InitStartupLanguage lang ->
        let norm = if String.IsNullOrWhiteSpace lang then "en" else lang.Trim().ToLowerInvariant()
        if norm = "en" then model, Cmd.none
        else
            match I18n.resolveLanguageInput norm with
            | Some loc when loc.Code <> "en" ->
                let existsInPrimary = I18n.primaryLocales |> List.exists (fun l -> l.Code = loc.Code)
                let existsInCustom = model.CustomLocales |> List.exists (fun l -> l.Code = loc.Code)
                let nextCustom = if existsInPrimary || existsInCustom then model.CustomLocales else model.CustomLocales @ [ loc ]
                { model with CustomLocales = nextCustom }, Cmd.ofMsg (SetLanguage loc.Code)
            | _ -> model, Cmd.none

    | SetLanguage lang ->
        if lang = "__other__" || lang = "__more__" then
            model, Cmd.ofMsg OpenLangModal
        else
            let norm = if String.IsNullOrWhiteSpace lang then "en" else lang.ToLowerInvariant()
            let savePrefCmd = Cmd.ofEffect (fun _ ->
                try js.InvokeVoidAsync("localStorage.setItem", "hywe_lang", norm).AsTask() |> ignore with _ -> ())
            if norm = "en" then
                I18n.setActive "en" Map.empty
                let fmt = I18n.t I18n.K.Boundary.MapWidthFmt
                let jsSync = Cmd.ofEffect (fun _ ->
                    js.InvokeVoidAsync("eval", sprintf "window.__hyweMapWidthFmt = %s; const lbl = document.getElementById('hymap-distance-label'); if (lbl && lbl.dataset.widthMeters) lbl.innerText = window.__hyweMapWidthFmt.replace('{0}', lbl.dataset.widthMeters);" (System.Text.Json.JsonSerializer.Serialize(fmt))).AsTask() |> ignore)
                let curTitle =
                    if not (String.IsNullOrWhiteSpace model.TeachMetadata.ExplorationDescription) then model.TeachMetadata.ExplorationDescription
                    else model.ReportOptions.ProjectTitle
                let curAuthor =
                    if not (String.IsNullOrWhiteSpace model.TeachMetadata.Author) then model.TeachMetadata.Author
                    else model.ReportOptions.Author
                let canRestoreExact =
                    (String.IsNullOrWhiteSpace curTitle || model.EnBaselineTitle.IsSome) &&
                    (String.IsNullOrWhiteSpace curAuthor || model.EnBaselineAuthor.IsSome)
                let backToEnCmd =
                    if model.Language <> "en" && canRestoreExact then
                        Cmd.ofMsg (ActiveTreeTranslated ("en", Map.empty, model.EnBaselineTitle |> Option.defaultValue "", model.EnBaselineAuthor |> Option.defaultValue ""))
                    elif model.Language <> "en" && (not (String.IsNullOrWhiteSpace curTitle) || not (String.IsNullOrWhiteSpace curAuthor)) then
                        Cmd.ofMsg (TranslateActiveTreeFrom model.Language)
                    else Cmd.none
                { model with Language = "en"; LabelTranslations = Map.empty; ShowLangDropdown = false; IsTranslatingUi = false; Translations = Map.empty; GalleryTranslatedTitles = Map.empty }, Cmd.batch [ savePrefCmd; jsSync; backToEnCmd ]
            else
                let curTitle =
                    if not (String.IsNullOrWhiteSpace model.TeachMetadata.ExplorationDescription) then model.TeachMetadata.ExplorationDescription
                    else model.ReportOptions.ProjectTitle
                let curAuthor =
                    if not (String.IsNullOrWhiteSpace model.TeachMetadata.Author) then model.TeachMetadata.Author
                    else model.ReportOptions.Author
                let snappedModel =
                    if model.Language = "en" then
                        { model with
                            EnBaselineTitle = if String.IsNullOrWhiteSpace curTitle then model.EnBaselineTitle else Some curTitle
                            EnBaselineAuthor = if String.IsNullOrWhiteSpace curAuthor then model.EnBaselineAuthor else Some curAuthor }
                    else model
                let cachedMap = I18n.getCached norm
                I18n.setActive norm cachedMap
                I18n.setActiveLabels Map.empty
                let panelGroups =
                    match model.ActivePanel with
                    | HomePanel -> [ "describe" ]
                    | TreePanel -> [ "priority"; "describe" ]
                    | BoundaryPanel -> [ "priority"; "boundary" ]
                    | AnalyzePanel -> [ "priority"; "analyze" ]
                    | ViewPanel | LayoutPanel -> [ "priority"; "threeD" ]
                    | BatchPanel -> [ "priority"; "batch" ]
                    | TeachPanel -> [ "priority"; "teach" ]
                    | ReportPanel -> [ "priority"; "report"; "analyze" ]
                let initialGroups =
                    panelGroups
                    @ (if model.EditorMode = Describe then [ "describe" ] else [])
                    @ (if not model.IsWorkspaceCollapsed then [ "waggle" ] else [])
                    @ (if model.Tree.SelectedNodeId.IsSome then [ "nodeProps" ] else [])
                    @ (if model.PendingConfirm.IsSome || model.ShowLangModal then [ "confirm" ] else [])
                    @ (if model.TutorialStep.IsSome then [ "tutorial" ] else [])
                    @ (if model.ShowGallery then [ "gallery" ] else [])
                let treeCmd =
                    if snappedModel.ActivePanel <> HomePanel &&
                       (not (String.IsNullOrWhiteSpace snappedModel.SrcOfTrth) || not (String.IsNullOrWhiteSpace snappedModel.TeachMetadata.ExplorationDescription) || not (String.IsNullOrWhiteSpace snappedModel.TeachMetadata.Author)) then
                        Cmd.ofMsg (TranslateActiveTreeFrom model.Language)
                    else Cmd.none
                let tutCmd =
                    if snappedModel.ActivePanel <> HomePanel then
                        TutorialState.translateActiveStepCmd js { snappedModel with Language = norm }
                    else Cmd.none
                let priorityCmd =
                    Cmd.OfAsync.perform (fun () -> I18n.loadGroupsAsync js norm initialGroups) () (fun map -> PriorityLanguageLoaded (norm, map))
                { snappedModel with Language = norm; LabelTranslations = Map.empty; ShowLangDropdown = false; IsTranslatingUi = true; Translations = cachedMap; GalleryTranslatedTitles = Map.empty }, Cmd.batch [ savePrefCmd; priorityCmd; treeCmd; tutCmd ]

    | PriorityLanguageLoaded (lang, map) ->
        if model.Language <> lang then
            model, Cmd.none
        elif lang <> "en" && map.IsEmpty then
            I18n.setActive "en" Map.empty
            { model with Language = "en"; IsTranslatingUi = false; Translations = Map.empty; ShowLangUnsupportedModal = true }, Cmd.none
        else
            I18n.setActive lang map
            let step2Cmd =
                if model.ActivePanel = HomePanel || model.Language <> lang || I18n.areGroupsLoaded lang [ "chrome" ] then
                    Cmd.ofMsg (LanguageLoaded (lang, map))
                else
                    Cmd.OfAsync.perform (fun () -> I18n.loadGroupsAsync js lang [ "chrome" ]) () (fun fullMap -> LanguageLoaded (lang, fullMap))
            { model with Language = lang; IsTranslatingUi = false; Translations = map }, step2Cmd

    | LoadLocaleGroups groups ->
        if model.Language = "en" || I18n.areGroupsLoaded model.Language groups then
            model, Cmd.none
        else
            let lang = model.Language
            let cmd =
                Cmd.OfAsync.perform (fun () -> I18n.loadGroupsAsync js lang groups) () (fun map -> LocaleGroupsLoaded (lang, map))
            model, cmd

    | LocaleGroupsLoaded (lang, map) ->
        if model.Language = lang && not map.IsEmpty then
            I18n.setActive lang map
            { model with Translations = map }, Cmd.none
        else
            model, Cmd.none

    | LanguageLoaded (lang, map) ->
        if model.Language <> lang then
            model, Cmd.none
        elif lang <> "en" && map.IsEmpty then
            I18n.setActive "en" Map.empty
            { model with Language = "en"; IsTranslatingUi = false; Translations = Map.empty; ShowLangUnsupportedModal = true }, Cmd.none
        else
            I18n.setActive lang map
            let fmt = I18n.t I18n.K.Boundary.MapWidthFmt
            let jsSync = Cmd.ofEffect (fun _ ->
                js.InvokeVoidAsync("eval", sprintf "window.__hyweMapWidthFmt = %s; const lbl = document.getElementById('hymap-distance-label'); if (lbl && lbl.dataset.widthMeters) lbl.innerText = window.__hyweMapWidthFmt.replace('{0}', lbl.dataset.widthMeters);" (System.Text.Json.JsonSerializer.Serialize(fmt))).AsTask() |> ignore)
            let extraCmd = if model.ShowGallery && lang <> "en" then Cmd.ofMsg TranslateGalleryPage else Cmd.none
            let bgCmd =
                if model.ActivePanel <> HomePanel && lang <> "en" && model.Language = lang then
                    let remaining = I18n.allGroupNames |> List.filter (fun g -> not (I18n.areGroupsLoaded lang [ g ]))
                    if remaining.IsEmpty then Cmd.none
                    else Cmd.ofMsg (LoadLocaleGroups remaining)
                else Cmd.none
            { model with Language = lang; IsTranslatingUi = false; Translations = map }, Cmd.batch [ jsSync; extraCmd; bgCmd ]

    | SetDescribePrompt prompt ->
        { model with DescribePrompt = prompt; DescribeError = None }, Cmd.none

    | SetDescribeDownloadProgress pct ->
        { model with DescribeDownloadProgress = pct }, Cmd.none

    | BotVoiceCapture ->
        let speechLang = I18n.speechLocale model.Language
        { model with
            IsDescribeRecording = true
            IsTreeVoiceRecording = true
            DescribeError = None
            BotReply = Some (I18n.t I18n.K.Describe.Listening) },
        Cmd.OfAsync.perform (fun () -> VoiceTreeCommands.recognizeSpeechOnce js speechLang) () BotVoiceResult

    | BotVoiceResult transcript ->
        let m = { model with IsDescribeRecording = false; IsTreeVoiceRecording = false }
        if transcript = "__UNSUPPORTED__" then
            { m with BotReply = None; DescribeError = Some (I18n.t I18n.K.Describe.VoiceUnsupported) }, Cmd.none
        elif String.IsNullOrWhiteSpace transcript then
            { m with BotReply = None }, Cmd.none
        else
            { m with DescribePrompt = transcript; BotReply = None }, Cmd.ofMsg SubmitBotPrompt

    | SubmitBotPrompt ->
        let prompt = model.DescribePrompt.Trim()
        if String.IsNullOrWhiteSpace prompt then
            { model with DescribeError = Some (I18n.t I18n.K.Describe.PromptRequired) }, Cmd.none
        elif prompt = (I18n.t I18n.K.Describe.SampleSpace).Trim() || prompt = "How about generating a space station?" then
            model, Cmd.ofMsg (ApplyGeneratedSyntax PageElements.beeyond)
        else
            // Fast-path: deterministic local commands (add/move/nest/undo/redo/weave)
            let fastResult =
                if model.ActivePanel = TreePanel && model.EditorMode = Interactive then VoiceTreeCommands.applyVoiceCommand prompt model.Tree
                else
                    match VoiceTreeCommands.applyVoiceCommand prompt model.Tree with
                    | VoiceTreeCommands.TriggerUndo
                    | VoiceTreeCommands.TriggerRedo
                    | VoiceTreeCommands.TriggerWeave
                    | VoiceTreeCommands.TriggerReset
                    | VoiceTreeCommands.TriggerTutorial _ as act -> act
                    | _ -> VoiceTreeCommands.VoiceError ""
            match fastResult with
            | VoiceTreeCommands.TreeUpdated (newSubModel, feedback, true) ->
                let mUndo = pushUndo model |> applyAlterationSuffix js
                let newOutput = serializeModelTree newSubModel mUndo.Sequences mUndo.PolygonExport
                let currentLevel = max 0 newSubModel.ActiveLevel
                let newDerived = Cache.deriveFromSource newOutput mUndo.Sequences mUndo.PolygonExport currentLevel
                FileManager.sync js newOutput mUndo.ActivePanel
                Haptics.trigger js HapticPattern.Success
                { mUndo with
                    Tree = newSubModel
                    LastValidTree = newSubModel
                    SrcOfTrth = newOutput
                    Derived = newDerived
                    LayoutCache = Map.empty
                    NeedsHyweave = true
                    DescribePrompt = ""
                    DescribeError = None
                    BotReply = Some feedback
                    TreeVoiceStatus = Some feedback
                }, Cmd.none
            | VoiceTreeCommands.TreeUpdated (newSubModel, feedback, false) ->
                Haptics.trigger js HapticPattern.Select
                { model with
                    Tree = newSubModel
                    DescribePrompt = ""
                    DescribeError = None
                    BotReply = Some feedback
                    TreeVoiceStatus = Some feedback }, Cmd.none
            | VoiceTreeCommands.TriggerUndo ->
                { model with DescribePrompt = ""; DescribeError = None; BotReply = Some "Undo" }, Cmd.ofMsg Undo
            | VoiceTreeCommands.TriggerRedo ->
                { model with DescribePrompt = ""; DescribeError = None; BotReply = Some "Redo" }, Cmd.ofMsg Redo
            | VoiceTreeCommands.TriggerWeave ->
                { model with DescribePrompt = ""; DescribeError = None; BotReply = Some (I18n.t I18n.K.Describe.WeavingLayout) }, Cmd.ofMsg StartHyweave
            | VoiceTreeCommands.TriggerReset ->
                { model with DescribePrompt = ""; DescribeError = None; BotReply = Some (I18n.t I18n.K.Describe.ResettingGraph) }, Cmd.ofMsg HardReset
            | VoiceTreeCommands.TriggerTutorial lvlOpt ->
                let lvl =
                    match lvlOpt with
                    | Some "hierarchy" -> Hierarchy
                    | Some "levels" -> Levels
                    | Some "nests" -> Nests
                    | _ -> Basic
                { model with DescribePrompt = ""; DescribeError = None; BotReply = None; ActivePanel = TreePanel; EditorMode = Interactive }, Cmd.ofMsg (SetTutorialLevel lvl)
            | VoiceTreeCommands.VoiceError _ ->
                let currentSyntax =
                    match model.EditorMode with
                    | Interactive -> serializeModelTree model.Tree model.Sequences model.PolygonExport
                    | Syntax | Describe -> model.SrcOfTrth
                let runCmd : Cmd<Message> = [
                    fun dispatch ->
                        async {
                            let mutable refOpt : DotNetObjectReference<DescribeProgressBridge> option = None
                            try
                                let b = DescribeProgressBridge(fun pct -> dispatch (SetDescribeDownloadProgress pct))
                                let r = DotNetObjectReference.Create(b)
                                refOpt <- Some r
                                let! res =
                                    js.InvokeAsync<System.Text.Json.JsonElement>(
                                        "generateFromHynteract",
                                        "https://hynteract.vercel.app/api/generate",
                                        prompt,
                                        r,
                                        currentSyntax,
                                        model.Language
                                    ).AsTask() |> Async.AwaitTask
                                let ok = res.GetProperty("ok").GetBoolean()
                                let kind =
                                    let mutable p = Unchecked.defaultof<System.Text.Json.JsonElement>
                                    if res.TryGetProperty("kind", &p) then p.GetString() else "syntax"
                                let syntax =
                                    let mutable p = Unchecked.defaultof<System.Text.Json.JsonElement>
                                    if res.TryGetProperty("syntax", &p) then p.GetString() else ""
                                let title =
                                    let mutable p = Unchecked.defaultof<System.Text.Json.JsonElement>
                                    if res.TryGetProperty("title", &p) then p.GetString() else ""
                                let answer =
                                    let mutable p = Unchecked.defaultof<System.Text.Json.JsonElement>
                                    if res.TryGetProperty("answer", &p) then p.GetString() else ""
                                let err =
                                    let mutable p = Unchecked.defaultof<System.Text.Json.JsonElement>
                                    if res.TryGetProperty("error", &p) then p.GetString() else ""
                                dispatch (BotResponseReceived (ok, kind, syntax, title, answer, err))
                            with ex ->
                                dispatch (BotResponseReceived (false, "error", "", "", "", ex.Message))
                            match refOpt with Some r -> r.Dispose() | None -> ()
                        } |> Async.StartImmediate
                ]
                { model with IsGeneratingSyntax = true; DescribeDownloadProgress = None; DescribeError = None; BotReply = None; BotSuggestedTitle = None }, runCmd

    | BotResponseReceived (ok, kind, rawSyntax, suggestedTitle, answer, err) ->
        if not ok then
            let errMsg = if String.IsNullOrWhiteSpace err then (I18n.t I18n.K.Describe.NoResponse) else err
            { model with IsGeneratingSyntax = false; DescribeDownloadProgress = None; DescribeError = Some errMsg }, Cmd.none
        elif kind = "answer" && not (String.IsNullOrWhiteSpace answer) then
            { model with
                IsGeneratingSyntax = false
                DescribeDownloadProgress = None
                DescribeError = None
                DescribePrompt = ""
                BotReply = Some (answer.Trim()) }, Cmd.none
        elif String.IsNullOrWhiteSpace rawSyntax then
            if not (String.IsNullOrWhiteSpace answer) then
                { model with IsGeneratingSyntax = false; DescribeDownloadProgress = None; DescribeError = None; DescribePrompt = ""; BotReply = Some (answer.Trim()) }, Cmd.none
            else
                let errMsg = if String.IsNullOrWhiteSpace err then (I18n.t I18n.K.Describe.NoResponse) else err
                { model with IsGeneratingSyntax = false; DescribeDownloadProgress = None; DescribeError = Some errMsg }, Cmd.none
        else
            try
                let clean = rawSyntax.Trim()
                let processed = Serialization.preprocessCode clean
                let parsedBlocks = Lexel.processFullString processed
                if parsedBlocks.IsEmpty then
                    // If the model returned natural-language prose instead of HYWE syntax, surface it as a bot reply
                    if not (clean.StartsWith("L0(") || clean.StartsWith("L1(") || clean.StartsWith("N")) then
                        { model with IsGeneratingSyntax = false; DescribeDownloadProgress = None; DescribeError = None; DescribePrompt = ""; BotReply = Some clean }, Cmd.none
                    else
                        { model with IsGeneratingSyntax = false; DescribeDownloadProgress = None; DescribeError = Some (I18n.t I18n.K.Describe.ParseError) }, Cmd.none
                else
                    let _ = Serialization.initModel processed
                    let extractLabels blocks =
                        blocks
                        |> List.collect (function
                            | Lexel.Level l -> l.Tree |> List.collect id
                            | Lexel.Nest n -> n.Tree |> List.collect id)
                        |> List.map (fun n -> n.Label.Trim().ToLowerInvariant())
                        |> List.filter (fun s -> s <> "")
                        |> Set.ofList
                    let currentLabels =
                        try Lexel.processFullString model.SrcOfTrth |> extractLabels
                        with _ -> Set.empty
                    let newLabels = extractLabels parsedBlocks
                    let overlapRatio =
                        if currentLabels.IsEmpty || model.ActivePanel = HomePanel || model.EditorMode = Describe then 1.0
                        else
                            let shared = Set.intersect currentLabels newLabels |> Set.count
                            float shared / float currentLabels.Count
                    let titleOpt = if String.IsNullOrWhiteSpace suggestedTitle then None else Some (suggestedTitle.Trim())
                    if overlapRatio < 0.25 then
                        { model with
                            IsGeneratingSyntax = false
                            DescribeDownloadProgress = None
                            DescribeError = None
                            BotSuggestedTitle = titleOpt
                            PendingConfirm = Some (ConfirmAction.ReplaceWithGeneratedSyntax processed)
                        }, ensureGroupsCmd model.Language [ "confirm" ]
                    else
                        { model with
                            IsGeneratingSyntax = false
                            DescribeDownloadProgress = None
                            DescribeError = None
                            BotSuggestedTitle = titleOpt
                            PendingConfirm = None
                        }, Cmd.ofMsg (ApplyGeneratedSyntax processed)
            with _ ->
                let clean = rawSyntax.Trim()
                if not (String.IsNullOrWhiteSpace clean) && not (clean.StartsWith("L0(") || clean.StartsWith("L1(")) then
                    { model with IsGeneratingSyntax = false; DescribeDownloadProgress = None; DescribeError = None; DescribePrompt = ""; BotReply = Some clean }, Cmd.none
                else
                    { model with IsGeneratingSyntax = false; DescribeDownloadProgress = None; DescribeError = Some (I18n.t I18n.K.Describe.InvalidSyntax) }, Cmd.none

    | StartDescribeVoiceCapture ->
        let speechLang = I18n.speechLocale model.Language
        let cmd =
            Cmd.OfAsync.perform (fun () ->
                async {
                    do! Teach.startTranscription js "hywe-describe-input" speechLang
                    return ()
                }) () (fun _ -> OnDescribeVoiceResult)
        { model with IsDescribeRecording = true; DescribeError = None }, cmd

    | OnDescribeVoiceResult ->
        { model with IsDescribeRecording = false }, Cmd.none

    | StartTreeVoiceCommand ->
        let speechLang = I18n.speechLocale model.Language
        { model with IsTreeVoiceRecording = true; TreeVoiceStatus = Some "Listening for tree command..." },
        Cmd.OfAsync.perform (fun () -> VoiceTreeCommands.recognizeSpeechOnce js speechLang) () TreeVoiceCommandResult

    | TreeVoiceCommandResult transcript ->
        let m = { model with IsTreeVoiceRecording = false }
        match VoiceTreeCommands.applyVoiceCommand transcript m.Tree with
        | VoiceTreeCommands.TreeUpdated (newSubModel, feedback, true) ->
            let mUndo = pushUndo m |> applyAlterationSuffix js
            let newOutput = serializeModelTree newSubModel mUndo.Sequences mUndo.PolygonExport
            let currentLevel = max 0 newSubModel.ActiveLevel
            let newDerived = Cache.deriveFromSource newOutput mUndo.Sequences mUndo.PolygonExport currentLevel
            FileManager.sync js newOutput mUndo.ActivePanel
            Haptics.trigger js HapticPattern.Success
            { mUndo with
                Tree = newSubModel
                LastValidTree = newSubModel
                SrcOfTrth = newOutput
                Derived = newDerived
                LayoutCache = Map.empty
                NeedsHyweave = true
                TreeVoiceStatus = Some feedback
            }, Cmd.none
        | VoiceTreeCommands.TreeUpdated (newSubModel, feedback, false) ->
            Haptics.trigger js HapticPattern.Select
            { m with Tree = newSubModel; TreeVoiceStatus = Some feedback }, Cmd.none
        | VoiceTreeCommands.TriggerUndo ->
            { m with TreeVoiceStatus = Some "Undo" }, Cmd.ofMsg Undo
        | VoiceTreeCommands.TriggerRedo ->
            { m with TreeVoiceStatus = Some "Redo" }, Cmd.ofMsg Redo
        | VoiceTreeCommands.TriggerWeave ->
            { m with TreeVoiceStatus = Some (I18n.t I18n.K.Describe.WeavingLayout) }, Cmd.ofMsg StartHyweave
        | VoiceTreeCommands.TriggerReset ->
            { m with TreeVoiceStatus = Some (I18n.t I18n.K.Describe.ResettingGraph) }, Cmd.ofMsg HardReset
        | VoiceTreeCommands.TriggerTutorial lvlOpt ->
            let lvl =
                match lvlOpt with
                | Some "hierarchy" -> Hierarchy
                | Some "levels" -> Levels
                | Some "nests" -> Nests
                | _ -> Basic
            { m with TreeVoiceStatus = Some (I18n.t I18n.K.Describe.StartingTutorial); ActivePanel = TreePanel; EditorMode = Interactive }, Cmd.ofMsg (SetTutorialLevel lvl)
        | VoiceTreeCommands.VoiceError err ->
            Haptics.trigger js HapticPattern.Warning
            { m with TreeVoiceStatus = Some err }, Cmd.none

    | GenerateSyntaxFromPrompt ->
        let prompt = model.DescribePrompt.Trim()
        if String.IsNullOrWhiteSpace prompt then
            { model with DescribeError = Some "Please enter or speak a layout description first." }, Cmd.none
        else
            let currentSyntax =
                match model.EditorMode with
                | Interactive -> serializeModelTree model.Tree model.Sequences model.PolygonExport
                | Syntax | Describe -> model.SrcOfTrth
            let runCmd : Cmd<Message> = [
                fun dispatch ->
                    async {
                        let mutable refOpt : DotNetObjectReference<DescribeProgressBridge> option = None
                        try
                            let b = DescribeProgressBridge(fun pct -> dispatch (SetDescribeDownloadProgress pct))
                            let r = DotNetObjectReference.Create(b)
                            refOpt <- Some r
                            let! res =
                                js.InvokeAsync<System.Text.Json.JsonElement>(
                                    "generateFromHynteract",
                                    "https://hynteract.vercel.app/api/generate",
                                    prompt,
                                    r,
                                    currentSyntax,
                                    model.Language
                                ).AsTask() |> Async.AwaitTask
                            let ok = res.GetProperty("ok").GetBoolean()
                            let syntax = res.GetProperty("syntax").GetString()
                            let err = res.GetProperty("error").GetString()
                            dispatch (GenerateSyntaxResult (ok, syntax, err))
                        with ex ->
                            dispatch (GenerateSyntaxResult (false, "", ex.Message))
                        match refOpt with Some r -> r.Dispose() | None -> ()
                    } |> Async.StartImmediate
            ]
            { model with IsGeneratingSyntax = true; DescribeDownloadProgress = None; DescribeError = None }, runCmd

    | GenerateSyntaxResult (ok, rawSyntax, err) ->
        if not ok || String.IsNullOrWhiteSpace rawSyntax then
            let errMsg = if String.IsNullOrWhiteSpace err then "No syntax was returned." else err
            { model with IsGeneratingSyntax = false; DescribeDownloadProgress = None; DescribeError = Some errMsg }, Cmd.none
        else
            try
                let clean = rawSyntax.Trim()
                let processed = Serialization.preprocessCode clean
                let parsedBlocks = Lexel.processFullString processed
                if parsedBlocks.IsEmpty then
                    { model with IsGeneratingSyntax = false; DescribeDownloadProgress = None; DescribeError = Some "Generated syntax could not be parsed. Please try rephrasing." }, Cmd.none
                else
                    // Validate initModel before applying or prompting
                    let _ = Serialization.initModel processed
                    let extractLabels blocks =
                        blocks
                        |> List.collect (function
                            | Lexel.Level l -> l.Tree |> List.collect id
                            | Lexel.Nest n -> n.Tree |> List.collect id)
                        |> List.map (fun n -> n.Label.Trim().ToLowerInvariant())
                        |> List.filter (fun s -> s <> "")
                        |> Set.ofList
                    let currentLabels =
                        try Lexel.processFullString model.SrcOfTrth |> extractLabels
                        with _ -> Set.empty
                    let newLabels = extractLabels parsedBlocks
                    let overlapRatio =
                        if currentLabels.IsEmpty then 1.0
                        else
                            let shared = Set.intersect currentLabels newLabels |> Set.count
                            float shared / float currentLabels.Count
                    if overlapRatio < 0.25 then
                        { model with
                            IsGeneratingSyntax = false
                            DescribeDownloadProgress = None
                            DescribeError = None
                            BotSuggestedTitle = None
                            PendingConfirm = Some (ConfirmAction.ReplaceWithGeneratedSyntax processed)
                        }, ensureGroupsCmd model.Language [ "confirm" ]
                    else
                        { model with
                            IsGeneratingSyntax = false
                            DescribeDownloadProgress = None
                            DescribeError = None
                            BotSuggestedTitle = None
                            PendingConfirm = None
                        }, Cmd.ofMsg (ApplyGeneratedSyntax processed)
            with _ ->
                { model with IsGeneratingSyntax = false; DescribeDownloadProgress = None; DescribeError = Some "Generated syntax was invalid. Please try rephrasing." }, Cmd.none

    | ApplyGeneratedSyntax processed ->
        let extractLabelsFromSrc (s: string) =
            try
                Lexel.processFullString s
                |> List.collect (function
                    | Lexel.Level l -> l.Tree |> List.collect id
                    | Lexel.Nest n -> n.Tree |> List.collect id)
                |> List.map (fun n -> n.Label.Trim().ToLowerInvariant())
                |> List.filter (fun x -> x <> "")
                |> Set.ofList
            with _ -> Set.empty
        let prevLabels = extractLabelsFromSrc model.SrcOfTrth
        let nextLabels = extractLabelsFromSrc processed
        let isReplacingConfig =
            model.ActivePanel = HomePanel ||
            model.PendingConfirm.IsSome ||
            prevLabels.IsEmpty ||
            (float (Set.intersect prevLabels nextLabels |> Set.count) / float prevLabels.Count) < 0.25
        let deriveWeaveName (suggestedOpt: string option) (prompt: string) (tree: SubModel) =
            let countWords (s: string) =
                if String.IsNullOrWhiteSpace s then 0
                else s.Split([|' '; '\t'; '\n'; '\r'|], StringSplitOptions.RemoveEmptyEntries).Length
            let baseCandidate =
                match suggestedOpt with
                | Some t when countWords t >= 3 && t.Trim().Length >= 8 -> t.Trim()
                | _ ->
                    let cleaned =
                        System.Text.RegularExpressions.Regex.Replace(
                            prompt.Trim(),
                            @"^(?:how\s+about\s+(?:generating|creating|making|designing|building)?|put\s+together|sketch\s+out|generate|create|design|build|make|weave)\s+(?:an?\s+|the\s+)?",
                            "",
                            System.Text.RegularExpressions.RegexOptions.IgnoreCase
                        )
                    let headClause =
                        System.Text.RegularExpressions.Regex.Split(
                            cleaned,
                            @"(?:[:,.?!]|\s+(?:with|on\s+a|featuring|including|that\s+has)\b)",
                            System.Text.RegularExpressions.RegexOptions.IgnoreCase
                        ).[0].Trim()
                    let rawPhrase =
                        if countWords headClause >= 3 then headClause
                        elif countWords cleaned >= 3 then cleaned
                        elif not (String.IsNullOrWhiteSpace headClause) then headClause
                        else
                            match tree.Levels |> Map.tryFind 0 with
                            | Some root when not (String.IsNullOrWhiteSpace root.Name) -> root.Name
                            | _ -> "Spatial"
                    let words = rawPhrase.Split([|' '; ','; '.'; '!'; '?'; ':'|], StringSplitOptions.RemoveEmptyEntries)
                    let shortPhrase = words |> Array.truncate 5 |> String.concat " "
                    System.Globalization.CultureInfo.InvariantCulture.TextInfo.ToTitleCase(shortPhrase.ToLowerInvariant())
            let rec ensureDescriptive (s: string) =
                let trimmed = s.Trim()
                if countWords trimmed >= 3 && trimmed.Length >= 8 then trimmed
                elif countWords trimmed = 2 then ensureDescriptive (trimmed + " Layout")
                elif countWords trimmed = 1 then ensureDescriptive (trimmed + " Spatial Layout")
                else "Custom Spatial Layout"
            ensureDescriptive baseCandidate
        let cleanModel =
            { model with
                IsGeneratingSyntax = false
                DescribeDownloadProgress = None
                DescribeError = None
                PendingConfirm = None
            }
        let synced = PageHelpers.syncSyntaxToModel processed cleanModel
        match synced.ParseError with
        | true ->
            { cleanModel with DescribeError = Some "Generated syntax was invalid. Please try rephrasing." }, Cmd.none
        | false ->
            let m = pushUndo synced |> applyAlterationSuffix js
            let currentInner = getInnerPolygonEditor m.PolygonEditor
            let importedState = FileManager.importFromHyw processed currentInner
            let importedPoly = getInnerPolygonEditor importedState
            let wantsBoundaryFromPrompt =
                System.Text.RegularExpressions.Regex.IsMatch(
                    model.DescribePrompt,
                    @"\b(boundary|boundaries|site|plot|lot|perimeter|\d+\s*(?:m|meter|metre|ft|feet)?\s*[x×]\s*\d+)\b",
                    System.Text.RegularExpressions.RegexOptions.IgnoreCase
                )
            let hasNegativeOuter =
                importedPoly.Outer |> Array.exists (fun pt -> pt.X < 0.0 || pt.Y < 0.0)
            let newState, finalSrc =
                if (not importedPoly.UseBoundary || hasNegativeOuter) && wantsBoundaryFromPrompt then
                    let w = max 10.0 (importedPoly.LogicalWidth / 10.0)
                    let h = max 10.0 (importedPoly.LogicalHeight / 10.0)
                    let rectStr = sprintf "0,0,%g,0,%g,%g,0,%g" w h w h
                    let sqns = Lexel.extractSequences processed
                    let baseExport = syncPolygonState importedPoly
                    let boundedExport = { baseExport with AbsStr = "0"; OuterStr = rectStr }
                    let updatedSrc = serializeModelTree m.Tree sqns boundedExport
                    let boundedState = FileManager.importFromHyw updatedSrc currentInner
                    boundedState, updatedSrc
                else
                    importedState, processed
            let finalPoly = getInnerPolygonEditor newState
            let newExport = syncPolygonState finalPoly
            let newSqns = Lexel.extractSequences finalSrc
            let newDerived = Cache.deriveFromSource finalSrc newSqns newExport m.Tree.ActiveLevel
            FileManager.sync js finalSrc m.ActivePanel
            let translateCmd =
                if m.Language <> "en" then
                    Cmd.batch [
                        ensureGroupsCmd m.Language [ "priority"; "chrome" ]
                        Cmd.ofMsg TranslateActiveTree
                    ]
                else Cmd.none
            let mWithTitle =
                if isReplacingConfig then
                    let newTitle = deriveWeaveName model.BotSuggestedTitle model.DescribePrompt m.Tree
                    try
                        js.InvokeVoidAsync("localStorage.setItem", "hywe_title", newTitle) |> ignore
                        if m.Language = "en" || not (I18n.containsNonAscii newTitle) then
                            js.InvokeVoidAsync("localStorage.setItem", "hywe_title_en", newTitle) |> ignore
                        else
                            js.InvokeVoidAsync("localStorage.removeItem", "hywe_title_en") |> ignore
                    with _ -> ()
                    { m with
                        TeachMetadata = { m.TeachMetadata with ExplorationDescription = newTitle }
                        ReportOptions = { m.ReportOptions with ProjectTitle = newTitle }
                        EnBaselineTitle = if m.Language = "en" || not (I18n.containsNonAscii newTitle) then Some newTitle else None
                        LoadedCommunityAuthor = None }
                else
                    m
            { mWithTitle with
                SrcOfTrth = finalSrc
                LastValidTree = mWithTitle.Tree
                Derived = newDerived
                PolygonEditor = newState
                PolygonExport = newExport
                Sequences = newSqns
                LayoutCache = Map.empty
                NeedsHyweave = true
                DescribePrompt = ""
                BotSuggestedTitle = None
                ActivePanel = TreePanel
                EditorMode = Interactive
            }, translateCmd

    | SetBatchFinished ->
        Haptics.trigger js HapticPattern.Success
        { model with 
            LastBatchSrc = Some model.SrcOfTrth 
            IsHyweaving = false 
            IsCancelling = false
            ActivePanel = (if model.StayOnPanelAfterBatch then model.ActivePanel else BatchPanel)
            StayOnPanelAfterBatch = false
            BatchProgress = 24
        }, Cmd.none

    | SetBatchProgress p ->
        { model with BatchProgress = p }, Cmd.none
    
    // --- Recursive Batch Generation ---
    | GenerateNextBatchItem i when i >= 24 || model.IsCancelling ->
        { model with IsHyweaving = false; IsCancelling = false }, 
        Cmd.ofMsg SetBatchFinished

    | GenerateNextBatchItem i ->
        model, Cmd.OfAsync.perform (fun () -> async {
            try
                let sqn = Hexel.sqnArray.[i]
                let marker = toMarker model.Tree.ActiveLevel
                
                match Cache.get marker i model.LayoutCache with
                | Some _ ->
                    // Fill-in-the-blanks approach: skip if already computed
                    do! Async.Sleep 1
                    return model.LayoutCache
                | None ->
                    // Force all levels in the source to match the current batch orientation 'sqn'
                    let srcForBatch = ensureCategory model.SrcOfTrth i
                    let fullData = Cache.computeFullLayout srcForBatch sqn model.PolygonExport 0
                    
                    let updatedCache =
                        (model.LayoutCache, model.Tree.Levels.Keys)
                        ||> Seq.fold (fun cache lvl ->
                            let config = Cache.fromFullLayout fullData sqn lvl model.PolygonExport
                            Cache.update (toMarker lvl) i config cache)
                    
                    do! Async.Sleep 5
                    return updatedCache
            with _ -> return model.LayoutCache
        }) () AddBatchItem

    | AddBatchItem updatedCache ->
        let nextI = model.BatchProgress + 1
        { model with BatchProgress = nextI; LayoutCache = updatedCache }, Cmd.ofMsg (GenerateNextBatchItem nextI)

    | TapBatchPreview i ->
        Haptics.trigger js HapticPattern.Select
        let nextSelection = 
            match model.SelectedPreviewIndex with
            | Some current when current = i -> None
            | _ -> Some i
        { model with SelectedPreviewIndex = nextSelection }, Cmd.none

    | CloseBatch ->
        { model with ActivePanel = LayoutPanel; SelectedPreviewIndex = None }, Cmd.none

    | CancelBatch ->
        Haptics.trigger js HapticPattern.Warning
        model.CancelToken |> Option.iter (fun cts -> cts.Cancel())
        { model with IsCancelling = true }, Cmd.none

    | BatchCancelled ->
        { model with IsHyweaving = false; IsCancelling = false }, Cmd.none

    | SaveRequested ->
        FileManager.saveFile js model.SrcOfTrth |> ignore
        FileManager.sync js model.SrcOfTrth model.ActivePanel
        model, Cmd.none

    | ImportRequested ->
        let doClick () =
            task {
                do! js.InvokeVoidAsync("clickElement", "hyw-import-hidden").AsTask()
            }
        model, Cmd.OfTask.perform doClick () (fun _ -> FinishHyweave)

    | ViewCaptured dataUrl ->
        { model with Captured3DImage = Some dataUrl }, Cmd.none

    | SetDescription _ | SuggestDescription | RecordResult _ | UpdateMetadata _ 
    | SetHoveredInfo _ | StartVoiceCapture | OnVoiceResult | RecordToHynteract as msg ->
        Teach.update js msg model
        |> Option.defaultValue (model, Cmd.none)

    | ShareLink ->
        let panelParam = FileManager.panelToString model.ActivePanel
        let hash = sprintf "%s|P=%s" model.SrcOfTrth panelParam
        let compressed = FileManager.compress hash
        { model with ShowLinkCopied = true }, 
        Cmd.batch [
            Cmd.OfTask.perform (fun () -> js.InvokeAsync<bool>("shareCompressedHash", "Hywe Design", "", compressed).AsTask()) () (fun _ -> NoOp)
            Cmd.OfAsync.perform (fun () -> async { do! Async.Sleep 2000 }) () (fun _ -> HideLinkCopied)
        ]

    | HideLinkCopied ->
        { model with ShowLinkCopied = false }, Cmd.none

    | LoadState (content, panel, isFromUrl) ->
        let resolvedPanel = panel |> Option.defaultValue model.ActivePanel
        let modelWithPanel = 
            match isFromUrl with
            | true ->
                async { do! js.InvokeVoidAsync("console.log", sprintf "Hywe: Restoration successful. Panel: %A" panel).AsTask() |> Async.AwaitTask } |> Async.StartImmediate
                { model with ActivePanel = resolvedPanel }
            | false ->
                { model with ActivePanel = resolvedPanel }

        match content with
        | BlankString ->
            // Fresh launch: stay on Describe shopfront with no auto-tutorial
            modelWithPanel, Cmd.none
        | ValidString cleanContent ->
            try
                let newSqns = Lexel.extractSequences cleanContent
                let newTree = Serialization.initModel cleanContent
                let currentInner = getInnerPolygonEditor model.PolygonEditor
                let newState = FileManager.importFromHyw cleanContent currentInner
                let finalPoly = getInnerPolygonEditor newState
                let newExport = syncPolygonState finalPoly
                
                let updatedModel = 
                    { modelWithPanel with 
                        SrcOfTrth = cleanContent
                        Tree = newTree
                        LastValidTree = newTree
                        PolygonEditor = newState
                        PolygonExport = newExport
                        Sequences = newSqns
                        Derived = Cache.deriveFromSource cleanContent newSqns newExport newTree.ActiveLevel
                        LayoutCache = Map.empty
                        NeedsHyweave = false
                        ActivePanel = HomePanel
                        EditorMode = Interactive
                        HasSavedSession = true
                        IsWorkspaceCollapsed = true
                        IsTreeCollapsed = false
                        EditsCount = 0
                        HasAppendedModSuffix = false
                    }
                
                // Validate that the loaded state actually results in a layout, 
                // but allow deep links to bypass this check so they can set the panel even on empty projects.
                match isFromUrl, updatedModel.Derived.cxCxl1 with
                | false, [||] -> modelWithPanel, Cmd.none 
                | _ ->
                    let trCmd =
                        if updatedModel.Language <> "en" || I18n.containsNonAscii cleanContent then Cmd.ofMsg TranslateActiveTree
                        else Cmd.none
                    updatedModel, trCmd
            with _ ->
                modelWithPanel, Cmd.none

    | HardReset ->
        FileManager.purgeLocalBackup js
        FileManager.sync js "" model.ActivePanel
        js.InvokeVoidAsync("localStorage.removeItem", "hywe_title") |> ignore
        js.InvokeVoidAsync("localStorage.removeItem", "hywe_title_en") |> ignore
        js.InvokeVoidAsync("localStorage.removeItem", "hywe_community_author") |> ignore
        let model = pushUndo model
        let resetSyntax = start
        let resetTree = Serialization.initModel resetSyntax
        let resetPoly = State.initModel
        let resetExport = syncPolygonState resetPoly
        
        { model with 
            SrcOfTrth = resetSyntax
            Tree = resetTree
            LastValidTree = resetTree
            TutorialStep = None
            TutorialAutoPlay = false
            PolygonEditor = Stable resetPoly
            PolygonExport = resetExport
            Sequences = Map.ofList [0, allSqns.[11]]
            Derived = Cache.deriveFromSource resetSyntax (Map.ofList [0, allSqns.[11]]) resetExport 0
            LayoutCache = Map.empty
            NeedsHyweave = false
            EditsCount = 0
            SelectedPreset = None
            PendingConfirm = None
            LoadedCommunityAuthor = None
            HasAppendedModSuffix = false
            TeachMetadata = { model.TeachMetadata with ExplorationDescription = "" }
            ReportOptions = { model.ReportOptions with ProjectTitle = "" }
            UserDescription = ""
        }, (if model.Language <> "en" then Cmd.ofMsg TranslateActiveTree else Cmd.none)

    | Undo ->
        performUndo js model

    | Redo ->
        performRedo js model

    | SetInstallPromptAvailable available ->
        { model with InstallPromptAvailable = available }, Cmd.none

    | InstallRequested ->
        model, Cmd.OfAsync.perform (fun () -> js.InvokeVoidAsync("triggerPwaInstall").AsTask() |> Async.AwaitTask) () (fun _ -> NoOp)

    | SetPrivacyAlert show ->
        { model with ShowPrivacyAlert = show }, Cmd.none

    | SetIsStandalone isS ->
        { model with IsStandalone = isS }, Cmd.none

    | SetIsIndianLocale isIn ->
        { model with IsIndianLocale = isIn }, Cmd.none

    | ToggleWorkspaceCollapse ->
        let nextCollapsed = not model.IsWorkspaceCollapsed
        let grpCmd = if not nextCollapsed then ensureGroupsCmd model.Language [ "waggle" ] else Cmd.none
        { model with IsWorkspaceCollapsed = nextCollapsed }, grpCmd

    | ToggleTreeCollapse ->
        { model with IsTreeCollapsed = not model.IsTreeCollapsed }, Cmd.none

    | SetTreeCollapse collapsed ->
        { model with IsTreeCollapsed = collapsed }, Cmd.none

    | ToggleGallery ->
        match model with
        | { ShowGallery = false } ->
            let grpCmd =
                if model.Language <> "en" && not (I18n.areGroupsLoaded model.Language [ "gallery" ]) then
                    Cmd.ofMsg (LoadLocaleGroups [ "gallery" ])
                else Cmd.none
            { model with ShowGallery = true; GalleryOffset = 0 }, Cmd.batch [ Cmd.ofMsg LoadGalleryEntries; grpCmd ]
        | { ShowGallery = true } ->
            { model with ShowGallery = false; GalleryOffset = 0 }, Cmd.none

    | ToggleAboutModal ->
        { model with ShowAboutModal = not model.ShowAboutModal }, Cmd.none

    | SetShowAboutModal show ->
        { model with ShowAboutModal = show }, Cmd.none

    | ToggleHarvestModal ->
        { model with ShowHarvestModal = not model.ShowHarvestModal }, Cmd.none

    | SetShowHarvestModal show ->
        { model with ShowHarvestModal = show }, Cmd.none

    | LoadGalleryEntries ->
        let fetchGallery () = async {
            let! res = js.InvokeAsync<System.Text.Json.JsonElement>("fetchHFGallery").AsTask() |> Async.AwaitTask
            let results = 
                res.EnumerateArray() 
                |> Seq.map (fun e -> 
                    let safeGetString (prop: string) =
                        match e.TryGetProperty(prop) with
                        | true, p when p.ValueKind = System.Text.Json.JsonValueKind.String -> p.GetString()
                        | _ -> ""
                    let safeGetInt (prop: string) =
                        match e.TryGetProperty(prop) with
                        | true, p when p.ValueKind = System.Text.Json.JsonValueKind.Number -> p.GetInt32()
                        | _ -> 0
                    let safeGetBool (prop: string) =
                        match e.TryGetProperty(prop) with
                        | true, p when p.ValueKind = System.Text.Json.JsonValueKind.True -> true
                        | true, p when p.ValueKind = System.Text.Json.JsonValueKind.False -> false
                        | true, p when p.ValueKind = System.Text.Json.JsonValueKind.String ->
                            System.String.Equals(p.GetString(), "true", System.StringComparison.OrdinalIgnoreCase)
                        | _ -> false

                    { Id = safeGetString "id"
                      ExplorationDescription = safeGetString "explorationDescription"
                      Author = safeGetString "author"
                      Description = safeGetString "description"
                      SvgThumbnail = safeGetString "svgThumbnail"
                      LevelsCount = safeGetInt "levelsCount"
                      SpacesCount = safeGetInt "spacesCount"
                      Typology = safeGetString "typology"
                      Scale = safeGetString "scale"
                      Stage = safeGetString "stage"
                      Flow = safeGetString "flow"
                      Ambience = safeGetString "ambience"
                      CreatedAt = safeGetString "createdAt"
                      IsFeatured = safeGetBool "isFeatured" })
                |> Seq.toList

            // Curated distribution:
            // The 3 most recent featured ones appear shuffled within the top 5-6 items,
            // preserving a fair chance for the newest community submission to appear at position 1.
            let featured = results |> List.filter (fun e -> e.IsFeatured)
            let curatedFeatured = featured |> List.truncate 3

            let otherItems = results |> List.filter (fun e -> not (curatedFeatured |> List.exists (fun f -> f.Id = e.Id)))
            let topPoolSize = min 6 results.Length
            let neededFromOther = max 0 (topPoolSize - curatedFeatured.Length)
            let topOther = otherItems |> List.truncate neededFromOther
            let remainingOther = otherItems |> List.skip neededFromOther

            let rnd = System.Random()
            let shuffledTopPool = (curatedFeatured @ topOther) |> List.sortBy (fun _ -> rnd.Next())
            let finalOrderedEntries = shuffledTopPool @ remainingOther

            return finalOrderedEntries
        }
        { model with IsLoadingGallery = true }, Cmd.OfAsync.either fetchGallery () GalleryEntriesLoaded (fun _ -> GalleryEntriesLoaded [])

    | GalleryEntriesLoaded entries ->
        let cmd = if model.Language <> "en" then Cmd.ofMsg TranslateGalleryPage else Cmd.none
        { model with IsLoadingGallery = false; GalleryEntries = Some entries }, cmd

    | NextGalleryPage ->
        let newOffset = model.GalleryOffset + GALLERY_PAGE_SIZE
        let cmd = if model.Language <> "en" then Cmd.ofMsg TranslateGalleryPage else Cmd.none
        { model with GalleryOffset = newOffset }, cmd
        
    | PrevGalleryPage ->
        let newOffset = max 0 (model.GalleryOffset - GALLERY_PAGE_SIZE)
        let cmd = if model.Language <> "en" then Cmd.ofMsg TranslateGalleryPage else Cmd.none
        { model with GalleryOffset = newOffset }, cmd

    | GoToGalleryPage page ->
        let newOffset = max 0 ((page - 1) * GALLERY_PAGE_SIZE)
        let cmd = if model.Language <> "en" then Cmd.ofMsg TranslateGalleryPage else Cmd.none
        { model with GalleryOffset = newOffset }, cmd

    | TranslateGalleryPage ->
        if model.Language = "en" then model, Cmd.none
        else
            match model.GalleryEntries with
            | None -> model, Cmd.none
            | Some entries ->
                let pageEntries =
                    entries
                    |> List.skip (min entries.Length model.GalleryOffset)
                    |> List.truncate GALLERY_PAGE_SIZE
                let titleItems =
                    pageEntries
                    |> List.choose (fun e ->
                        if String.IsNullOrWhiteSpace e.ExplorationDescription || model.GalleryTranslatedTitles.ContainsKey e.Id then None
                        else Some (e.Id, e.ExplorationDescription))
                let customTagItems =
                    pageEntries
                    |> List.collect (fun e -> [ e.Typology; e.Flow ])
                    |> List.filter (fun v ->
                        not (String.IsNullOrWhiteSpace v)
                        && v <> "N/A"
                        && not (I18n.masterStrings.ContainsKey ("teach.opt." + v))
                        && not (model.GalleryTranslatedTitles.ContainsKey ("tag:" + v)))
                    |> List.distinct
                    |> List.map (fun v -> "tag:" + v, v)
                let authorItems =
                    pageEntries
                    |> List.choose (fun e ->
                        if String.IsNullOrWhiteSpace e.Author then None
                        else Some (e.Author.Trim()))
                    |> List.distinct
                    |> List.filter (fun a -> not (model.GalleryTranslatedTitles.ContainsKey ("author:" + a)))
                    |> List.map (fun a -> "author:" + a, a)
                let dateItems =
                    pageEntries
                    |> List.choose (fun e ->
                        match DateTime.TryParse e.CreatedAt with
                        | true, dt ->
                            let span = DateTime.UtcNow - dt.ToUniversalTime()
                            if span.TotalDays >= 30.0 then Some (dt.ToString("MMM d", System.Globalization.CultureInfo.InvariantCulture))
                            else None
                        | false, _ -> None)
                    |> List.distinct
                    |> List.filter (fun d -> not (model.GalleryTranslatedTitles.ContainsKey ("date:" + d)))
                    |> List.map (fun d -> "date:" + d, d)
                let pageItems = (titleItems @ customTagItems @ authorItems @ dateItems) |> Map.ofList
                if pageItems.IsEmpty then model, Cmd.none
                else
                    let lang = model.Language
                    model, Cmd.OfAsync.perform (fun () -> I18n.translateDynamicMapAsync js lang pageItems) () GalleryPageTranslated

    | GalleryPageTranslated trMap ->
        let merged = trMap |> Map.fold (fun acc k v -> Map.add k v acc) model.GalleryTranslatedTitles
        { model with GalleryTranslatedTitles = merged }, Cmd.none

    | TranslateActiveTree ->
        model, Cmd.ofMsg (TranslateActiveTreeFrom (if model.Language = "en" then "auto" else "en"))

    | TranslateActiveTreeFrom sourceLang ->
        let currentTitle =
            if not (String.IsNullOrWhiteSpace model.TeachMetadata.ExplorationDescription) then model.TeachMetadata.ExplorationDescription
            else model.ReportOptions.ProjectTitle
        let currentAuthor =
            if not (String.IsNullOrWhiteSpace model.TeachMetadata.Author) then model.TeachMetadata.Author
            else model.ReportOptions.Author
        let lang = model.Language
        let useEnTitle = lang <> "en" && model.EnBaselineTitle.IsSome
        let useEnAuthor = lang <> "en" && model.EnBaselineAuthor.IsSome
        let effSrc = if lang = "en" then "" else model.SrcOfTrth
        let effTitle = if useEnTitle then (model.EnBaselineTitle |> Option.defaultValue "") else currentTitle
        let effAuthor = if useEnAuthor then (model.EnBaselineAuthor |> Option.defaultValue "") else currentAuthor
        let effSrcLang = if lang <> "en" then "en" else sourceLang
        if String.IsNullOrWhiteSpace effSrc && String.IsNullOrWhiteSpace effTitle && String.IsNullOrWhiteSpace effAuthor then
            model, Cmd.none
        else
            let cmd =
                Cmd.OfAsync.perform (fun () -> async {
                    let! labelMap, trTitle, trAuthor = I18n.translateLabelsAsync js effSrcLang lang effSrc effTitle effAuthor
                    return lang, labelMap, trTitle, trAuthor
                }) () ActiveTreeTranslated
            model, cmd

    | ActiveTreeTranslated (targetLang, labelMap, newTitle, newAuthor) ->
        if model.Language <> targetLang then
            model, Cmd.none
        else
        if targetLang <> "en" then
            I18n.setActiveLabels labelMap
        else
            I18n.setActiveLabels Map.empty
        let currentTitle =
            if not (String.IsNullOrWhiteSpace model.TeachMetadata.ExplorationDescription) then model.TeachMetadata.ExplorationDescription
            else model.ReportOptions.ProjectTitle
        let currentAuthor =
            if not (String.IsNullOrWhiteSpace model.TeachMetadata.Author) then model.TeachMetadata.Author
            else model.ReportOptions.Author
        let nextTitle =
            if not (String.IsNullOrWhiteSpace newTitle) && newTitle <> currentTitle then newTitle
            else currentTitle
        let nextAuthor =
            if not (String.IsNullOrWhiteSpace newAuthor) && newAuthor <> currentAuthor then newAuthor
            else currentAuthor
        let baseUpdated =
            let m0 = { model with LabelTranslations = (if targetLang = "en" then Map.empty else labelMap) }
            if targetLang = "en" then
                if not (String.IsNullOrWhiteSpace nextTitle) then
                    try js.InvokeVoidAsync("localStorage.setItem", "hywe_title_en", nextTitle).AsTask() |> ignore with _ -> ()
                if not (String.IsNullOrWhiteSpace nextAuthor) then
                    try js.InvokeVoidAsync("localStorage.setItem", "hywe_author_en", nextAuthor).AsTask() |> ignore with _ -> ()
                { m0 with
                    EnBaselineTitle = if String.IsNullOrWhiteSpace nextTitle then m0.EnBaselineTitle else Some nextTitle
                    EnBaselineAuthor = if String.IsNullOrWhiteSpace nextAuthor then m0.EnBaselineAuthor else Some nextAuthor }
            else m0
        let finalModel =
            if nextTitle <> currentTitle || nextAuthor <> currentAuthor then
                if nextTitle <> currentTitle then
                    try js.InvokeVoidAsync("localStorage.setItem", "hywe_title", nextTitle).AsTask() |> ignore with _ -> ()
                if nextAuthor <> currentAuthor then
                    let key = if baseUpdated.LoadedCommunityAuthor.IsSome then "hywe_community_author" else "hywe_author"
                    try js.InvokeVoidAsync("localStorage.setItem", key, nextAuthor).AsTask() |> ignore with _ -> ()
                { baseUpdated with
                    TeachMetadata = { baseUpdated.TeachMetadata with ExplorationDescription = nextTitle; Author = nextAuthor }
                    ReportOptions = { baseUpdated.ReportOptions with ProjectTitle = nextTitle; Author = nextAuthor } }
            else baseUpdated
        finalModel, Cmd.none

    | LoadGalleryDefinition (name, rowId, author) ->
        let loadAsync () = async {
            let! def = js.InvokeAsync<string>("fetchGalleryDefinition", rowId).AsTask() |> Async.AwaitTask
            return (name, def, author)
        }
        let successHandler (loadedName, loadedDef, loadedAuthor) =
            match loadedDef with
            | BlankString -> NoOp
            | ValidString _ -> LoadGalleryDefinitionSuccess (loadedName, loadedDef, loadedAuthor)
            
        { model with PendingConfirm = None; ShowGallery = false }, Cmd.OfAsync.perform loadAsync () successHandler

    | LoadGalleryDefinitionSuccess (name, def, author) ->
        let clean = def.Trim()
        let newTree = 
            clean 
            |> Serialization.preprocessCode 
            |> fun processed ->
                try Serialization.initModel processed
                with _ -> model.Tree 

        let currentInner = getInnerPolygonEditor model.PolygonEditor
        let newState = FileManager.importFromHyw clean currentInner
        let finalPoly = getInnerPolygonEditor newState
        let newExport = syncPolygonState finalPoly
        let newSqns = Lexel.extractSequences clean
        let loadedAuthorOpt = match author with NonEmptyString a -> Some a | _ -> None
        let loadedAuthorStr = defaultArg loadedAuthorOpt ""
        
        let newModel = 
            { model with 
                SrcOfTrth = clean
                Tree = newTree
                LastValidTree = newTree
                Derived = Cache.deriveFromSource clean newSqns newExport newTree.ActiveLevel
                PolygonEditor = newState
                PolygonExport = newExport
                ParseError = false
                Sequences = newSqns
                LayoutCache = Map.empty
                UserDescription = name
                ShowGallery = false
                PendingConfirm = None
                EditsCount = 0
                LoadedCommunityAuthor = loadedAuthorOpt
                HasAppendedModSuffix = false
                EnBaselineTitle = if not (I18n.containsNonAscii name) then Some name else None
                EnBaselineAuthor = loadedAuthorOpt |> Option.filter (fun a -> not (I18n.containsNonAscii a))
                TeachMetadata = { model.TeachMetadata with ExplorationDescription = name; Author = loadedAuthorStr }
                ReportOptions = { model.ReportOptions with ProjectTitle = name; Author = loadedAuthorStr }
            }
        js.InvokeVoidAsync("localStorage.setItem", "hywe_title", name) |> ignore
        if not (I18n.containsNonAscii name) then
            js.InvokeVoidAsync("localStorage.setItem", "hywe_title_en", name) |> ignore
        else
            js.InvokeVoidAsync("localStorage.removeItem", "hywe_title_en") |> ignore
        match loadedAuthorOpt with
        | Some a ->
            js.InvokeVoidAsync("localStorage.setItem", "hywe_community_author", a) |> ignore
            if not (I18n.containsNonAscii a) then
                js.InvokeVoidAsync("localStorage.setItem", "hywe_author_en", a) |> ignore
        | None -> js.InvokeVoidAsync("localStorage.removeItem", "hywe_community_author") |> ignore

        pushUndo newModel, Cmd.batch [
            Cmd.ofMsg (PolygonEditorUpdated finalPoly)
            Cmd.ofMsg StartHyweave
            (if newModel.Language <> "en" then Cmd.ofMsg TranslateActiveTree else Cmd.none)
        ]

    | ToggleConfirm action ->
        let nextModel = 
            match action with
            | Some (ConfirmAction.LoadGallery _) -> { model with PendingConfirm = action; ShowGallery = false }
            | _ -> { model with PendingConfirm = action }
        let grpCmd =
            if action.IsSome then ensureGroupsCmd model.Language [ "confirm" ] else Cmd.none
        nextModel, grpCmd

    | UpdateGalleryFilter filter ->
        { model with GalleryFilter = filter; GalleryOffset = 0 }, Cmd.none

    | SetAuthor newAuthor ->
        let authorOpt = match newAuthor with NonEmptyString a -> Some a | _ -> None
        match authorOpt with
        | Some a ->
            js.InvokeVoidAsync("localStorage.setItem", "hywe_author", a) |> ignore
            if model.Language = "en" then js.InvokeVoidAsync("localStorage.setItem", "hywe_author_en", a) |> ignore
            else js.InvokeVoidAsync("localStorage.removeItem", "hywe_author_en") |> ignore
        | None ->
            js.InvokeVoidAsync("localStorage.removeItem", "hywe_author") |> ignore
            js.InvokeVoidAsync("localStorage.removeItem", "hywe_author_en") |> ignore
        
        let authorStr = defaultArg authorOpt ""
        let newModel = 
            { model with 
                CachedAuthor = authorOpt
                EnBaselineAuthor = if model.Language = "en" then authorOpt else None
                TeachMetadata = { model.TeachMetadata with Author = authorStr }
                ReportOptions = { model.ReportOptions with Author = authorStr }
                LoadedCommunityAuthor = None
            }
        newModel, Cmd.none

    | AuthorCachedLoaded cachedAuthor ->
        match cachedAuthor with
        | BlankString -> model, Cmd.none
        | ValidString author ->
            let newModel = 
                match model.LoadedCommunityAuthor with
                | None ->
                    { model with 
                        CachedAuthor = Some author
                        EnBaselineAuthor = if not (I18n.containsNonAscii author) then Some author else model.EnBaselineAuthor
                        TeachMetadata = { model.TeachMetadata with Author = author }
                        ReportOptions = { model.ReportOptions with Author = author }
                    }
                | Some _ ->
                    { model with CachedAuthor = Some author }
            newModel, Cmd.none

    | SetExplorationTitle newTitle ->
        let titleOpt = match newTitle with NonEmptyString t -> Some t | _ -> None
        match titleOpt with
        | Some t ->
            js.InvokeVoidAsync("localStorage.setItem", "hywe_title", t) |> ignore
            if model.Language = "en" then js.InvokeVoidAsync("localStorage.setItem", "hywe_title_en", t) |> ignore
            else js.InvokeVoidAsync("localStorage.removeItem", "hywe_title_en") |> ignore
        | None ->
            js.InvokeVoidAsync("localStorage.removeItem", "hywe_title") |> ignore
            js.InvokeVoidAsync("localStorage.removeItem", "hywe_title_en") |> ignore

        let userAuthor = 
            match model.CachedAuthor with
            | Some (NonEmptyString a) -> a
            | _ -> ""

        let newAuthor =
            match model.LoadedCommunityAuthor with
            | Some _ ->
                js.InvokeVoidAsync("localStorage.removeItem", "hywe_community_author") |> ignore
                userAuthor
            | None ->
                model.TeachMetadata.Author

        let titleStr = defaultArg titleOpt ""
        let newModel = 
            { model with 
                EnBaselineTitle = if model.Language = "en" then titleOpt else None
                TeachMetadata = { model.TeachMetadata with ExplorationDescription = titleStr; Author = newAuthor }
                ReportOptions = { model.ReportOptions with ProjectTitle = titleStr; Author = newAuthor }
                LoadedCommunityAuthor = None
                HasAppendedModSuffix = false
            }
        newModel, Cmd.none

    | TitleCachedLoaded cachedTitle ->
        match cachedTitle with
        | BlankString -> model, Cmd.none
        | ValidString title ->
            let newModel = 
                { model with 
                    EnBaselineTitle = if not (I18n.containsNonAscii title) then Some title else model.EnBaselineTitle
                    TeachMetadata = { model.TeachMetadata with ExplorationDescription = title }
                    ReportOptions = { model.ReportOptions with ProjectTitle = title }
                }
            let trCmd =
                if newModel.Language <> "en" || I18n.containsNonAscii title then Cmd.ofMsg TranslateActiveTree
                else Cmd.none
            newModel, trCmd

    | CommunityAuthorCachedLoaded cachedAuthor ->
        match cachedAuthor with
        | BlankString -> model, Cmd.none
        | ValidString author ->
            let newModel =
                { model with
                    LoadedCommunityAuthor = Some author
                    EnBaselineAuthor = if not (I18n.containsNonAscii author) then Some author else model.EnBaselineAuthor
                    TeachMetadata = { model.TeachMetadata with Author = author }
                    ReportOptions = { model.ReportOptions with Author = author }
                }
            newModel, Cmd.none

    | EnBaselineCachedLoaded (enTitle, enAuthor) ->
        { model with
            EnBaselineTitle = if String.IsNullOrWhiteSpace enTitle then model.EnBaselineTitle else Some enTitle
            EnBaselineAuthor = if String.IsNullOrWhiteSpace enAuthor then model.EnBaselineAuthor else Some enAuthor }, Cmd.none
