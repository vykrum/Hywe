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
open TreeTypes
open Types
open State
open ModelTypes
open Hywe.Core
open FileManager
open Hywe.Web

type DescribeProgressBridge(onProgress: int option -> unit) =
    [<JSInvokable>]
    member _.OnDownloadProgress(pct: Nullable<int>) =
        if pct.HasValue then onProgress (Some pct.Value) else onProgress None

// Active Patterns & Pure Helpers

/// <summary>
/// Active pattern distinguishing null, empty, or whitespace strings from valid, non-blank strings.
/// </summary>
let (|BlankString|ValidString|) (s: string) =
    match s with
    | null -> BlankString
    | s when String.IsNullOrWhiteSpace s -> BlankString
    | s -> ValidString (s.Trim())

/// <summary>
/// Partial active pattern returning trimmed text for non-empty, non-whitespace strings.
/// </summary>
let (|NonEmptyString|_|) (s: string) =
    match s with
    | BlankString -> None
    | ValidString trimmed -> Some trimmed

/// <summary>
/// Formats an architectural level integer index into a standardized marker string (e.g. <c>0 -> "L0"</c>, <c>1 -> "L1"</c>).
/// </summary>
/// <param name="lvl">Zero-based level index.</param>
/// <returns>Level marker string.</returns>
let toMarker lvl = match lvl with 0 -> "L0" | _ -> sprintf "L%d" lvl

/// <summary>
/// Extracts the underlying <see cref="PolygonEditorModel"/> from a <see cref="PolygonEditorState"/> wrapper.
/// </summary>
/// <param name="state">The polygon editor state union (<c>Stable</c> or <c>FreshlyImported</c>).</param>
/// <returns>The unwrapped inner <see cref="PolygonEditorModel"/>.</returns>
let getInnerPolygonEditor = function
    | Stable m | FreshlyImported m -> m

/// <summary>
/// Resolves the sequence operator index in <see cref="Hexel.sqnArray"/> for a given level,
/// defaulting to index 11 (<c>VRCCNE</c>) if unassigned.
/// </summary>
/// <param name="level">Target architectural level index.</param>
/// <param name="sequences">Map of level indices to sequence operator strings.</param>
/// <returns>The zero-based index of the sequence operator.</returns>
let getSequenceIndex level sequences =
    sequences
    |> Map.tryFind level
    |> Option.bind (fun s -> Hexel.sqnArray |> Array.tryFindIndex (fun x -> Hexel.sqnToString x = s))
    |> Option.defaultValue 11

/// <summary>
/// Serializes the hierarchical tree, level sequence operators, and polygon boundary definition
/// into a canonical Hywe domain-specific language (DSL) string.
/// </summary>
/// <param name="tree">The hierarchical node tree model.</param>
/// <param name="sequences">Map of level sequence operators.</param>
/// <param name="export">Synchronized polygon boundary export data.</param>
/// <returns>The serialized Hywe AST representation.</returns>
let serializeModelTree (tree: SubModel) sequences (export: PolygonExportData) =
    Serialization.getOutput
        tree
        sequences
        export.Width
        export.Height
        export.AbsStr
        export.BaseStr
        export.OuterStr
        export.IslandsStr

/// <summary>
/// Determines whether any geometric attributes (boundaries, islands, entry point, dimensions, or coordinates)
/// have changed between two <see cref="PolygonExportData"/> snapshots.
/// </summary>
/// <param name="a">First export data snapshot.</param>
/// <param name="b">Second export data snapshot.</param>
/// <returns><c>true</c> if any geometric attribute differs; otherwise <c>false</c>.</returns>
let hasGeometryChanged (a: PolygonExportData) (b: PolygonExportData) =
    a.OuterStr <> b.OuterStr || 
    a.IslandsStr <> b.IslandsStr ||
    a.EntryStr <> b.EntryStr ||
    a.Width <> b.Width ||
    a.Height <> b.Height ||
    a.BaseStr <> b.BaseStr ||
    a.AbsStr <> b.AbsStr

/// <summary>
/// Determines whether boundary topology (outer boundary, island holes, or entry point)
/// has changed between two <see cref="PolygonExportData"/> snapshots, ignoring dimension scaling.
/// </summary>
/// <param name="a">First export data snapshot.</param>
/// <param name="b">Second export data snapshot.</param>
/// <returns><c>true</c> if outer boundary, islands, or entry string differ; otherwise <c>false</c>.</returns>
let hasBoundaryChanged (a: PolygonExportData) (b: PolygonExportData) =
    a.OuterStr <> b.OuterStr || 
    a.IslandsStr <> b.IslandsStr ||
    a.EntryStr <> b.EntryStr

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
        Derived = Cache.deriveFromSource beeyond (Map.ofList [0, initialSequence]) initialPolygonExport 0
        LayoutCache = Map.empty
        NeedsHyweave = false
        IsHyweaving = false
        IsCancelling = false
        CancelToken = None
        PolygonEditor = Stable State.initModel
        ActivePanel = TreePanel 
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
        IsDescribeAvailable = false
        IsTreeVoiceRecording = false
        TreeVoiceStatus = None
        DescribeDownloadProgress = None
        DescribeError = None
        PolygonExport = initialPolygonExport
        BatchProgress = 0
        CurrentScreen = LoadingScreen
        ViewLocked = false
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
        TutorialAutoPlay = true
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
/// Maximum number of undo and redo snapshots preserved in history.
/// </summary>
let maxUndoDepth = 50

/// <summary>
/// Captures the current undoable state as an <see cref="UndoSnapshot"/>.
/// </summary>
/// <param name="model">Current application model.</param>
/// <returns>UndoSnapshot instance representing current project state.</returns>
let createSnapshot (model: Model) : UndoSnapshot =
    let cleanPolyInner = 
        model.PolygonEditor
        |> getInnerPolygonEditor
        |> State.snapshot
        |> State.refreshCachedStrings
    let cleanTree =
        { model.Tree with
            DraggingId = None
            PendingDragId = None
            DropTargetId = None
            DropTargetMode = None
            DragPos = None
            SvgInfo = None
            PointerDownPos = None
            ConfirmingId = None
            ActiveActionId = ActionIds.NoAction
            ActiveMenuId = None }
    {
        SrcOfTrth     = model.SrcOfTrth
        Tree          = cleanTree
        PolygonEditor = Stable cleanPolyInner
        Sequences     = model.Sequences
    }

/// <summary>
/// Captures the current undoable state (AST source of truth, node tree, polygon editor, and sequence map)
/// and prepends it to the undo stack, discarding the redo stack unless the current state is identical to the top snapshot.
/// </summary>
/// <param name="model">Current application model.</param>
/// <returns>Updated model with new undo snapshot prepended.</returns>
let pushUndo (model: Model) : Model =
    let snap = createSnapshot model
    let cleanPolyInner = getInnerPolygonEditor snap.PolygonEditor
    match model.UndoStack with
    // Only skip if both source of truth and boundary geometry are identical
    | top :: _ when top.SrcOfTrth = snap.SrcOfTrth && 
                    syncPolygonState (getInnerPolygonEditor top.PolygonEditor) = syncPolygonState cleanPolyInner -> 
        model 
    | _ ->
        let newStack = snap :: model.UndoStack |> List.truncate maxUndoDepth
        { model with UndoStack = newStack; RedoStack = [] }

/// <summary>
/// Appends a date-based modification suffix to the exploration title when a user alters a design,
/// clearing community authorship attributes to reflect local user derivative ownership.
/// </summary>
/// <param name="js">JavaScript runtime interop instance.</param>
/// <param name="model">Current application model.</param>
/// <returns>Updated model with modified title and cleared community authorship.</returns>
let applyAlterationSuffix (js: IJSRuntime) (model: Model) : Model =
    let userAuthor = 
        match model.CachedAuthor with
        | Some (NonEmptyString a) -> a
        | _ -> ""

    let modelWithoutCommunity = 
        match model.LoadedCommunityAuthor with
        | Some _ ->
            js.InvokeVoidAsync("localStorage.removeItem", "hywe_community_author") |> ignore
            { model with 
                LoadedCommunityAuthor = None
                TeachMetadata = { model.TeachMetadata with Author = userAuthor }
                ReportOptions = { model.ReportOptions with Author = userAuthor }
            } 
        | None -> model

    match modelWithoutCommunity with
    | { HasAppendedModSuffix = true } -> modelWithoutCommunity
    | m ->
        let currentTitleOpt = 
            [ m.TeachMetadata.ExplorationDescription
              m.ReportOptions.ProjectTitle ]
            |> List.tryPick (function NonEmptyString s -> Some s | _ -> None)
            
        let dateStr = System.DateTime.Now.ToString("MMdd")
        let dateMarker = sprintf "(%s)" dateStr

        match currentTitleOpt with
        | None -> m
        | Some currentTitle when currentTitle.Contains(dateMarker) || currentTitle.Contains("(mod ") ->
            { m with HasAppendedModSuffix = true }
        | Some currentTitle ->
            let suffixedTitle = sprintf "%s (%s)" currentTitle dateStr
            js.InvokeVoidAsync("localStorage.setItem", "hywe_title", suffixedTitle) |> ignore
            { m with
                HasAppendedModSuffix = true
                TeachMetadata = { m.TeachMetadata with ExplorationDescription = suffixedTitle }
                ReportOptions = { m.ReportOptions with ProjectTitle = suffixedTitle }
            }

/// <summary>
/// Restores an application state from an <see cref="UndoSnapshot"/>, updating undo/redo stacks,
/// synchronizing polygon geometry, recalculating or reusing derived layouts, and notifying the JS protocol bridge.
/// </summary>
/// <param name="js">JavaScript runtime interop instance.</param>
/// <param name="model">Current application model.</param>
/// <param name="snap">Target snapshot to restore.</param>
/// <param name="updateStacks">Function to update undo and redo history stacks.</param>
/// <returns>Tuple of updated model and asynchronous command to synchronize protocol state.</returns>
let restoreSnapshot (js: IJSRuntime) (model: Model) (snap: UndoSnapshot) (updateStacks: UndoSnapshot -> Model -> Model) : Model * Cmd<Message> =
    let currentPolyInner = getInnerPolygonEditor model.PolygonEditor
    let cleanCurrentTree =
        { model.Tree with
            DraggingId = None
            PendingDragId = None
            DropTargetId = None
            DropTargetMode = None
            DragPos = None
            SvgInfo = None
            PointerDownPos = None
            ConfirmingId = None
            ActiveActionId = ActionIds.NoAction
            ActiveMenuId = None }
    let reverseSnap = { 
        SrcOfTrth     = model.SrcOfTrth
        Tree          = cleanCurrentTree
        PolygonEditor = Stable (currentPolyInner |> State.snapshot |> State.refreshCachedStrings)
        Sequences     = model.Sequences 
    }
    let restoredPolyInner = 
        getInnerPolygonEditor snap.PolygonEditor
        |> State.snapshot
        |> State.refreshCachedStrings
    let newExport = syncPolygonState restoredPolyInner

    // Fast path: if in BoundaryPanel or if source of truth didn't change, reuse current Derived.
    // Avoid running the heavy multi-level layout solver (deriveFromSource) on the UI thread!
    let newDerived =
        match model.ActivePanel with
        | BoundaryPanel -> model.Derived
        | _ when snap.SrcOfTrth = model.SrcOfTrth -> model.Derived
        | _ -> Cache.deriveFromSource snap.SrcOfTrth snap.Sequences newExport snap.Tree.ActiveLevel

    let restoredTree = Coloring.colorModel snap.Tree

    let restored = 
        { model with
            SrcOfTrth       = snap.SrcOfTrth
            Tree            = restoredTree
            LastValidTree   = restoredTree
            PolygonEditor   = Stable restoredPolyInner
            PolygonExport   = newExport
            Sequences       = snap.Sequences
            Derived         = newDerived
            LayoutCache     = Map.empty
            PreDragSnapshot = None
            NeedsHyweave    = false }
        |> updateStacks reverseSnap

    let syncCmd = 
        Cmd.OfAsync.perform (fun () -> async { FileManager.sync js snap.SrcOfTrth model.ActivePanel }) () (fun _ -> NoOp)

    restored, syncCmd

/// <summary>
/// Executes an undo operation by popping the latest snapshot from <c>UndoStack</c>,
/// restoring previous state, and pushing the inverted snapshot onto <c>RedoStack</c>.
/// </summary>
/// <param name="js">JavaScript runtime interop instance.</param>
/// <param name="model">Current application model.</param>
/// <returns>Updated model and synchronization command.</returns>
let performUndo (js: IJSRuntime) (model: Model) : Model * Cmd<Message> =
    match model.UndoStack with
    | [] -> model, Cmd.none
    | snap :: rest ->
        Haptics.trigger js HapticPattern.Tick
        restoreSnapshot js model snap (fun revSnap m ->
            { m with UndoStack = rest; RedoStack = revSnap :: m.RedoStack })

/// <summary>
/// Executes a redo operation by popping the latest snapshot from <c>RedoStack</c>,
/// restoring state, and pushing the inverted snapshot onto <c>UndoStack</c>.
/// </summary>
/// <param name="js">JavaScript runtime interop instance.</param>
/// <param name="model">Current application model.</param>
/// <returns>Updated model and synchronization command.</returns>
let performRedo (js: IJSRuntime) (model: Model) : Model * Cmd<Message> =
    match model.RedoStack with
    | [] -> model, Cmd.none
    | snap :: rest ->
        Haptics.trigger js HapticPattern.Tick
        restoreSnapshot js model snap (fun revSnap m ->
            { m with RedoStack = rest; UndoStack = revSnap :: m.UndoStack })

/// <summary>
/// Handles UI helper commands and page actions (panel switching, file imports, preset selection,
/// report generation, and data exports), recording undo checkpoints when destructive changes occur.
/// </summary>
/// <param name="js">JavaScript runtime interop instance.</param>
/// <param name="msg">Incoming application message.</param>
/// <param name="model">Current application model.</param>
/// <returns>Tuple of updated model and resulting Elmish command.</returns>
let handlePageHelperUpdate (js: IJSRuntime) (msg: Message) (model: Model) : Model * Cmd<Message> =
    let modelToUpdate =
        match msg with
        | FileImported _ | SelectPreset _ | ToggleBoundary | ToggleEditorMode -> pushUndo model
        | _ -> model

    match PageHelpers.update js msg modelToUpdate with
    | Some (newModel, cmd) -> 
        FileManager.sync js newModel.SrcOfTrth newModel.ActivePanel
        newModel, cmd
    | None -> model, Cmd.none

/// <summary>
/// Schedules an asynchronous timer command to automatically advance to the next tutorial step after a duration.
/// </summary>
/// <param name="level">Target tutorial difficulty level.</param>
/// <param name="step">Current step index within the tutorial level.</param>
/// <returns>Elmish command triggering <see cref="TutorialAutoAdvance"/> upon timer completion.</returns>
let scheduleAutoAdvanceForStep (level: TutorialLevel) (step: int) =
    let stepDef = Tutorial.getStepDef level step
    let isGenStep = stepDef.Badge = Tutorial.HyweaveBtn || stepDef.TargetPanel = Some BatchPanel
    let durationMs = if isGenStep then 8000 else 4500
    Cmd.OfAsync.perform (fun () -> async {
        do! Async.Sleep durationMs
        return step
    }) () TutorialAutoAdvance

/// <summary>
/// Synchronizes a tutorial step snapshot into full AST text, level sequence operators, and derived layout geometries.
/// </summary>
/// <param name="model">Current application model.</param>
/// <param name="level">Target tutorial level.</param>
/// <param name="step">Target step index within the tutorial level.</param>
/// <returns>Updated application model configured for the specified tutorial step.</returns>
let updateTutorialStep (model: Model) (level: TutorialLevel) (step: int) : Model =
    let stepDef = Tutorial.getStepDef level step
    let snapshot = Tutorial.getSnapshot level step

    let srcText = serializeModelTree snapshot model.Sequences model.PolygonExport
    let newSqns = Lexel.extractSequences srcText

    let needsBatchCache = stepDef.Badge = Tutorial.BadgeSlider || stepDef.TargetPanel = Some BatchPanel

    let derived =
        if stepDef.TargetPanel = Some TreePanel then
            emptyDerivedData
        else
            try
                Cache.deriveFromSource srcText newSqns model.PolygonExport snapshot.ActiveLevel
            with _ ->
                emptyDerivedData

    let cache =
        if not needsBatchCache then
            Map.empty
        else
            try
                let toMarker lvl = match lvl with 0 -> "L0" | _ -> sprintf "L%d" lvl
                let markers = snapshot.Levels.Keys |> Seq.map toMarker |> Seq.toList
                let baseCache = Cache.init markers
                snapshot.Levels.Keys
                |> Seq.fold (fun c lvl ->
                    let marker = toMarker lvl
                    [0 .. 23]
                    |> List.fold (fun cAcc sqnIdx ->
                        let cfg = Cache.generateSingleConfig srcText Hexel.sqnArray.[sqnIdx] model.PolygonExport lvl
                        Cache.update marker sqnIdx cfg cAcc
                    ) c
                ) baseCache
            with _ ->
                Map.empty

    let m = {
        model with
            TutorialLevel = level
            TutorialStep = Some step
            Tree = snapshot
            LastValidTree = snapshot
            SrcOfTrth = srcText
            Sequences = newSqns
            Derived = derived
            NeedsHyweave = false
            LayoutCache = cache
            BatchProgress = if needsBatchCache then 24 else 0
            LastBatchSrc = if needsBatchCache then Some srcText else None
    }

    match stepDef.TargetPanel with
    | Some p -> { m with ActivePanel = p }
    | None   -> m

/// <summary>
/// Restores the pre-tutorial project state when exiting or dismissing the onboarding tutorial.
/// </summary>
/// <param name="js">JavaScript runtime interop instance.</param>
/// <param name="model">Current application model.</param>
/// <returns>Tuple of restored model and resulting Elmish command.</returns>
let exitTutorial (js: IJSRuntime) (model: Model) : Model * Cmd<Message> =
    match model.PreTutorialSnapshot with
    | Some snap ->
        let m, cmd = restoreSnapshot js model snap (fun _ m -> { m with PreTutorialSnapshot = None; TutorialStep = None; ActivePanel = TreePanel })
        m, cmd
    | None ->
        match model.UndoStack with
        | snap :: rest ->
            let m, cmd = restoreSnapshot js model snap (fun _ m -> { m with UndoStack = rest; TutorialStep = None; ActivePanel = TreePanel })
            m, cmd
        | [] ->
            { model with PreTutorialSnapshot = None; TutorialStep = None; ActivePanel = TreePanel }, Cmd.none

/// <summary>
/// Main Elmish update loop processing all application-level messages.
/// Coordinates bidirectional synchronization across AST text syntax, hierarchical node trees,
/// polygon boundary editing, layout caching, multi-container batch synthesis, and undo/redo stacks.
/// </summary>
/// <param name="js">JavaScript runtime interop instance.</param>
/// <param name="message">Incoming application message.</param>
/// <param name="model">Current application state model.</param>
/// <returns>Tuple of updated model and Elmish command.</returns>
let update (js: IJSRuntime) (message: Message) (model: Model) : Model * Cmd<Message> =

    match message with
    | NoOp -> model, Cmd.none

    | SetTutorialLevel lvl ->
        let preSnap =
            match model.PreTutorialSnapshot with
            | Some snap -> Some snap
            | None -> Some (createSnapshot model)
        let nextStep = 0
        let m = updateTutorialStep model lvl nextStep
        let mWithPanel = { m with PreTutorialSnapshot = preSnap; TutorialAutoPlay = false }
        mWithPanel, Cmd.none

    | SetTutorialStep stepIdx ->
        let total = Tutorial.getTotalSteps model.TutorialLevel
        let validStep = Math.Clamp(stepIdx, 0, total - 1)
        let m = { updateTutorialStep model model.TutorialLevel validStep with TutorialAutoPlay = false }
        m, Cmd.none

    | TutorialNext ->
        match model.TutorialStep with
        | None -> model, Cmd.none
        | Some step ->
            let total = Tutorial.getTotalSteps model.TutorialLevel
            let nextStep = step + 1
            if nextStep >= total then
                match Tutorial.TutorialLevel.nextLevel model.TutorialLevel with
                | Some nxt ->
                    let m = { updateTutorialStep model nxt 0 with TutorialAutoPlay = false }
                    m, Cmd.none
                | None ->
                    exitTutorial js model
            else
                let m = { updateTutorialStep model model.TutorialLevel nextStep with TutorialAutoPlay = false }
                m, Cmd.none

    | TutorialBack ->
        match model.TutorialStep with
        | None | Some 0 -> model, Cmd.none
        | Some step ->
            let prevStep = step - 1
            let m = { updateTutorialStep model model.TutorialLevel prevStep with TutorialAutoPlay = false }
            m, Cmd.none

    | DismissTutorial ->
        exitTutorial js model

    | ToggleTutorialAutoPlay ->
        let newAutoPlay = not model.TutorialAutoPlay
        let m =
            if not newAutoPlay then
                { model with TutorialAutoPlay = false; ActivePanel = TreePanel }
            else
                let stepDefOpt = model.TutorialStep |> Option.map (Tutorial.getStepDef model.TutorialLevel)
                let panel = stepDefOpt |> Option.bind (fun d -> d.TargetPanel) |> Option.defaultValue model.ActivePanel
                { model with TutorialAutoPlay = true; ActivePanel = panel }
        match newAutoPlay, model.TutorialStep with
        | true, Some step -> m, scheduleAutoAdvanceForStep model.TutorialLevel step
        | _ -> m, Cmd.none

    | TutorialAutoAdvance expectedStep ->
        match model.TutorialAutoPlay, model.TutorialStep with
        | true, Some step when step = expectedStep ->
            let total = Tutorial.getTotalSteps model.TutorialLevel
            let nextStep = step + 1
            if nextStep >= total then
                exitTutorial js model
            else
                let m = updateTutorialStep model model.TutorialLevel nextStep
                m, scheduleAutoAdvanceForStep model.TutorialLevel nextStep
        | _ -> model, Cmd.none

    | SetSqnIndex i ->
        let model = pushUndo model
        let newSqn = indexToSqn i
        let currentLevel = model.Tree.ActiveLevel
        let targetIsVR = i < 12

        // Enforce category consistency: When generating for upper levels, the base level should also match.
        let newSqns = 
            model.Sequences 
            |> Map.map (fun lvl sqn ->
                match lvl, sqnToIndex sqn < 12 with
                | l, _ when l = currentLevel || (currentLevel > 0 && l < currentLevel) -> newSqn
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

        let updatedSrc = ensureCategory baseSrc i
        let finalSqns = Lexel.extractSequences updatedSrc

        FileManager.sync js updatedSrc model.ActivePanel

        match Cache.get (toMarker currentLevel) i model.LayoutCache with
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
            let src = ensureCategory updatedSrcOfTrth orientationIdx
            let fullData = Cache.computeFullLayout src sqn currentExport layoutLevel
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
        | SubMsg.SetLevel _ | SubMsg.SetNest _ | SubMsg.ExecuteAction _ ->
            match modelWithTree.ActivePanel with
            | BatchPanel ->
                { modelWithTree with 
                    IsHyweaving = true
                    BatchProgress = 0
                }, Cmd.batch [ Cmd.map TreeMsg treeCmd; Cmd.ofMsg (GenerateNextBatchItem 0) ]
            | _ ->
                modelWithTree, Cmd.map TreeMsg treeCmd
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
            { model with PendingConfirm = Some ConfirmAction.ResetBoundaryAction }, Cmd.none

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

    | SetActivePanel _ | FileImported _ | SelectPreset _ | ReportGenerated _ | UpdateReportOptions _ 
    | DownloadCoordCsv | DownloadMetricsCsv | DownloadAdjCsv | DownloadBatchCoordCsv 
    | DownloadBatchMetricsCsv | DownloadBatchAdjCsv | ToggleCoords
    | ToggleEditorMode | SetEditorMode _ | ExportPdfRequested | ToggleBoundary | ToggleViewLock | Download3DPng 
    | Download3DSvg | DownloadBatchSvg | DownloadBatchPng | DownloadTreeSvg | DownloadTreePng 
    | DownloadLayoutSvg | DownloadLayoutPng | DownloadMapImage | DownloadTerrainGrid | GenerateReport as msg ->
        handlePageHelperUpdate js msg model

    | SetDescribePrompt prompt ->
        { model with DescribePrompt = prompt; DescribeError = None }, Cmd.none

    | SetDescribeAvailable available ->
        { model with IsDescribeAvailable = available }, Cmd.none

    | SetDescribeDownloadProgress pct ->
        { model with DescribeDownloadProgress = pct }, Cmd.none

    | StartDescribeVoiceCapture ->
        let cmd =
            Cmd.OfAsync.perform (fun () ->
                async {
                    do! Teach.startTranscription js "hywe-describe-input"
                    return ()
                }) () (fun _ -> OnDescribeVoiceResult)
        { model with IsDescribeRecording = true; DescribeError = None }, cmd

    | OnDescribeVoiceResult ->
        { model with IsDescribeRecording = false }, Cmd.none

    | StartTreeVoiceCommand ->
        { model with IsTreeVoiceRecording = true; TreeVoiceStatus = Some "Listening for tree command..." },
        Cmd.OfAsync.perform (fun () -> VoiceTreeCommands.recognizeSpeechOnce js) () TreeVoiceCommandResult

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
            { m with TreeVoiceStatus = Some "Weaving layout..." }, Cmd.ofMsg StartHyweave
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
                                    currentSyntax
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
                            PendingConfirm = Some (ConfirmAction.ReplaceWithGeneratedSyntax processed)
                        }, Cmd.none
                    else
                        { model with
                            IsGeneratingSyntax = false
                            DescribeDownloadProgress = None
                            DescribeError = None
                            PendingConfirm = None
                        }, Cmd.ofMsg (ApplyGeneratedSyntax processed)
            with _ ->
                { model with IsGeneratingSyntax = false; DescribeDownloadProgress = None; DescribeError = Some "Generated syntax was invalid. Please try rephrasing." }, Cmd.none

    | ApplyGeneratedSyntax processed ->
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
            let newState = FileManager.importFromHyw processed currentInner
            let finalPoly = getInnerPolygonEditor newState
            let newExport = syncPolygonState finalPoly
            let newSqns = Lexel.extractSequences processed
            let newDerived = Cache.deriveFromSource processed newSqns newExport m.Tree.ActiveLevel
            FileManager.sync js processed m.ActivePanel
            { m with
                SrcOfTrth = processed
                LastValidTree = m.Tree
                Derived = newDerived
                PolygonEditor = newState
                PolygonExport = newExport
                Sequences = newSqns
                LayoutCache = Map.empty
                NeedsHyweave = true
                EditorMode = Interactive
            }, Cmd.none

    | SetBatchFinished ->
        Haptics.trigger js HapticPattern.Success
        { model with 
            LastBatchSrc = Some model.SrcOfTrth 
            IsHyweaving = false 
            IsCancelling = false
            ActivePanel = BatchPanel 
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
            // Fresh launch (no URL, no local backup): activate tutorial
            match isFromUrl with
            | false ->
                let m = updateTutorialStep modelWithPanel Basic 0
                { m with TutorialAutoPlay = true }, scheduleAutoAdvanceForStep Basic 0
            | true  -> modelWithPanel, Cmd.none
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
                        IsWorkspaceCollapsed = true
                        IsTreeCollapsed = false
                        EditsCount = 0
                        HasAppendedModSuffix = false
                    }
                
                // Validate that the loaded state actually results in a layout, 
                // but allow deep links to bypass this check so they can set the panel even on empty projects.
                match isFromUrl, updatedModel.Derived.cxCxl1 with
                | false, [||] -> modelWithPanel, Cmd.none 
                | _ -> updatedModel, Cmd.none
            with _ ->
                modelWithPanel, Cmd.none

    | HardReset ->
        FileManager.purgeLocalBackup js
        FileManager.sync js "" model.ActivePanel
        js.InvokeVoidAsync("localStorage.removeItem", "hywe_title") |> ignore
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
        }, Cmd.none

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

    | TransitionToIntro ->
        { model with CurrentScreen = IntroScreen }, Cmd.none

    | TransitionToMain ->
        { model with 
            CurrentScreen = MainScreen
            IsWorkspaceCollapsed = true
        }, Cmd.none

    | ToggleWorkspaceCollapse ->
        { model with IsWorkspaceCollapsed = not model.IsWorkspaceCollapsed }, Cmd.none

    | ToggleTreeCollapse ->
        { model with IsTreeCollapsed = not model.IsTreeCollapsed }, Cmd.none

    | SetTreeCollapse collapsed ->
        { model with IsTreeCollapsed = collapsed }, Cmd.none

    | ToggleGallery ->
        match model with
        | { ShowGallery = false } ->
            { model with ShowGallery = true; GalleryOffset = 0 }, Cmd.ofMsg LoadGalleryEntries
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
        { model with IsLoadingGallery = false; GalleryEntries = Some entries }, Cmd.none

    | NextGalleryPage ->
        let newOffset = model.GalleryOffset + GALLERY_PAGE_SIZE
        { model with GalleryOffset = newOffset }, Cmd.none
        
    | PrevGalleryPage ->
        let newOffset = max 0 (model.GalleryOffset - GALLERY_PAGE_SIZE)
        { model with GalleryOffset = newOffset }, Cmd.none

    | GoToGalleryPage page ->
        let newOffset = max 0 ((page - 1) * GALLERY_PAGE_SIZE)
        { model with GalleryOffset = newOffset }, Cmd.none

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
                TeachMetadata = { model.TeachMetadata with ExplorationDescription = name; Author = loadedAuthorStr }
                ReportOptions = { model.ReportOptions with ProjectTitle = name; Author = loadedAuthorStr }
            }
        js.InvokeVoidAsync("localStorage.setItem", "hywe_title", name) |> ignore
        match loadedAuthorOpt with
        | Some a -> js.InvokeVoidAsync("localStorage.setItem", "hywe_community_author", a) |> ignore
        | None -> js.InvokeVoidAsync("localStorage.removeItem", "hywe_community_author") |> ignore

        pushUndo newModel, Cmd.batch [
            Cmd.ofMsg (PolygonEditorUpdated finalPoly)
            Cmd.ofMsg StartHyweave
        ]

    | ToggleConfirm action ->
        let nextModel = 
            match action with
            | Some (ConfirmAction.LoadGallery _) -> { model with PendingConfirm = action; ShowGallery = false }
            | _ -> { model with PendingConfirm = action }
        nextModel, Cmd.none

    | UpdateGalleryFilter filter ->
        { model with GalleryFilter = filter; GalleryOffset = 0 }, Cmd.none

    | SetAuthor newAuthor ->
        let authorOpt = match newAuthor with NonEmptyString a -> Some a | _ -> None
        match authorOpt with
        | Some a -> js.InvokeVoidAsync("localStorage.setItem", "hywe_author", a) |> ignore
        | None -> js.InvokeVoidAsync("localStorage.removeItem", "hywe_author") |> ignore
        
        let authorStr = defaultArg authorOpt ""
        let newModel = 
            { model with 
                CachedAuthor = authorOpt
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
                        TeachMetadata = { model.TeachMetadata with Author = author }
                        ReportOptions = { model.ReportOptions with Author = author }
                    }
                | Some _ ->
                    { model with CachedAuthor = Some author }
            newModel, Cmd.none

    | SetExplorationTitle newTitle ->
        let titleOpt = match newTitle with NonEmptyString t -> Some t | _ -> None
        match titleOpt with
        | Some t -> js.InvokeVoidAsync("localStorage.setItem", "hywe_title", t) |> ignore
        | None -> js.InvokeVoidAsync("localStorage.removeItem", "hywe_title") |> ignore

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
                    TeachMetadata = { model.TeachMetadata with ExplorationDescription = title }
                    ReportOptions = { model.ReportOptions with ProjectTitle = title }
                }
            newModel, Cmd.none

    | CommunityAuthorCachedLoaded cachedAuthor ->
        match cachedAuthor with
        | BlankString -> model, Cmd.none
        | ValidString author ->
            let newModel = 
                { model with 
                    LoadedCommunityAuthor = Some author
                    TeachMetadata = { model.TeachMetadata with Author = author }
                    ReportOptions = { model.ReportOptions with Author = author }
                }
            newModel, Cmd.none
