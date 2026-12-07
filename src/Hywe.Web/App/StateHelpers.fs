/// <summary>
/// Pure state helpers, AST serialization bridges, and undo/redo snapshot management.
/// </summary>
module StateHelpers

open System
open Microsoft.JSInterop
open Elmish
open PageElements
open TreeTypes
open Types
open State
open ModelTypes
open Hywe.Core
open Hywe.Web
open FileManager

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
let toMarker lvl = match lvl with 0 -> "L0" | _ -> sprintf "L%d" lvl

/// <summary>
/// Extracts the underlying <see cref="PolygonEditorModel"/> from a <see cref="PolygonEditorState"/> wrapper.
/// </summary>
let getInnerPolygonEditor = function
    | Stable m | FreshlyImported m -> m

/// <summary>
/// Resolves the sequence operator index in <see cref="Hexel.sqnArray"/> for a given level,
/// defaulting to index 11 (<c>VRCCNE</c>) if unassigned.
/// </summary>
let getSequenceIndex level sequences =
    sequences
    |> Map.tryFind level
    |> Option.bind (fun s -> Hexel.sqnArray |> Array.tryFindIndex (fun x -> Hexel.sqnToString x = s))
    |> Option.defaultValue 11

/// <summary>
/// Serializes the hierarchical tree, level sequence operators, and polygon boundary definition
/// into a canonical Hywe domain-specific language (DSL) string.
/// </summary>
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
/// Determines whether any geometric attributes have changed between two <see cref="PolygonExportData"/> snapshots.
/// </summary>
let hasGeometryChanged (a: PolygonExportData) (b: PolygonExportData) =
    a.OuterStr <> b.OuterStr ||
    a.IslandsStr <> b.IslandsStr ||
    a.EntryStr <> b.EntryStr ||
    a.Width <> b.Width ||
    a.Height <> b.Height ||
    a.BaseStr <> b.BaseStr ||
    a.AbsStr <> b.AbsStr ||
    a.AutoCourts <> b.AutoCourts

/// <summary>
/// Determines whether boundary topology has changed between two <see cref="PolygonExportData"/> snapshots.
/// </summary>
let hasBoundaryChanged (a: PolygonExportData) (b: PolygonExportData) =
    a.OuterStr <> b.OuterStr ||
    a.IslandsStr <> b.IslandsStr ||
    a.EntryStr <> b.EntryStr

/// <summary>
/// Maximum number of undo and redo snapshots preserved in history.
/// </summary>
let maxUndoDepth = 50

/// <summary>
/// Captures the current undoable state as an <see cref="UndoSnapshot"/>.
/// </summary>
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
/// Captures the current undoable state and prepends it to the undo stack, discarding redo history.
/// </summary>
let pushUndo (model: Model) : Model =
    let snap = createSnapshot model
    let cleanPolyInner = getInnerPolygonEditor snap.PolygonEditor
    match model.UndoStack with
    | top :: _ when top.SrcOfTrth = snap.SrcOfTrth &&
                    syncPolygonState (getInnerPolygonEditor top.PolygonEditor) = syncPolygonState cleanPolyInner ->
        model
    | _ ->
        let newStack = snap :: model.UndoStack |> List.truncate maxUndoDepth
        { model with UndoStack = newStack; RedoStack = [] }

/// <summary>
/// Appends a date-based modification suffix to the exploration title when a user alters a design.
/// </summary>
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
/// Restores an application state from an <see cref="UndoSnapshot"/>.
/// </summary>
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
/// Executes an undo operation by popping the latest snapshot from <c>UndoStack</c>.
/// </summary>
let performUndo (js: IJSRuntime) (model: Model) : Model * Cmd<Message> =
    match model.UndoStack with
    | [] -> model, Cmd.none
    | snap :: rest ->
        Haptics.trigger js HapticPattern.Tick
        restoreSnapshot js model snap (fun revSnap m ->
            { m with UndoStack = rest; RedoStack = revSnap :: m.RedoStack })

/// <summary>
/// Executes a redo operation by popping the latest snapshot from <c>RedoStack</c>.
/// </summary>
let performRedo (js: IJSRuntime) (model: Model) : Model * Cmd<Message> =
    match model.RedoStack with
    | [] -> model, Cmd.none
    | snap :: rest ->
        Haptics.trigger js HapticPattern.Tick
        restoreSnapshot js model snap (fun revSnap m ->
            { m with RedoStack = rest; UndoStack = revSnap :: m.UndoStack })

/// <summary>
/// Handles UI helper commands and page actions, recording undo checkpoints when destructive changes occur.
/// </summary>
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
