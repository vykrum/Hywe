/// <summary>
/// Onboarding tutorial state transitions and step-level layout synchronization.
/// </summary>
module TutorialState

open System
open Microsoft.JSInterop
open Elmish
open ModelTypes
open Hywe.Core
open StateHelpers

/// <summary>
/// Schedules an asynchronous timer command to automatically advance to the next tutorial step after a duration.
/// </summary>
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
let exitTutorial (js: IJSRuntime) (model: Model) : Model * Cmd<Message> =
    match model.PreTutorialSnapshot with
    | Some snap ->
        restoreSnapshot js model snap (fun _ m -> { m with PreTutorialSnapshot = None; TutorialStep = None; ActivePanel = TreePanel })
    | None ->
        match model.UndoStack with
        | snap :: rest ->
            restoreSnapshot js model snap (fun _ m -> { m with UndoStack = rest; TutorialStep = None; ActivePanel = TreePanel })
        | [] ->
            { model with PreTutorialSnapshot = None; TutorialStep = None; ActivePanel = TreePanel }, Cmd.none

let translateActiveStepCmd (js: IJSRuntime) (model: Model) : Cmd<Message> =
    if model.Language = "en" then Cmd.none
    else
        match model.TutorialStep with
        | None -> Cmd.none
        | Some step ->
            let lang = model.Language
            let level = model.TutorialLevel
            let grpCmd =
                if not (Hywe.Web.I18n.areGroupsLoaded lang [ "tutorial" ]) then
                    Cmd.ofMsg (LoadLocaleGroups [ "tutorial" ])
                else Cmd.none
            let stepCmd =
                match Tutorial.tryGetTranslatedStep lang level step with
                | Some _ -> Cmd.none
                | None ->
                    let def = Tutorial.getStepDef level step
                    let items =
                        [ "t", def.Title
                          "b", def.Body
                          if not (String.IsNullOrWhiteSpace def.Annotation) then "a", def.Annotation ]
                        |> Map.ofList
                    Cmd.OfAsync.perform (fun () -> async {
                        let! tr = Hywe.Web.I18n.translateDynamicMapAsync js lang items
                        let tt = tr |> Map.tryFind "t" |> Option.defaultValue def.Title
                        let tb = tr |> Map.tryFind "b" |> Option.defaultValue def.Body
                        let ta = tr |> Map.tryFind "a" |> Option.defaultValue def.Annotation
                        Tutorial.setTranslatedStep lang level step tt tb ta
                    }) () (fun () -> TutorialTranslated)
            Cmd.batch [ grpCmd; stepCmd ]

/// <summary>
/// Handles tutorial-specific Elmish messages, returning <c>Some</c> when handled.
/// </summary>
let tryHandle (js: IJSRuntime) (message: Message) (model: Model) : (Model * Cmd<Message>) option =
    match message with
    | SetTutorialLevel lvl ->
        let preSnap =
            match model.PreTutorialSnapshot with
            | Some snap -> Some snap
            | None -> Some (createSnapshot model)
        let m = { updateTutorialStep model lvl 0 with PreTutorialSnapshot = preSnap; TutorialAutoPlay = false }
        Some (m, translateActiveStepCmd js m)

    | SetTutorialStep stepIdx ->
        let total = Tutorial.getTotalSteps model.TutorialLevel
        let validStep = Math.Clamp(stepIdx, 0, total - 1)
        let m = { updateTutorialStep model model.TutorialLevel validStep with TutorialAutoPlay = false }
        Some (m, translateActiveStepCmd js m)

    | TutorialNext ->
        match model.TutorialStep with
        | None -> Some (model, Cmd.none)
        | Some step ->
            let total = Tutorial.getTotalSteps model.TutorialLevel
            let nextStep = step + 1
            if nextStep >= total then
                match Tutorial.TutorialLevel.nextLevel model.TutorialLevel with
                | Some nxt ->
                    let m = { updateTutorialStep model nxt 0 with TutorialAutoPlay = false }
                    Some (m, translateActiveStepCmd js m)
                | None ->
                    Some (exitTutorial js model)
            else
                let m = { updateTutorialStep model model.TutorialLevel nextStep with TutorialAutoPlay = false }
                Some (m, translateActiveStepCmd js m)

    | TutorialBack ->
        match model.TutorialStep with
        | None | Some 0 -> Some (model, Cmd.none)
        | Some step ->
            let prevStep = step - 1
            let m = { updateTutorialStep model model.TutorialLevel prevStep with TutorialAutoPlay = false }
            Some (m, translateActiveStepCmd js m)

    | DismissTutorial ->
        Some (exitTutorial js model)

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
        | true, Some step -> Some (m, Cmd.batch [ scheduleAutoAdvanceForStep model.TutorialLevel step; translateActiveStepCmd js m ])
        | _ -> Some (m, Cmd.none)

    | TutorialAutoAdvance expectedStep ->
        match model.TutorialAutoPlay, model.TutorialStep with
        | true, Some step when step = expectedStep ->
            let total = Tutorial.getTotalSteps model.TutorialLevel
            let nextStep = step + 1
            if nextStep >= total then
                Some (exitTutorial js model)
            else
                let m = updateTutorialStep model model.TutorialLevel nextStep
                Some (m, Cmd.batch [ scheduleAutoAdvanceForStep model.TutorialLevel nextStep; translateActiveStepCmd js m ])
        | _ -> Some (model, Cmd.none)

    | TutorialTranslated ->
        Some (model, Cmd.none)

    | _ -> None
