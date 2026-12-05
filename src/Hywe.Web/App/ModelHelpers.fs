module ModelHelpers

open System
open Microsoft.JSInterop
open Layout
open PageElements
open TreeFilter
open TreeTypes
open Types
open ModelTypes
open Bolero.Html
open Hywe.Core
open Tutorial
open Overlays

// View helpers
let private iconSwitchNode model = drawMenuIcon (match model.EditorMode with Syntax | Describe -> pathSwitchNode | Interactive -> pathSwitchCode)
let private iconDescribeBtn      = drawMenuIcon "M12 2L14.5 9.5L22 12L14.5 14.5L12 22L9.5 14.5L2 12L9.5 9.5L12 2Z"
let private iconMicBtn           = drawMenuIcon "M12 2a3 3 0 0 1 3 3v7a3 3 0 0 1-6 0V5a3 3 0 0 1 3-3zm7 10a1 1 0 0 1 2 0 9 9 0 0 1-8 8.94V23h3a1 1 0 1 1 0 2H8a1 1 0 1 1 0-2h3v-2.06A9 9 0 0 1 3 12a1 1 0 1 1 2 0 7 7 0 0 0 14 0z"
let private iconSave             = drawMenuIcon pathSave
let private iconLoad             = drawMenuIcon pathLoad
let private iconShare model      = drawMenuIcon pathShare
let private iconReset            = drawMenuIcon pathReset
let private iconUndo             = drawMenuIcon pathUndo
let private iconRedo             = drawMenuIcon pathRedo
let private iconChevronUp        = drawMenuIcon pathChevronUp
let private iconChevronDown      = drawMenuIcon pathChevronDown
let private iconToggleTree isCollapsed = drawMenuIcon (if isCollapsed then pathChevronDown else pathChevronUp)

let private toolbarBtn (title: string) (msg: Message option) (icon: Bolero.Node) (dispatch: Message -> unit) (cls: string) (style: string) =
    match msg with
    | Some m ->
        button {
            attr.``class`` ("hywe-btn " + cls)
            attr.style ("padding: 2px; " + style)
            attr.title title
            on.click (fun _ -> dispatch m)
            icon
        }
    | None ->
        button {
            attr.``class`` ("hywe-btn " + cls)
            attr.style ("padding: 2px; " + style)
            attr.title title
            icon
        }

// View helpers
let private drawerActionBtn (title: string) (label: string) (msg: Message option) (icon: Bolero.Node) (dispatch: Message -> unit) (style: string) =
    let btnCls = "hywe-btn"
    let content =
        concat {
            icon
            span {
                attr.style "font-size: 7px; font-weight: 700; text-transform: uppercase; letter-spacing: 0.5px; margin-top: 1px; color: inherit; opacity: 0.8;"
                text label
            }
        }
    match msg with
    | Some m ->
        button {
            attr.``class`` btnCls
            attr.style ("padding: 2px; display: flex; flex-direction: column; align-items: center; justify-content: center; width: 100%; height: 32px; gap: 1px; " + style)
            attr.title title
            on.click (fun _ -> dispatch m)
            content
        }
    | None ->
        button {
            attr.``class`` btnCls
            attr.style ("padding: 2px; display: flex; flex-direction: column; align-items: center; justify-content: center; width: 100%; height: 32px; gap: 1px; opacity: 0.3; pointer-events: none; " + style)
            attr.title title
            content
        }

let private iconDownloadSvg =
    rawHtml """<svg width="12" height="12" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"></path><polyline points="7 10 12 15 17 10"></polyline><line x1="12" y1="15" x2="12" y2="3"></line></svg>"""

// View helpers
let private viewNodeCodeButtons (model: Model) (dispatch: Message -> unit) (js: IJSRuntime) =
    concat {
        div {
            attr.style "display:flex; width: 100%; box-sizing: border-box; gap:0px; padding: 0 20px; justify-content: flex-start; align-items: center; position: relative; z-index: 3000; pointer-events: none;"
            
            // 1. Undo/Redo & Tutorial (on the top left edge)
            div {
                attr.style "margin-top: 2px; pointer-events: auto; display: flex; align-items: center; gap: 4px;"

                // Undo/Redo
                let canUndo = model.UndoStack <> []
                let canRedo = model.RedoStack <> []

                toolbarBtn 
                    "Undo (Ctrl+Z)" 
                    (match canUndo with true -> Some Undo | false -> None) 
                    iconUndo 
                    dispatch 
                    "" (sprintf "opacity: %s;" (match canUndo with true -> "1" | false -> "0.3"))

                toolbarBtn 
                    "Redo (Ctrl+Y)" 
                    (match canRedo with true -> Some Redo | false -> None) 
                    iconRedo 
                    dispatch 
                    "" (sprintf "opacity: %s;" (match canRedo with true -> "1" | false -> "0.3"))

                let tutActive = model.TutorialStep.IsSome
                toolbarBtn
                    "Tutorial Help"
                    (Some (SetTutorialLevel Basic))
                    (span { attr.style "font-size: 11px; font-weight: 700; font-family: system-ui, sans-serif; line-height: 1; padding: 0 1px;"; text "?" })
                    dispatch
                    (if tutActive then "active" else "")
                    ""
            }

            match model.InstallPromptAvailable with
            | false -> empty()
            | true ->
                div {
                    attr.style "margin-left: auto; margin-top: 6px; pointer-events: auto; display: flex; align-items: center;"
                    button {
                        attr.``class`` "hywe-btn"
                        attr.title "Install as an App"
                        attr.style "display: flex; align-items: center; gap: 2px; padding: 1px 4px; border: 1px solid rgba(0,0,0,0.1); background: transparent; box-shadow: none; opacity: 0.6; transition: opacity 0.2s ease;"
                        on.click (fun _ -> dispatch InstallRequested)
                        
                        rawHtml """<svg width="9" height="9" viewBox="0 0 24 24" fill="none" stroke="#666" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round"><path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"></path><polyline points="7 10 12 15 17 10"></polyline><line x1="12" y1="15" x2="12" y2="3"></line></svg>"""
                        span { attr.style "font-size: 8.5px; font-weight: 400; color: #666; letter-spacing: -0.3px;"; text "Install" }
                    }
                }
        }
        
        // 2. Waggle Exchange Drawer
        let isWorkspaceCollapsed = model.IsWorkspaceCollapsed
        concat {
            div {
                attr.style (match isWorkspaceCollapsed with true -> "display: none;" | false -> "position: fixed; inset: 0; z-index: 1800; background: transparent; pointer-events: auto;")
                on.click (fun _ -> dispatch ToggleWorkspaceCollapse)
            }

            div {
                attr.``class`` (match isWorkspaceCollapsed with true -> "waggle-exchange collapsed" | false -> "waggle-exchange")
                attr.style "top: 132px;"
                
                div {
                    attr.``class`` "waggle-exchange-content"
                    attr.style "width: 145px; min-width: 145px; max-width: 145px; box-sizing: border-box; max-height: calc(100vh - 160px); overflow-y: auto;"
                    
                    div {
                        attr.style "display: grid; grid-template-columns: repeat(2, 1fr); gap: 3px;"
                        
                        // Save
                        drawerActionBtn "Save" "Save" (Some SaveRequested) iconSave dispatch ""

                        // Load
                        drawerActionBtn "Load" "Load" (Some ImportRequested) iconLoad dispatch ""

                        // Share
                        drawerActionBtn 
                            (match model.ShowLinkCopied with true -> "Link Shared!" | false -> "Share Link")
                            (match model.ShowLinkCopied with true -> "Copied" | false -> "Share")
                            (Some ShareLink)
                            (iconShare model)
                            dispatch
                            (sprintf "color: %s;" (match model.ShowLinkCopied with true -> "#27ae60" | false -> "#555"))

                        // Reset
                        drawerActionBtn 
                            "Hard Reset" 
                            "Reset"
                            (Some (ToggleConfirm (Some ConfirmAction.ResetWorkspace))) 
                            iconReset 
                            dispatch 
                            ""
                    }

                    div {
                        attr.style "margin-top: 4px; padding-top: 4px; border-top: 1px solid #edf0f2; display: flex; flex-direction: column; gap: 2px; align-items: flex-start; width: 100%; box-sizing: border-box;"
                        
                        // Header row with Presets
                        div {
                            attr.style "font-size: 9.5px; font-weight: 700; color: #999; text-transform: uppercase; letter-spacing: 0.5px; text-align: left; border-bottom: 1px solid #e0e0e0; margin-bottom: 2px; padding-bottom: 2px; width: 100%;"
                            text "Presets"
                        }
                        
                        let presetLink name label isActive =
                            if isActive then
                                a {
                                    attr.style "cursor: pointer; color: #666; font-size: 0.78rem; text-decoration: none;"
                                    "onclick:stopPropagation" => true
                                    on.click (fun _ -> dispatch (ToggleConfirm (Some (ConfirmAction.LoadPreset (name, label)))))
                                    text label
                                }
                            else
                                span {
                                    attr.style "color: #bbb; font-size: 0.78rem; cursor: not-allowed;"
                                    text label
                                }

                        div {
                            attr.style "display: grid; grid-template-columns: 1fr 1fr; gap: 2px 4px; width: 100%; margin-top: 2px;"
                            presetLink "Simple" "Simple" true
                            presetLink "Branched" "Branch" true
                            presetLink "Stacked" "Stack" true
                            presetLink "Nest" "Nest" false
                        }
                        
                        div {
                            attr.style "width: 100%; margin-top: 5px; padding-top: 5px; border-top: 1px solid #edf0f2; box-sizing: border-box; display: flex; flex-direction: column; align-items: center; gap: 4px;"

                            // Single Contextual Harvest button
                            match model.ActivePanel with
                            | TeachPanel | ReportPanel -> empty()
                            | _ ->
                                let panelBadge =
                                    match model.ActivePanel with
                                    | TreePanel -> "Tree"
                                    | BoundaryPanel -> "Boundary"
                                    | LayoutPanel -> "Layout"
                                    | AnalyzePanel -> "Analysis"
                                    | ViewPanel -> "3D View"
                                    | BatchPanel -> "Variations"
                                    | _ -> ""

                                button {
                                    attr.id "waggle-harvest-btn"
                                    attr.``class`` "hywe-btn drawer-harvest-trigger"
                                    attr.title "Open Harvest & Export window"
                                    "onclick:stopPropagation" => true
                                    on.click (fun _ -> 
                                        dispatch ToggleHarvestModal
                                        dispatch ToggleWorkspaceCollapse
                                    )
                                    div {
                                        attr.style "display: flex; align-items: center; gap: 4px;"
                                        rawHtml """<svg width="12" height="12" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"></path><polyline points="7 10 12 15 17 10"></polyline><line x1="12" y1="15" x2="12" y2="3"></line></svg>"""
                                        span { text "Harvest" }
                                    }
                                    if panelBadge <> "" then
                                        span {
                                            attr.``class`` "hywe-badge"
                                            text panelBadge
                                        }
                                }

                            // Prominent Gallery button
                            a {
                                attr.``class`` "drawer-gallery-link"
                                "onclick:stopPropagation" => true
                                on.click (fun _ -> 
                                    dispatch ToggleGallery
                                    dispatch ToggleWorkspaceCollapse
                                )
                                rawHtml """<svg width="12" height="12" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><rect x="3" y="3" width="18" height="18" rx="2"/><circle cx="8.5" cy="8.5" r="1.5"/><polyline points="21 15 16 10 5 21"/></svg>"""
                                text "Gallery"
                            }

                            // Subtle About link
                            a {
                                attr.style "cursor: pointer; color: #94a3b8; font-size: 10px; text-decoration: none; margin-top: 1px; transition: color 0.15s ease;"
                                "onclick:stopPropagation" => true
                                on.click (fun _ -> 
                                    dispatch ToggleAboutModal
                                    dispatch ToggleWorkspaceCollapse
                                )
                                text "About HYWE"
                            }
                        }
                    }

                    input {
                        attr.id "hyw-import-hidden"
                        attr.``type`` "file"
                        attr.style "display:none"
                        attr.accept ".hyw"
                        on.change (fun e ->
                            async {
                                let! content = js.InvokeAsync<string>("readHywFile", "hyw-import-hidden").AsTask() |> Async.AwaitTask
                                dispatch (FileImported content)
                            } |> Async.StartImmediate
                        )
                    }
                }

                div {
                    attr.``class`` "waggle-exchange-handle"
                    on.click (fun _ -> dispatch ToggleWorkspaceCollapse)
                    span { 
                        attr.style "white-space: pre;"
                        text "Waggle  Exchange" 
                    }
                }
            }
        }


    }

let private viewSessionMetadataBar (model: Model) (dispatch: Message -> unit) =
    let expWords = 
        if System.String.IsNullOrWhiteSpace model.TeachMetadata.ExplorationDescription then 0
        else model.TeachMetadata.ExplorationDescription.Split([| ' '; '\t'; '\n'; '\r' |], System.StringSplitOptions.RemoveEmptyEntries).Length

    div {
        attr.``class`` "workspace-meta-bar"
        
        div {
            attr.``class`` "workspace-meta-title-wrapper"
            input {
                attr.``class`` "workspace-meta-title"
                attr.placeholder "Weave name..."
                attr.title "Weave name (at least 3 words, required before committing to dataset or generating report)"
                attr.value model.TeachMetadata.ExplorationDescription
                on.input (fun e -> dispatch (SetExplorationTitle (unbox<string> e.Value)))
            }
            if not (System.String.IsNullOrWhiteSpace model.TeachMetadata.ExplorationDescription) && expWords < 3 then
                span {
                    attr.style "font-size: 0.68rem; color: #d97706; background: #fff8eb; border: 1px solid #fbd38d; border-radius: 10px; padding: 1px 7px; white-space: nowrap; font-weight: 600; user-select: none; flex-shrink: 0;"
                    text (sprintf "min 3 words (%d/3)" expWords)
                }
        }

        div {
            attr.``class`` "workspace-meta-right"

            input {
                attr.``class`` "workspace-meta-author"
                attr.placeholder "Woven by..."
                attr.title "Woven by (required before committing to dataset or generating report)"
                attr.value model.TeachMetadata.Author
                on.input (fun e -> dispatch (SetAuthor (unbox<string> e.Value)))
            }
        }
    }

let private viewEditorPanel (model: Model) (dispatch: Message -> unit) =
    match model.EditorMode with
    | Syntax ->
        div {
            attr.id "hywe-input-syntax"
            attr.style "width: 100%; display: flex; flex-direction: column; align-items: center; box-sizing: border-box; padding: 10px 42px 5px 14px;"
            textarea {
                attr.``class`` "hyweSyntax"
                attr.style "min-height: 250px; width: 100%;"
                attr.key (model.SrcOfTrth.GetHashCode().ToString())
                attr.value model.SrcOfTrth
                on.change (fun e -> dispatch (SetSrcOfTrth (unbox<string> e.Value)))
            }
        }
    | Describe ->
        div {
            attr.id "hywe-input-describe"
            attr.style "width: 100%; display: flex; flex-direction: column; align-items: stretch; box-sizing: border-box; padding: 10px 42px 8px 14px; gap: 10px;"
            textarea {
                attr.id "hywe-describe-input"
                attr.``class`` "hyweSyntax"
                attr.style "min-height: 150px; width: 100%; resize: vertical; font-family: inherit; line-height: 1.45;"
                attr.placeholder "Describe your layout (vague or detailed)... e.g., 'Cozy 2-bedroom house with a central courtyard' or 'L0: Living 20 leading to Kitchen 12 and Entry 8'"
                attr.value model.DescribePrompt
                attr.disabled model.IsGeneratingSyntax
                on.input (fun e -> dispatch (SetDescribePrompt (unbox<string> e.Value)))
            }
            if model.IsGeneratingSyntax then
                div {
                    attr.id "hywe-describe-progress"
                    attr.style "display: flex; flex-direction: column; gap: 4px; padding: 4px 2px;"
                    match model.DescribeDownloadProgress with
                    | Some pct ->
                        div {
                            attr.style "font-size: 0.8rem; opacity: 0.85;"
                            text (sprintf "Downloading AI model to cache: %d%%" pct)
                        }
                        div {
                            attr.style "width: 100%; height: 4px; background: rgba(128,128,128,0.25); border-radius: 2px; overflow: hidden;"
                            div {
                                attr.style (sprintf "width: %d%%; height: 100%%; background: var(--color-primary, #333); transition: width 0.2s ease;" pct)
                            }
                        }
                    | None ->
                        div {
                            attr.style "font-size: 0.8rem; opacity: 0.75;"
                            text "Generating layout syntax..."
                        }
                }
            else empty()
            match model.DescribeError with
            | Some err ->
                div {
                    attr.style "color: #d9534f; font-size: 0.85rem; padding: 4px 6px;"
                    text err
                }
            | None -> empty()
        }
    | Interactive ->
        div {
            attr.id "hywe-input-interactive"
            attr.style "width: 100%; display: flex; flex-direction: column; align-items: center; box-sizing: border-box; padding: 0 10px; gap: 5px; flex: 1; overflow: hidden;"
            match model.TutorialStep with
            | Some step ->
                let stepDef = Tutorial.getStepDef model.TutorialLevel step
                let highlightClass = Tutorial.badgeCssClass stepDef.Badge
                let color = Tutorial.badgeColor stepDef.Badge
                div {
                    attr.``class`` (if highlightClass <> "" then $"tutorial-tree-wrapper {highlightClass}" else "tutorial-tree-wrapper")
                    attr.style (if color <> "transparent" then $"--thl-pulse-color: {color}; --thl-pulse-glow: {color}88;" else "")
                    NodeTree.viewTreeEditor model.Tree [||] (TreeMsg >> dispatch)
                }
            | None ->
                NodeTree.viewTreeEditor model.Tree [||] (TreeMsg >> dispatch)
        }

let private viewGenerateButton (model: Model) (dispatch: Message -> unit) =
    div {
        attr.``class`` "hyweave-container"
        button {
            attr.id "hywe-hyweave"
            attr.``class`` (if model.IsGeneratingSyntax then "hywe-btn hyWeaveButton stop-state" else "hywe-btn hyWeaveButton")
            attr.disabled (model.IsGeneratingSyntax || String.IsNullOrWhiteSpace model.DescribePrompt)
            on.click (fun _ -> dispatch GenerateSyntaxFromPrompt)
            if model.IsGeneratingSyntax then
                span { attr.key "gen-spinner"; attr.``class`` "spinner" }
                span { attr.key "gen-lbl"; attr.``class`` "hyweave-main-text"; text "G E N E R A T I N G . . ." }
            else
                span { attr.key "gen-main-txt"; attr.``class`` "hyweave-main-text"; text "G E N E R A T E" }
        }
    }

let private viewHyweButton (model: Model) (dispatch: Message -> unit) =
    let syntaxAltered = model.NeedsHyweave && not model.IsHyweaving
    let isHyweaveTutorialHl =
        match model.TutorialStep with
        | Some step -> (Tutorial.getStepDef model.TutorialLevel step).Badge = HyweaveBtn
        | None -> false
    
    let buttonClass = 
        let baseClass = "hywe-btn hyWeaveButton"
        let cls1 = match model.IsHyweaving with true -> baseClass + " stop-state" | false -> match syntaxAltered with true -> baseClass + " needs-update" | false -> baseClass
        match isHyweaveTutorialHl with true -> cls1 + " tutorial-hl-hyweave-btn" | false -> cls1

    div {
        attr.``class`` (match isHyweaveTutorialHl with true -> "hyweave-container tutorial-hl-hyweave" | false -> "hyweave-container")
        button {
            attr.id "hywe-hyweave"
            attr.``class`` buttonClass
            attr.disabled model.IsCancelling 

            on.click (fun _ -> 
                match model.IsHyweaving with
                | true -> dispatch CancelBatch
                | false -> dispatch StartHyweave)
            
            match model.IsHyweaving with
            | true ->
                span { attr.key "hy-spinner"; attr.``class`` "spinner" }
                span { 
                    attr.key "hy-labels"
                    attr.``class`` "label-stack"
                    span { attr.key "weaving-lbl"; attr.``class`` "weaving-label"; text " h y W E A V E i n g . . ." }
                    span { 
                        attr.key "stop-lbl"
                        attr.``class`` "stop-label"
                        span { attr.style "color: #E67E22; font-weight: bold;white-space: pre"; text " S T O P " } 
                        text "h y W E A V E i n g" 
                    }
                }
            | false -> 
                match syntaxAltered with
                | true ->
                    span { attr.``class`` "hyweave-prompt"; text "input altered" }
                    span { attr.key "hy-tree-main-txt"; attr.``class`` "hyweave-main-text"; text "h y W E A V E" }
                    span { attr.``class`` "hyweave-prompt"; text "to regenerate" }
                | false -> 
                    span { attr.key "hy-tree-idle-txt"; text "h y W E A V E" }
        }
    }

let private viewBoundaryWeaveButton (model: Model) (dispatch: Message -> unit) =
    let isChanged = model.NeedsHyweave && not model.IsHyweaving
    let buttonClass = 
        let baseClass = "hywe-btn hyWeaveButton"
        match model.IsHyweaving with 
        | true -> baseClass + " stop-state" 
        | false -> match isChanged with true -> baseClass + " needs-update" | false -> baseClass

    div {
        attr.key "boundary-hyweave-container"
        attr.``class`` "hyweave-container"
        button {
            attr.key "boundary-hyweave-btn"
            attr.id "hywe-boundary-hyweave"
            attr.``class`` buttonClass
            attr.disabled model.IsCancelling 

            on.click (fun _ -> 
                match model.IsHyweaving with
                | true -> dispatch CancelBatch
                | false -> dispatch StartHyweave)
            
            match model.IsHyweaving with
            | true ->
                span { attr.key "hy-spinner"; attr.``class`` "spinner" }
                span { 
                    attr.key "hy-labels"
                    attr.``class`` "label-stack"
                    span { attr.key "weaving-lbl"; attr.``class`` "weaving-label"; text " h y W E A V E i n g . . ." }
                    span { 
                        attr.key "stop-lbl"
                        attr.``class`` "stop-label"
                        span { attr.style "color: #E67E22; font-weight: bold;white-space: pre"; text " S T O P " } 
                        text "h y W E A V E i n g" 
                    }
                }
            | false -> 
                match isChanged with
                | true ->
                    span { attr.key "boundary-altered-prompt"; attr.``class`` "hyweave-prompt"; text "boundary altered" }
                    span { attr.key "boundary-altered-main"; attr.``class`` "hyweave-main-text"; text "h y W E A V E" }
                    span { attr.key "boundary-altered-apply"; attr.``class`` "hyweave-prompt"; text "to apply changes" }
                | false -> 
                    span { attr.key "boundary-idle-text"; text "h y W E A V E" }
        }
    }

let private viewHyweTabs (model: Model) (dispatch: Message -> unit) =
    let tutBadge =
        match model.TutorialStep with
        | Some step -> (Tutorial.getStepDef model.TutorialLevel step).Badge
        | None -> NoBadge

    let tabStripClass =
        match tutBadge with
        | TabTreePanel   -> "hywe-tab-strip tutorial-hl-tab-tree"
        | TabLayoutPanel -> "hywe-tab-strip tutorial-hl-tab-layout"
        | TabViewPanel   -> "hywe-tab-strip tutorial-hl-tab-view"
        | TabBatchPanel  -> "hywe-tab-strip tutorial-hl-tab-batch"
        | _              -> "hywe-tab-strip"

    let isBoundaryActive =
        let poly =
            match model.PolygonEditor with
            | Stable p | FreshlyImported p -> p
        poly.UseBoundary

    div {
        attr.``class`` tabStripClass
        
        let tab title path panel targetBadge =
            let isActive = model.ActivePanel = panel
            let isHighlighted = tutBadge <> NoBadge && tutBadge = targetBadge
            let activeClass = match isActive with true -> " active" | false -> ""
            let hlClass = match isHighlighted with true -> " tutorial-hl-tab" | false -> ""

            let isBoundaryTab = panel = BoundaryPanel
            let isProgramTab = panel = TreePanel
            let statusClass =
                if isBoundaryTab then
                    if isBoundaryActive then " boundary-bound" else " boundary-unbound"
                elif isProgramTab then " tab-program"
                else ""

            let dynamicTitle =
                if isBoundaryTab then
                    if isBoundaryActive then "Boundary (Bound)" else "Boundary (Unbound)"
                else title

            button {
                attr.title dynamicTitle 
                attr.``class`` ("hywe-tab-btn" + activeClass + hlClass + statusClass)
                on.click (fun _ -> dispatch (SetActivePanel panel))
                
                if isProgramTab then
                    drawTreeIcon ()
                else
                    // Show text if active or highlighted, icon if inactive
                    match isActive || isHighlighted with
                    | true -> text title
                    | false ->
                        if isBoundaryTab then
                            drawBoundaryIcon isBoundaryActive
                        else
                            drawIcon path
            }

        let divider () =
            div {
                attr.``class`` "hywe-tab-divider"
            }

        // Inputs
        tab "Program"  pathTree          TreePanel     TabTreePanel
        tab "Boundary" pathBoundary      BoundaryPanel NoBadge

        divider ()

        // Analysis / Visualizations
        tab "Layout"   pathLayout        LayoutPanel   TabLayoutPanel
        tab "Analyze"  pathAnalyze       AnalyzePanel  NoBadge
        tab "3D"       path3D            ViewPanel     TabViewPanel
        tab "Batch"    pathBatch         BatchPanel    TabBatchPanel

        divider ()

        // Outputs
        tab "Teach"    pathTeach         TeachPanel    NoBadge
        tab "Report"   pathReport        ReportPanel   NoBadge
    }


let private viewHywePanels (model: Model) (dispatch: Message -> unit) (js: IJSRuntime) =
    let baseSqn = model.Sequences |> Map.tryFind 0 |> Option.defaultValue allSqns.[11]
    let currentSqn = model.Sequences |> Map.tryFind model.Tree.ActiveLevel |> Option.defaultValue baseSqn
    let minIdx, maxIdx = 
        match model.Tree.ActiveLevel, baseSqn.StartsWith "V" with
        | 0, _ -> 0, 23
        | _, true -> 0, 11
        | _, false -> 12, 23

    let getFilteredGeometries () =
        let rec getIds (marker: string) (prefix: string) (node: TreeNode) =
            seq {
                yield $"{marker}.{prefix}"
                yield! node.Children |> List.indexed |> Seq.collect (fun (i, child) -> getIds marker $"{prefix}.{i + 1}" child)
            }
        let validIds =
            match model.Tree.ActiveNest with
            | Some nestId ->
                match model.Tree.Nests |> Map.tryFind nestId with
                | Some nestNode -> getIds $"N{nestId}" "1" nestNode |> Set.ofSeq
                | None -> Set.empty
            | None ->
                match model.Tree.Levels |> Map.tryFind model.Tree.ActiveLevel with
                | Some levelNode ->
                    let marker = match model.Tree.ActiveLevel with | 0 -> "L0" | lvl -> $"L{lvl}"
                    getIds marker "1" levelNode |> Set.ofSeq
                | None -> Set.empty
        
        let indexed = 
            model.Derived.cxCxl1 
            |> Array.indexed 
            |> Array.filter (fun (_, c) -> validIds.Contains(Hywe.Core.Coxel.prpVlu c.Rfid))
            
        let cxls = indexed |> Array.map (fun (i, _) -> model.Derived.cxCxl1.[i])
        let clrs = indexed |> Array.map (fun (i, _) -> model.Derived.cxClr1.[i])
        let avls = indexed |> Array.map (fun (i, _) -> model.Derived.cxlAvl.[i])
        
        let bgCxl = 
            match model.Tree.ActiveNest with
            | Some nestId ->
                match model.Tree.Nests |> Map.tryFind nestId with
                | Some nestNode ->
                    let isParentCxl (rfid: string) =
                        match nestNode.Base with
                        | Some targetId -> rfid = targetId || rfid.EndsWith("." + targetId)
                        | None -> false
                    model.Derived.cxCxl1 |> Array.tryFind (fun c -> isParentCxl (Hywe.Core.Coxel.prpVlu c.Rfid))
                | None -> None
            | None -> None
            
        let wtmkCxls = 
            match model.Tree.ActiveNest with
            | Some _ ->
                match model.Tree.Levels |> Map.tryFind model.Tree.ActiveLevel with
                | Some levelNode ->
                    let marker = match model.Tree.ActiveLevel with | 0 -> "L0" | lvl -> $"L{lvl}"
                    let levelIds = getIds marker "1" levelNode |> Set.ofSeq
                    let bgCxlId = bgCxl |> Option.map (fun c -> Hywe.Core.Coxel.prpVlu c.Rfid)
                    model.Derived.cxCxl1 
                    |> Array.filter (fun c -> 
                        let id = Hywe.Core.Coxel.prpVlu c.Rfid
                        levelIds.Contains(id) && (Some id <> bgCxlId))
                | None -> [||]
            | None -> [||]

        cxls, clrs, avls, bgCxl, wtmkCxls

    let isSliderTutorialHl =
        match model.TutorialStep with
        | Some step -> (Tutorial.getStepDef model.TutorialLevel step).Badge = BadgeSlider
        | None -> false

    div {
        attr.style "padding: 10px; min-height: 400px;"
        
        let currentInner = match model.PolygonEditor with Stable m | FreshlyImported m -> m
        let canUndo = model.UndoStack <> []
        let canRedo = model.RedoStack <> []
        div { 
            attr.key "hywe-polygon-editor-panel"
            attr.id "hywe-polygon-editor"
            attr.style (match model.ActivePanel = BoundaryPanel with true -> "display: block;" | false -> "display: none;")
            Boundary.view currentInner (PolygonEditorMsg >> dispatch) js canUndo canRedo (viewBoundaryWeaveButton model dispatch)
        }

        match model.ActivePanel with
        | TreePanel ->
            div {
                attr.id "hywe-tree-panel"
                attr.style "display: flex; flex-direction: column; align-items: center; width: 100%; gap: 10px; position: relative;"
                
                div {
                    attr.id "tree-mode-toolbar"
                    attr.style "position: absolute; top: 36px; right: 14px; z-index: 25; display: flex; flex-direction: column; align-items: center; gap: 6px;"

                    button {
                        attr.id "tree-floating-mode-btn"
                        attr.``class`` (if model.EditorMode = Syntax then "hywe-btn active" else "hywe-btn")
                        attr.style "padding: 4px;"
                        attr.title (match model.EditorMode with Syntax | Describe -> "Switch to Interactive Node Graph" | Interactive -> "Switch to DSL Code Editor")
                        on.click (fun _ -> dispatch ToggleEditorMode)
                        iconSwitchNode model
                    }

                    button {
                        attr.id "tree-floating-describe-btn"
                        attr.``class`` (if model.EditorMode = Describe then "hywe-btn active" else "hywe-btn")
                        attr.style "padding: 4px;"
                        attr.title (if model.EditorMode = Describe then "Back to Interactive Node Graph" else "AI Describe Layout (Voice or Text)")
                        on.click (fun _ ->
                            let nextMode = if model.EditorMode = Describe then Interactive else Describe
                            dispatch (SetEditorMode nextMode))
                        iconDescribeBtn
                    }

                    if model.EditorMode = Interactive || model.EditorMode = Describe then
                        let isVoiceActive =
                            match model.EditorMode with
                            | Describe -> model.IsDescribeRecording
                            | _ -> model.IsTreeVoiceRecording
                        let isVoiceDisabled =
                            match model.EditorMode with
                            | Describe -> model.IsGeneratingSyntax || model.IsDescribeRecording
                            | _ -> model.IsTreeVoiceRecording
                        let voiceTitle =
                            match model.EditorMode with
                            | Describe -> "Dictate layout description using microphone"
                            | _ -> "Voice Edit Tree (e.g. 'add bedroom 15', 'move kitchen to living', 'elevate study', 'nest bath')"
                        button {
                            attr.id "tree-floating-voice-btn"
                            attr.``class`` (if isVoiceActive then "hywe-btn active-recording" else "hywe-btn")
                            attr.style "padding: 4px;"
                            attr.title voiceTitle
                            attr.disabled isVoiceDisabled
                            on.click (fun _ ->
                                match model.EditorMode with
                                | Describe -> dispatch StartDescribeVoiceCapture
                                | _ -> dispatch StartTreeVoiceCommand)
                            iconMicBtn
                        }
                    else empty()
                }

                viewEditorPanel model dispatch
                if model.EditorMode = Interactive then
                    match model.TreeVoiceStatus with
                    | Some status ->
                        div {
                            attr.id "tree-voice-status"
                            attr.style "font-size: 0.78rem; color: #555; padding: 2px 10px; opacity: 0.9;"
                            text status
                        }
                    | None -> empty()
                else empty()
                if model.EditorMode = Describe then
                    viewGenerateButton model dispatch
                else
                    viewHyweButton model dispatch
            }

        | BoundaryPanel -> empty()

        | LayoutPanel ->
            div {
                attr.id "hywe-layout-panel"
                attr.style "display: flex; flex-direction: column; align-items: center; gap: 15px; position: relative; width: 100%;"

                div {
                    attr.style "width: 100%; display: flex; justify-content: center;"
                    NodeTree.viewLevelNav false model.Tree (TreeMsg >> dispatch)
                }

                div {
                    attr.id "hywe-sequence-selector"
                    attr.``class`` (if isSliderTutorialHl then "tutorial-hl-slider" else "")
                    attr.style "width: 100%;"
                    sequenceSlider currentSqn minIdx maxIdx (fun i -> SetSqnIndex i |> dispatch)
                }
                
                let filteredCxls, filteredClrs, _, bgCxl, wtmkCxls = getFilteredGeometries ()

                let bdrToPass = 
                    match bgCxl with
                    | Some bg -> 
                        let (_, _, z) = Hywe.Core.Hexel.hxlCrd bg.Base
                        [| Hywe.Core.Coxel.cxlPrm bg z |> Hywe.Core.Goxel.cleanPolygon bg.Seqn |]
                    | None -> model.Derived.cxOuIl
                
                div {
                    attr.id "hywe-svg-wrapper"
                    attr.key (model.SrcOfTrth.GetHashCode().ToString() + "_" + currentSqn.ToString())
                    attr.style "width: 100%;"
                    svgCoxels filteredCxls bdrToPass wtmkCxls model.Tree.ActiveLevel filteredClrs 20 (Some "layout-svg-output") (Some js)
                }

                let legendItems =
                    if Array.length filteredCxls = Array.length filteredClrs then
                        Array.zip filteredCxls filteredClrs
                        |> Array.map (fun (c, clr) -> Hywe.Core.Coxel.prpVlu c.Name, clr)
                    else
                        [||]

                Graphics.viewLegend legendItems
            }
        
        | AnalyzePanel ->
            let elv = model.Tree.ActiveLevel
            let currentSqnIdx = sqnToIndex currentSqn
            let toMarker lvl = match lvl with 0 -> "L0" | _ -> sprintf "L%d" lvl
            
            let fCxls, fClrs, fAvls, fAdj, fSol = 
                match Cache.get (toMarker elv) currentSqnIdx model.LayoutCache with
                | Some cfg -> 
                    let filtered = TreeFilter.filterBatchConfig true model.Tree cfg
                    filtered.cxCxl1, filtered.cxClr1, filtered.cxlAvl, filtered.cxAdj1, filtered.cxSol1
                | None ->
                    // Fallback to on-the-fly filtering if not yet cached
                    let fCxls, fClrs, fAvls, _, _ = getFilteredGeometries ()
                    fCxls, fClrs, fAvls, Coxel.cxlAdj fCxls, model.Derived.cxSol1

            div {
                attr.id "hywe-analyze-panel"
                attr.style "display: flex; flex-direction: column; align-items: center; gap: 15px; position: relative; width: 100%;"
                div {
                    attr.style "width: 100%; display: flex; justify-content: center;"
                    NodeTree.viewLevelNav false model.Tree (TreeMsg >> dispatch)
                }
                div {
                    attr.id "hywe-sequence-selector"; attr.style "width: 100%;"
                    sequenceSlider currentSqn minIdx maxIdx (fun i -> SetSqnIndex i |> dispatch)
                }
                
                let editor = match model.PolygonEditor with Stable m | FreshlyImported m -> m
                let isMapSelected = editor.UseBoundary && editor.UseMapBase
                
                div {
                    attr.id "hywe-table-wrapper"; attr.style "width: 100%; overflow-x: auto;"
                    Analyze.viewHyweAnalyze dispatch currentSqn fCxls fClrs fAvls fSol fAdj (model.Derived.cxRto1 |> Array.tryItem elv |> Option.defaultValue 1.0) elv model.IsCoordsVisible isMapSelected
                }
            }

        | ViewPanel ->
            let idMap = TreeFilter.getHierarchicalIdMap model.Tree
            let hostIds = 
                model.Tree.NestAnchors 
                |> Map.toSeq 
                |> Seq.choose (fun (_, guid) -> Map.tryFind guid idMap) 
                |> Set.ofSeq

            let viewCxls, viewClrs =
                match hostIds.IsEmpty with
                | true ->
                    model.Derived.cxCxl1, model.Derived.cxClr1
                | false ->
                    let validIndices = 
                        model.Derived.cxCxl1 
                        |> Array.indexed 
                        |> Array.filter (fun (_, c) -> not (hostIds.Contains(Hywe.Core.Coxel.prpVlu c.Rfid)))
                        |> Array.map fst
                    
                    validIndices |> Array.map (fun i -> model.Derived.cxCxl1.[i]),
                    validIndices |> Array.map (fun i -> model.Derived.cxClr1.[i])

            let sideEffect = async { do! ThreeD.extrudePolygons js "hywe-extruded-polygon" viewCxls viewClrs model.Derived.cxElv1 model.ViewLocked } |> Async.StartImmediate
            div {
                attr.style "display: flex; flex-direction: column; align-items: center; gap: 8px; width: 100%; overflow-x: hidden;"
                
                div {
                    attr.id "hywe-sequence-selector"; attr.style "padding: 4px 0; width: 100%; max-width: 100vw; margin-top: 5px;"
                    sequenceSlider currentSqn minIdx maxIdx (fun i -> SetSqnIndex i |> dispatch)
                }                

                div {
                    attr.style "width: 95%; max-width: 100%; aspect-ratio: 3/2; max-height: 70vh; position: relative; overflow: hidden; background: #f9f9f9; border-radius: 8px;"
                    
                    // Floating Lock button
                    button {
                        attr.``class`` ("hywe-btn" + (match model.ViewLocked with true -> " active" | false -> ""))
                        attr.title (match model.ViewLocked with true -> "View Locked: Captured for cover" | false -> "Lock 3D view for report cover")
                        attr.style "position: absolute; top: 10px; right: 10px; width: 34px; height: 34px; padding: 0; border-radius: 50%; z-index: 10; border: none; background: rgba(255,255,255,0.6); backdrop-filter: blur(4px);"
                        on.pointerdown (fun _ -> dispatch ToggleViewLock)
                        match model.ViewLocked with
                        | true -> drawMenuIcon pathLock
                        | false -> drawMenuIcon pathUnlock
                    }

                    canvas { 
                        attr.id "hywe-extruded-polygon"
                        attr.style "width: 100%; height: 100%; display: block; touch-action: none;" 
                    }
                }

                let d3LegendItems =
                    Array.zip model.Derived.cxCxl1 model.Derived.cxClr1
                    |> Array.map (fun (c, clr) -> Coxel.prpVlu c.Name, clr)
                Graphics.viewLegend d3LegendItems
            }

        | BatchPanel ->
            div {
                attr.style "width: 100vw; margin-left: calc(-50vw + 50%); min-height: 500px; display: flex; flex-direction: column; align-items: center; background: #ffffff;"
                div {
                    attr.style "width: 100%; max-width: 800px; display: flex; justify-content: center; padding: 8px 10px 0; box-sizing: border-box;"
                    NodeTree.viewLevelNav false model.Tree (TreeMsg >> dispatch)
                }
                let toMarker lvl = match lvl with 0 -> "L0" | _ -> sprintf "L%d" lvl
                let rawResults = Cache.getAllVariations (toMarker model.Tree.ActiveLevel) model.LayoutCache
                match rawResults.Length > 0 && model.BatchProgress = 24 with
                | true ->
                    let results = rawResults |> Array.map (TreeFilter.filterBatchConfig false model.Tree)
                    let lvlStr = match model.Tree.ActiveLevel with 0 -> "L0" | lvl -> sprintf "L%d" lvl
                    let meta = ExportHelpers.createExportMetadata model lvlStr
                    alternateConfigurations 
                        model.TutorialStep.IsSome
                        results 
                        model.SelectedPreviewIndex 
                        TapBatchPreview                   
                        dispatch                   
                        (fun () -> dispatch (SetActivePanel LayoutPanel))
                        js
                        meta
                | false ->
                    div { 
                        attr.style "text-align:center; padding: 40px 20px; color: #888; width: 100%; display: flex; flex-direction: column; align-items: center;"
                        
                        // Text Above - Multi-line, width constrained to match 4x6 grid (156px)
                        div {
                            attr.style "font-family: 'Outfit', system-ui, sans-serif; font-size: 1.1em; letter-spacing: 0.5px; color: #666; width: 156px; margin-bottom: 15px; text-align: center; font-weight: 500; line-height: 1.3;"
                            text "Generating Configurations"
                        }

                        span { attr.``class`` "spinner"; attr.style "display: block; margin-bottom: 25px;" }
                        
                        // Progress Grid (4x6) - Delicate filleted squares
                        div {
                            // 4 columns * 14px + 3 gaps * 14px = 56 + 42 = 98px
                            attr.style "display: grid; grid-template-columns: repeat(4, 14px); grid-template-rows: repeat(6, 14px); gap: 14px; margin: 0 auto; justify-content: center; width: 98px;"
                            forEach [0 .. 23] (fun i ->
                                let isComplete = i < model.BatchProgress
                                div {
                                    attr.style (sprintf "width: 14px; height: 14px; border: 1px solid #e0e0e0; border-radius: 3px; background: %s; transition: all 0.5s ease;" 
                                        (match isComplete with true -> "rgba(136, 136, 136, 0.4)" | false -> "transparent"))
                                }
                            )
                        }
                    }
            }

        | TeachPanel ->
            Teach.view model dispatch
            
        | ReportPanel ->
            Report.viewReport model dispatch
    }


let view model dispatch (js: IJSRuntime) =
    concat {
        viewNodeCodeButtons model dispatch js
        viewSessionMetadataBar model dispatch
        match model.TutorialStep with
        | Some step -> Tutorial.viewTutorialBanner model.TutorialLevel step model.TutorialAutoPlay dispatch
        | None -> empty()
        viewHyweTabs model dispatch 
        viewHywePanels model dispatch js
        Overlays.viewConfirmOverlay model dispatch
    }
