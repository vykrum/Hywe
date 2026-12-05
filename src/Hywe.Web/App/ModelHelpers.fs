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
let iconSwitchNode model = drawMenuIcon (match model.EditorMode with Syntax | Describe -> pathSwitchNode | Interactive -> pathSwitchCode)
let iconDescribeBtn      = drawMenuIcon "M12 2L14.5 9.5L22 12L14.5 14.5L12 22L9.5 14.5L2 12L9.5 9.5L12 2Z"
let iconMicBtn           = drawMenuIcon "M12 2a3 3 0 0 1 3 3v7a3 3 0 0 1-6 0V5a3 3 0 0 1 3-3zm7 10a1 1 0 0 1 2 0 9 9 0 0 1-8 8.94V23h3a1 1 0 1 1 0 2H8a1 1 0 1 1 0-2h3v-2.06A9 9 0 0 1 3 12a1 1 0 1 1 2 0 7 7 0 0 0 14 0z"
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
let viewNodeCodeButtons (model: Model) (dispatch: Message -> unit) (js: IJSRuntime) =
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

let viewSessionMetadataBar (model: Model) (dispatch: Message -> unit) =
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

let viewEditorPanel (model: Model) (dispatch: Message -> unit) =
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

let viewGenerateButton (model: Model) (dispatch: Message -> unit) =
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

let viewHyweButton (model: Model) (dispatch: Message -> unit) =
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

let viewBoundaryWeaveButton (model: Model) (dispatch: Message -> unit) =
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

let viewHyweTabs (model: Model) (dispatch: Message -> unit) =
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
