module PageElements

open System
open Bolero.Html
open Hywe.Core
open ModelTypes
open Hywe.Web

/// <summary> Helper to parse a sequence name string into a Sqn type. </summary>
let parseSqn (name: string) =
    Hexel.sqnArray |> Array.tryFind (fun x -> (Hexel.sqnToString x).Equals(name, StringComparison.OrdinalIgnoreCase))

// SVG Icons

// Panel Icons (Original Silhouette Style)
let pathBoundaryBound   = "M4 7l14-3 2 14-14 1L4 7zm1.6 1.7l1.2 8.1 10.6-.8-1.5-10.7-10.3 3.4z M4 4.5a2.5 2.5 0 100 5 2.5 2.5 0 000-5z M18 1.5a2.5 2.5 0 100 5 2.5 2.5 0 000-5z M20 15.5a2.5 2.5 0 100 5 2.5 2.5 0 000-5z M6 16.5a2.5 2.5 0 100 5 2.5 2.5 0 000-5z"
let pathBoundaryUnbound = "M4 12.5l1.6-.1-.2-4.7 4.8-1-.3-1.6L4 6.3z M13.8 5.1l.3 1.6 4.6-1-.5 4.8 1.6-.1.6-6.4z M19.7 12.5l-1.6.1.5 4.7-4.8.3.1 1.6 6.3-.4z M10.2 18.8l-.1-1.6-4.6.3.5-4.8-1.6.1-.6 6.4z M4 4.5a2.5 2.5 0 100 5 2.5 2.5 0 000-5z M18 1.5a2.5 2.5 0 100 5 2.5 2.5 0 000-5z M20 15.5a2.5 2.5 0 100 5 2.5 2.5 0 000-5z M6 16.5a2.5 2.5 0 100 5 2.5 2.5 0 000-5z"
let pathTree            = "M3.34 16.72Q3.34 17 3.58 17.14L5.58 18.3Q6.34 18.74 6.34 17.86L6.34 12Q6.34 11.5 6.84 11.5L10 11.5Q10.5 11.5 10.5 12L10.5 14.76Q10.5 15.76 11.5 15.76L14.96 15.76Q16.82 15.76 15.2 16.68L9.76 19.84Q9 20.26 9.76 20.7L11.76 21.86Q12 22 12.26 21.86L20.42 17.14Q20.66 17 20.66 16.72L20.66 7.28Q20.66 7 20.42 6.86L18.42 5.7Q17.66 5.26 17.66 6.14L17.66 12.26Q17.66 12.76 17.16 12.76L14 12.76Q13.5 12.76 13.5 12.26L13.5 9Q13.5 8.5 13 8.5L8.6 8.5Q6.74 8.5 8.36 7.56L14.26 4.16Q15 3.74 14.26 3.3L12.26 2.08Q12 2 11.76 2.08L3.58 6.86Q3.34 7 3.34 7.28Z"
let pathBoundary        = pathBoundaryBound
let pathLayout   = "M12 2l3.5 2v4l-3.5 2-3.5-2V4l3.5-2z M7 11.5l3.5 2v4l-3.5 2-3.5-2v-4l3.5-2z M17 11.5l3.5 2v4l-3.5 2-3.5-2v-4l3.5-2z"
let pathAnalyze  = "M5 9.2h3V19H5zM10.6 5h2.8v14h-2.8zm5.6 8H19v6h-2.8z"
let path3D       = "M21 16.5c0 .38-.21.71-.53.88l-7.97 4.65c-.31.18-.69.18-1 0l-7.97-4.65c-.32-.17-.53-.5-.53-.88V7.5c0-.38.21-.71.53-.88l7.97-4.65c.31-.18.69-.18 1 0l7.97 4.65c.32.17.53.5.53.88v9zM12 4.15L6.04 7.5 12 10.85l5.96-3.35L12 4.15zM5 15.91l6 3.5v-6.71L5 9.21v6.7zm14 0v-6.7l-6 3.49v6.71l6-3.5z"
let pathBatch    = "M4 11h5V5H4v6zm0 7h5v-6H4v6zm6 0h5v-6h-5v6zm6 0h5v-6h-5v6zm-6-7h5V5h-5v6zm6-6v6h5V5h-5z"
let pathTeach    = "M5 13.18v2.81c0 .73.4 1.41 1.05 1.76l5 2.63c.59.32 1.29.32 1.88 0l5-2.63c.65-.35 1.05-1.03 1.05-1.76v-2.81l-6 3.16c-.63.33-1.37.33-2 0l-6-3.16zM12 3L1 9l11 6 9-4.91V17h2V9L12 3z"
let pathReport   = "M18 2H6c-1.1 0-2 .9-2 2v16c0 1.1.9 2 2 2h12c1.1 0 2-.9 2-2V4c0-1.1-.9-2-2-2zm0 18H6V4h12v16z"

// Menu Icons (Refined Outlines)
let pathSwitchNode = "M21 12l-4.5 7.79h-9L3 12l4.5-7.79h9z"
let pathSwitchCode = "M16 18l6-6-6-6M8 6l-6 6 6 6"
let pathSave       = "M19 21H5a2 2 0 01-2-2V5a2 2 0 012-2h11l5 5v11a2 2 0 01-2 2zM7 3v5h8"
let pathLoad       = "M12 3v12m0 0l-4-4m4 4l4-4M4 17v2a2 2 0 002 2h12a2 2 0 002-2v-2"
let pathShare      = "M18 8a3 3 0 100-6 3 3 0 000 6zM6 15a3 3 0 100-6 3 3 0 000 6zM18 22a3 3 0 100-6 3 3 0 000 6zM8.59 13.51l7.82 4.55M16.41 5.94l-7.82 4.55"
let pathReset      = "M1 4v6h6M3.51 15a9 9 0 102.13-9.36L1 10"
let pathUndo       = "M10 15l-5-5 5-5 M5 10h12a5 5 0 015 5v2"
let pathRedo       = "M14 15l5-5-5-5 M19 10H7a5 5 0 00-5 5v2"
let pathLock       = "M19 11H5a2 2 0 00-2 2v7a2 2 0 002 2h14a2 2 0 002-2v-7a2 2 0 00-2-2z M7 11V7a5 5 0 0110 0v4"
let pathUnlock     = "M19 11H5a2 2 0 00-2 2v7a2 2 0 002 2h14a2 2 0 002-2v-7a2 2 0 00-2-2z M7 11V7a5 5 0 019.9-1"
let pathChevronUp   = "M18 15l-6-6-6 6"
let pathChevronDown = "M6 9l6 6 6-6"


let drawIcon path =
    svg {
        "viewBox" => "0 0 24 24"
        attr.style "width: 1.3rem; height: 1.3rem; fill: currentColor;"
        elt "path" { "d" => path }
    }

let drawTreeIcon () =
    svg {
        "viewBox" => "0 0 24 24"
        attr.style "width: 1.3rem; height: 1.3rem;"
        elt "path" {
            "d" => pathTree
            "class" => "tree-icon-canopy"
            "fill" => "#f59e0b"
        }
    }

/// <summary>
/// Renders the boundary icon with no color fill (inherits standard icon color)
/// and a very subtle diagonal slash when unbound.
/// </summary>
let drawBoundaryIcon (isBound: bool) =
    svg {
        "viewBox" => "0 0 24 24"
        attr.style "width: 1.3rem; height: 1.3rem; fill: currentColor;"
        match isBound with
        | true ->
            elt "path" {
                "d" => pathBoundary
            }
        | false ->
            concat {
                elt "path" {
                    "d" => pathBoundary
                    "opacity" => "0.5"
                }
                elt "line" {
                    "x1" => "2.5"
                    "y1" => "3.5"
                    "x2" => "21.5"
                    "y2" => "20.5"
                    "stroke" => "rgba(220, 38, 38, 0.45)"
                    "stroke-width" => "1.2"
                    "stroke-linecap" => "round"
                }
            }
    }

let drawMenuIcon path =
    svg {
        "viewBox" => "0 0 24 24"
        attr.style "width: 14px !important; height: 14px !important; fill: none !important; stroke: currentColor !important; stroke-width: 1.5 !important; stroke-linecap: round; stroke-linejoin: round;"
        elt "path" { "d" => path }
    }

// Default Syntax
let start = "L0(Q=VRCCNE/L=0/X=1/B=0/E=0)(1/75/Root)"

let beeyond = "L0(Q=VRCCNE/L=0/X=1/B=0/E=0)(1/105/Dock)(1.1/85/Logistics)(1.2/95/Lab)(1.3/65/Habitation)(1.4/75/Power)"

let beedroom = "L0(Q=HRCCNW/L=0/W=30/H=30/X=0/E=0/B=0/O=0,0,30,0,30,30,0,30/I=/T=3)(1/12/Foyer)(1.1/12/Living)(1.1.1/18/Dining)" +
                "(1.1.1.1/15/Kitchen)(1.1.1.1.1/6/Utility)(1.1.1.2/14/Bed-1)(1.1.1.2.1/8/Bath-1)(1.1.1.3/18/Bed-2)" +
                "(1.1.1.3.1/10/Closet-2)(1.1.1.3.1.1/10/Bath-2)(1.1.1.4/18/Bed-3)(1.1.1.4.1/11/Closet-3)(1.1.1.4.2/10/Bath-3)" +
                "(1.1.2/12/Staircase)(1.2/12/Study)"

let stacked = "L0(Q=VRCCNE/L=0/W=30/H=30/X=1/E=0/B=0/O=/I=)(1/75/Lobby)(1.1/88/Retail)(1.2/54/Toilets)(1.3/67/Retail)(1.4/94/Retail)" +
                    "L1(Q=VRCCNE/L=3/E=1/B=1)(1/75/Lobby)(1.1/43/Office)(1.2/123/Office)(1.2.1/34/Toilets)(1.3/52/Office)" + 
                    "L2(Q=VRCCNE/L=6/E=1/B=1/T=5)(1/75/Lobby)(1.1/99/Suite)"


/// Sqn selection via slider
let allSqns : string list = [
    "VRCWEE"; "VRCCEE"; "VRCWSE"; "VRCCSE"; "VRCWSW"; "VRCCSW"; "VRCWWW"; "VRCCWW"; "VRCWNW"; "VRCCNW"; "VRCWNE"; "VRCCNE";
    "HRCWNN"; "HRCCNN"; "HRCWNE"; "HRCCNE"; "HRCWSE"; "HRCCSE"; "HRCWSS"; "HRCCSS"; "HRCWSW"; "HRCCSW"; "HRCWNW"; "HRCCNW"
]
let indexToSqn i = allSqns.[i]
let sqnToIndex sqn = allSqns |> List.findIndex ((=) sqn)

/// Forces all levels in the source string to match the target sequence index.
let ensureCategory (src: string) (targetIdx: int) =
    let targetSqnStr = allSqns.[targetIdx]
    let sqns = Lexel.extractSequences src
    (src, sqns) ||> Map.fold (fun s lvl _ ->
        Lexel.injectSqn s lvl targetSqnStr
    )

// Label string (24 characters)
let labelPhrase = "alternATE◦CONFIGURATions"

// Sequence Slider Component
let sequenceSliderWithRanks (selected: string) (minIdx: int) (maxIdx: int) (ranksOpt: (int * float)[] option) (dispatch: int -> unit) =
    let currentIndex = sqnToIndex selected
    
    div {
        attr.``class`` "slider-wrapper"

        // Labels
        div {
            yield attr.``class`` "slider-labels"
            for i in 0 .. 23 -> 
                let inRange = i >= minIdx && i <= maxIdx
                span {
                    attr.``class`` (
                        match i = currentIndex, inRange with 
                        | true, true  -> "slider-label active"
                        | true, false -> "slider-label active inactive"
                        | false, true -> "slider-label"
                        | false, false -> "slider-label inactive"
                    )
                    text (labelPhrase.[i].ToString())
                }
        }

        // Slider track
        div {
            attr.``class`` "slider-track-container"
            
            // Precise math to align slider thumb (14px wide) with label centers (16px labels, space-between)
            let leftCalc = $"calc(1px + ({minIdx}.0 / 23.0) * (100%% - 16px))"
            let widthCalc = $"calc(14px + (({maxIdx}.0 - {minIdx}.0) / 23.0) * (100%% - 16px))"
            
            input {
                attr.``type`` "range"
                attr.``class`` "custom-slider"
                attr.min (string minIdx)
                attr.max (string maxIdx)
                attr.step "1"
                attr.value (string currentIndex)
                attr.style $"left: {leftCalc}; width: {widthCalc}; position: absolute;"
                on.input (fun ev ->
                    match ev.Value with
                    | :? string as s ->
                        match System.Int32.TryParse(s) with
                        | true, i -> 
                            let clamped = max minIdx (min maxIdx i)
                            dispatch clamped
                        | _ -> ()
                    | _ -> ()
                )
            }

            // Inactive area masks to disallow direct selection/clicks on deactivated fields
            let totalSteps = 23.0
            if minIdx > 0 then
                let leftWidth = (float minIdx / totalSteps) * 100.0
                div {
                    attr.style $"position: absolute; left: 0; top: 0; bottom: 0; width: {leftWidth}%%; z-index: 5; cursor: default;"
                    "onpointerdown:stopPropagation" => true
                    "onclick:stopPropagation" => true
                }
            if maxIdx < 23 then
                let rightOffset = (float (maxIdx + 1) / totalSteps) * 100.0
                let rightWidth = 100.0 - rightOffset
                div {
                    attr.style $"position: absolute; left: {rightOffset}%%; top: 0; bottom: 0; width: {rightWidth}%%; z-index: 5; cursor: default;"
                    "onpointerdown:stopPropagation" => true
                    "onclick:stopPropagation" => true
                }
        }

        // Per-marker rank badges directly below each slider tick (when batch ranks are computed)
        match ranksOpt with
        | Some ranks when ranks.Length = 24 ->
            div {
                yield attr.``class`` "slider-labels"
                yield attr.style "margin-top: 4px;"
                for i in 0 .. 23 ->
                    let rank, score = ranks.[i]
                    let inRange = i >= minIdx && i <= maxIdx
                    let isCur = i = currentIndex
                    let alpha =
                        if not inRange then 0.20
                        elif rank = 1 then 1.0
                        else 0.90 - (float (rank - 1) / 23.0) * 0.68
                    let fg = sprintf "rgba(3, 105, 161, %.2f)" alpha
                    let borderBottom = if isCur && inRange then "2px solid rgba(3, 105, 161, 0.85)" else "2px solid transparent"
                    let cursor = if inRange then "pointer" else "default"
                    span {
                        attr.title (sprintf "%s · Rank #%d / 24 · Score %.1f" allSqns.[i] rank score)
                        attr.style $"width: 16px; font-size: 8px; font-weight: {(if rank = 1 then 700 elif rank <= 3 then 600 else 500)}; line-height: 13px; padding-bottom: 1px; text-align: center; background: transparent; color: {fg}; border-bottom: {borderBottom}; box-sizing: border-box; cursor: {cursor}; user-select: none;"
                        on.click (fun _ -> if inRange then dispatch i)
                        text (string rank)
                    }
            }
        | _ -> empty()
    }

let sequenceSlider (selected: string) (minIdx: int) (maxIdx: int) (dispatch: int -> unit) =
    sequenceSliderWithRanks selected minIdx maxIdx None dispatch


/// The top navigation bar with tab switching
let viewTabs (active: EditorTab) (dispatch: Message -> unit) =
    let isBoundary = match active with Boundary -> true | _ -> false
    let isEditor   = match active with Editor _ -> true | _ -> false
    
    div {
        attr.``class`` "hywe-tabs-container"
        
        button {
            attr.``class`` (if isBoundary then "hywe-tab-btn active" else "hywe-tab-btn")
            on.click (fun _ -> dispatch (ToggleConfirm (Some (ConfirmAction.SwitchTo Boundary))))
            drawIcon pathBoundary
            text (I18n.t I18n.K.Common.Boundary)
        }

        button {
            attr.``class`` (if isEditor then "hywe-tab-btn active" else "hywe-tab-btn")
            on.click (fun _ -> dispatch (ToggleConfirm (Some (ConfirmAction.SwitchTo (Editor false)))))
            drawIcon pathLayout
            text (I18n.t I18n.K.Common.Hierarchy)
        }
    }

/// Progress bar shown during batch generation
let viewBatchProgress (progress: int) (total: int) =
    div {
        attr.``class`` "hywe-batch-progress-container"
        div {
            attr.``class`` "hywe-batch-progress-bar"
            attr.style (sprintf "width: %d%%;" (progress * 100 / total))
        }
        span { text (sprintf "Generating %d / %d..." progress total) }
    }

/// Footer with scale information
let viewFooter (model: Model) =
    footer {
        attr.``class`` "hywe-footer"
        div {
            attr.``class`` "hywe-scale-info"
            let scaleStr = if String.IsNullOrWhiteSpace model.TeachMetadata.Scale then "N/A" else model.TeachMetadata.Scale
            text (sprintf "Scale: %s | Elevation: %d" scaleStr model.Elevation)
        }
    }

/// Draggable resize handle for panel widths
let viewResizeHandle (dispatch: Message -> unit) =
    div {
        attr.``class`` "hywe-resize-handle"
        on.mousedown (fun _ -> ()) // Logic handled via JS normally
    }

/// Overlay to catch pointer events during certain operations
let viewPointerOverlay (totalSteps: float) (maxIdx: int) =
    concat {
        if maxIdx >= 0 then
            let rightOffset = (float (maxIdx + 1) / totalSteps) * 100.0
            let rightWidth = 100.0 - rightOffset
            div {
                attr.style $"position: absolute; left: {rightOffset}%%; top: 0; bottom: 0; width: {rightWidth}%%; z-index: 5; cursor: default;"
                "onpointerdown:stopPropagation" => true
                "onclick:stopPropagation" => true
            }
    }
