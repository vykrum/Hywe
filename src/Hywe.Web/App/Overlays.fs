module Overlays

open System
open Bolero.Html
open ModelTypes
open Hywe.Web

let viewConfirmOverlay (model: Model) (dispatch: Message -> unit) =
    match model.PendingConfirm with
    | None -> empty()
    | Some action ->
        let title, msg, confirmMsg, onConfirm =
            match action with
            | ConfirmAction.ResetWorkspace ->
                (I18n.t I18n.K.Confirm.ResetLayoutTitle), [I18n.t I18n.K.Confirm.ReplaceWarning], (I18n.t I18n.K.Confirm.ResetBtn), HardReset
            | ConfirmAction.LoadPreset (name, label) ->
                (I18n.fmt I18n.K.Confirm.LoadPresetFmt [| label |]), [I18n.t I18n.K.Confirm.ReplaceWarning], (I18n.t I18n.K.Confirm.LoadBtn), SelectPreset name
            | ConfirmAction.LoadGallery (name, rowId, author) ->
                let dispName = model.GalleryTranslatedTitles |> Map.tryFind rowId |> Option.defaultValue name
                (I18n.fmt I18n.K.Confirm.LoadGalleryFmt [| dispName |]), [I18n.t I18n.K.Confirm.ReplaceWarning], (I18n.t I18n.K.Confirm.LoadBtn), LoadGalleryDefinition (name, rowId, author)
            | ConfirmAction.SwitchTo tab ->
                (I18n.t I18n.K.Confirm.SwitchViewTitle), [I18n.t I18n.K.Confirm.SwitchViewMsg], (I18n.t I18n.K.Confirm.SwitchBtn), SetActivePanel (match tab with Boundary -> BoundaryPanel | _ -> LayoutPanel)
            | ConfirmAction.ResetBoundaryAction ->
                (I18n.t I18n.K.Confirm.ResetBoundaryTitle), [ I18n.t I18n.K.Confirm.ResetBoundaryMsg1; I18n.t I18n.K.Confirm.ResetBoundaryMsg2 ], (I18n.t I18n.K.Confirm.ResetBtn), PolygonEditorMsg ResetBoundary
            | ConfirmAction.ReplaceWithGeneratedSyntax syntax ->
                (I18n.t I18n.K.Confirm.ReplaceLayoutTitle), [ I18n.t I18n.K.Confirm.ReplaceLayoutMsg1; I18n.t I18n.K.Confirm.ReplaceLayoutMsg2 ], (I18n.t I18n.K.Confirm.ReplaceBtn), ApplyGeneratedSyntax syntax

        div {
            attr.style "position: fixed; inset: 0; background: rgba(255,255,255,0.7); backdrop-filter: blur(4px); z-index: 10000; display: flex; align-items: center; justify-content: center; animation: fadeIn 0.3s ease;"
            on.pointerdown (fun _ -> dispatch (ToggleConfirm None))
            
            div {
                attr.style "background: #fff; border: 1px solid #eee; padding: 20px 24px; border-radius: 8px; width: 220px; box-shadow: 0 10px 30px rgba(0,0,0,0.05); display: flex; flex-direction: column; gap: 12px; text-align: center; pointer-events: auto; justify-content: center;"
                "onclick:stopPropagation" => true
                
                let baseTitle, suffix =
                    match title.EndsWith("?") with
                    | true -> title.Substring(0, title.Length - 1), "?"
                    | false -> title, ""
                
                div {
                    attr.style "display: flex; justify-content: center; width: 100%; font-weight: 600; font-size: 1.1rem; color: #333;"
                    div {
                        attr.style "white-space: nowrap; overflow: hidden; text-overflow: ellipsis; min-width: 0;"
                        text baseTitle
                    }
                    match suffix with
                    | "" -> empty()
                    | s ->
                        div {
                            attr.style "flex-shrink: 0;"
                            text s
                        }
                }
                div {
                    attr.style "font-size: 0.9rem; color: #666; line-height: 1.3; display: flex; flex-direction: column; gap: 4px;"
                    for line in msg do
                        div { text line }
                }
                div {
                    attr.style "display: flex; flex-direction: column; gap: 8px; margin-top: 8px;"
                    button {
                        attr.``class`` "hywe-btn"
                        on.pointerdown (fun _ -> dispatch (ToggleConfirm None))
                        text (I18n.t I18n.K.Common.Cancel)
                    }
                    button {
                        attr.``class`` "hywe-btn active"
                        on.pointerdown (fun _ -> dispatch onConfirm)
                        text confirmMsg
                    }
                }
            }
        }

let viewGalleryModal (model: Model) (dispatch: Message -> unit) =
    match model.ShowGallery with
    | false -> empty()
    | true ->
        div {
            attr.style "position: fixed; top: 0; left: 0; right: 0; bottom: 0; z-index: 10000; display: flex; align-items: center; justify-content: center;"
            
            // Sibling 1: Backdrop
            div {
                attr.style "position: absolute; top: 0; left: 0; right: 0; bottom: 0; background: rgba(0,0,0,0.8);"
                on.click (fun _ -> dispatch ToggleGallery)
            }
            
            // Sibling 2: Modal Content
            div {
                attr.style "position: relative; background: #fff; width: 90%; max-width: 1100px; max-height: 80vh; border-radius: 8px; display: flex; flex-direction: column; overflow: hidden; box-shadow: 0 10px 30px rgba(0,0,0,0.5);"
                
                div {
                    attr.style "padding: 15px 20px; border-bottom: 1px solid #eee; display: flex; justify-content: space-between; align-items: center; background: #fafafa;"
                    h2 { 
                        attr.style "margin: 0; font-size: 1.2rem; color: #333; font-weight: 600;"
                        text (I18n.t I18n.K.Drawer.Gallery) 
                    }
                    button {
                        attr.``class`` "hywe-btn"
                        attr.style "font-size: 1.2rem; padding: 0 5px; line-height: 1;"
                        on.click (fun _ -> dispatch ToggleGallery)
                        text "×"
                    }
                }
                
                div {
                    attr.style "flex: 1; overflow-y: auto; padding: 15px 20px; display: flex; flex-direction: column; gap: 10px; background: #fdfdfd;"
                    
                    match model.IsLoadingGallery with
                    | true ->
                        div {
                            attr.style "text-align: center; padding: 30px; color: #777; font-style: italic;"
                            text (I18n.t I18n.K.Common.GalleryLoading)
                        }
                    | false ->
                        match model.GalleryEntries with
                        | None | Some [] -> 
                            div {
                                attr.style "text-align: center; padding: 30px; color: #777;"
                                text (I18n.t I18n.K.Common.GallerySyncing)
                            }
                        | Some entries ->
                            let filterText = 
                                match System.String.IsNullOrWhiteSpace(model.GalleryFilter) with
                                | true -> ""
                                | false -> model.GalleryFilter.ToLower()
                            let filteredEntries = 
                                match filterText with
                                | "" -> entries
                                | _ -> entries |> List.filter (fun e -> 
                                    (e.IsFeatured && ("featured".Contains(filterText) || filterText.Contains("featured") || filterText = "is:featured")) ||
                                    (not (System.String.IsNullOrWhiteSpace e.ExplorationDescription) && e.ExplorationDescription.ToLower().Contains(filterText)) || 
                                    (not (System.String.IsNullOrWhiteSpace e.Author) && e.Author.ToLower().Contains(filterText)) ||
                                    (not (System.String.IsNullOrWhiteSpace e.Description) && e.Description.ToLower().Contains(filterText)) ||
                                    (not (System.String.IsNullOrWhiteSpace e.Typology) && e.Typology.ToLower().Contains(filterText)) ||
                                    (not (System.String.IsNullOrWhiteSpace e.Flow) && e.Flow.ToLower().Contains(filterText)) ||
                                    (not (System.String.IsNullOrWhiteSpace e.Stage) && e.Stage.ToLower().Contains(filterText)) ||
                                    (not (System.String.IsNullOrWhiteSpace e.Scale) && e.Scale.ToLower().Contains(filterText)))
                                    
                            let pagedEntries = 
                                filteredEntries 
                                |> List.skip (min model.GalleryOffset (max 0 (filteredEntries.Length - 1))) 
                                |> List.truncate GALLERY_PAGE_SIZE

                            div {
                                attr.style "width: 100%; display: flex; flex-direction: column;"
                                
                                input {
                                    attr.``class`` "hywe-input"
                                    attr.style "margin-bottom: 12px; width: 100%; padding: 8px 12px; border-radius: 4px; border: 1px solid #ddd;"
                                    "onclick:stopPropagation" => true
                                    "onpointerdown:stopPropagation" => true
                                    attr.placeholder (I18n.t I18n.K.Gallery.SearchPlaceholder)
                                    attr.value model.GalleryFilter
                                    on.input (fun e -> dispatch (UpdateGalleryFilter (unbox<string> e.Value)))
                                }
                                
                                match pagedEntries.IsEmpty with
                                | true ->
                                    div {
                                        attr.style "text-align: center; padding: 30px; color: #777;"
                                        text (I18n.t I18n.K.Common.GalleryNoMatch)
                                    }
                                | false ->
                                    div {
                                        attr.style "display: grid; grid-template-columns: repeat(auto-fill, minmax(min(100%, 340px), 1fr)); gap: 10px; margin-bottom: 8px;"
                                        for entry in pagedEntries do
                                            div {
                                                attr.style "display: flex; align-items: stretch; border-radius: 8px; border: 1px solid #e9ecef; background: #ffffff; box-shadow: 0 1px 3px rgba(0,0,0,0.03); overflow: hidden; transition: border-color 0.15s ease;"
                                                
                                                // Content Container (Thumbnail + Information)
                                                div {
                                                    attr.style "flex: 1; display: flex; gap: 10px; align-items: center; padding: 8px 10px; min-width: 0;"

                                                    // Left: 60x60 SVG Thumbnail
                                                    div {
                                                        attr.style "width: 60px; height: 60px; min-width: 60px; border-radius: 6px; overflow: hidden; background: #f8f9fa; border: 1px solid #dee2e6; display: flex; align-items: center; justify-content: center; padding: 2px;"
                                                        match String.IsNullOrWhiteSpace entry.SvgThumbnail with
                                                        | false -> rawHtml entry.SvgThumbnail
                                                        | true -> rawHtml """<svg width="24" height="24" viewBox="0 0 24 24" fill="none" stroke="#adb5bd" stroke-width="1.5"><rect x="3" y="3" width="18" height="18" rx="2"/><path d="M3 9h18M9 21V9"/></svg>"""
                                                    }

                                                    // Middle: Content Column
                                                    div {
                                                        attr.style "flex: 1; display: flex; flex-direction: column; gap: 4px; overflow: hidden; min-width: 0;"
                                                        
                                                        // Exploration Description (Title)
                                                        div {
                                                            attr.style "font-weight: 600; color: #1a1a1a; font-size: 0.92rem; line-height: 1.25; white-space: nowrap; overflow: hidden; text-overflow: ellipsis;"
                                                            attr.title entry.ExplorationDescription
                                                            let shownTitle =
                                                                model.GalleryTranslatedTitles
                                                                |> Map.tryFind entry.Id
                                                                |> Option.defaultValue entry.ExplorationDescription
                                                            let desc = match String.IsNullOrWhiteSpace shownTitle with true -> I18n.t I18n.K.Gallery.Untitled | false -> shownTitle
                                                            text desc
                                                        }

                                                        // Author and Badges row
                                                        div {
                                                            attr.style "display: flex; align-items: center; flex-wrap: wrap; gap: 4px; font-size: 0.75rem;"
                                                            let dateSuffix =
                                                                match String.IsNullOrWhiteSpace entry.CreatedAt with
                                                                | true -> ""
                                                                | false ->
                                                                    match DateTime.TryParse entry.CreatedAt with
                                                                    | true, dt ->
                                                                        let span = DateTime.UtcNow - dt.ToUniversalTime()
                                                                        match span.TotalMinutes < 1.0 with
                                                                        | true -> I18n.t I18n.K.Gallery.JustNow
                                                                        | false ->
                                                                            match span.TotalHours < 1.0 with
                                                                            | true -> I18n.fmt I18n.K.Gallery.MinAgoFmt [| int span.TotalMinutes |]
                                                                            | false ->
                                                                                match span.TotalDays < 1.0 with
                                                                                | true -> I18n.fmt I18n.K.Gallery.HourAgoFmt [| int span.TotalHours |]
                                                                                | false ->
                                                                                    match span.TotalDays < 30.0 with
                                                                                    | true -> I18n.fmt I18n.K.Gallery.DayAgoFmt [| int span.TotalDays |]
                                                                                    | false ->
                                                                                        let rawDate = dt.ToString("MMM d", System.Globalization.CultureInfo.InvariantCulture)
                                                                                        let trDate = model.GalleryTranslatedTitles |> Map.tryFind ("date:" + rawDate) |> Option.defaultValue rawDate
                                                                                        sprintf " • %s" trDate
                                                                    | false, _ -> ""
                                                            span {
                                                                attr.style "color: #6c757d; white-space: nowrap; margin-right: 2px;"
                                                                let authorName =
                                                                    match String.IsNullOrWhiteSpace entry.Author with
                                                                    | true -> I18n.t I18n.K.Gallery.Anonymous
                                                                    | false -> model.GalleryTranslatedTitles |> Map.tryFind ("author:" + entry.Author.Trim()) |> Option.defaultValue entry.Author
                                                                text ((I18n.fmt I18n.K.Gallery.ByFmt [| authorName |]) + dateSuffix)
                                                            }
                                                            match entry.IsFeatured with
                                                            | true ->
                                                                span { 
                                                                    attr.style "background: #fef3c7; color: #92400e; border: 1px solid #fde68a; padding: 1px 5px; border-radius: 3px; font-size: 0.7rem; font-weight: 600;"
                                                                    text (I18n.t I18n.K.Common.Featured) 
                                                                }
                                                            | false -> empty()
                                                            
                                                            match entry.LevelsCount > 0 with
                                                            | true ->
                                                                let lvlLabel = match entry.LevelsCount with 1 -> I18n.t I18n.K.Teach.Level | _ -> I18n.t I18n.K.Teach.Levels
                                                                span { attr.style "background: #f1f3f5; color: #495057; padding: 1px 5px; border-radius: 3px; font-size: 0.7rem; font-weight: 500;"; text (sprintf "%d %s" entry.LevelsCount lvlLabel) }
                                                            | false -> empty()
                                                            
                                                            match entry.SpacesCount > 0 with
                                                            | true ->
                                                                let spcLabel = match entry.SpacesCount with 1 -> I18n.t I18n.K.Teach.Node | _ -> I18n.t I18n.K.Teach.Nodes
                                                                span { attr.style "background: #f1f3f5; color: #495057; padding: 1px 5px; border-radius: 3px; font-size: 0.7rem; font-weight: 500;"; text (sprintf "%d %s" entry.SpacesCount spcLabel) }
                                                            | false -> empty()

                                                            let resolveTag (v: string) =
                                                                let optKey = "teach.opt." + v
                                                                if I18n.masterStrings.ContainsKey optKey then I18n.t optKey
                                                                else model.GalleryTranslatedTitles |> Map.tryFind ("tag:" + v) |> Option.defaultValue v

                                                            match not (String.IsNullOrWhiteSpace entry.Typology) && entry.Typology <> "N/A" with
                                                            | true -> span { attr.style "background: #e7f1ff; color: #0d6efd; padding: 1px 5px; border-radius: 3px; font-size: 0.7rem; font-weight: 500;"; text (resolveTag entry.Typology) }
                                                            | false -> empty()

                                                            match not (String.IsNullOrWhiteSpace entry.Flow) && entry.Flow <> "N/A" with
                                                            | true -> span { attr.style "background: #f1f3f5; color: #495057; padding: 1px 5px; border-radius: 3px; font-size: 0.7rem; font-weight: 500;"; text (resolveTag entry.Flow) }
                                                            | false -> empty()
                                                        }
                                                    }
                                                }

                                                // Right: Vertical Full-Height Load Button
                                                button {
                                                    attr.``class`` "hywe-btn"
                                                    attr.style "align-self: stretch; width: 18px; min-width: 18px; border: none; border-left: 1px solid #dee2e6; border-radius: 0; display: flex; align-items: center; justify-content: center; padding: 0; cursor: pointer; transition: background 0.15s ease; box-sizing: border-box;"
                                                    attr.title "Load this configuration into workspace"
                                                    let loadLabel = match String.IsNullOrWhiteSpace entry.ExplorationDescription with true -> "configuration" | false -> entry.ExplorationDescription
                                                    "aria-label" => sprintf "Load %s into workspace" (match String.IsNullOrWhiteSpace entry.ExplorationDescription with true -> "configuration" | false -> entry.ExplorationDescription)
                                                    on.click (fun _ -> dispatch (ToggleConfirm (Some (ConfirmAction.LoadGallery (entry.ExplorationDescription, entry.Id, entry.Author)))))
                                                    span {
                                                        attr.style "writing-mode: vertical-rl; transform: rotate(180deg); font-size: 8px; font-weight: 600; letter-spacing: 1.2px; text-transform: uppercase;"
                                                        text (I18n.t I18n.K.Common.LoadArrow)
                                                    }
                                                }
                                            }
                                    }
                            }
                            
                            // Pagination Footer
                            div {
                                attr.style "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 12px; padding-top: 14px; margin-top: auto; border-top: 1px solid #f1f3f5;"
                                
                                let totalItems = filteredEntries.Length
                                let totalPages = max 1 ((totalItems + GALLERY_PAGE_SIZE - 1) / GALLERY_PAGE_SIZE)
                                let currentPage = min totalPages ((model.GalleryOffset / GALLERY_PAGE_SIZE) + 1)
                                
                                // Left: Item & Page Summary
                                div {
                                    attr.style "font-size: 0.82rem; color: #6c757d; display: flex; align-items: center; gap: 6px;"
                                    let currentStart = match filteredEntries.IsEmpty with true -> 0 | false -> model.GalleryOffset + 1
                                    let currentEnd = min totalItems (model.GalleryOffset + pagedEntries.Length)
                                    text (sprintf "Showing %d - %d of %d" currentStart currentEnd totalItems)
                                    match totalPages > 1 with
                                    | true ->
                                        span {
                                            attr.style "color: #adb5bd;"
                                            text "•"
                                        }
                                        span {
                                            text (sprintf "Page %d of %d" currentPage totalPages)
                                        }
                                    | false -> empty()
                                }

                                // Right: Numbered Navigation Controls
                                div {
                                    attr.style "display: flex; align-items: center; gap: 4px;"

                                    // First Page Button
                                    button {
                                        attr.``class`` "hywe-btn"
                                        attr.title "First page"
                                        match currentPage <= 1 with
                                        | true ->
                                            attr.disabled true
                                            attr.style "opacity: 0.35; cursor: not-allowed; background: #f8f9fa; border: 1px solid #dee2e6; color: #adb5bd; min-width: 30px; height: 30px; padding: 0 6px; border-radius: 5px; font-weight: bold; display: inline-flex; align-items: center; justify-content: center;"
                                        | false ->
                                            attr.style "background: #ffffff; border: 1px solid #dee2e6; color: #495057; min-width: 30px; height: 30px; padding: 0 6px; border-radius: 5px; cursor: pointer; font-weight: bold; display: inline-flex; align-items: center; justify-content: center;"
                                            on.click (fun _ -> dispatch (GoToGalleryPage 1))
                                        text "«"
                                    }

                                    // Previous Page Button
                                    button {
                                        attr.``class`` "hywe-btn"
                                        attr.title "Previous page"
                                        match currentPage <= 1 with
                                        | true ->
                                            attr.disabled true
                                            attr.style "opacity: 0.35; cursor: not-allowed; background: #f8f9fa; border: 1px solid #dee2e6; color: #adb5bd; min-width: 30px; height: 30px; padding: 0 8px; border-radius: 5px; font-weight: bold; display: inline-flex; align-items: center; justify-content: center;"
                                        | false ->
                                            attr.style "background: #ffffff; border: 1px solid #dee2e6; color: #495057; min-width: 30px; height: 30px; padding: 0 8px; border-radius: 5px; cursor: pointer; font-weight: bold; display: inline-flex; align-items: center; justify-content: center;"
                                            on.click (fun _ -> dispatch (GoToGalleryPage (currentPage - 1)))
                                        text "‹"
                                    }

                                    // Page Number Buttons with Ellipses
                                    let paginationItems =
                                        match totalPages <= 7 with
                                        | true -> [ 1 .. totalPages ] |> List.map Some
                                        | false ->
                                            match currentPage <= 4 with
                                            | true -> ([ 1 .. 5 ] |> List.map Some) @ [ None; Some totalPages ]
                                            | false ->
                                                match currentPage >= totalPages - 3 with
                                                | true -> [ Some 1; None ] @ ([ totalPages - 4 .. totalPages ] |> List.map Some)
                                                | false -> [ Some 1; None; Some (currentPage - 1); Some currentPage; Some (currentPage + 1); None; Some totalPages ]

                                    for item in paginationItems do
                                        match item with
                                        | Some pageNum ->
                                            button {
                                                attr.``class`` "hywe-btn"
                                                match pageNum = currentPage with
                                                | true ->
                                                    attr.disabled true
                                                    attr.style "background: #212529; border: 1px solid #212529; color: #ffffff; min-width: 30px; height: 30px; padding: 0 6px; border-radius: 5px; font-weight: 600; cursor: default; display: inline-flex; align-items: center; justify-content: center; box-shadow: 0 1px 2px rgba(0,0,0,0.1);"
                                                | false ->
                                                    attr.style "background: #ffffff; border: 1px solid #dee2e6; color: #495057; min-width: 30px; height: 30px; padding: 0 6px; border-radius: 5px; cursor: pointer; font-weight: 500; display: inline-flex; align-items: center; justify-content: center;"
                                                    on.click (fun _ -> dispatch (GoToGalleryPage pageNum))
                                                text (string pageNum)
                                            }
                                        | None ->
                                            span {
                                                attr.style "min-width: 22px; height: 30px; display: inline-flex; align-items: center; justify-content: center; color: #868e96; font-size: 0.85rem; user-select: none;"
                                                text "…"
                                            }

                                    // Next Page Button
                                    button {
                                        attr.``class`` "hywe-btn"
                                        attr.title "Next page"
                                        match currentPage >= totalPages with
                                        | true ->
                                            attr.disabled true
                                            attr.style "opacity: 0.35; cursor: not-allowed; background: #f8f9fa; border: 1px solid #dee2e6; color: #adb5bd; min-width: 30px; height: 30px; padding: 0 8px; border-radius: 5px; font-weight: bold; display: inline-flex; align-items: center; justify-content: center;"
                                        | false ->
                                            attr.style "background: #ffffff; border: 1px solid #dee2e6; color: #495057; min-width: 30px; height: 30px; padding: 0 8px; border-radius: 5px; cursor: pointer; font-weight: bold; display: inline-flex; align-items: center; justify-content: center;"
                                            on.click (fun _ -> dispatch (GoToGalleryPage (currentPage + 1)))
                                        text "›"
                                    }

                                    // Last Page Button
                                    button {
                                        attr.``class`` "hywe-btn"
                                        attr.title "Last page"
                                        match currentPage >= totalPages with
                                        | true ->
                                            attr.disabled true
                                            attr.style "opacity: 0.35; cursor: not-allowed; background: #f8f9fa; border: 1px solid #dee2e6; color: #adb5bd; min-width: 30px; height: 30px; padding: 0 6px; border-radius: 5px; font-weight: bold; display: inline-flex; align-items: center; justify-content: center;"
                                        | false ->
                                            attr.style "background: #ffffff; border: 1px solid #dee2e6; color: #495057; min-width: 30px; height: 30px; padding: 0 6px; border-radius: 5px; cursor: pointer; font-weight: bold; display: inline-flex; align-items: center; justify-content: center;"
                                            on.click (fun _ -> dispatch (GoToGalleryPage totalPages))
                                        text "»"
                                    }
                                }
                            }
                }
            }
        }

/// <summary> Declarative About HYWE modal dialog. </summary>
let viewAboutModal (model: Model) (dispatch: Message -> unit) =
    match model.ShowAboutModal with
    | false -> empty()
    | true ->
        div {
            attr.id "about-hywe-modal"
            attr.``class`` "hywe-modal-overlay active"
            "role" => "dialog"
            "aria-modal" => "true"
            on.click (fun _ -> dispatch (SetShowAboutModal false))
            
            section {
                attr.id "about-hywe"
                attr.``class`` "hywe-modal-content hywe-prose"
                "onclick:stopPropagation" => true
                
                button {
                    attr.``class`` "hywe-modal-close"
                    "aria-label" => "Close dialog"
                    on.click (fun _ -> dispatch (SetShowAboutModal false))
                    text "✕"
                }

                h1 {
                    text "HYWE "
                    span {
                        attr.style "font-size: 15px; font-weight: 400; color: #666; margin-left: 8px;"
                        text "Hygrid Woven Ensemble"
                    }
                }

                div {
                    attr.``class`` "hywe-card"
                    attr.style "margin: 14px 0 16px 0; padding: 14px 16px; background: #f8fafc; border-left: 3px solid #18181b;"
                    p {
                        attr.style "font-size: 14px; font-weight: 600; color: #18181b; margin: 0 0 6px 0;"
                        text "Weave spatial configurations with H Y W E"
                    }
                    p {
                        attr.style "font-size: 13px; line-height: 1.5; color: #444; margin: 0;"
                        text "A relational computational spatial design environment for early-stage architecture. Define spaces and their relationships—HYWE generates discrete spatial configurations from that programme."
                    }
                }

                p {
                    attr.style "font-size: 15px; line-height: 1.6; color: #1a1a1a; margin: 16px 0 12px 0;"
                    text "HYWE is a computational spatial design environment for exploring architecture from "
                    strong { text "relationships rather than geometry" }
                    text "."
                }
                p {
                    attr.style "font-size: 14px; line-height: 1.6; color: #444; margin-bottom: 12px;"
                    text "Instead of beginning by drawing rooms and then deciding how they connect, HYWE begins with spatial intent: hierarchy, sequence, adjacency, containment, boundaries, and flow."
                }
                p {
                    attr.style "font-size: 14px; line-height: 1.6; color: #444; margin-bottom: 22px;"
                    text "These relationships are compiled into spatial configurations through a deterministic computational process. The result is not a single prescribed solution, but a spatial system that can be generated, inspected, modified, compared, and explored."
                }

                h2 { text "Define → Generate → Explore" }
                div {
                    attr.``class`` "hywe-auto-grid"
                    div {
                        attr.``class`` "hywe-card hywe-card-accent"
                        strong { text "Define" }
                        p { text "Express architectural intent through hierarchical structure, spatial relationships, sequence, boundaries, and constraints." }
                        p {
                            attr.style "margin-top: 8px; color: #777; font-size: 12px;"
                            text "Intent can be constructed visually, edited via voice commands, described in natural language (AI Describe), or represented through HYWE's compact spatial syntax — with multilingual UI, voice, and RTL support layered cleanly over canonical English syntax."
                        }
                    }
                    div {
                        attr.``class`` "hywe-card hywe-card-accent"
                        strong { text "Generate" }
                        p { text "HYWE translates this relational structure into spatial configurations using its discrete Hygrid model." }
                        p {
                            attr.style "margin-top: 8px; margin-bottom: 4px; font-weight: 500; font-size: 12px; color: #555;"
                            text "The same underlying relationships can resolve into:"
                        }
                        ul {
                            attr.style "margin: 0 0 8px 16px; padding: 0; font-size: 12px; color: #666; line-height: 1.5;"
                            li { text "planar spatial layouts" }
                            li { text "site-bounded configurations" }
                            li { text "hierarchical spatial arrangements" }
                            li { text "volumetric massing" }
                        }
                        p {
                            attr.style "margin: 0; color: #777; font-size: 12px;"
                            text "Because the process is deterministic, the same encoded intent produces the same configuration."
                        }
                    }
                    div {
                        attr.``class`` "hywe-card hywe-card-accent"
                        strong { text "Explore" }
                        p { text "The generated configurations become a space for investigation." }
                        p {
                            attr.style "margin-top: 8px; color: #666; font-size: 12px;"
                            text "Inspect relationships, modify constraints, compare alternatives, analyse spatial properties, and explore permutations of the same underlying intent."
                        }
                        p {
                            attr.style "margin-top: 8px; color: #777; font-size: 12px;"
                            text "HYWE therefore treats early-stage design not simply as drawing, but as exploring a structured space of possibilities."
                        }
                    }
                }

                h2 { text "Why HYWE?" }
                p {
                    attr.style "font-size: 14px; line-height: 1.6; color: #444; margin-bottom: 10px;"
                    text "Most architectural computational tools begin with geometry: points, curves, surfaces, solids, or predefined components."
                }
                p {
                    attr.style "font-size: 14.5px; line-height: 1.6; color: #1a1a1a; margin-bottom: 10px; background: #fafafa; border-left: 3px solid #111; padding: 10px 14px; border-radius: 0 4px 4px 0;"
                    strong { text "HYWE asks a different question:" }
                    br {}
                    em { text "Can architectural intent be represented as relationships first, and can those relationships be computationally resolved into geometry?" }
                }
                p {
                    attr.style "font-size: 14px; line-height: 1.6; color: #444; margin-bottom: 14px;"
                    text "This shifts the emphasis from drawing a solution toward defining a system from which solutions can emerge."
                }
                p {
                    attr.style "font-size: 13.5px; line-height: 1.5; color: #333; margin-bottom: 6px; font-weight: 500;"
                    text "HYWE is a computational investigation into:"
                }
                ul {
                    attr.style "margin: 0 0 22px 20px; padding: 0; font-size: 13.5px; color: #555; line-height: 1.65;"
                    li { text "relational and flow-based spatial design" }
                    li { text "deterministic generative systems" }
                    li { text "computational architectural programming" }
                    li { text "discrete spatial topology" }
                    li { text "hierarchical space formation" }
                    li { text "systematic exploration of spatial permutations" }
                }

                h2 { text "An Evolving Research Environment" }
                p {
                    attr.style "font-size: 13.5px; line-height: 1.6; color: #444; margin-bottom: 10px;"
                    text "HYWE is not intended to replace comprehensive architectural modelling, structural coordination, or construction documentation."
                }
                p {
                    attr.style "font-size: 13.5px; line-height: 1.6; color: #444; margin-bottom: 12px;"
                    text "It focuses deliberately on the early and exploratory stages of architectural design — where relationships are established, alternatives are generated, and the boundaries of a design problem are still being discovered."
                }
                p {
                    attr.style "font-size: 13.5px; line-height: 1.6; color: #555; margin-bottom: 18px;"
                    text "The application, computational engine, documentation, and growing dataset form parts of the same ongoing research."
                }

                div {
                    attr.``class`` "hywe-auto-grid"
                    let chip (title: string) (url: string) (displayUrl: string) =
                        a {
                            attr.href url
                            attr.target "_blank"
                            attr.rel "noopener noreferrer"
                            attr.``class`` "hywe-card-link"
                            div {
                                attr.``class`` "hywe-card-link-header"
                                span { text title }
                                span { text "→" }
                            }
                            div {
                                attr.``class`` "hywe-card-link-url"
                                text displayUrl
                            }
                        }
                    chip "HYWE Wiki" "https://wiki.hywe.in" "wiki.hywe.in"
                    chip "HYWE Engine" "https://repo.hywe.in" "repo.hywe.in"
                    chip "HYWE API" "https://hywe.in/api/" "api.hywe.in"
                    chip "HYWE Data" "https://data.hywe.in" "data.hywe.in"
                    chip "LinkedIn" "https://linkedin.hywe.in" "linkedin.hywe.in"
                    chip "X (Twitter)" "https://x.com/_hywe_" "x.com/_hywe_"
                }
            }
        }

/// <summary> Declarative Contextual Harvest modal window. </summary>
let viewHarvestModal (model: Model) (dispatch: Message -> unit) =
    match model.ShowHarvestModal with
    | false -> empty()
    | true ->
        let panelBadge, panelDesc =
            match model.ActivePanel with
            | TreePanel -> "Tree", "Download relational program tree diagrams and vector graphs."
            | LayoutPanel -> "Layout", "Export architectural layout plans with titleblocks and documentation."
            | ViewPanel -> "3D View", "Export 3D perspectives, isometric representations, and massing."
            | BatchPanel -> "Variations", "Download 24-variation comparative sheets and aggregate batch CSV datasets."
            | AnalyzePanel -> "Analysis", "Download quantitative spatial data, room coordinates, and adjacency matrices."
            | BoundaryPanel -> "Boundary", "Export site imagery and terrain elevation grid data."
            | _ -> "Workspace", "Export design and spatial assets."

        div {
            attr.id "harvest-modal-overlay"
            attr.``class`` "hywe-modal-overlay active"
            "role" => "dialog"
            "aria-modal" => "true"
            on.click (fun _ -> dispatch (SetShowHarvestModal false))

            div {
                attr.``class`` "hywe-modal-content harvest-modal-window"
                "onclick:stopPropagation" => true

                button {
                    attr.``class`` "hywe-modal-close"
                    "aria-label" => "Close harvest window"
                    on.click (fun _ -> dispatch (SetShowHarvestModal false))
                    text "✕"
                }

                div {
                    attr.style "display: flex; align-items: baseline; justify-content: space-between; border-bottom: 1px solid #edf0f2; padding-bottom: 12px; margin-bottom: 16px; padding-right: 38px;"
                    div {
                        h1 {
                            attr.style "margin: 0; font-size: 1.35rem; font-weight: 600; color: #1e293b; display: flex; align-items: center; gap: 8px;"
                            rawHtml """<svg width="20" height="20" viewBox="0 0 24 24" fill="none" stroke="#2563eb" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"></path><polyline points="7 10 12 15 17 10"></polyline><line x1="12" y1="15" x2="12" y2="3"></line></svg>"""
                            text (I18n.t I18n.K.Drawer.Harvest)
                        }
                        p {
                            attr.style "margin: 4px 0 0 0; font-size: 12px; color: #64748b;"
                            text panelDesc
                        }
                    }
                    span {
                        attr.``class`` "hywe-badge"
                        attr.style "font-size: 10px; padding: 3px 8px; background: #e0f2fe; color: #0369a1; border-radius: 12px; font-weight: 600; text-transform: uppercase;"
                        text panelBadge
                    }
                }

                let harvestCard id title desc badge msg =
                    button {
                        attr.id id
                        attr.``class`` "hywe-card harvest-modal-card"
                        on.click (fun _ -> dispatch msg)
                        div {
                            attr.``class`` "harvest-modal-card-header"
                            span {
                                attr.``class`` "harvest-modal-card-title"
                                rawHtml """<svg width="13" height="13" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"></path><polyline points="7 10 12 15 17 10"></polyline><line x1="12" y1="15" x2="12" y2="3"></line></svg>"""
                                text title
                            }
                            span {
                                attr.``class`` "hywe-badge"
                                text badge
                            }
                        }
                        p {
                            attr.``class`` "harvest-modal-card-desc"
                            text desc
                        }
                    }

                let harvestSectionTitle title =
                    div {
                        attr.style "font-size: 11px; font-weight: 700; color: #475569; text-transform: uppercase; letter-spacing: 0.5px; margin: 14px 0 6px 0;"
                        text title
                    }

                match model.ActivePanel with
                | TreePanel ->
                    harvestSectionTitle "Vector & Bitmap Drawings"
                    div {
                        attr.``class`` "harvest-modal-grid"
                        harvestCard "harvest-tree-svg" "Tree Hierarchy" "Scalable vector representation of spatial tree" "SVG" DownloadTreeSvg
                        harvestCard "harvest-tree-png" "Tree Hierarchy" "High-resolution raster graphic of current tree" "PNG" DownloadTreePng
                    }

                | LayoutPanel ->
                    harvestSectionTitle "Architectural Plan Documentation"
                    div {
                        attr.``class`` "harvest-modal-grid"
                        harvestCard "harvest-layout-svg" "Layout Plan" "Clean vector architectural plan with titleblock" "SVG" DownloadLayoutSvg
                        harvestCard "harvest-layout-png" "Layout Plan" "High-resolution raster plan presentation" "PNG" DownloadLayoutPng
                    }

                | ViewPanel ->
                    harvestSectionTitle "3D Perspectives & Massing"
                    div {
                        attr.``class`` "harvest-modal-grid"
                        harvestCard "harvest-3d-svg" "3D Perspective" "Vector line drawing of 3D arrangement" "SVG" Download3DSvg
                        harvestCard "harvest-3d-png" "3D Perspective" "Pixel-rendered view of 3D volumes" "PNG" Download3DPng
                    }

                | BatchPanel ->
                    harvestSectionTitle "Variation Sheets"
                    div {
                        attr.``class`` "harvest-modal-grid"
                        harvestCard "harvest-batch-svg" "24 Variations Grid" "Vector sheet of all 24 spatial configurations" "SVG" DownloadBatchSvg
                        harvestCard "harvest-batch-png" "24 Variations Grid" "High-resolution raster sheet of variations" "PNG" DownloadBatchPng
                    }

                    harvestSectionTitle "Batch Numerical Datasets"
                    div {
                        attr.``class`` "harvest-modal-grid"
                        harvestCard "harvest-batch-crd" "Hexel Coordinates" "Grid coordinates across all 24 permutations" "CSV" DownloadBatchCoordCsv
                        harvestCard "harvest-batch-metrics" "Area Metrics" "Square footage & dimensions for all variants" "CSV" DownloadBatchMetricsCsv
                        harvestCard "harvest-batch-adj" "Adjacency Matrix" "Spatial adjacency relations across permutations" "CSV" DownloadBatchAdjCsv
                    }

                | AnalyzePanel ->
                    harvestSectionTitle "Spatial Analytics & Graph Topologies"
                    div {
                        attr.``class`` "harvest-modal-grid"
                        harvestCard "harvest-ana-crd" "Room Hexel Coordinates" "Spatial discrete coordinates for layout hexels" "CSV" DownloadCoordCsv
                        harvestCard "harvest-ana-metrics" "Area Allocation Metrics" "Detailed room areas, boundaries, and ratios" "CSV" DownloadMetricsCsv
                        harvestCard "harvest-ana-adj" "Adjacency Matrix" "Room-to-room connectivity and adjacency data" "CSV" DownloadAdjCsv
                    }

                    harvestSectionTitle "Interactive Inspectors"
                    button {
                        attr.id "harvest-toggle-coords"
                        attr.``class`` "hywe-card harvest-modal-card"
                        attr.style "width: 100%; box-sizing: border-box;"
                        on.click (fun _ -> dispatch ToggleCoords)
                        div {
                            attr.``class`` "harvest-modal-card-header"
                            span {
                                attr.``class`` "harvest-modal-card-title"
                                text (I18n.t I18n.K.Drawer.CoordsWindow)
                            }
                            span {
                                attr.``class`` "hywe-badge"
                                attr.style (if model.IsCoordsVisible then "background: #22c55e; color: #fff;" else "")
                                text (if model.IsCoordsVisible then "ACTIVE" else "TOGGLE")
                            }
                        }
                        p {
                            attr.``class`` "harvest-modal-card-desc"
                            text (I18n.t I18n.K.Drawer.CoordsDesc)
                        }
                    }

                | BoundaryPanel ->
                    let poly = match model.PolygonEditor with Stable m | FreshlyImported m -> m
                    match poly.UseMapBase, poly.IsMapLocked, poly.TopographyData with
                    | true, true, Some _ ->
                        harvestSectionTitle "Site Context & Elevation"
                        div {
                            attr.``class`` "harvest-modal-grid"
                            harvestCard "harvest-map-img" "Map Extents" "Satellite background image capture" "PNG" DownloadMapImage
                            harvestCard "harvest-terrain-grid" "Terrain Grid" "Elevation contour grid data" "CSV" DownloadTerrainGrid
                        }
                    | _ ->
                        div {
                            attr.style "font-size: 12px; color: #64748b; padding: 20px; text-align: center; background: #f8fafc; border-radius: 8px; border: 1px dashed #cbd5e1; margin-top: 10px;"
                            text (I18n.t I18n.K.Drawer.HarvestEmpty)
                        }

                | _ ->
                    div {
                        attr.style "font-size: 12px; color: #64748b; padding: 20px; text-align: center; background: #f8fafc; border-radius: 8px; border: 1px dashed #cbd5e1; margin-top: 10px;"
                        text (I18n.t I18n.K.Drawer.NoExports)
                    }
            }
        }

let viewLangModal (model: Model) (dispatch: Message -> unit) =
    match model.ShowLangModal with
    | false -> empty()
    | true ->
        div {
            attr.style "position: fixed; top: 0; left: 0; right: 0; bottom: 0; z-index: 10000; display: flex; align-items: center; justify-content: center;"
            div {
                attr.style "position: absolute; top: 0; left: 0; right: 0; bottom: 0; background: rgba(0,0,0,0.45);"
                on.click (fun _ -> dispatch CloseLangModal)
            }
            div {
                attr.style "position: relative; background: #fff; width: 92%; max-width: 360px; border-radius: 10px; padding: 16px 18px; display: flex; flex-direction: column; gap: 10px; box-shadow: 0 10px 30px rgba(0,0,0,0.25);"
                div {
                    attr.style "display: flex; justify-content: space-between; align-items: center;"
                    span { attr.style "font-weight: 600; font-size: 0.95rem; color: #1e293b;"; text (I18n.t I18n.K.Meta.LangTitle) }
                    button {
                        attr.``class`` "hywe-btn"
                        attr.style "padding: 2px 6px; font-size: 0.95rem;"
                        on.click (fun _ -> dispatch CloseLangModal)
                        text "×"
                    }
                }
                p {
                    attr.style "margin: 0; font-size: 0.78rem; color: #64748b; line-height: 1.4;"
                    text "Enter any language name or BCP-47 code (e.g. Marathi, Dutch, ja, pt, ko, ar, zh)."
                }
                input {
                    attr.``class`` "hywe-input"
                    attr.style "width: 100%; box-sizing: border-box;"
                    attr.placeholder "e.g. Marathi, ja, pt, nl, ko..."
                    attr.value model.CustomLangInput
                    on.input (fun e -> dispatch (SetCustomLangInput (unbox<string> e.Value)))
                    on.keydown (fun e -> if e.Key = "Enter" then dispatch ApplyCustomLang)
                }
                match model.CustomLangError with
                | Some err ->
                    div {
                        attr.style "font-size: 0.76rem; color: #dc2626; line-height: 1.35;"
                        text err
                    }
                | None -> ()
                if not model.AvailableLangPrompts.IsEmpty then
                    div {
                        attr.style "display: flex; flex-wrap: wrap; gap: 5px; max-height: 92px; overflow-y: auto;"
                        for loc in model.AvailableLangPrompts do
                            button {
                                attr.``class`` "hywe-btn"
                                attr.style "font-size: 0.72rem; padding: 2px 7px; border-radius: 10px; background: #f8fafc; border: 1px solid #e2e8f0; color: #334155;"
                                on.click (fun _ -> dispatch (CustomLangValidated (Ok loc)))
                                text $"{loc.ShortLabel} · {loc.NativeName}"
                            }
                    }
                div {
                    attr.style "display: flex; justify-content: flex-end; gap: 8px; margin-top: 4px;"
                    button {
                        attr.``class`` "hywe-btn"
                        on.click (fun _ -> dispatch CloseLangModal)
                        text (I18n.t I18n.K.Common.Cancel)
                    }
                    button {
                        attr.``class`` "hywe-btn active"
                        on.click (fun _ -> dispatch ApplyCustomLang)
                        text "Apply"
                    }
                }
            }
        }

let viewLangUnsupportedModal (model: Model) (dispatch: Message -> unit) =
    match model.ShowLangUnsupportedModal with
    | false -> empty()
    | true ->
        div {
            attr.style "position: fixed; top: 0; left: 0; right: 0; bottom: 0; z-index: 10000; display: flex; align-items: center; justify-content: center;"
            div {
                attr.style "position: absolute; top: 0; left: 0; right: 0; bottom: 0; background: rgba(0,0,0,0.45);"
                on.click (fun _ -> dispatch CloseLangUnsupportedModal)
            }
            div {
                attr.style "position: relative; background: #fff; width: 92%; max-width: 380px; border-radius: 10px; padding: 16px 18px; display: flex; flex-direction: column; gap: 10px; box-shadow: 0 10px 30px rgba(0,0,0,0.25);"
                div {
                    attr.style "display: flex; justify-content: space-between; align-items: center;"
                    span { attr.style "font-weight: 600; font-size: 0.95rem; color: #1e293b;"; text "Translation Unavailable" }
                    button {
                        attr.``class`` "hywe-btn"
                        attr.style "padding: 2px 6px; font-size: 0.95rem;"
                        on.click (fun _ -> dispatch CloseLangUnsupportedModal)
                        text "×"
                    }
                }
                p {
                    attr.style "margin: 0; font-size: 0.8rem; color: #475569; line-height: 1.45;"
                    text "Live translation could not be loaded right now (you may be offline, or the translation service is temporarily busy)."
                }
                p {
                    attr.style "margin: 0; font-size: 0.78rem; color: #64748b; line-height: 1.45;"
                    text "HYWE will continue in English. You can try switching languages again shortly."
                }
                div {
                    attr.style "display: flex; justify-content: flex-end; gap: 8px; margin-top: 4px;"
                    button {
                        attr.``class`` "hywe-btn active"
                        on.click (fun _ -> dispatch CloseLangUnsupportedModal)
                        text "OK"
                    }
                }
            }
        }
