module Home

open System
open Bolero.Html
open ModelTypes
open Hywe.Web

let private iconSparkle =
    svg {
        "viewBox" => "0 0 24 24"
        attr.style "width: 15px; height: 15px; fill: none; stroke: currentColor; stroke-width: 1.6; stroke-linecap: round; stroke-linejoin: round;"
        elt "path" { "d" => "M12 2L14.5 9.5L22 12L14.5 14.5L12 22L9.5 14.5L2 12L9.5 9.5Z" }
    }

let private iconMic =
    svg {
        "viewBox" => "0 0 24 24"
        attr.style "width: 15px; height: 15px; fill: none; stroke: currentColor; stroke-width: 1.6; stroke-linecap: round; stroke-linejoin: round;"
        elt "path" { "d" => "M12 2a3 3 0 0 1 3 3v7a3 3 0 0 1-6 0V5a3 3 0 0 1 3-3z M19 10v2a7 7 0 0 1-14 0v-2 M12 19v3 M8 22h8" }
    }

let private iconSend =
    svg {
        "viewBox" => "0 0 24 24"
        attr.style "width: 14px; height: 14px; fill: none; stroke: currentColor; stroke-width: 2; stroke-linecap: round; stroke-linejoin: round;"
        elt "path" { "d" => "M12 19V5 M5 12l7-7 7 7" }
    }

let private iconArrowRight =
    svg {
        "viewBox" => "0 0 24 24"
        attr.style "width: 14px; height: 14px; fill: none; stroke: currentColor; stroke-width: 1.8; stroke-linecap: round; stroke-linejoin: round;"
        elt "path" { "d" => "M5 12h14 M13 6l6 6-6 6" }
    }

let view (model: Model) (dispatch: Message -> unit) =
    let canSubmit = not model.IsGeneratingSyntax && not (String.IsNullOrWhiteSpace model.DescribePrompt)
    let placeholderText = "What would you like to weave?"

    let spaceStationPrompt = "How about generating a space station?"
    let samplePrompts = [
        "Generate a 2-story office with a busy lobby and retail downstairs, and quiet suites above."
        "Sketch out a 3-bedroom house on a 30m x 20m site boundary: a 20 sqm living room opening to a 14 sqm dining area, a 12 sqm kitchen with utility, a tucked-away study, and three bedrooms—each with its own closet and en-suite bath."
    ]

    div {
        attr.id "hywe-describe-panel"
        attr.style "display: flex; flex-direction: column; align-items: center; justify-content: center; min-height: calc(100vh - 210px); width: 100%; padding: 20px 14px; box-sizing: border-box;"

        div {
            attr.id "hywe-input-describe"
            attr.style "width: 100%; max-width: 480px; display: flex; flex-direction: column; align-items: stretch; box-sizing: border-box; gap: 14px;"

            div {
                attr.style "display: flex; flex-direction: column; align-items: center; text-align: center; gap: 4px; padding: 0 2px;"
                div {
                    attr.style "font-size: 1.05rem; font-weight: 700; color: var(--color-text-main, #333); letter-spacing: -0.01em;"
                    text "Weave spatial configurations with H Y W E"
                }
                div {
                    attr.style "font-size: 0.84rem; color: var(--color-text-muted, #666); line-height: 1.45;"
                    text "Explore architecture from relationships rather than geometry."
                }
            }

            // Main prompt box (soft surface, sparkle at top-left, guidance inside placeholder)
            div {
                attr.style "position: relative; display: flex; flex-direction: column; width: 100%; background: rgba(15, 23, 42, 0.03); border-radius: 14px;"
                div {
                    attr.style "position: absolute; left: 14px; top: 17px; color: #94a3b8; pointer-events: none; display: flex; align-items: center;"
                    iconSparkle
                }
                textarea {
                    attr.id "hywe-describe-input"
                    attr.style "min-height: 124px; width: 100%; border: none; outline: none; box-shadow: none; resize: none; background: transparent; font-family: var(--font-sans, inherit); font-size: 0.95rem; color: var(--color-text-main, #333); line-height: 1.5; padding: 14px 16px 6px 38px; box-sizing: border-box;"
                    attr.placeholder placeholderText
                    attr.value model.DescribePrompt
                    attr.disabled model.IsGeneratingSyntax
                    on.input (fun e -> dispatch (SetDescribePrompt (unbox<string> e.Value)))
                    on.keydown (fun e ->
                        if e.Key = "Enter" && (e.CtrlKey || e.MetaKey) && canSubmit then
                            dispatch SubmitBotPrompt)
                }

                // Action row: Language selector (left of mic), Mic, Generate
                div {
                    attr.style "display: flex; align-items: center; justify-content: flex-end; gap: 6px; padding: 4px 10px 10px 12px;"

                    div {
                        attr.style "position: relative; display: flex; align-items: center;"
                        button {
                            attr.id "home-lang-btn"
                            attr.``type`` "button"
                            attr.``class`` "hywe-btn"
                            attr.style "padding: 4px 7px; border: none; background: transparent; color: var(--color-text-muted, #666); font-size: 0.74rem; font-weight: 500; border-radius: 8px;"
                            attr.title (I18n.t I18n.K.Meta.LangTitle)
                            on.click (fun _ -> dispatch ToggleLangDropdown)
                            span { text (I18n.getLocaleInfo model.Language).ShortLabel }
                            rawHtml """<svg width="9" height="9" viewBox="0 0 12 12" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round" style="margin-left: 2px; opacity: 0.75;"><polyline points="3 4.5 6 7.5 9 4.5"></polyline></svg>"""
                        }
                        if model.ShowLangDropdown then
                            div {
                                attr.``class`` "hywe-header-lang-menu"
                                for loc in I18n.dropdownLocales model.IsIndianLocale model.CustomLocales do
                                    button {
                                        attr.``type`` "button"
                                        attr.``class`` (if loc.Code = model.Language then "hywe-header-lang-item active" else "hywe-header-lang-item")
                                        attr.title loc.NativeName
                                        on.click (fun _ -> dispatch (SetLanguage loc.Code))
                                        span { attr.style "font-weight: 500;"; text loc.ShortLabel }
                                        span { attr.style "opacity: 0.75; font-size: 10px;"; text loc.NativeName }
                                    }
                                button {
                                    attr.``type`` "button"
                                    attr.``class`` "hywe-header-lang-item hywe-header-lang-more"
                                    attr.title (I18n.t I18n.K.Meta.LoadMoreLangs)
                                    on.click (fun _ -> dispatch OpenLangModal)
                                    span { text "+" }
                                    span { attr.style "opacity: 0.75; font-size: 10px; overflow: hidden; text-overflow: ellipsis; white-space: nowrap;"; text (I18n.t I18n.K.Meta.LoadMoreLangs) }
                                }
                            }
                    }

                    button {
                        attr.id "describe-voice-btn"
                        attr.``type`` "button"
                        attr.``class`` (if model.IsDescribeRecording then "hywe-btn active-recording" else "hywe-btn")
                        attr.style "padding: 6px; border: none; background: transparent; border-radius: 999px;"
                        attr.title "Speak instruction or question"
                        attr.disabled (model.IsGeneratingSyntax || model.IsDescribeRecording)
                        on.click (fun _ -> dispatch BotVoiceCapture)
                        iconMic
                    }

                    button {
                        attr.id "hywe-hyweave"
                        attr.``type`` "button"
                        attr.``class`` "hywe-btn"
                        attr.style (sprintf "width: 30px; height: 30px; padding: 0; border: none; border-radius: 999px; background: %s; color: #ffffff; opacity: %s;"
                            (if canSubmit || model.IsGeneratingSyntax then "var(--color-primary, #363636)" else "#cbd5e1")
                            (if canSubmit || model.IsGeneratingSyntax then "1" else "0.7"))
                        attr.title (I18n.t I18n.K.Describe.Generate)
                        attr.disabled (not canSubmit)
                        on.click (fun _ -> dispatch SubmitBotPrompt)
                        if model.IsGeneratingSyntax then
                            span { attr.key "gen-spinner"; attr.``class`` "spinner" }
                        else
                            iconSend
                    }
                }
            }

            // Stacked full-width prompt bars (varying detail) + Continue previous session bar
            div {
                attr.style "display: flex; flex-direction: column; width: 100%; gap: 6px;"

                if model.HasSavedSession then
                    button {
                        attr.id "hywe-continue-session-btn"
                        attr.``type`` "button"
                        attr.``class`` "hywe-btn"
                        attr.style "width: 100%; justify-content: space-between; padding: 10px 14px; border-radius: 10px; font-size: 0.82rem; font-weight: 600; color: var(--color-text-main, #333); background: transparent; border: 1px solid #cbd5e1; white-space: normal; text-align: left;"
                        on.click (fun _ -> dispatch (SetActivePanel TreePanel))
                        span { text "Continue previous session" }
                        iconArrowRight
                    }

                button {
                    attr.``type`` "button"
                    attr.``class`` "hywe-btn"
                    attr.style "width: 100%; justify-content: flex-start; padding: 9px 14px; border-radius: 10px; font-size: 0.82rem; font-weight: 400; color: var(--color-text-muted, #666); background: transparent; border: 1px solid #e2e8f0; white-space: normal; text-align: left; line-height: 1.4;"
                    on.click (fun _ -> dispatch (ApplyGeneratedSyntax PageElements.beeyond))
                    text spaceStationPrompt
                }

                for promptText in samplePrompts do
                    button {
                        attr.``type`` "button"
                        attr.``class`` "hywe-btn"
                        attr.style "width: 100%; justify-content: flex-start; padding: 9px 14px; border-radius: 10px; font-size: 0.82rem; font-weight: 400; color: var(--color-text-muted, #666); background: transparent; border: 1px solid #e2e8f0; white-space: normal; text-align: left; line-height: 1.4;"
                        on.click (fun _ -> dispatch (SetDescribePrompt promptText))
                        text promptText
                    }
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
                            text (I18n.t I18n.K.Common.GeneratingSyntax)
                        }
                }
            else empty()

            match model.BotReply with
            | Some reply ->
                div {
                    attr.id "hywe-bot-reply"
                    attr.style "font-size: 0.82rem; padding: 8px 12px; border-radius: 10px; background: rgba(100,116,139,0.08); line-height: 1.45; white-space: pre-wrap;"
                    text reply
                }
            | None -> empty()

            match model.DescribeError with
            | Some err ->
                div {
                    attr.style "color: #d9534f; font-size: 0.84rem; padding: 4px 6px;"
                    text err
                }
            | None -> empty()
        }
    }
