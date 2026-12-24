module Shell

open Bolero.Html
open ModelTypes
open Hywe.Web

/// The top navigation header with branding
let siteHeader (model: Model) (dispatch: Message -> unit) =
    concat {
        if model.ShowLangDropdown then
            div {
                attr.style "position: fixed; inset: 0; z-index: 9499; background: transparent;"
                on.click (fun _ -> dispatch CloseLangDropdown)
            }
        header {
            attr.``class`` "site-header"
            div {
                img {
                    attr.src "images/icon-32x32.png"
                    attr.width "30"
                    attr.height "30"
                    attr.alt "HYWE logo"
                }
            }
            div { attr.``class`` "title"; text "H Y W E" }
            div {
                attr.``class`` "logo-acronym"
                attr.style "margin-left: -25px;"
                img {
                    attr.src "images/hyweLogoAcronym.png"
                    attr.width "200"
                    attr.height "45"
                    attr.alt "HYWE acronym"
                }
            }
            if model.ActivePanel <> HomePanel then
                div {
                    attr.style "position: absolute; right: 10px; top: 50%; transform: translateY(-50%); z-index: 1001; display: flex; align-items: center; gap: 5px;"
                    if model.IsTranslatingUi then
                        span {
                            attr.style "font-size: 9px; color: #cbd5e1; white-space: nowrap;"
                            text "…"
                        }
                    div {
                        attr.style "position: relative; display: flex; align-items: center;"
                        button {
                            attr.``type`` "button"
                            attr.``class`` "hywe-header-lang"
                            attr.title (I18n.t I18n.K.Meta.LangTitle)
                            on.click (fun _ -> dispatch ToggleLangDropdown)
                            span { text (I18n.getLocaleInfo model.Language).ShortLabel }
                            rawHtml """<svg width="9" height="9" viewBox="0 0 12 12" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round" style="margin-left: 3px; opacity: 0.8;"><polyline points="3 4.5 6 7.5 9 4.5"></polyline></svg>"""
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
                }
        }
    }


/// The site footer with social links and license
let siteFooter (dispatch: Message -> unit) =
    footer {
        attr.id "footer"
        attr.``class`` "fade-in"
        attr.style "flex-wrap: wrap; justify-content: center; display: flex; opacity: 1; transition: opacity 0.5s ease; flex-direction: column; align-items: center;"
        
        div {
            attr.style "display: flex; gap: 25px; padding: 20px;"
            a {
                attr.href "https://forms.gle/TnH8ghGYz3ugEfWg9"
                attr.target "_blank"
                attr.rel "noopener noreferrer"
                img { attr.width "20"; attr.height "20"; attr.src "images/message.svg"; attr.alt "Email"; attr.style "display: block;" }
            }
            a {
                attr.href "https://linkedin.hywe.in"
                attr.target "_blank"
                img { attr.width "20"; attr.height "20"; attr.src "images/linkedin.svg"; attr.alt "LinkedIn"; attr.style "display: block;" }
            }
            a {
                attr.href "https://x.com/_hywe_"
                attr.target "_blank"
                attr.rel "noopener noreferrer"
                img { attr.width "20"; attr.height "20"; attr.src "images/X.svg"; attr.alt "X (Twitter)"; attr.style "display: block;" }
            }
            a {
                attr.href "https://repo.hywe.in"
                attr.target "_blank"
                img { attr.width "20"; attr.height "20"; attr.src "images/github.svg"; attr.alt "GitHub"; attr.style "display: block;" }
            }
            a {
                attr.href "https://data.hywe.in"
                attr.target "_blank"
                img { attr.width "20"; attr.height "20"; attr.src "images/hugging-face.svg"; attr.alt "HuggingFace"; attr.style "display: block;" }
            }
        }
        div {
            attr.``class`` "license-footer"
            text "© 2022–2026 "
            a {
                attr.href "https://orcid.org/0009-0000-2438-7308"
                attr.target "_blank"
                attr.rel "noopener noreferrer"
                text "Vikram Subbaiah"
            }
            text (I18n.t I18n.K.Footer.ReleasedUnder)
            a {
                attr.href "https://github.com/vykrum/Hywe/blob/394fddf8edb5c43f594d008c0c876e092f4d38cf/LICENSE#L11"
                attr.target "_blank"
                text (I18n.t I18n.K.Footer.MitLicense)
            }
            text " · "
            a {
                attr.style "cursor: pointer; text-decoration: underline;"
                on.click (fun _ -> dispatch ToggleAboutModal)
                text (I18n.t I18n.K.Footer.AboutHywe)
            }
        }
    }
