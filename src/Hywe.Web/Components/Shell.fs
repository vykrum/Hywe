module Shell

open Bolero.Html
open ModelTypes
open Hywe.Web

/// The top navigation header with branding
let siteHeader (model: Model) (dispatch: Message -> unit) =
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
            attr.style "margin-left: -18px;"
            img {
                attr.src "images/hyweLogoAcronym.png"
                attr.width "200"
                attr.height "45"
                attr.alt "HYWE acronym"
            }
        }
        div {
            attr.style "position: absolute; right: 10px; top: 50%; transform: translateY(-50%); z-index: 1001; display: flex; align-items: center; gap: 5px;"
            if model.IsTranslatingUi then
                span {
                    attr.style "font-size: 9px; color: #cbd5e1; white-space: nowrap;"
                    text "…"
                }
            select {
                attr.key (if model.ShowLangModal then "lang-modal" else $"lang-{model.Language}-{model.CustomLocales.Length}")
                attr.style "font-size: 9.5px; font-weight: 400; padding: 0 3px; height: 20px; width: auto; min-width: 0; border-radius: 4px; color: #e2e8f0; background: var(--color-primary, #363636); border: none; outline: none; cursor: pointer; flex-shrink: 0;"
                attr.title (I18n.t I18n.K.Meta.LangTitle)
                attr.value model.Language
                on.pointerdown (fun _ -> dispatch CheckLangSupport)
                on.change (fun e -> dispatch (SetLanguage (unbox<string> e.Value)))
                for loc in I18n.primaryLocales @ model.CustomLocales do
                    option {
                        attr.value loc.Code
                        attr.title loc.NativeName
                        text loc.ShortLabel
                    }
                option {
                    attr.value "__other__"
                    attr.title (I18n.t I18n.K.Meta.LoadMoreLangs)
                    text "+"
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
