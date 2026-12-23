module Main

open Microsoft.AspNetCore.Components
open Microsoft.JSInterop
open Elmish
open Bolero
open Bolero.Html
open ModelTypes
open Overlays
open AppState
open Hywe.Web

type MyApp() =
    inherit ProgramComponent<Model, Message>()

    let mutable _dotnetRef: DotNetObjectReference<MyApp> option = None

    [<Inject>]
    member val JSRuntime: IJSRuntime = Unchecked.defaultof<_> with get, set

    [<JSInvokable>]
    member this.HandleUndo() = this.Dispatch Undo

    [<JSInvokable>]
    member this.HandleRedo() = this.Dispatch Redo

    [<JSInvokable>]
    member this.HandleStartHyweave() = this.Dispatch StartHyweave

    [<JSInvokable>]
    member this.HandleHashChange(rawHash: string) =
        let (content, panel, isFromUrl) = FileManager.resolveHashChange rawHash
        this.Dispatch (LoadState (content, panel, isFromUrl))

    [<JSInvokable>]
    member this.SetInstallPromptAvailable(available: bool) = this.Dispatch (SetInstallPromptAvailable available)

    [<JSInvokable>]
    member this.SetPrivacyAlert(show: bool) = this.Dispatch (SetPrivacyAlert show)

    [<JSInvokable>]
    member this.SetIsStandalone(isS: bool) = this.Dispatch (SetIsStandalone isS)

    [<JSInvokable>]
    member this.UpdateMapDimensions(w: float, h: float) =
        this.Dispatch (PolygonEditorMsg (UpdateLogicalDimensions (w, h)))

    [<JSInvokable>]
    member this.ReceiveMapTopography(w: float, h: float, rawJson: string) =
        this.Dispatch (PolygonEditorMsg (MapTopographyReceived (w, h, rawJson)))

    override this.OnAfterRenderAsync(firstRender) =
        let t = base.OnAfterRenderAsync(firstRender)
        match firstRender with
        | true ->
            let ref = DotNetObjectReference.Create(this)
            _dotnetRef <- Some ref
            this.JSRuntime.InvokeVoidAsync("registerUndoRedo", ref).AsTask() |> ignore
            this.JSRuntime.InvokeVoidAsync("registerPwaInstall", ref).AsTask() |> ignore
            this.JSRuntime.InvokeVoidAsync("registerHashChange", ref).AsTask() |> ignore
            this.JSRuntime.InvokeVoidAsync("Hymap.registerInterop", ref).AsTask() |> ignore
        | false -> ()
        t

    interface System.IDisposable with
        member _.Dispose() =
            _dotnetRef |> Option.iter (fun r -> r.Dispose())

    override this.OnInitialized() =
        base.OnInitialized()

    override this.Program =
        Program.mkProgram
            (fun _ -> initModel, Cmd.batch [
                Cmd.OfAsync.perform (fun () -> FileManager.resolveStartupState this.JSRuntime) () (fun (res, panel, isFromUrl) -> 
                        LoadState (res, panel, isFromUrl))
                Cmd.OfAsync.perform (fun () -> async {
                    try
                        let! author = this.JSRuntime.InvokeAsync<string>("localStorage.getItem", "hywe_author").AsTask() |> Async.AwaitTask
                        return author
                    with _ -> return ""
                }) () (fun author -> AuthorCachedLoaded author)
                Cmd.OfAsync.perform (fun () -> async {
                    try
                        let! title = this.JSRuntime.InvokeAsync<string>("localStorage.getItem", "hywe_title").AsTask() |> Async.AwaitTask
                        return title
                    with _ -> return ""
                }) () (fun title -> TitleCachedLoaded title)
                Cmd.OfAsync.perform (fun () -> async {
                    try
                        let! cAuthor = this.JSRuntime.InvokeAsync<string>("localStorage.getItem", "hywe_community_author").AsTask() |> Async.AwaitTask
                        return cAuthor
                    with _ -> return ""
                }) () (fun cAuthor -> CommunityAuthorCachedLoaded cAuthor)
                Cmd.OfAsync.perform (fun () -> async {
                    try
                        let! enTitle = this.JSRuntime.InvokeAsync<string>("localStorage.getItem", "hywe_title_en").AsTask() |> Async.AwaitTask
                        let! enAuthor = this.JSRuntime.InvokeAsync<string>("localStorage.getItem", "hywe_author_en").AsTask() |> Async.AwaitTask
                        return (if isNull enTitle then "" else enTitle), (if isNull enAuthor then "" else enAuthor)
                    with _ -> return "", ""
                }) () EnBaselineCachedLoaded
                Cmd.OfAsync.perform (fun () -> async {
                    try
                        let! lang = this.JSRuntime.InvokeAsync<string>("eval", "localStorage.getItem('hywe_lang') || ((navigator.languages && navigator.languages[0]) || navigator.language || 'en').split('-')[0].toLowerCase()").AsTask() |> Async.AwaitTask
                        return lang
                    with _ -> return "en"
                }) () (fun lang ->
                    if System.String.IsNullOrWhiteSpace lang || lang.Trim().ToLowerInvariant() = "en" then NoOp
                    else InitStartupLanguage lang)
                Cmd.OfAsync.perform (fun () -> async {
                    try
                        let! isIn = this.JSRuntime.InvokeAsync<bool>("eval", "(() => { try { const ls = (navigator.languages && navigator.languages.length ? navigator.languages : [navigator.language || '']).map(s => String(s).toLowerCase()); const inLang = ls.some(l => l.endsWith('-in') || /^(hi|kn|ta|te|ml|mr|bn|gu|pa)(-|$)/.test(l)); const tz = (Intl.DateTimeFormat().resolvedOptions().timeZone || '').toLowerCase(); return inLang || tz === 'asia/kolkata' || tz === 'asia/calcutta'; } catch (_) { return false; } })()").AsTask() |> Async.AwaitTask
                        return isIn
                    with _ -> return false
                }) () SetIsIndianLocale
                Cmd.OfAsync.perform (fun () -> async { updateMetadata this.JSRuntime; return () }) () (fun _ -> NoOp)
            ])
            (fun msg model -> update this.JSRuntime msg model)
            (fun model dispatch -> 
                concat {
                    Shell.siteHeader model dispatch
                    div {
                        attr.id "page-content"
                        attr.``class`` "fade-container fade-in"
                        attr.dir (if (I18n.getLocaleInfo model.Language).IsRtl then "rtl" else "ltr")

                        div {
                            attr.id "main"
                            attr.``class`` "fade-in"
                            attr.style "display: block; opacity: 1;"

                            PanelViews.view model dispatch this.JSRuntime
                            viewGalleryModal model dispatch
                            viewAboutModal model dispatch
                            viewHarvestModal model dispatch
                        }

                        match model.ShowPrivacyAlert with
                        | true ->
                            div {
                                attr.style "position: fixed; top: 80px; left: 50%; transform: translateX(-50%); z-index: 5000; background: #363636; color: white; padding: 15px 18px; border-radius: 6px; box-shadow: 0 8px 24px rgba(0,0,0,0.3); font-size: 13px; max-width: 260px; display: flex; flex-direction: column; gap: 10px; border: 1px solid rgba(255,255,255,0.1); animation: fadeIn 0.3s ease-out;"
                                div {
                                    attr.style "font-weight: 500; display: flex; align-items: center; gap: 8px;"
                                    rawHtml """<svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="#f0ad4e" stroke-width="2.5" stroke-linecap="round" stroke-linejoin="round"><path d="M10.29 3.86L1.82 18a2 2 0 0 0 1.71 3h16.94a2 2 0 0 0 1.71-3L13.71 3.86a2 2 0 0 0-3.42 0z"></path><line x1="12" y1="9" x2="12" y2="13"></line><line x1="12" y1="17" x2="12" y2="17.01"></line></svg>"""
                                    span { attr.style "font-size: 11px; letter-spacing: 0.5px; text-transform: uppercase;"; text "Persistence" }
                                }
                                div {
                                    attr.style "opacity: 0.7; line-height: 1.4; font-size: 11px;"
                                    text "Privacy browsers may clear local work. Install as an app to ensure data is saved."
                                }
                                div {
                                    attr.style "display: flex; flex-direction: column; gap: 6px; margin-top: 4px;"
                                    match model.InstallPromptAvailable with
                                    | true ->
                                        button {
                                            attr.``class`` "hywe-btn"
                                            attr.style "width: 100%; font-size: 10px; font-weight: 600;"
                                            on.click (fun _ -> dispatch InstallRequested)
                                            text (I18n.t I18n.K.Common.Install)
                                        }
                                    | false -> empty()
                                    button {
                                        attr.``class`` "hywe-btn"
                                        attr.style "width: 100%; color: white; opacity: 0.5; font-size: 10px;"
                                        on.click (fun _ -> dispatch (SetPrivacyAlert false))
                                        text (I18n.t I18n.K.Common.Dismiss)
                                    }
                                }
                            }
                        | false -> empty()

                        Shell.siteFooter dispatch
                    }
                }
            )
