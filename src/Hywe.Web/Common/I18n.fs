namespace Hywe.Web

open System
open System.Net.Http
open System.Text
open System.Text.Json
open System.Text.RegularExpressions
open Microsoft.JSInterop

/// <summary>
/// Metadata for a supported UI/voice locale.
/// </summary>
type LocaleInfo = {
    Code: string
    ShortLabel: string
    NativeName: string
    SpeechLang: string
    IsRtl: bool
}

/// <summary>
/// Lightweight, zero-bloat localization service with a single English Master catalog.
/// English reads directly from <c>masterStrings</c> (zero fetch); other locales lazy-load from <c>wwwroot/i18n/&lt;code&gt;.json</c>.
/// </summary>
module I18n =
    let primaryLocales : LocaleInfo list = [
        { Code = "en"; ShortLabel = "EN"; NativeName = "English";    SpeechLang = "en-US"; IsRtl = false }
        { Code = "es"; ShortLabel = "ES"; NativeName = "Español";    SpeechLang = "es-ES"; IsRtl = false }
        { Code = "fr"; ShortLabel = "FR"; NativeName = "Français";   SpeechLang = "fr-FR"; IsRtl = false }
        { Code = "de"; ShortLabel = "DE"; NativeName = "Deutsch";    SpeechLang = "de-DE"; IsRtl = false }
        { Code = "pt"; ShortLabel = "PT"; NativeName = "Português";  SpeechLang = "pt-PT"; IsRtl = false }
        { Code = "zh"; ShortLabel = "ZH"; NativeName = "中文";        SpeechLang = "zh-CN"; IsRtl = false }
        { Code = "ja"; ShortLabel = "JA"; NativeName = "日本語";      SpeechLang = "ja-JP"; IsRtl = false }
        { Code = "ar"; ShortLabel = "AR"; NativeName = "العربية";    SpeechLang = "ar-SA"; IsRtl = true }
    ]

    let indicLocales : LocaleInfo list = [
        { Code = "hi"; ShortLabel = "HI"; NativeName = "हिन्दी";      SpeechLang = "hi-IN"; IsRtl = false }
        { Code = "bn"; ShortLabel = "BN"; NativeName = "বাংলা";      SpeechLang = "bn-IN"; IsRtl = false }
        { Code = "mr"; ShortLabel = "MR"; NativeName = "मराठी";      SpeechLang = "mr-IN"; IsRtl = false }
        { Code = "te"; ShortLabel = "TE"; NativeName = "తెలుగు";     SpeechLang = "te-IN"; IsRtl = false }
        { Code = "ta"; ShortLabel = "TA"; NativeName = "தமிழ்";      SpeechLang = "ta-IN"; IsRtl = false }
        { Code = "gu"; ShortLabel = "GU"; NativeName = "ગુજરાતી";    SpeechLang = "gu-IN"; IsRtl = false }
        { Code = "kn"; ShortLabel = "KN"; NativeName = "ಕನ್ನಡ";      SpeechLang = "kn-IN"; IsRtl = false }
        { Code = "ml"; ShortLabel = "ML"; NativeName = "മലയാളം";    SpeechLang = "ml-IN"; IsRtl = false }
        { Code = "pa"; ShortLabel = "PA"; NativeName = "ਪੰਜਾਬੀ";     SpeechLang = "pa-IN"; IsRtl = false }
        { Code = "ur"; ShortLabel = "UR"; NativeName = "اردو";       SpeechLang = "ur-PK"; IsRtl = true }
    ]

    let extraLocales : LocaleInfo list = [
        { Code = "it"; ShortLabel = "IT"; NativeName = "Italiano";   SpeechLang = "it-IT"; IsRtl = false }
        { Code = "ko"; ShortLabel = "KO"; NativeName = "한국어";      SpeechLang = "ko-KR"; IsRtl = false }
    ]

    let supportedLocales : LocaleInfo list = primaryLocales @ indicLocales @ extraLocales

    let dropdownLocales (isIndian: bool) (customLocales: LocaleInfo list) : LocaleInfo list =
        let baseList = if isIndian then primaryLocales @ indicLocales else primaryLocales
        let extras = customLocales |> List.filter (fun c -> not (baseList |> List.exists (fun b -> b.Code = c.Code)))
        baseList @ extras

    /// Typed key constants grouped by UI area.
    module K =
        module Meta =
            let WeaveName = "meta.weaveName"
            let WovenBy = "meta.wovenBy"
            let LangTitle = "meta.langTitle"
            let LoadMoreLangs = "meta.loadMoreLangs"
        module Footer =
            let ReleasedUnder = "footer.releasedUnder"
            let MitLicense = "footer.mitLicense"
            let AboutHywe = "footer.aboutHywe"
        module Tab =
            let Program = "tab.program"
            let Boundary = "tab.boundary"
            let BoundaryBound = "tab.boundaryBound"
            let BoundaryUnbound = "tab.boundaryUnbound"
            let Layout = "tab.layout"
            let Analyze = "tab.analyze"
            let ThreeD = "tab.3d"
            let Batch = "tab.batch"
            let Teach = "tab.teach"
            let Report = "tab.report"
        module Levels =
            let Label = "levels.label"
        module Prop =
            let Child = "prop.child"
            let Delete = "prop.delete"
            let DeleteNest = "prop.deleteNest"
            let Elevate = "prop.elevate"
            let Nest = "prop.nest"
            let AddChildTitle = "prop.addChildTitle"
            let ElevateTitle = "prop.elevateTitle"
            let NestTitle = "prop.nestTitle"
        module Action =
            let Delete = "action.delete"
            let Elevate = "action.elevate"
            let Nest = "action.nest"
        module Hyweave =
            let Stop = "hyweave.stop"
            let Altered = "hyweave.altered"
            let Regenerate = "hyweave.regenerate"
        module Describe =
            let Placeholder = "describe.placeholder"
            let Generate = "describe.generate"
            let Generating = "describe.generating"
            let VoiceTitle = "describe.voiceTitle"
            let HomeTitle = "describe.homeTitle"
            let HomeSubtitle = "describe.homeSubtitle"
            let HomePlaceholder = "describe.homePlaceholder"
            let ContinueSession = "describe.continueSession"
            let SampleSpace = "describe.sampleSpace"
            let SampleOffice = "describe.sampleOffice"
            let SampleResidence = "describe.sampleResidence"
            let BotPlaceholder = "describe.botPlaceholder"
            let BotSendTitle = "describe.botSendTitle"
            let DownloadModelFmt = "describe.downloadModelFmt"
            let Listening = "describe.listening"
            let VoiceUnsupported = "describe.voiceUnsupported"
            let PromptRequired = "describe.promptRequired"
            let WeavingLayout = "describe.weavingLayout"
            let ResettingGraph = "describe.resettingGraph"
            let StartingTutorial = "describe.startingTutorial"
            let NoResponse = "describe.noResponse"
            let InvalidSyntax = "describe.invalidSyntax"
            let ParseError = "describe.parseError"
        module Batch =
            let RankBtn = "batch.rankBtn"
            let SortLabel = "batch.sortLabel"
            let SortSequence = "batch.sortSequence"
            let SortBestScore = "batch.sortBestScore"
            let Generating = "batch.generating"
            let Stop = "batch.stop"
            let Stopping = "batch.stopping"
        module Boundary =
            let Width = "boundary.width"
            let Height = "boundary.height"
            let Scale = "boundary.scale"
            let Site = "boundary.site"
            let Count = "boundary.count"
            let Base = "boundary.base"
            let Courts = "boundary.courts"
            let None = "boundary.none"
            let Boundary = "boundary.boundary"
            let Relative = "boundary.relative"
            let Absolute = "boundary.absolute"
            let Map = "boundary.map"
            let Off = "boundary.off"
            let Auto = "boundary.auto"
            let Undo = "boundary.undo"
            let Redo = "boundary.redo"
            let Guide = "boundary.guide"
            let Reset = "boundary.reset"
            let Lock = "boundary.lock"
            let Locked = "boundary.locked"
            let Close = "boundary.close"
            let MapWidthFmt = "boundary.mapWidthFmt"
        module Analyze =
            let AdjMatrix = "analyze.adjMatrix"
            let AreaMetrics = "analyze.areaMetrics"
            let Envelope = "analyze.envelope"
            let SpaceSyntax = "analyze.spaceSyntax"
            let Index = "analyze.index"
            let Label = "analyze.label"
            let Required = "analyze.required"
            let Achieved = "analyze.achieved"
            let Proportion = "analyze.proportion"
            let Total = "analyze.total"
            let Open = "analyze.open"
            let Solar = "analyze.solar"
            let TotalOpen = "analyze.totalOpen"
            let Depth = "analyze.depth"
            let Deg = "analyze.deg"
            let Integ = "analyze.integ"
            let Ctrl = "analyze.ctrl"
            let Btw = "analyze.btw"
            let MeanMax = "analyze.meanMax"
            let CsvTitle = "analyze.csvTitle"
            let DownloadCsv = "analyze.downloadCsv"
            let KpiCompact = "analyze.kpiCompact"
            let KpiExposed = "analyze.kpiExposed"
            let KpiHierarchy = "analyze.kpiHierarchy"
            let KpiAdjDelta = "analyze.kpiAdjDelta"
            let KpiAreaDelta = "analyze.kpiAreaDelta"
            let KpiSyntax = "analyze.kpiSyntax"
            let PropUnplaced = "analyze.propUnplaced"
            let PropCompact = "analyze.propCompact"
            let PropProportionate = "analyze.propProportionate"
            let PropElongated = "analyze.propElongated"
            let CompCompact = "analyze.compCompact"
            let CompBalanced = "analyze.compBalanced"
            let CompSprawled = "analyze.compSprawled"
            let OrientInternal = "analyze.orientInternal"
            let OrientExterior = "analyze.orientExterior"
            let OrientNorth = "analyze.orientNorth"
            let OrientEastWest = "analyze.orientEastWest"
            let OrientSouth = "analyze.orientSouth"
            let ExposedDescFmt = "analyze.exposedDescFmt"
            let TiersFmt = "analyze.tiersFmt"
            let Units = "analyze.units"
            let IntShort = "analyze.intShort"
            let SyntaxHubFmt = "analyze.syntaxHubFmt"
            let SyntaxMeanFmt = "analyze.syntaxMeanFmt"
            let CiSubFmt = "analyze.ciSubFmt"
            let HierarchySub = "analyze.hierarchySub"
            let AdjSubFmt = "analyze.adjSubFmt"
            let AreaSubFmt = "analyze.areaSubFmt"
        module Report =
            let Title = "report.title"
            let Subtitle = "report.subtitle"
            let CoverPage = "report.coverPage"
            let CoverLocked = "report.coverLocked"
            let CoverUnlocked = "report.coverUnlocked"
            let FlowChart = "report.flowChart"
            let BatchGrid = "report.batchGrid"
            let Variations = "report.variations"
            let FilterShow = "report.filterShow"
            let FilterHide = "report.filterHide"
            let SortSeq = "report.sortSeq"
            let SortRank = "report.sortRank"
            let Generate = "report.generate"
            let Generating = "report.generating"
            let Compiling = "report.compiling"
            let ReadyFmt = "report.readyFmt"
            let MissingFmt = "report.missingFmt"
            let MissingAuthor = "report.missingAuthor"
            let MissingName3 = "report.missingName3"
            let MissingNameCountFmt = "report.missingNameCountFmt"
            let MissingNameChars = "report.missingNameChars"
            let NestFmt = "report.nestFmt"
            let LevelFmt = "report.levelFmt"
            let BatchOverview = "report.batchOverview"
            let PageFmt = "report.pageFmt"
            let WovenBy = "report.wovenBy"
            let Date = "report.date"
            let ReportTitleFmt = "report.reportTitleFmt"
            let ReqShort = "report.reqShort"
            let AchShort = "report.achShort"
            let PropShort = "report.propShort"
            let ElongShort = "report.elongShort"
            let TiersLabel = "report.tiersLabel"
            let SyntaxLabel = "report.syntaxLabel"
            let RankScoreFmt = "report.rankScoreFmt"
        module Teach =
            let DescPlaceholder = "teach.descPlaceholder"
            let HynteractNote = "teach.hynteractNote"
            let Title = "teach.title"
            let Intro = "teach.intro"
            let Level = "teach.level"
            let Levels = "teach.levels"
            let Node = "teach.node"
            let Nodes = "teach.nodes"
            let Typology = "teach.typology"
            let Scale = "teach.scale"
            let Flow = "teach.flow"
            let Ambience = "teach.ambience"
            let Stage = "teach.stage"
            let Thumbnail = "teach.thumbnail"
            let ThumbnailHint = "teach.thumbnailHint"
            let Commit = "teach.commit"
            let Committing = "teach.committing"
            let OptOther = "teach.opt.Other"
            let NarrativeTitle = "teach.narrativeTitle"
            let CustomHint = "teach.customHint"
            let UrlWarning = "teach.urlWarning"
            let ReadyHint = "teach.readyHint"
            let ReadyHintEmpty = "teach.readyHintEmpty"
            let StatsAllFmt = "teach.statsAllFmt"
            let StatsPartialFmt = "teach.statsPartialFmt"
            let MissingTypology = "teach.missingTypology"
            let SubmitSuccess = "teach.submitSuccess"
        module Drawer =
            let Presets = "drawer.presets"
            let Save = "drawer.save"
            let Load = "drawer.load"
            let Share = "drawer.share"
            let Copied = "drawer.copied"
            let Reset = "drawer.reset"
            let PresetSimple = "drawer.presetSimple"
            let PresetBranch = "drawer.presetBranch"
            let PresetStack = "drawer.presetStack"
            let PresetNest = "drawer.presetNest"
            let Harvest = "drawer.harvest"
            let Gallery = "drawer.gallery"
            let WaggleExchange = "drawer.waggleExchange"
            let CoordsWindow = "drawer.coordsWindow"
            let CoordsDesc = "drawer.coordsDesc"
            let HarvestEmpty = "drawer.harvestEmpty"
            let NoExports = "drawer.noExports"
        module Node =
            let ChildBadge = "node.childBadge"
            let RootBadge = "node.rootBadge"
            let LabelField = "node.labelField"
            let AreaField = "node.areaField"
        module ThreeD =
            let AllLevels = "threed.allLevels"
            let FocusFmt = "threed.focusFmt"
        module Common =
            let All = "common.all"
            let None = "common.none"
            let Cancel = "common.cancel"
            let Close = "common.close"
            let Boundary = "common.boundary"
            let Hierarchy = "common.hierarchy"
            let BaseUnavailable = "common.baseUnavailable"
            let GeneratingSyntax = "common.generatingSyntax"
            let Install = "common.install"
            let Dismiss = "common.dismiss"
            let Featured = "common.featured"
            let LoadArrow = "common.loadArrow"
            let GalleryLoading = "common.galleryLoading"
            let GallerySyncing = "common.gallerySyncing"
            let GalleryNoMatch = "common.galleryNoMatch"
        module Tutorial =
            let Skip = "tutorial.skip"
            let Pause = "tutorial.pause"
            let Auto = "tutorial.auto"
            let Back = "tutorial.back"
            let StartDesigning = "tutorial.startDesigning"
            let Next = "tutorial.next"
            let StepFmt = "tutorial.stepFmt"
            let NextPrefixFmt = "tutorial.nextPrefixFmt"
            let JumpStepFmt = "tutorial.jumpStepFmt"
            let Basic = "tutorial.basic"
            let Hierarchy = "tutorial.hierarchy"
            let Levels = "tutorial.levels"
            let Nests = "tutorial.nests"
        module Gallery =
            let ByFmt = "gallery.byFmt"
            let Anonymous = "gallery.anonymous"
            let Untitled = "gallery.untitled"
            let JustNow = "gallery.justNow"
            let MinAgoFmt = "gallery.minAgoFmt"
            let HourAgoFmt = "gallery.hourAgoFmt"
            let DayAgoFmt = "gallery.dayAgoFmt"
            let SearchPlaceholder = "gallery.searchPlaceholder"
        module Confirm =
            let ResetLayoutTitle = "confirm.resetLayoutTitle"
            let LoadPresetFmt = "confirm.loadPresetFmt"
            let LoadGalleryFmt = "confirm.loadGalleryFmt"
            let ReplaceWarning = "confirm.replaceWarning"
            let LoadBtn = "confirm.loadBtn"
            let ResetBtn = "confirm.resetBtn"
            let SwitchViewTitle = "confirm.switchViewTitle"
            let SwitchViewMsg = "confirm.switchViewMsg"
            let SwitchBtn = "confirm.switchBtn"
            let ResetBoundaryTitle = "confirm.resetBoundaryTitle"
            let ResetBoundaryMsg1 = "confirm.resetBoundaryMsg1"
            let ResetBoundaryMsg2 = "confirm.resetBoundaryMsg2"
            let ReplaceLayoutTitle = "confirm.replaceLayoutTitle"
            let ReplaceLayoutMsg1 = "confirm.replaceLayoutMsg1"
            let ReplaceLayoutMsg2 = "confirm.replaceLayoutMsg2"
            let ReplaceBtn = "confirm.replaceBtn"

    /// Canonical English master catalog (single source of truth for keys & placeholders).
    let masterStrings : Map<string, string> = Map [
        K.Meta.WeaveName, "Weave name..."
        K.Meta.WovenBy, "Woven by..."
        K.Meta.LangTitle, "Interface & voice language"
        K.Meta.LoadMoreLangs, "+ Load more languages..."
        K.Footer.ReleasedUnder, " · Released under the "
        K.Footer.MitLicense, "MIT License"
        K.Footer.AboutHywe, "About HYWE"
        K.Tab.Program, "Program"
        K.Tab.Boundary, "Boundary"
        K.Tab.BoundaryBound, "Boundary (Bound)"
        K.Tab.BoundaryUnbound, "Boundary (Unbound)"
        K.Tab.Layout, "Layout"
        K.Tab.Analyze, "Analyze"
        K.Tab.ThreeD, "3D"
        K.Tab.Batch, "Batch"
        K.Tab.Teach, "Teach"
        K.Tab.Report, "Report"
        K.Levels.Label, "LEVELS:"
        K.Prop.Child, "Child"
        K.Prop.Delete, "Delete"
        K.Prop.DeleteNest, "Delete Nest"
        K.Prop.Elevate, "Elevate"
        K.Prop.Nest, "Nest"
        K.Prop.AddChildTitle, "Add Child"
        K.Prop.ElevateTitle, "Elevate Node"
        K.Prop.NestTitle, "Nest Node"
        K.Action.Delete, "DELETE"
        K.Action.Elevate, "ELEVATE"
        K.Action.Nest, "NEST"
        K.Hyweave.Stop, "Stop"
        K.Hyweave.Altered, "input altered"
        K.Hyweave.Regenerate, "to regenerate"
        K.Describe.Placeholder, "Describe your layout (vague or detailed)... e.g., 'Cozy 2-bedroom house with a central courtyard' or 'L0: Living 20 leading to Kitchen 12 and Entry 8'"
        K.Describe.Generate, "G E N E R A T E"
        K.Describe.Generating, "G E N E R A T I N G . . ."
        K.Describe.VoiceTitle, "Dictate layout description"
        K.Describe.HomeTitle, "Weave spatial configurations with H Y W E"
        K.Describe.HomeSubtitle, "Explore architecture from relationships rather than geometry."
        K.Describe.HomePlaceholder, "What would you like to weave?"
        K.Describe.ContinueSession, "Continue previous session"
        K.Describe.SampleSpace, "How about generating a space station?"
        K.Describe.SampleOffice, "Put together a 2-story office with a busy lobby and retail downstairs, and quiet suites above."
        K.Describe.SampleResidence, "Sketch out a 3-bedroom house on a 30m x 20m site boundary: a 20 sqm living room opening to a 14 sqm dining area, a 12 sqm kitchen with utility, a tucked-away study, and three bedrooms—each with its own closet and en-suite bath."
        K.Describe.BotPlaceholder, "Ask Hywe, edit graph (e.g. 'add bedroom 15'), or describe a layout..."
        K.Describe.BotSendTitle, "Run instruction or ask Hywe"
        K.Describe.DownloadModelFmt, "Downloading AI model to cache: {0}%"
        K.Describe.Listening, "Listening..."
        K.Describe.VoiceUnsupported, "Voice input is not supported in this browser."
        K.Describe.PromptRequired, "Please enter or speak an instruction or question first."
        K.Describe.WeavingLayout, "Weaving layout..."
        K.Describe.ResettingGraph, "Resetting graph..."
        K.Describe.StartingTutorial, "Starting tutorial..."
        K.Describe.NoResponse, "No response was returned."
        K.Describe.InvalidSyntax, "Generated syntax was invalid. Please try rephrasing."
        K.Describe.ParseError, "Generated syntax could not be parsed. Please try rephrasing."
        K.Batch.RankBtn, "Rank Configurations"
        K.Batch.SortLabel, "Sort:"
        K.Batch.SortSequence, "Sequence"
        K.Batch.SortBestScore, "Best Score"
        K.Batch.Generating, "Generating Configurations"
        K.Batch.Stop, "Stop"
        K.Batch.Stopping, "Stopping..."
        K.Boundary.Width, "Width:"
        K.Boundary.Height, "Height:"
        K.Boundary.Scale, "Scale:"
        K.Boundary.Site, "Site:"
        K.Boundary.Count, "Count:"
        K.Boundary.Base, "Base:"
        K.Boundary.Courts, "Courts:"
        K.Boundary.None, "None"
        K.Boundary.Boundary, "Boundary"
        K.Boundary.Relative, "Relative"
        K.Boundary.Absolute, "Absolute"
        K.Boundary.Map, "Map"
        K.Boundary.Off, "Off"
        K.Boundary.Auto, "Auto"
        K.Boundary.Undo, "Undo"
        K.Boundary.Redo, "Redo"
        K.Boundary.Guide, "Boundary Guide"
        K.Boundary.Reset, "Reset Boundary"
        K.Boundary.Lock, "Lock"
        K.Boundary.Locked, "Locked"
        K.Boundary.Close, "Close"
        K.Boundary.MapWidthFmt, "Map Width: {0} meters"
        K.Analyze.AdjMatrix, "ADJACENCY MATRIX"
        K.Analyze.AreaMetrics, "AREA METRICS"
        K.Analyze.Envelope, "ENVELOPE ANALYSIS"
        K.Analyze.SpaceSyntax, "SPACE SYNTAX"
        K.Analyze.Index, "Index"
        K.Analyze.Label, "Label"
        K.Analyze.Required, "Required"
        K.Analyze.Achieved, "Achieved"
        K.Analyze.Proportion, "Proportion"
        K.Analyze.Total, "Total"
        K.Analyze.Open, "Open"
        K.Analyze.Solar, "Solar"
        K.Analyze.TotalOpen, "Total Open"
        K.Analyze.Depth, "Depth"
        K.Analyze.Deg, "Deg"
        K.Analyze.Integ, "Integ"
        K.Analyze.Ctrl, "Ctrl"
        K.Analyze.Btw, "Btw"
        K.Analyze.MeanMax, "Mean / Max"
        K.Analyze.CsvTitle, "HEXEL COORDINATES (CSV)"
        K.Analyze.DownloadCsv, "Download CSV"
        K.Analyze.KpiCompact, "Plan Compactness (I_comp)"
        K.Analyze.KpiExposed, "Exterior Access (E_ext)"
        K.Analyze.KpiHierarchy, "Circulation Hierarchy"
        K.Analyze.KpiAdjDelta, "Adjacency Delta (ΔJ)"
        K.Analyze.KpiAreaDelta, "Total Area Deviation (ΔA)"
        K.Analyze.KpiSyntax, "Space Syntax (Graph)"
        K.Analyze.PropUnplaced, "Unplaced"
        K.Analyze.PropCompact, "Compact"
        K.Analyze.PropProportionate, "Proportionate"
        K.Analyze.PropElongated, "Elongated"
        K.Analyze.CompCompact, "Compact"
        K.Analyze.CompBalanced, "Balanced"
        K.Analyze.CompSprawled, "Sprawled"
        K.Analyze.OrientInternal, "Internal"
        K.Analyze.OrientExterior, "Exterior"
        K.Analyze.OrientNorth, "North"
        K.Analyze.OrientEastWest, "East / West"
        K.Analyze.OrientSouth, "South"
        K.Analyze.ExposedDescFmt, "{0} of {1} spaces with perimeter contact"
        K.Analyze.TiersFmt, "{0} Tiers"
        K.Analyze.Units, "units"
        K.Analyze.IntShort, "Int"
        K.Analyze.SyntaxHubFmt, "Max depth {0} steps • Hub: {1} ({2:F2})"
        K.Analyze.SyntaxMeanFmt, "Max depth {0} steps • Mean depth {1:F1}"
        K.Analyze.CiSubFmt, "CI: {0:F3} • Envelope efficiency"
        K.Analyze.HierarchySub, "Spatial depth from arrival to private core"
        K.Analyze.AdjSubFmt, "{0} shared / {1} total graph edges"
        K.Analyze.AreaSubFmt, "Achieved {0:F0} vs required {1:F0}"
        K.Report.Title, "Report Generation"
        K.Report.Subtitle, "Consolidates all generated configurations in a single compilation."
        K.Report.CoverPage, "Cover Page"
        K.Report.CoverLocked, "(3D view locked: will be included in cover page)"
        K.Report.CoverUnlocked, "Please lock 3D view for inclusion in cover page"
        K.Report.FlowChart, "Flow Chart"
        K.Report.BatchGrid, "Batch Overview (Grid)"
        K.Report.Variations, "Individual Variations"
        K.Report.FilterShow, "Filter variations"
        K.Report.FilterHide, "Hide filters"
        K.Report.SortSeq, "Sort: Seq"
        K.Report.SortRank, "Sort: Rank"
        K.Report.Generate, "Generate Report (PDF)"
        K.Report.Generating, "Generating..."
        K.Report.Compiling, "Processing layouts and compiling report..."
        K.Report.ReadyFmt, "Report ready — {0} pages"
        K.Report.MissingFmt, "Missing: {0}"
        K.Report.MissingAuthor, "Woven by"
        K.Report.MissingName3, "Descriptive multi-word weave name"
        K.Report.MissingNameCountFmt, "Descriptive multi-word weave name"
        K.Report.MissingNameChars, "Descriptive multi-word weave name"
        K.Report.NestFmt, "Nest {0}"
        K.Report.LevelFmt, "Level {0}"
        K.Report.BatchOverview, "Batch Overview"
        K.Report.PageFmt, "Page {0}"
        K.Report.WovenBy, "Woven by"
        K.Report.Date, "Date"
        K.Report.ReportTitleFmt, "{0} Report"
        K.Report.ReqShort, "Req"
        K.Report.AchShort, "Ach"
        K.Report.PropShort, "Prop."
        K.Report.ElongShort, "Elong."
        K.Report.TiersLabel, "Tiers:"
        K.Report.SyntaxLabel, "Syntax:"
        K.Report.RankScoreFmt, "Rank #{0} / {1} · Score {2:F1}"
        K.Teach.DescPlaceholder, "Describe your design nuances, circulation logic, or spatial atmosphere in your own words (or use voice capture to dictate)..."
        K.Teach.HynteractNote, "Note: Non-English submissions are translated to English (with original description and language preserved for review)."
        K.Teach.Title, "Teach HYWE"
        K.Teach.Intro, "Contribute an architectural exploration to the HYWE Spatial Dataset. Each contribution records design intent alongside its structured relational representation and deterministic spatial configurations."
        K.Teach.Level, "Level"
        K.Teach.Levels, "Levels"
        K.Teach.Node, "Node"
        K.Teach.Nodes, "Nodes"
        K.Teach.Typology, "Typology*"
        K.Teach.Scale, "Scale"
        K.Teach.Flow, "Flow"
        K.Teach.Ambience, "Ambience"
        K.Teach.Stage, "Stage"
        K.Teach.Thumbnail, "Thumbnail"
        K.Teach.ThumbnailHint, "Matches 60×60 gallery card"
        K.Teach.Commit, "Commit to Dataset"
        K.Teach.Committing, "Committing..."
        "teach.opt.Residential", "Residential"
        "teach.opt.Commercial", "Commercial"
        "teach.opt.Institutional", "Institutional"
        "teach.opt.Layout", "Layout"
        "teach.opt.Building", "Building"
        "teach.opt.Masterplan", "Masterplan"
        "teach.opt.Sequential", "Sequential"
        "teach.opt.Radial", "Radial"
        "teach.opt.Hierarchical", "Hierarchical"
        "teach.opt.Organic", "Organic"
        "teach.opt.Structured", "Structured"
        "teach.opt.Intimate", "Intimate"
        "teach.opt.Ideation", "Ideation"
        "teach.opt.Zoning", "Zoning"
        "teach.opt.Massing", "Massing"
        K.Teach.OptOther, "Other..."
        K.Teach.NarrativeTitle, "Architectural Intent & Spatial Narrative"
        K.Teach.CustomHint, "Leave blank to record as N/A, or enter your custom classification."
        K.Teach.UrlWarning, "⚠ External URLs and links are prohibited in dataset submissions."
        K.Teach.ReadyHint, "Ready to commit. Your spatial narrative will be paired with the structural breakdown."
        K.Teach.ReadyHintEmpty, "Ready to commit. Sharing your spatial insights above greatly enriches the dataset."
        K.Teach.StatsAllFmt, "⚡ All {0} spatial configurations explored & ready (24 variations × {1} {2})"
        K.Teach.StatsPartialFmt, "⚙ {0}/{1} spatial configurations explored (24 variations × {2} {3}), remaining will compute on commit"
        K.Teach.MissingTypology, "Typology"
        K.Teach.SubmitSuccess, "✓ Spatial intent successfully submitted for review."
        K.Drawer.Presets, "Presets"
        K.Drawer.Save, "Save"
        K.Drawer.Load, "Load"
        K.Drawer.Share, "Share"
        K.Drawer.Copied, "Copied"
        K.Drawer.Reset, "Reset"
        K.Drawer.PresetSimple, "Simple"
        K.Drawer.PresetBranch, "Branch"
        K.Drawer.PresetStack, "Stack"
        K.Drawer.PresetNest, "Nest"
        K.Drawer.Harvest, "Harvest"
        K.Drawer.Gallery, "Gallery"
        K.Drawer.WaggleExchange, "Waggle Exchange"
        K.Drawer.CoordsWindow, "Coordinates Inspector Window"
        K.Drawer.CoordsDesc, "Open or close the on-screen live coordinate inspector."
        K.Drawer.HarvestEmpty, "Lock map in boundary editor or generate layout to harvest site and terrain data."
        K.Drawer.NoExports, "No exportable outputs on the current screen. Switch to Tree, Layout, 3D, Variations, or Analysis to export drawings and datasets."
        K.Node.ChildBadge, "↳ child"
        K.Node.RootBadge, "ROOT"
        K.Node.LabelField, "Label"
        K.Node.AreaField, "Area"
        K.ThreeD.AllLevels, "All Levels"
        K.ThreeD.FocusFmt, "L{0} Focus"
        K.Common.All, "All"
        K.Common.None, "None"
        K.Common.Cancel, "Cancel"
        K.Common.Close, "Close"
        K.Common.Boundary, "BOUNDARY"
        K.Common.Hierarchy, "HIERARCHY"
        K.Common.BaseUnavailable, "Base Unavailable"
        K.Common.GeneratingSyntax, "Generating layout syntax..."
        K.Common.Install, "INSTALL"
        K.Common.Dismiss, "DISMISS"
        K.Common.Featured, "Featured"
        K.Common.LoadArrow, "LOAD ↵"
        K.Common.GalleryLoading, "Loading latest HYWE configurations..."
        K.Common.GallerySyncing, "Gallery is syncing... Please check back in a few minutes."
        K.Common.GalleryNoMatch, "No configurations match your search."
        K.Tutorial.Skip, "Skip"
        K.Tutorial.Pause, " Pause"
        K.Tutorial.Auto, " Auto"
        K.Tutorial.Back, " Back"
        K.Tutorial.StartDesigning, "Start designing "
        K.Tutorial.Next, "Next "
        K.Tutorial.StepFmt, "Step {0} of {1}"
        K.Tutorial.NextPrefixFmt, "Next: {0} "
        K.Tutorial.JumpStepFmt, "Jump to Step {0}"
        K.Tutorial.Basic, "Basic"
        K.Tutorial.Hierarchy, "Hierarchy"
        K.Tutorial.Levels, "Levels"
        K.Tutorial.Nests, "Nests"
        K.Gallery.ByFmt, "by {0}"
        K.Gallery.Anonymous, "Anonymous"
        K.Gallery.Untitled, "Untitled Exploration"
        K.Gallery.JustNow, " • just now"
        K.Gallery.MinAgoFmt, " • {0}m ago"
        K.Gallery.HourAgoFmt, " • {0}h ago"
        K.Gallery.DayAgoFmt, " • {0}d ago"
        K.Gallery.SearchPlaceholder, "Search by exploration, author, typology, flow, featured..."
        K.Confirm.ResetLayoutTitle, "Reset Layout?"
        K.Confirm.LoadPresetFmt, "Load {0} preset?"
        K.Confirm.LoadGalleryFmt, "Load {0}?"
        K.Confirm.ReplaceWarning, "Current layout will be replaced."
        K.Confirm.LoadBtn, "Load"
        K.Confirm.ResetBtn, "Reset"
        K.Confirm.SwitchViewTitle, "Switch View"
        K.Confirm.SwitchViewMsg, "Switch to this view?"
        K.Confirm.SwitchBtn, "Switch"
        K.Confirm.ResetBoundaryTitle, "Reset Boundary?"
        K.Confirm.ResetBoundaryMsg1, "Boundary will be reset to default rectangle."
        K.Confirm.ResetBoundaryMsg2, "All cutouts will be cleared."
        K.Confirm.ReplaceLayoutTitle, "Replace Layout?"
        K.Confirm.ReplaceLayoutMsg1, "The generated layout differs significantly from your current design."
        K.Confirm.ReplaceLayoutMsg2, "Replace current layout?"
        K.Confirm.ReplaceBtn, "Replace"
    ]

    let mutable private activeLang = "en"
    let mutable private activeStrings : Map<string, string> = Map.empty
    let mutable private cache : Map<string, Map<string, string>> = Map.empty
    let mutable private loadedGroups : Map<string, Set<string>> = Map.empty

    let currentLang () = activeLang

    let getCached (code: string) : Map<string, string> =
        let norm = if String.IsNullOrWhiteSpace code then "en" else code.Trim().ToLowerInvariant()
        cache |> Map.tryFind norm |> Option.defaultValue Map.empty

    let getLocaleInfo (code: string) =
        supportedLocales
        |> List.tryFind (fun l -> String.Equals(l.Code, code, StringComparison.OrdinalIgnoreCase))
        |> Option.defaultWith (fun () ->
            let norm = if String.IsNullOrWhiteSpace code then "en" else code.Trim().ToLowerInvariant()
            let baseCode = norm.Split([| '-'; '_' |]).[0]
            { Code = norm; ShortLabel = norm.ToUpperInvariant(); NativeName = norm; SpeechLang = norm; IsRtl = (baseCode = "ar" || baseCode = "ur" || baseCode = "he" || baseCode = "fa") })

    let private languageAliases : Map<string, LocaleInfo> = Map [
        "marathi",    { Code = "mr"; ShortLabel = "MR"; NativeName = "मराठी";     SpeechLang = "mr-IN"; IsRtl = false }
        "bengali",    { Code = "bn"; ShortLabel = "BN"; NativeName = "বাংলা";     SpeechLang = "bn-IN"; IsRtl = false }
        "gujarati",   { Code = "gu"; ShortLabel = "GU"; NativeName = "ગુજરાતી";   SpeechLang = "gu-IN"; IsRtl = false }
        "punjabi",    { Code = "pa"; ShortLabel = "PA"; NativeName = "ਪੰਜਾਬੀ";    SpeechLang = "pa-IN"; IsRtl = false }
        "urdu",       { Code = "ur"; ShortLabel = "UR"; NativeName = "اردو";      SpeechLang = "ur-PK"; IsRtl = true }
        "dutch",      { Code = "nl"; ShortLabel = "NL"; NativeName = "Nederlands"; SpeechLang = "nl-NL"; IsRtl = false }
        "polish",     { Code = "pl"; ShortLabel = "PL"; NativeName = "Polski";     SpeechLang = "pl-PL"; IsRtl = false }
        "turkish",    { Code = "tr"; ShortLabel = "TR"; NativeName = "Türkçe";     SpeechLang = "tr-TR"; IsRtl = false }
        "russian",    { Code = "ru"; ShortLabel = "RU"; NativeName = "Русский";    SpeechLang = "ru-RU"; IsRtl = false }
        "vietnamese", { Code = "vi"; ShortLabel = "VI"; NativeName = "Tiếng Việt"; SpeechLang = "vi-VN"; IsRtl = false }
        "thai",       { Code = "th"; ShortLabel = "TH"; NativeName = "ไทย";        SpeechLang = "th-TH"; IsRtl = false }
        "indonesian", { Code = "id"; ShortLabel = "ID"; NativeName = "Indonesia";  SpeechLang = "id-ID"; IsRtl = false }
        "portuguese", { Code = "pt"; ShortLabel = "PT"; NativeName = "Português";  SpeechLang = "pt-PT"; IsRtl = false }
        "italian",    { Code = "it"; ShortLabel = "IT"; NativeName = "Italiano";   SpeechLang = "it-IT"; IsRtl = false }
        "chinese",    { Code = "zh"; ShortLabel = "ZH"; NativeName = "中文";        SpeechLang = "zh-CN"; IsRtl = false }
        "japanese",   { Code = "ja"; ShortLabel = "JA"; NativeName = "日本語";      SpeechLang = "ja-JP"; IsRtl = false }
        "korean",     { Code = "ko"; ShortLabel = "KO"; NativeName = "한국어";      SpeechLang = "ko-KR"; IsRtl = false }
        "arabic",     { Code = "ar"; ShortLabel = "AR"; NativeName = "العربية";    SpeechLang = "ar-SA"; IsRtl = true }
        "spanish",    { Code = "es"; ShortLabel = "ES"; NativeName = "Español";    SpeechLang = "es-ES"; IsRtl = false }
        "french",     { Code = "fr"; ShortLabel = "FR"; NativeName = "Français";   SpeechLang = "fr-FR"; IsRtl = false }
        "german",     { Code = "de"; ShortLabel = "DE"; NativeName = "Deutsch";    SpeechLang = "de-DE"; IsRtl = false }
        "hindi",      { Code = "hi"; ShortLabel = "HI"; NativeName = "हिन्दी";      SpeechLang = "hi-IN"; IsRtl = false }
        "kannada",    { Code = "kn"; ShortLabel = "KN"; NativeName = "ಕನ್ನಡ";      SpeechLang = "kn-IN"; IsRtl = false }
        "tamil",      { Code = "ta"; ShortLabel = "TA"; NativeName = "தமிழ்";      SpeechLang = "ta-IN"; IsRtl = false }
        "telugu",     { Code = "te"; ShortLabel = "TE"; NativeName = "తెలుగు";     SpeechLang = "te-IN"; IsRtl = false }
        "malayalam",  { Code = "ml"; ShortLabel = "ML"; NativeName = "മലയാളം";    SpeechLang = "ml-IN"; IsRtl = false }
    ]

    /// Resolves any user-entered language name or BCP-47 code into a LocaleInfo.
    let resolveLanguageInput (raw: string) : LocaleInfo option =
        let clean = if String.IsNullOrWhiteSpace raw then "" else raw.Trim()
        if clean = "" then None
        else
            let lower = clean.ToLowerInvariant()
            match supportedLocales |> List.tryFind (fun l -> l.Code = lower || l.NativeName.ToLowerInvariant() = lower) with
            | Some found -> Some found
            | None ->
                match languageAliases |> Map.tryFind lower with
                | Some aliased -> Some aliased
                | None ->
                    let code = lower.Split([| ' '; '_' |], StringSplitOptions.RemoveEmptyEntries).[0]
                    let shortLbl = (if code.Length > 4 then code.Substring(0, 4) else code).ToUpperInvariant()
                    Some { Code = code; ShortLabel = shortLbl; NativeName = clean; SpeechLang = code; IsRtl = (code = "ar" || code = "ur" || code = "he" || code = "fa") }

    let speechLocale (code: string) =
        (getLocaleInfo code).SpeechLang

    let mutable private activeLabelMap : Map<string, string> = Map.empty

    let setActive (code: string) (strings: Map<string, string>) =
        activeLang <- if String.IsNullOrWhiteSpace code then "en" else code.ToLowerInvariant()
        activeStrings <- strings
        if activeLang = "en" then
            activeLabelMap <- Map.empty

    let setActiveLabels (labels: Map<string, string>) =
        activeLabelMap <- labels

    /// Looks up a localized room/node label from the active label overlay, falling back to the English label.
    let tLabel (enLabel: string) : string =
        if activeLang = "en" || activeLabelMap.IsEmpty || String.IsNullOrWhiteSpace enLabel then enLabel
        else
            match activeLabelMap |> Map.tryFind enLabel with
            | Some v when not (String.IsNullOrWhiteSpace v) -> v
            | _ -> enLabel

    /// Looks up a key from the active locale, falling back to the English Master catalog.
    let t (key: string) : string =
        if activeLang <> "en" && not activeStrings.IsEmpty then
            match activeStrings |> Map.tryFind key with
            | Some v -> v
            | None -> masterStrings |> Map.tryFind key |> Option.defaultValue key
        else
            masterStrings |> Map.tryFind key |> Option.defaultValue key

    /// Formats a localized template key with positional {0}, {1}, ... placeholders.
    let fmt (key: string) (args: obj[]) : string =
        String.Format(t key, args)

    /// Legacy/custom fallback helper.
    let tr (key: string) (fallback: string) : string =
        if activeLang = "en" || activeStrings.IsEmpty then fallback
        else activeStrings |> Map.tryFind key |> Option.defaultValue fallback

    /// Checks whether a string contains non-ASCII characters (used to detect non-English labels/prompts).
    let containsNonAscii (s: string) =
        not (String.IsNullOrEmpty s) && s |> Seq.exists (fun c -> int c > 127)

    /// Checks whether a string contains any ASCII Latin letters (A-Z, a-z).
    let containsAsciiLetter (s: string) =
        not (String.IsNullOrEmpty s) && s |> Seq.exists (fun c -> (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z'))

    /// Checks whether a node label should be translated/normalized into the target language.
    let needsLabelTranslation (targetLang: string) (s: string) =
        if String.IsNullOrWhiteSpace s then false
        else
            let norm = if String.IsNullOrWhiteSpace targetLang then "en" else targetLang.Split('-').[0].ToLowerInvariant()
            match norm with
            | "en" -> containsNonAscii s
            | "hi" | "mr" -> containsAsciiLetter s || (s |> Seq.exists (fun c -> int c > 127 && not (int c >= 0x0900 && int c <= 0x097F)))
            | "bn" -> containsAsciiLetter s || (s |> Seq.exists (fun c -> int c > 127 && not (int c >= 0x0980 && int c <= 0x09FF)))
            | "pa" -> containsAsciiLetter s || (s |> Seq.exists (fun c -> int c > 127 && not (int c >= 0x0A00 && int c <= 0x0A7F)))
            | "gu" -> containsAsciiLetter s || (s |> Seq.exists (fun c -> int c > 127 && not (int c >= 0x0A80 && int c <= 0x0AFF)))
            | "ta" -> containsAsciiLetter s || (s |> Seq.exists (fun c -> int c > 127 && not (int c >= 0x0B80 && int c <= 0x0BFF)))
            | "te" -> containsAsciiLetter s || (s |> Seq.exists (fun c -> int c > 127 && not (int c >= 0x0C00 && int c <= 0x0C7F)))
            | "kn" -> containsAsciiLetter s || (s |> Seq.exists (fun c -> int c > 127 && not (int c >= 0x0C80 && int c <= 0x0CFF)))
            | "ml" -> containsAsciiLetter s || (s |> Seq.exists (fun c -> int c > 127 && not (int c >= 0x0D00 && int c <= 0x0D7F)))
            | "ar" | "ur" | "fa" ->
                containsAsciiLetter s || (s |> Seq.exists (fun c ->
                    let cp = int c
                    cp > 127 && not ((cp >= 0x0600 && cp <= 0x06FF) || (cp >= 0x0750 && cp <= 0x077F) || (cp >= 0x08A0 && cp <= 0x08FF) || (cp >= 0xFB50 && cp <= 0xFDFF) || (cp >= 0xFE70 && cp <= 0xFEFF))))
            | _ -> containsAsciiLetter s || containsNonAscii s

    let private fnv1aHash (pairs: (string * string) list) : string =
        let step (h: uint32) (c: char) = (h ^^^ uint32 c) * 16777619u
        pairs
        |> List.fold (fun h (k, v) ->
            let h1 = k |> Seq.fold step h
            v |> Seq.fold step h1) 2166136261u
        |> sprintf "%08x"

    let private indicBases : Map<string, int> = Map [
        "hi", 0x0900; "mr", 0x0900
        "bn", 0x0980
        "pa", 0x0A00
        "gu", 0x0A80
        "ta", 0x0B80
        "te", 0x0C00
        "kn", 0x0C80
        "ml", 0x0D00
    ]

    let private consMap : (string * int list) list = [
        "chh", [ 0x1B ]; "ksh", [ 0x15; 0x4D; 0x37 ]; "kh", [ 0x16 ]; "gh", [ 0x18 ]; "ng", [ 0x19 ]
        "ch", [ 0x1A ]; "jh", [ 0x1D ]; "th", [ 0x25 ]; "dh", [ 0x27 ]; "ph", [ 0x2B ]; "bh", [ 0x2D ]
        "sh", [ 0x36 ]; "zh", [ 0x33 ]
        "k", [ 0x15 ]; "q", [ 0x15 ]; "g", [ 0x17 ]; "c", [ 0x1A ]; "j", [ 0x1C ]; "z", [ 0x1C ]
        "t", [ 0x24 ]; "d", [ 0x26 ]; "n", [ 0x28 ]; "p", [ 0x2A ]; "f", [ 0x2B ]; "b", [ 0x2C ]
        "m", [ 0x2E ]; "y", [ 0x2F ]; "r", [ 0x30 ]; "l", [ 0x32 ]; "v", [ 0x35 ]; "w", [ 0x35 ]
        "x", [ 0x15; 0x4D; 0x38 ]; "s", [ 0x38 ]; "h", [ 0x39 ]
    ]

    let private vowelIndep : (string * int) list = [
        "aa", 0x06; "ai", 0x10; "au", 0x14; "ee", 0x08; "ii", 0x08; "oo", 0x0A; "uu", 0x0A
        "a", 0x05; "i", 0x07; "u", 0x09; "e", 0x0F; "o", 0x13
    ]

    let private vowelMatra : (string * int) list = [
        "aa", 0x3E; "ai", 0x48; "au", 0x4C; "ee", 0x40; "ii", 0x40; "oo", 0x42; "uu", 0x42
        "a", 0; "i", 0x3F; "u", 0x41; "e", 0x47; "o", 0x4B
    ]

    let private tokenRegex = Regex(@"(\{\d+(?::[^}]+)?\}|\bHYWE\b|\bhyWEAVE\b|\bHynteract\b|\b3D\b|\bCSV\b|\bPDF\b)", RegexOptions.Compiled)
    let private placeholderRegex = Regex(@"__T(\d+)__", RegexOptions.Compiled)
    let private wordOrTokRegex = Regex(@"(__T\d+__)|([A-Za-z]+)", RegexOptions.Compiled)

    let private protectTokens (text: string) : string * string array =
        let tokens = ResizeArray<string>()
        let masked =
            tokenRegex.Replace(text, fun m ->
                let idx = tokens.Count
                tokens.Add(m.Value)
                $"__T{idx}__")
        masked, tokens.ToArray()

    let private restoreTokens (text: string) (tokens: string array) : string =
        placeholderRegex.Replace(text, fun m ->
            match Int32.TryParse(m.Groups.[1].Value) with
            | true, i when i >= 0 && i < tokens.Length -> tokens.[i]
            | _ -> "")

    let private transliterateWordToIndic (word: string) (baseCode: int) : string =
        let s = word.ToLowerInvariant()
        let ch off = string (char (baseCode + off))
        let startsAt (i: int) (k: string) = i + k.Length <= s.Length && s.Substring(i, k.Length) = k
        let rec loop i acc =
            if i >= s.Length then acc |> List.rev |> String.concat ""
            else
                match consMap |> List.tryFind (fun (k, _) -> startsAt i k) with
                | Some (ck, codes) ->
                    let cStr = codes |> List.map ch |> String.concat ""
                    let afterC = i + ck.Length
                    match vowelMatra |> List.tryFind (fun (vk, _) -> startsAt afterC vk) with
                    | Some (vk, 0) -> loop (afterC + vk.Length) (cStr :: acc)
                    | Some (vk, vCode) -> loop (afterC + vk.Length) ((cStr + ch vCode) :: acc)
                    | None when afterC < s.Length && s.[afterC] >= 'a' && s.[afterC] <= 'z' ->
                        loop afterC ((cStr + ch 0x4D) :: acc)
                    | None -> loop afterC (cStr :: acc)
                | None ->
                    match vowelIndep |> List.tryFind (fun (vk, _) -> startsAt i vk) with
                    | Some (vk, vCode) -> loop (i + vk.Length) (ch vCode :: acc)
                    | None -> loop (i + 1) (string word.[i] :: acc)
        loop 0 []

    let private transliterateFallback (orig: string) (translated: string) (targetLang: string) : string =
        let baseCodeOpt =
            let norm = if String.IsNullOrWhiteSpace targetLang then "" else targetLang.Split('-').[0].ToLowerInvariant()
            indicBases |> Map.tryFind norm
        match baseCodeOpt with
        | None -> translated
        | Some baseCode ->
            let source =
                match String.IsNullOrWhiteSpace translated with
                | true -> (if isNull orig then "" else orig.Trim())
                | false -> translated.Trim()
            if not (containsAsciiLetter source) then translated
            else
                let masked, tokens = protectTokens source
                let stripped = placeholderRegex.Replace(masked, "")
                if not (containsAsciiLetter stripped) then source
                else
                    let converted =
                        wordOrTokRegex.Replace(masked, fun m ->
                            if m.Groups.[1].Success then m.Groups.[1].Value
                            else transliterateWordToIndic m.Groups.[2].Value baseCode)
                    restoreTokens converted tokens

    let private priorityKeys = set [
        K.Meta.WeaveName
        K.Meta.WovenBy
        K.Drawer.WaggleExchange
        K.Levels.Label
    ]

    let private galleryCommonKeys = set [
        K.Common.Featured
        K.Common.LoadArrow
        K.Common.GalleryLoading
        K.Common.GallerySyncing
        K.Common.GalleryNoMatch
    ]

    let private chromeCommonKeys = set [
        K.Common.Boundary
        K.Common.Hierarchy
        K.Common.Install
        K.Common.Dismiss
    ]

    let private analyzeCommonKeys = set [
        K.Common.None
        K.Common.Close
    ]

    let private groupPrefixes : Map<string, string list> = Map [
        "priority",  []
        "chrome",    [ "meta."; "footer."; "tab."; "hyweave." ]
        "waggle",    [ "drawer." ]
        "describe",  [ "describe." ]
        "nodeProps", [ "node."; "prop."; "action." ]
        "confirm",   [ "confirm." ]
        "boundary",  [ "boundary." ]
        "analyze",   [ "analyze." ]
        "threeD",    [ "threeD." ]
        "batch",     [ "batch." ]
        "report",    [ "report." ]
        "teach",     [ "teach." ]
        "tutorial",  [ "tutorial." ]
        "gallery",   [ "gallery." ]
    ]

    let private keyInGroup (group: string) (k: string) : bool =
        match group with
        | "priority" -> priorityKeys.Contains k
        | "chrome" ->
            not (priorityKeys.Contains k) &&
            (chromeCommonKeys.Contains k || (groupPrefixes |> Map.find "chrome" |> List.exists k.StartsWith))
        | "waggle" -> k.StartsWith "drawer." && k <> "drawer.waggleExchange"
        | "describe" -> k.StartsWith "describe." || k = K.Common.GeneratingSyntax
        | "confirm" -> k.StartsWith "confirm." || k = K.Common.Cancel
        | "analyze" -> k.StartsWith "analyze." || analyzeCommonKeys.Contains k
        | "threeD" -> k.StartsWith "threeD." || k = K.Common.BaseUnavailable
        | "report" -> k.StartsWith "report." || k = K.Common.All
        | "gallery" -> k.StartsWith "gallery." || galleryCommonKeys.Contains k
        | _ ->
            groupPrefixes
            |> Map.tryFind group
            |> Option.defaultValue []
            |> List.exists k.StartsWith

    let allGroupNames : string list =
        groupPrefixes |> Map.keys |> Seq.toList

    let areGroupsLoaded (code: string) (groups: string list) : bool =
        let norm = if String.IsNullOrWhiteSpace code then "en" else code.ToLowerInvariant()
        if norm = "en" then true
        else
            let loaded = loadedGroups |> Map.tryFind norm |> Option.defaultValue Set.empty
            groups |> List.forall loaded.Contains

    let private entriesAndHashForGroups (groups: string list) : (string * string) list * string =
        let pairs =
            masterStrings
            |> Map.toList
            |> List.filter (fun (k, _) -> groups |> List.exists (fun g -> keyInGroup g k))
        pairs, fnv1aHash pairs

    let private serializeStringMap (items: Map<string, string>) : string =
        use ms = new System.IO.MemoryStream()
        use w = new Utf8JsonWriter(ms)
        w.WriteStartObject()
        items |> Map.iter (fun k v -> w.WriteString(k, v))
        w.WriteEndObject()
        w.Flush()
        Encoding.UTF8.GetString(ms.ToArray())

    let private serializeWorkerPayload (sourceLang: string) (targetLang: string) (masterHash: string) (items: Map<string, string>) : string =
        use ms = new System.IO.MemoryStream()
        use w = new Utf8JsonWriter(ms)
        w.WriteStartObject()
        w.WriteString("sourceLang", sourceLang)
        w.WriteString("targetLang", targetLang)
        if not (String.IsNullOrWhiteSpace masterHash) then
            w.WriteString("masterHash", masterHash)
        w.WriteStartObject("items")
        items |> Map.iter (fun k v -> w.WriteString(k, v))
        w.WriteEndObject()
        w.WriteEndObject()
        w.Flush()
        Encoding.UTF8.GetString(ms.ToArray())

    let private parseStringMap (json: string) : Map<string, string> =
        match String.IsNullOrWhiteSpace json with
        | true -> Map.empty
        | false ->
            try
                use doc = JsonDocument.Parse(json)
                doc.RootElement.EnumerateObject()
                |> Seq.choose (fun prop ->
                    match prop.Value.ValueKind with
                    | JsonValueKind.String -> Some (prop.Name, prop.Value.GetString())
                    | _ -> None)
                |> Map.ofSeq
            with _ -> Map.empty

    let private hasEnoughTranslations (origPairs: (string * string) list) (candidate: Map<string, string>) : bool =
        match origPairs with
        | [] -> false
        | _ ->
            let changed =
                origPairs
                |> List.filter (fun (k, orig) ->
                    match candidate |> Map.tryFind k with
                    | Some tv -> not (String.IsNullOrWhiteSpace tv) && tv.Trim() <> orig.Trim()
                    | None -> false)
                |> List.length
            changed >= max 1 (origPairs.Length / 5)

    let private workerUrl = "https://hywe-translate.testingwaters.workers.dev"
    let private httpClient = new HttpClient()

    let private postWorkerAsync (sourceLang: string) (targetLang: string) (masterHash: string) (items: Map<string, string>) : Async<Map<string, string> option> =
        async {
            try
                let bodyJson = serializeWorkerPayload sourceLang targetLang masterHash items
                use content = new StringContent(bodyJson, Encoding.UTF8, "application/json")
                let! resp = httpClient.PostAsync(workerUrl, content) |> Async.AwaitTask
                match resp.IsSuccessStatusCode with
                | false -> return None
                | true ->
                    let! respJson = resp.Content.ReadAsStringAsync() |> Async.AwaitTask
                    use doc = JsonDocument.Parse(respJson)
                    let okProp = ref Unchecked.defaultof<JsonElement>
                    let trProp = ref Unchecked.defaultof<JsonElement>
                    match doc.RootElement.TryGetProperty("ok", okProp), doc.RootElement.TryGetProperty("translations", trProp) with
                    | true, true when okProp.Value.ValueKind = JsonValueKind.True && trProp.Value.ValueKind = JsonValueKind.Object ->
                        let raw =
                            trProp.Value.EnumerateObject()
                            |> Seq.choose (fun p ->
                                match p.Value.ValueKind with
                                | JsonValueKind.String ->
                                    let orig = items |> Map.tryFind p.Name |> Option.defaultValue ""
                                    let finalVal =
                                        match targetLang with
                                        | "en" -> p.Value.GetString()
                                        | _ -> transliterateFallback orig (p.Value.GetString()) targetLang
                                    Some (p.Name, finalVal)
                                | _ -> None)
                            |> Map.ofSeq
                        return Some raw
                    | _ -> return None
            with _ ->
                return None
        }

    let private tryBrowserTranslatorAsync (js: IJSRuntime) (targetLang: string) (items: Map<string, string>) : Async<Map<string, string> option> =
        async {
            try
                let! modRef = js.InvokeAsync<IJSObjectReference>("import", "/scripts/i18n.js?v=19").AsTask() |> Async.AwaitTask
                try
                    let! json = modRef.InvokeAsync<string>("translateViaBrowserTranslator", targetLang, serializeStringMap items).AsTask() |> Async.AwaitTask
                    let parsed = parseStringMap json
                    match parsed.IsEmpty with
                    | true -> return None
                    | false ->
                        let normalized =
                            parsed |> Map.map (fun k v ->
                                let orig = items |> Map.tryFind k |> Option.defaultValue ""
                                transliterateFallback orig v targetLang)
                        return Some normalized
                finally
                    try modRef.DisposeAsync().AsTask() |> ignore with _ -> ()
            with _ ->
                return None
        }

    let private isExemptUntranslated (orig: string) : bool =
        String.IsNullOrWhiteSpace orig || orig = "3D" || not (containsAsciiLetter orig)

    let private untranslatedPairs (origPairs: (string * string) list) (candidate: Map<string, string>) : Map<string, string> =
        origPairs
        |> List.choose (fun (k, orig) ->
            if isExemptUntranslated orig then None
            else
                match candidate |> Map.tryFind k with
                | Some tv when String.Equals(tv.Trim(), orig.Trim(), StringComparison.OrdinalIgnoreCase) -> Some (k, orig)
                | None -> Some (k, orig)
                | _ -> None)
        |> Map.ofList

    let private repairUntranslatedAsync (norm: string) (origPairs: (string * string) list) (candidate: Map<string, string>) : Async<Map<string, string>> =
        async {
            let missing = untranslatedPairs origPairs candidate
            match missing.IsEmpty with
            | true -> return candidate
            | false ->
                let! patched = postWorkerAsync "en" norm "" missing
                match patched with
                | Some p when not p.IsEmpty -> return p |> Map.fold (fun acc k v -> Map.add k v acc) candidate
                | _ -> return candidate
        }

    /// Translates only the requested UI groups on demand (cached in memory, localStorage, and Worker KV).
    let loadGroupsAsync (js: IJSRuntime) (code: string) (groups: string list) : Async<Map<string, string>> =
        async {
            let norm = if String.IsNullOrWhiteSpace code then "en" else code.ToLowerInvariant()
            match norm with
            | "en" -> return Map.empty
            | _ ->
                let existingMap = cache |> Map.tryFind norm |> Option.defaultValue Map.empty
                let existingGroups = loadedGroups |> Map.tryFind norm |> Option.defaultValue Set.empty
                let missingGroups = groups |> List.distinct |> List.filter (fun g -> not (existingGroups.Contains g))
                match missingGroups with
                | [] -> return existingMap
                | _ ->
                    try
                        let pairs, groupHash = entriesAndHashForGroups missingGroups
                        match pairs with
                        | [] -> return existingMap
                        | _ ->
                            let storageKey = $"hywe_i18n_{norm}_{groupHash}_v7"
                            let! cachedJson =
                                async {
                                    try return! js.InvokeAsync<string>("localStorage.getItem", storageKey).AsTask() |> Async.AwaitTask
                                    with _ -> return ""
                                }
                            let cachedParsed = parseStringMap cachedJson
                            let! parsed =
                                async {
                                    if hasEnoughTranslations pairs cachedParsed then
                                        let! repaired = repairUntranslatedAsync norm pairs cachedParsed
                                        if repaired <> cachedParsed then
                                            try js.InvokeVoidAsync("localStorage.setItem", storageKey, serializeStringMap repaired).AsTask() |> ignore with _ -> ()
                                        return repaired
                                    else
                                        let itemsMap = pairs |> Map.ofList
                                        let! workerRes = postWorkerAsync "en" norm groupHash itemsMap
                                        match workerRes with
                                        | Some w when hasEnoughTranslations pairs w ->
                                            let! repaired = repairUntranslatedAsync norm pairs w
                                            try js.InvokeVoidAsync("localStorage.setItem", storageKey, serializeStringMap repaired).AsTask() |> ignore with _ -> ()
                                            return repaired
                                        | _ ->
                                            let! browserRes = tryBrowserTranslatorAsync js norm itemsMap
                                            match browserRes with
                                            | Some b when hasEnoughTranslations pairs b ->
                                                try js.InvokeVoidAsync("localStorage.setItem", storageKey, serializeStringMap b).AsTask() |> ignore with _ -> ()
                                                return b
                                            | _ -> return Map.empty
                                }
                            match parsed.IsEmpty with
                            | true -> return existingMap
                            | false ->
                                let latestMap = cache |> Map.tryFind norm |> Option.defaultValue Map.empty
                                let latestGroups = loadedGroups |> Map.tryFind norm |> Option.defaultValue Set.empty
                                let merged = parsed |> Map.fold (fun acc k v -> Map.add k v acc) latestMap
                                let nextLoaded = missingGroups |> List.fold (fun s g -> Set.add g s) latestGroups
                                cache <- cache |> Map.add norm merged
                                loadedGroups <- loadedGroups |> Map.add norm nextLoaded
                                if activeLang = norm then activeStrings <- merged
                                return merged
                    with ex ->
                        try do! js.InvokeVoidAsync("console.error", $"i18n load error ({norm}): {ex.Message}").AsTask() |> Async.AwaitTask with _ -> ()
                        return existingMap
        }

    /// Translates the full English Master catalog on demand.
    let loadLocaleAsync (js: IJSRuntime) (code: string) : Async<Map<string, string>> =
        loadGroupsAsync js code (groupPrefixes |> Map.keys |> Seq.toList)

    /// Validates a resolved language code in the browser (Intl.DisplayNames + Translator.availability).
    let validateLanguageAsync (js: IJSRuntime) (loc: LocaleInfo) : Async<Result<LocaleInfo, string>> =
        async {
            try
                let! modRef = js.InvokeAsync<IJSObjectReference>("import", "/scripts/i18n.js?v=19").AsTask() |> Async.AwaitTask
                try
                    let! res = modRef.InvokeAsync<System.Text.Json.JsonElement>("validateLanguageCode", loc.Code).AsTask() |> Async.AwaitTask
                    if res.GetProperty("ok").GetBoolean() then
                        let code = res.GetProperty("code").GetString()
                        let finalLoc =
                            if String.Equals(loc.Code, code, StringComparison.OrdinalIgnoreCase) then loc
                            else { loc with Code = code; ShortLabel = code.ToUpperInvariant() }
                        return Ok finalLoc
                    else
                        let err = res.GetProperty("error").GetString()
                        return Error (if String.IsNullOrWhiteSpace err then "Invalid language." else err)
                finally
                    try modRef.DisposeAsync().AsTask() |> ignore with _ -> ()
            with _ ->
                return Error "Could not validate language in this browser."
        }

    /// Returns candidate extra languages supported by the current browser's Translator API.
    let getLanguagePromptsAsync (js: IJSRuntime) : Async<LocaleInfo list> =
        async {
            try
                let! modRef = js.InvokeAsync<IJSObjectReference>("import", "/scripts/i18n.js?v=19").AsTask() |> Async.AwaitTask
                try
                    let! arr = modRef.InvokeAsync<System.Text.Json.JsonElement>("getAvailableLanguagePrompts").AsTask() |> Async.AwaitTask
                    return
                        arr.EnumerateArray()
                        |> Seq.choose (fun el ->
                            let code = el.GetProperty("code").GetString()
                            let name = el.GetProperty("name").GetString()
                            if String.IsNullOrWhiteSpace code then None
                            else resolveLanguageInput code |> Option.map (fun l -> if l.NativeName = l.Code then { l with NativeName = name } else l))
                        |> Seq.toList
                finally
                    try modRef.DisposeAsync().AsTask() |> ignore with _ -> ()
            with _ ->
                return []
        }

    /// Checks whether the current browser supports client-side translation (or a worker is configured).
    let isTranslationSupportedAsync (js: IJSRuntime) : Async<bool> =
        async {
            try
                let! modRef = js.InvokeAsync<IJSObjectReference>("import", "/scripts/i18n.js?v=19").AsTask() |> Async.AwaitTask
                try
                    return! modRef.InvokeAsync<bool>("isTranslationSupported").AsTask() |> Async.AwaitTask
                finally
                    try modRef.DisposeAsync().AsTask() |> ignore with _ -> ()
            with _ ->
                return false
        }

    /// Translates dynamic runtime text via Cloudflare Worker or browser Translator (never Hynteract).
    let translateDynamicMapFromAsync (js: IJSRuntime) (sourceCode: string) (code: string) (items: Map<string, string>) : Async<Map<string, string>> =
        async {
            let norm = if String.IsNullOrWhiteSpace code then "en" else code.ToLowerInvariant()
            let srcNorm = if String.IsNullOrWhiteSpace sourceCode then (if norm = "en" then "auto" else "en") else sourceCode.ToLowerInvariant()
            match items.IsEmpty with
            | true -> return items
            | false ->
                let! workerRes = postWorkerAsync srcNorm norm "" items
                match workerRes with
                | Some w when not w.IsEmpty -> return w
                | _ when norm = "en" -> return items
                | _ ->
                    let! browserRes = tryBrowserTranslatorAsync js norm items
                    match browserRes with
                    | Some b when not b.IsEmpty -> return b
                    | _ ->
                        return items |> Map.map (fun _ v -> transliterateFallback v v norm)
        }

    let translateDynamicMapAsync (js: IJSRuntime) (code: string) (items: Map<string, string>) : Async<Map<string, string>> =
        translateDynamicMapFromAsync js (if code = "en" then "auto" else "en") code items

    /// Translates only room labels inside (id/area/Label) tuples, the weave title, and the author name, preserving .hyw syntax intact.
    let translateHyweDefinitionFromAsync (js: IJSRuntime) (sourceCode: string) (code: string) (def: string) (title: string) (author: string) : Async<string * string * string> =
        async {
            let norm = if String.IsNullOrWhiteSpace code then "en" else code.ToLowerInvariant()
            if String.IsNullOrWhiteSpace def && String.IsNullOrWhiteSpace title && String.IsNullOrWhiteSpace author then
                return def, title, author
            else
                let tupleRx = System.Text.RegularExpressions.Regex(@"\(([0-9]+(?:\.[0-9]+)*)/(\d+)/([^/()]+)((?:/[^/()]+)?)\)")
                let splitCamel (s: string) =
                    System.Text.RegularExpressions.Regex.Replace(s, "([a-z0-9])([A-Z])", "$1 $2")
                let rawLabels =
                    tupleRx.Matches(def)
                    |> Seq.cast<System.Text.RegularExpressions.Match>
                    |> Seq.map (fun m -> m.Groups.[3].Value.Trim())
                    |> Seq.filter (fun s -> s <> "")
                    |> Seq.distinct
                    |> Seq.toList
                let labels =
                    rawLabels
                    |> List.indexed
                    |> List.map (fun (i, lbl) -> $"l{i}", splitCamel lbl)
                    |> Map.ofList
                let origByKey =
                    rawLabels
                    |> List.indexed
                    |> List.map (fun (i, lbl) -> $"l{i}", lbl)
                    |> Map.ofList
                let inputMap =
                    labels
                    |> (fun m -> if String.IsNullOrWhiteSpace title then m else Map.add "title" title m)
                    |> (fun m -> if String.IsNullOrWhiteSpace author then m else Map.add "author" author m)
                let! translated = translateDynamicMapFromAsync js sourceCode norm inputMap
                let lookup =
                    origByKey
                    |> Seq.choose (fun (KeyValue (k, orig)) ->
                        match translated |> Map.tryFind k with
                        | Some tr when not (String.IsNullOrWhiteSpace tr) ->
                            let safe = tr.Replace("/", " ").Replace("(", "").Replace(")", "").Trim()
                            Some (orig, safe)
                        | _ -> None)
                    |> Map.ofSeq
                let newDef =
                    tupleRx.Replace(def, fun m ->
                        let idPart = m.Groups.[1].Value
                        let areaPart = m.Groups.[2].Value
                        let lblOrig = m.Groups.[3].Value.Trim()
                        let tailPart = m.Groups.[4].Value
                        let newLbl = lookup |> Map.tryFind lblOrig |> Option.defaultValue lblOrig
                        $"({idPart}/{areaPart}/{newLbl}{tailPart})")
                let newTitle =
                    translated |> Map.tryFind "title" |> Option.filter (fun s -> not (String.IsNullOrWhiteSpace s)) |> Option.defaultValue title
                let newAuthor =
                    translated |> Map.tryFind "author" |> Option.filter (fun s -> not (String.IsNullOrWhiteSpace s)) |> Option.defaultValue author
                return newDef, newTitle, newAuthor
        }

    /// Translates room labels from an English .hyw definition plus weave title and author into a display-only lookup map, without modifying .hyw syntax.
    let translateLabelsAsync (js: IJSRuntime) (sourceCode: string) (code: string) (def: string) (title: string) (author: string) : Async<Map<string, string> * string * string> =
        async {
            let norm = if String.IsNullOrWhiteSpace code then "en" else code.ToLowerInvariant()
            if String.IsNullOrWhiteSpace def && String.IsNullOrWhiteSpace title && String.IsNullOrWhiteSpace author then
                return Map.empty, title, author
            else
                let tupleRx = System.Text.RegularExpressions.Regex(@"\(([0-9]+(?:\.[0-9]+)*)/(\d+)/([^/()]+)((?:/[^/()]+)?)\)")
                let splitCamel (s: string) =
                    System.Text.RegularExpressions.Regex.Replace(s, "([a-z0-9])([A-Z])", "$1 $2")
                let rawLabels =
                    tupleRx.Matches(def)
                    |> Seq.cast<System.Text.RegularExpressions.Match>
                    |> Seq.map (fun m -> m.Groups.[3].Value.Trim())
                    |> Seq.filter (fun s -> s <> "")
                    |> Seq.distinct
                    |> Seq.toList
                let labels =
                    rawLabels
                    |> List.indexed
                    |> List.map (fun (i, lbl) -> $"l{i}", splitCamel lbl)
                    |> Map.ofList
                let origByKey =
                    rawLabels
                    |> List.indexed
                    |> List.map (fun (i, lbl) -> $"l{i}", lbl)
                    |> Map.ofList
                let inputMap =
                    labels
                    |> (fun m -> if String.IsNullOrWhiteSpace title then m else Map.add "title" title m)
                    |> (fun m -> if String.IsNullOrWhiteSpace author then m else Map.add "author" author m)
                let! translated = translateDynamicMapFromAsync js sourceCode norm inputMap
                let lookup =
                    origByKey
                    |> Seq.choose (fun (KeyValue (k, orig)) ->
                        match translated |> Map.tryFind k with
                        | Some tr when not (String.IsNullOrWhiteSpace tr) ->
                            let safe = tr.Replace("/", " ").Replace("(", "").Replace(")", "").Trim()
                            Some (orig, safe)
                        | _ -> None)
                    |> Map.ofSeq
                let newTitle =
                    translated |> Map.tryFind "title" |> Option.filter (fun s -> not (String.IsNullOrWhiteSpace s)) |> Option.defaultValue title
                let newAuthor =
                    translated |> Map.tryFind "author" |> Option.filter (fun s -> not (String.IsNullOrWhiteSpace s)) |> Option.defaultValue author
                return lookup, newTitle, newAuthor
        }
