module VoiceTreeCommands

open System
open System.Text.RegularExpressions
open Microsoft.JSInterop

type VoiceTreeResult =
    | TreeUpdated of newSubModel: SubModel * feedback: string * structuralChange: bool
    | TriggerUndo
    | TriggerRedo
    | TriggerWeave
    | TriggerReset
    | TriggerTutorial of string option
    | VoiceError of string

/// Captures a single spoken command via the browser's Web Speech API.
let recognizeSpeechOnce (js: IJSRuntime) (speechLang: string) : Async<string> =
    let safeLang = if String.IsNullOrWhiteSpace speechLang then "en-US" else speechLang.Replace("'", "")
    async {
        return!
            js.InvokeAsync<string>("eval", sprintf """
                new Promise((resolve) => {
                    const SpeechRecognition = window.SpeechRecognition || window.webkitSpeechRecognition;
                    if (!SpeechRecognition) {
                        resolve("__UNSUPPORTED__");
                        return;
                    }
                    const recognition = new SpeechRecognition();
                    recognition.lang = '%s';
                    recognition.interimResults = false;
                    recognition.maxAlternatives = 1;
                    let resolved = false;
                    recognition.onresult = (event) => {
                        let transcript = '';
                        for (let i = event.resultIndex; i < event.results.length; ++i) {
                            if (event.results[i].isFinal) {
                                transcript += event.results[i][0].transcript;
                            }
                        }
                        resolved = true;
                        resolve(transcript.trim());
                    };
                    recognition.onerror = () => {
                        if (!resolved) { resolved = true; resolve(""); }
                    };
                    recognition.onend = () => {
                        if (!resolved) { resolved = true; resolve(""); }
                    };
                    recognition.start();
                })
            """ safeLang).AsTask() |> Async.AwaitTask
    }

let private getCurrentTree (model: SubModel) =
    match model.ActiveNest with
    | Some nId -> model.Nests |> Map.tryFind nId |> Option.defaultValue (model.Levels |> Map.tryFind model.ActiveLevel |> Option.defaultValue model.Levels.[0])
    | None -> model.Levels |> Map.tryFind model.ActiveLevel |> Option.defaultValue model.Levels.[0]

let private updateCurrentTree (model: SubModel) (newTree: TreeNode) =
    let laidOut = fst (TreeOps.layoutTree newTree 0 50.0)
    match model.ActiveNest with
    | Some nId ->
        { model with Nests = model.Nests |> Map.add nId laidOut } |> Coloring.colorModel
    | None ->
        let finalLevels = TreeOps.syncHierarchy (model.Levels |> Map.add model.ActiveLevel laidOut) model.LevelAnchors 0
        { model with Levels = finalLevels } |> Coloring.colorModel

let rec private flattenNodes (node: TreeNode) : TreeNode list =
    node :: (node.Children |> List.collect flattenNodes)

let private normalizeName (s: string) =
    Regex.Replace(s.Trim().ToLowerInvariant(), @"\s+", " ")

let private toTitleCase (s: string) =
    let trimmed = s.Trim()
    if String.IsNullOrWhiteSpace trimmed then trimmed
    else
        trimmed.Split([| ' ' |], StringSplitOptions.RemoveEmptyEntries)
        |> Array.map (fun w ->
            if w.Length = 1 then w.ToUpperInvariant()
            else string (Char.ToUpperInvariant w.[0]) + w.Substring(1))
        |> String.concat " "

let private findNodeByNameOrSelected (nameOpt: string option) (model: SubModel) : TreeNode option =
    let tree = getCurrentTree model
    let all = flattenNodes tree
    match nameOpt with
    | Some raw when not (String.IsNullOrWhiteSpace raw) ->
        let q = normalizeName raw
        if q = "selected" || q = "this" || q = "current" then
            model.SelectedNodeId |> Option.bind (fun id -> TreeOps.findNodeById id tree)
        else
            all |> List.tryFind (fun n -> normalizeName n.Name = q)
            |> Option.orElseWith (fun () -> all |> List.tryFind (fun n -> (normalizeName n.Name).Contains(q)))
            |> Option.orElseWith (fun () -> all |> List.tryFind (fun n -> q.Contains(normalizeName n.Name)))
    | _ ->
        model.SelectedNodeId |> Option.bind (fun id -> TreeOps.findNodeById id tree)

let private findTargetParentOrRoot (nameOpt: string option) (model: SubModel) : TreeNode =
    let tree = getCurrentTree model
    match findNodeByNameOrSelected nameOpt model with
    | Some n -> n
    | None -> tree

let private isNestAnchor (id: Guid) (model: SubModel) =
    model.NestAnchors |> Map.exists (fun _ anchorId -> anchorId = id)

let private tryMatch (pattern: string) (input: string) : Match option =
    let m = Regex.Match(input, pattern, RegexOptions.IgnoreCase)
    if m.Success then Some m else None

let private toAlternation (words: string list) =
    words
    |> List.sortByDescending (fun w -> w.Length)
    |> List.map Regex.Escape
    |> String.concat "|"

let private normalizeSpokenNumbers (text: string) =
    let tens = [ "twenty", 20; "thirty", 30; "forty", 40; "fifty", 50; "sixty", 60; "seventy", 70; "eighty", 80; "ninety", 90 ]
    let units = [ "one", 1; "two", 2; "three", 3; "four", 4; "five", 5; "six", 6; "seven", 7; "eight", 8; "nine", 9 ]
    let withCompounds =
        (text, tens)
        ||> List.fold (fun acc (tWord, tVal) ->
            (acc, units)
            ||> List.fold (fun inner (uWord, uVal) ->
                Regex.Replace(inner, sprintf @"\b%s[\s-]+%s\b" tWord uWord, string (tVal + uVal), RegexOptions.IgnoreCase)))
    (withCompounds, VoiceTreeVocabulary.numberWords)
    ||> List.fold (fun acc (word, num) ->
        Regex.Replace(acc, sprintf @"\b%s\b" (Regex.Escape word), string num, RegexOptions.IgnoreCase))

let private preprocessTranscript (transcript: string) =
    let cleaned = Regex.Replace(transcript.Trim(), @"[.,!?]+$", "").Trim().ToLowerInvariant()
    let corrected =
        (cleaned, VoiceTreeVocabulary.speechCorrections)
        ||> List.fold (fun acc (bad, good) ->
            Regex.Replace(acc, sprintf @"\b%s\b" (Regex.Escape bad), good, RegexOptions.IgnoreCase))
    let withoutLeading =
        let pattern = sprintf @"^(?:%s)\s+" (toAlternation VoiceTreeVocabulary.leadingFillers)
        Regex.Replace(corrected, pattern, "", RegexOptions.IgnoreCase)
    let withoutNoise =
        let pattern = sprintf @"\b(?:%s)\b" (toAlternation VoiceTreeVocabulary.noiseWords)
        Regex.Replace(withoutLeading, pattern, " ", RegexOptions.IgnoreCase)
    withoutNoise
    |> normalizeSpokenNumbers
    |> normalizeName

/// Parses a spoken command deterministically and applies it to the SubModel.
let applyVoiceCommand (transcript: string) (model: SubModel) : VoiceTreeResult =
    let clean = Regex.Replace(transcript.Trim(), @"[.,!?]+$", "").Trim()
    let lower = preprocessTranscript transcript

    if String.IsNullOrWhiteSpace lower then
        VoiceError "No speech detected. Try again."
    elif lower = "__unsupported__" then
        VoiceError "Speech recognition is not supported in this browser."
    elif VoiceTreeVocabulary.undoWords |> List.contains lower then
        TriggerUndo
    elif VoiceTreeVocabulary.redoWords |> List.contains lower then
        TriggerRedo
    elif VoiceTreeVocabulary.weaveWords |> List.contains lower then
        TriggerWeave
    elif List.contains lower [ "reset"; "reset graph"; "reset tree"; "reset layout"; "reset all"; "clear graph"; "clear tree"; "clear layout"; "clear all"; "delete graph"; "delete tree"; "delete layout"; "delete all"; "delete everything"; "start over" ] then
        TriggerReset
    elif List.contains lower [ "tutorial"; "start tutorial"; "open tutorial"; "show tutorial"; "help tutorial"; "onboarding"; "guide me" ] then
        TriggerTutorial None
    elif List.contains lower [ "basic tutorial"; "tutorial basic" ] then
        TriggerTutorial (Some "basic")
    elif List.contains lower [ "hierarchy tutorial"; "tutorial hierarchy" ] then
        TriggerTutorial (Some "hierarchy")
    elif List.contains lower [ "levels tutorial"; "level tutorial"; "tutorial levels" ] then
        TriggerTutorial (Some "levels")
    elif List.contains lower [ "nests tutorial"; "nest tutorial"; "tutorial nests" ] then
        TriggerTutorial (Some "nests")
    elif VoiceTreeVocabulary.exitNestWords |> List.contains lower then
        let nextModel = { model with ActiveNest = None; ActiveMenuId = None; SelectedNodeId = None } |> Coloring.colorModel
        TreeUpdated (nextModel, sprintf "Switched to Level %d" model.ActiveLevel, false)
    else
        let tree = getCurrentTree model
        let lvlAlt = toAlternation VoiceTreeVocabulary.levelWords
        let selAlt = toAlternation VoiceTreeVocabulary.selectWords
        let elvAlt = toAlternation VoiceTreeVocabulary.elevateWords
        let nestAlt = toAlternation VoiceTreeVocabulary.nestWords
        let moveAlt = toAlternation VoiceTreeVocabulary.moveWords
        let delAlt = toAlternation VoiceTreeVocabulary.deleteWords
        let renAlt = toAlternation VoiceTreeVocabulary.renameWords
        let hgtAlt = toAlternation VoiceTreeVocabulary.heightWords
        let rszAlt = toAlternation VoiceTreeVocabulary.resizeWords
        let addAlt = toAlternation VoiceTreeVocabulary.addWords

        // 1. Switch level: "level 1" / "floor 0"
        match tryMatch (sprintf @"^(?:%s)\s+(\d+)$" lvlAlt) lower with
        | Some m ->
            let lvl = int m.Groups.[1].Value
            if model.Levels.ContainsKey lvl then
                let nextModel = { model with ActiveLevel = lvl; ActiveNest = None; ActiveMenuId = None; SelectedNodeId = None } |> Coloring.colorModel
                TreeUpdated (nextModel, sprintf "Switched to Level %d" lvl, false)
            else
                VoiceError (sprintf "Level %d does not exist." lvl)
        | None ->

        // 2. Switch nest: "open nest 1" / "switch to nest 1"
        match tryMatch @"^(?:open|switch to|go to)?\s*nest\s+(\d+)$" lower with
        | Some m ->
            let nId = int m.Groups.[1].Value
            if model.Nests.ContainsKey nId then
                let parentLvl =
                    model.NestAnchors |> Map.tryFind nId
                    |> Option.bind (fun aid -> model.Levels |> Map.tryPick (fun lvl root -> TreeOps.findNodeById aid root |> Option.map (fun _ -> lvl)))
                    |> Option.defaultValue model.ActiveLevel
                let nextModel = { model with ActiveLevel = parentLvl; ActiveNest = Some nId; ActiveMenuId = None; SelectedNodeId = None } |> Coloring.colorModel
                TreeUpdated (nextModel, sprintf "Switched to Nest N%d" nId, false)
            else
                VoiceError (sprintf "Nest N%d does not exist." nId)
        | None ->

        // 3. Select node: "select <name>"
        match tryMatch (sprintf @"^(?:%s)\s+(.+)$" selAlt) lower with
        | Some m ->
            let targetName = m.Groups.[1].Value
            match findNodeByNameOrSelected (Some targetName) model with
            | Some node ->
                let nextModel = { model with SelectedNodeId = Some node.Id; ActiveMenuId = None; ConfirmingId = None }
                TreeUpdated (nextModel, sprintf "Selected \"%s\"" node.Name, false)
            | None -> VoiceError (sprintf "Could not find \"%s\"." targetName)
        | None ->

        // 4. Elevate node: "elevate <name>" or "elevate"
        match tryMatch (sprintf @"^(?:%s)(?:\s+(.+))?$" elvAlt) lower with
        | Some m ->
            let targetOpt = if m.Groups.[1].Success then Some m.Groups.[1].Value else None
            match findNodeByNameOrSelected targetOpt model with
            | Some node when Actions.elevateActionLogic.IsApplicable model node ->
                let nextModel, _ = Actions.elevateActionLogic.Execute model node
                TreeUpdated (nextModel, sprintf "Elevated \"%s\" to next level" node.Name, true)
            | Some node -> VoiceError (sprintf "Cannot elevate \"%s\"." node.Name)
            | None -> VoiceError "Select or name a room to elevate."
        | None ->

        // 5. Nest node: "nest [into] <name>" or "nest"
        match tryMatch (sprintf @"^(?:%s)(?:\s+(?:into|inside|under)?\s*(.+))?$" nestAlt) lower with
        | Some m ->
            let targetOpt = if m.Groups.[1].Success && not (String.IsNullOrWhiteSpace m.Groups.[1].Value) then Some m.Groups.[1].Value else None
            match findNodeByNameOrSelected targetOpt model with
            | Some node when Actions.nestActionLogic.IsApplicable model node ->
                let nextModel, _ = Actions.nestActionLogic.Execute model node
                TreeUpdated (nextModel, sprintf "Created nest inside \"%s\"" node.Name, true)
            | Some node -> VoiceError (sprintf "Cannot nest inside \"%s\"." node.Name)
            | None -> VoiceError "Select or name a room to nest into."
        | None ->

        // 6. Move / Reparent node: "move <src> (before|after|to|under|into) <target>"
        //    or "make <src> child of <target>"
        match tryMatch (sprintf @"^(?:%s)\s+(.+?)\s+(before|after|to|under|into|inside|as\s+child\s+of)\s+(.+)$" moveAlt) lower
              |> Option.orElseWith (fun () -> tryMatch @"^(?:make|set)\s+(.+?)\s+(?:as\s+)?(child\s+of)\s+(.+)$" lower) with
        | Some m ->
            let srcName = m.Groups.[1].Value
            let prep = m.Groups.[2].Value.ToLowerInvariant()
            let dstName = m.Groups.[3].Value
            match findNodeByNameOrSelected (Some srcName) model, findNodeByNameOrSelected (Some dstName) model with
            | Some sn, Some tn when sn.Id <> tn.Id && not (TreeOps.isDescendant tn.Id sn) ->
                if (prep <> "before" && prep <> "after") && isNestAnchor tn.Id model then
                    VoiceError (sprintf "Cannot move \"%s\" under nest anchor \"%s\"." sn.Name tn.Name)
                else
                    let (rootWithoutSource, extracted) = TreeOps.extractNode sn.Id tree
                    match rootWithoutSource, extracted with
                    | Some rs, Some ex ->
                        let reordered =
                            match prep with
                            | "before" -> TreeOps.insertBefore tn.Id ex rs
                            | "after" -> TreeOps.insertAfter tn.Id ex rs
                            | _ -> TreeOps.attachChild tn.Id ex rs
                        let nextModel = updateCurrentTree model reordered
                        let finalModel = { nextModel with SelectedNodeId = Some sn.Id }
                        let msg =
                            if prep.Contains("child") then sprintf "Made \"%s\" a child of \"%s\"" sn.Name tn.Name
                            else sprintf "Moved \"%s\" %s \"%s\"" sn.Name prep tn.Name
                        TreeUpdated (finalModel, msg, true)
                    | _ -> VoiceError (sprintf "Cannot move \"%s\"." sn.Name)
            | Some _, Some _ -> VoiceError "Cannot move a room into itself or its child."
            | None, Some tn when prep.Contains("child") ->
                if isNestAnchor tn.Id model then
                    VoiceError (sprintf "Cannot add child under nest anchor \"%s\"." tn.Name)
                else
                    let newName = toTitleCase srcName
                    let newNode = { Id = Guid.NewGuid(); Name = newName; Weight = "10"; X = 0.0; Y = 0.0; Children = []; Level = tn.Level; Extrusion = 3.0; Base = None; Color = None }
                    let updated = TreeOps.updateNodeById tn.Id (fun p -> { p with Children = p.Children @ [newNode] }) tree
                    let nextModel = updateCurrentTree model updated
                    TreeUpdated ({ nextModel with SelectedNodeId = Some newNode.Id }, sprintf "Created \"%s\" as child of \"%s\"" newName tn.Name, true)
            | None, _ -> VoiceError (sprintf "Could not find \"%s\"." srcName)
            | _, None -> VoiceError (sprintf "Could not find \"%s\"." dstName)
        | None ->

        // 7. Delete node: "delete <name>" / "remove <name>"
        match tryMatch (sprintf @"^(?:%s)(?:\s+(.+))?$" delAlt) lower with
        | Some m ->
            let targetOpt = if m.Groups.[1].Success then Some m.Groups.[1].Value else None
            match targetOpt |> Option.map normalizeName with
            | Some ("graph" | "tree" | "layout" | "all" | "everything") ->
                TriggerReset
            | _ ->
                match findNodeByNameOrSelected targetOpt model with
                | Some node when Actions.deleteActionLogic.IsApplicable model node ->
                    let nextModel, _ = Actions.deleteActionLogic.Execute model node
                    TreeUpdated (nextModel, sprintf "Deleted \"%s\"" node.Name, true)
                | Some node -> VoiceError (sprintf "Cannot delete \"%s\" (it may anchor a level or nest)." node.Name)
                | None -> VoiceError "Select or name a room to delete."
        | None ->

        // 8. Rename node: "rename <old> to <new>" or "rename [to] <new>"
        match tryMatch (sprintf @"^(?:%s)\s+(?:(.+?)\s+to\s+)?(.+)$" renAlt) lower with
        | Some m ->
            let oldOpt = if m.Groups.[1].Success then Some m.Groups.[1].Value else None
            let newName = toTitleCase m.Groups.[2].Value
            match findNodeByNameOrSelected oldOpt model with
            | Some node ->
                let updated = TreeOps.updateNodeById node.Id (fun n -> { n with Name = newName }) tree
                let nextModel = updateCurrentTree model updated
                TreeUpdated (nextModel, sprintf "Renamed \"%s\" to \"%s\"" node.Name newName, true)
            | None -> VoiceError "Select or name a room to rename."
        | None ->

        // 9. Set height / extrusion: "set height of <name> to <val>" / "extrude <name> to <val>" / "height <val>"
        match tryMatch (sprintf @"^(?:%s)(?:\s+of)?\s+(?:(.+?)\s+(?:to\s+)?)?(\d+(?:\.\d+)?)$" hgtAlt) lower with
        | Some m ->
            let targetOpt = if m.Groups.[1].Success && not (String.IsNullOrWhiteSpace m.Groups.[1].Value) then Some m.Groups.[1].Value else None
            let hVal = max 0.1 (float m.Groups.[2].Value)
            match findNodeByNameOrSelected targetOpt model with
            | Some node ->
                let updated = TreeOps.updateNodeById node.Id (fun n -> { n with Extrusion = hVal }) tree
                let nextModel = updateCurrentTree model updated
                TreeUpdated (nextModel, sprintf "Set height of \"%s\" to %g" node.Name hVal, true)
            | None -> VoiceError "Select or name a room to set height."
        | None ->

        // 10. Resize / weight: "resize <name> to <w>" / "set <name> to <w>" / "make <name> <w>"
        match tryMatch (sprintf @"^(?:%s)\s+(?:(.+?)\s+(?:to\s+)?)?(\d+(?:\.\d+)?)$" rszAlt) lower with
        | Some m ->
            let targetOpt = if m.Groups.[1].Success && not (String.IsNullOrWhiteSpace m.Groups.[1].Value) then Some m.Groups.[1].Value else None
            let wStr = (int (Math.Round(float m.Groups.[2].Value))).ToString()
            match findNodeByNameOrSelected targetOpt model with
            | Some node ->
                let updated = TreeOps.updateNodeById node.Id (fun n -> { n with Weight = wStr }) tree
                let nextModel = updateCurrentTree model updated
                TreeUpdated (nextModel, sprintf "Set \"%s\" area to %s" node.Name wStr, true)
            | None -> VoiceError "Select or name a room to resize."
        | None ->

        // 11. Create / Add child(ren):
        match tryMatch (sprintf @"^(?:%s)\s+(?:(\d+)\s+)?(?:child(?:ren)?)(?:\s+(?:named|called)\s+(.+?))?(?:\s+(?:of\s+size\s+|weight\s+)(\d+))?(?:\s+(?:to|under|in|into|of|for)\s+(.+))?$" addAlt) lower with
        | Some m ->
            let count = if m.Groups.[1].Success then min 10 (max 1 (int m.Groups.[1].Value)) else 1
            let rawName = if m.Groups.[2].Success && not (String.IsNullOrWhiteSpace m.Groups.[2].Value) then toTitleCase m.Groups.[2].Value else "Room"
            let weight = if m.Groups.[3].Success then m.Groups.[3].Value else "10"
            let parentOpt = if m.Groups.[4].Success then Some m.Groups.[4].Value else None
            let parent = findTargetParentOrRoot parentOpt model
            if isNestAnchor parent.Id model then
                VoiceError (sprintf "Cannot add child under nest anchor \"%s\"." parent.Name)
            else
                let newNodes =
                    [1 .. count] |> List.map (fun i ->
                        let finalName = if count > 1 then sprintf "%s %d" rawName i else rawName
                        { Id = Guid.NewGuid(); Name = finalName; Weight = weight; X = 0.0; Y = 0.0; Children = []; Level = parent.Level; Extrusion = 3.0; Base = None; Color = None })
                let updated = TreeOps.updateNodeById parent.Id (fun p -> { p with Children = p.Children @ newNodes }) tree
                let nextModel = updateCurrentTree model updated
                let finalModel = { nextModel with SelectedNodeId = Some (List.last newNodes).Id }
                let msg =
                    if count > 1 then sprintf "Created %d \"%s\" (%s) under \"%s\"" count rawName weight parent.Name
                    else sprintf "Created \"%s\" (%s) under \"%s\"" rawName weight parent.Name
                TreeUpdated (finalModel, msg, true)
        | None ->

        match tryMatch (sprintf @"^(?:%s)\s+(?:(\d+)\s+)?(.+?)(?:\s+(?:of\s+)?(\d+))?(?:\s+(?:as\s+child\s+of|to|under|in|into)\s+(.+))?$" addAlt) lower with
        | Some m ->
            let count = if m.Groups.[1].Success then min 10 (max 1 (int m.Groups.[1].Value)) else 1
            let rawName = toTitleCase m.Groups.[2].Value
            let weight = if m.Groups.[3].Success then m.Groups.[3].Value else "10"
            let parentOpt = if m.Groups.[4].Success then Some m.Groups.[4].Value else None
            let parent = findTargetParentOrRoot parentOpt model
            if isNestAnchor parent.Id model then
                VoiceError (sprintf "Cannot add child under nest anchor \"%s\"." parent.Name)
            else
                let newNodes =
                    [1 .. count] |> List.map (fun i ->
                        let finalName = if count > 1 then sprintf "%s %d" rawName i else rawName
                        { Id = Guid.NewGuid(); Name = finalName; Weight = weight; X = 0.0; Y = 0.0; Children = []; Level = parent.Level; Extrusion = 3.0; Base = None; Color = None })
                let updated = TreeOps.updateNodeById parent.Id (fun p -> { p with Children = p.Children @ newNodes }) tree
                let nextModel = updateCurrentTree model updated
                let finalModel = { nextModel with SelectedNodeId = Some (List.last newNodes).Id }
                let msg =
                    if count > 1 then sprintf "Added %d \"%s\" (%s) under \"%s\"" count rawName weight parent.Name
                    else sprintf "Added \"%s\" (%s) under \"%s\"" rawName weight parent.Name
                TreeUpdated (finalModel, msg, true)
        | None ->
            VoiceError (sprintf "Unrecognized command: \"%s\"" clean)
