/// <summary>
/// Declarative vocabulary, synonyms, spoken-number mappings, and speech-recognition
/// corrections for deterministic voice editing of the interactive node tree.
/// Add new synonyms or phrases here without modifying parser logic.
/// </summary>
module VoiceTreeVocabulary

/// Common Web Speech API misrecognitions -> canonical phrases.
let speechCorrections : (string * string) list =
    [
        "high weave", "hyweave"
        "hi weave", "hyweave"
        "hive", "hyweave"
        "on do", "undo"
        "re do", "redo"
        "exit next", "exit nest"
        "open next", "open nest"
        "elevated", "elevate"
        "nested", "nest"
        "deleted", "delete"
        "selected", "select"
    ]

/// Polite / filler prefixes stripped from the start of spoken commands.
let leadingFillers : string list =
    [
        "please"
        "can you please"
        "could you please"
        "can you"
        "could you"
        "would you"
        "just"
        "hey"
        "ok"
        "okay"
    ]

/// Standalone noise words stripped anywhere in the command.
let noiseWords : string list =
    [
        "please"
        "the"
        "a"
        "an"
        "node"
    ]

/// Spoken number words -> digits.
let numberWords : (string * int) list =
    [
        "zero", 0; "one", 1; "two", 2; "three", 3; "four", 4
        "five", 5; "six", 6; "seven", 7; "eight", 8; "nine", 9
        "ten", 10; "eleven", 11; "twelve", 12; "thirteen", 13; "fourteen", 14
        "fifteen", 15; "sixteen", 16; "seventeen", 17; "eighteen", 18; "nineteen", 19
        "twenty", 20; "thirty", 30; "forty", 40; "fifty", 50
        "sixty", 60; "seventy", 70; "eighty", 80; "ninety", 90
        "hundred", 100
    ]

/// Verb synonym lists per tree command category.
let undoWords       = [ "undo"; "revert"; "step back" ]
let redoWords       = [ "redo"; "step forward" ]
let weaveWords      = [ "weave"; "hyweave"; "generate layout"; "render"; "generate"; "build layout" ]
let exitNestWords   = [ "exit nest"; "back to level"; "leave nest"; "close nest" ]
let levelWords      = [ "level"; "floor"; "story"; "storey" ]
let selectWords     = [ "select"; "focus"; "pick"; "choose"; "highlight"; "open" ]
let elevateWords    = [ "elevate"; "promote"; "lift"; "raise" ]
let nestWords       = [ "nest"; "embed" ]
let moveWords       = [ "move"; "put"; "shift"; "place"; "transfer"; "reparent" ]
let deleteWords     = [ "delete"; "remove"; "drop"; "erase"; "clear" ]
let renameWords     = [ "rename"; "label"; "title"; "call" ]
let heightWords     = [ "set height"; "height"; "extrude"; "extrusion"; "tall" ]
let resizeWords     = [ "resize"; "scale"; "size"; "area"; "weight"; "set"; "make"; "change" ]
let addWords        = [ "add"; "create"; "insert"; "new"; "append"; "spawn" ]
