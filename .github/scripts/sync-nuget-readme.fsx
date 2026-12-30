open System.IO
open System.Text
open System.Text.RegularExpressions

let root = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "..", ".."))
let src = Path.Combine(root, "README.md")
let dst = Path.Combine(root, "src", "Hywe.Core", "README.md")

let mutable text = File.ReadAllText(src, Encoding.UTF8)

// 1. Replace relative banner image with raw.githubusercontent.com URL
text <-
    text.Replace(
        "![HYWE Banner](src/Hywe.Web/wwwroot/images/hyweLogoBanner.png)",
        "![HYWE Banner](https://raw.githubusercontent.com/vykrum/Hywe/main/src/Hywe.Web/wwwroot/images/hyweLogoBanner.png)"
    )

// 2. Replace GitHub-only video + user-attachments screenshot table with a clean sandbox link
text <-
    Regex.Replace(
        text,
        @"### Overview Video\r?\n.*?---\r?\n",
        "### Interactive Sandbox & Previews\n"
        + "Explore the live browser sandbox, video walkthrough, 2D SVG layouts, and WebGPU 3D massing at **[hywe.in](https://hywe.in)**.\n\n"
        + "---\n",
        RegexOptions.Singleline
    )

// 3. Replace Mermaid block with a plain-text architectural flow
text <-
    Regex.Replace(
        text,
        @"```mermaid\r?\n.*?```",
        "```text\n"
        + "Program Intent & Site Rules\n"
        + "  -> Lexel (AST) + Hexel (Q24 Lattice) + Goxel (Boundary Rasterization)\n"
        + "  -> Coxel (Clustering) <-> Opxel (Branch Resilience & Optimization)\n"
        + "  -> Xyxel (Planar Level Orchestration)\n"
        + "  -> Nexel (Nesting) + Zaxel (3D Volumetric Stacking)\n"
        + "  -> Asxel (Modular Decomposition & Assembly)\n"
        + "  -> Mexel (Compactness & Space Syntax Metrics)\n"
        + "```",
        RegexOptions.Singleline
    )

// 4. Strip GitHub alert markers (> [!IMPORTANT], > [!NOTE], etc.)
text <- Regex.Replace(text, @"^>\s*\[!(?:IMPORTANT|NOTE|TIP|WARNING|CAUTION)\]\s*\r?\n", "", RegexOptions.Multiline)

// 5. Convert LaTeX display/inline math to plain text for NuGet.org
text <-
    text
        .Replace(
            @"$$\text{Programmatic Intent} \longrightarrow \text{Relational Topology} \longrightarrow \text{Deterministic Permutations} \longrightarrow \text{Resolved Geometry}$$",
            "`Programmatic Intent -> Relational Topology -> Deterministic Permutations -> Resolved Geometry`"
        )
        .Replace(@"$$F(P, Q, L, O, I) \longrightarrow C$$", "`F(P, Q, L, O, I) -> C`")
        .Replace(
            @"$$\text{Design Intent} \longrightarrow \text{HYWE Syntax} \longrightarrow \text{24 Sequence Sweeps} \longrightarrow \text{Hynteract Ingestion} \longrightarrow \text{JSONL Spatial Corpus}$$",
            "`Design Intent -> HYWE Syntax -> 24 Sequence Sweeps -> Hynteract Ingestion -> JSONL Spatial Corpus`"
        )
        .Replace("$(AV|RV|EX)$", "`(AV|RV|EX)`")
        .Replace("$Q_{24}$", "Q24")
        .Replace(@"$\times$", "x")

for v in [ "P"; "Q"; "L"; "O"; "I"; "C" ] do
    text <- text.Replace($"${v}$", $"`{v}`")

// 6. Convert relative repository links to absolute GitHub URLs
for rel in [ "LICENSE"; "CONTRIBUTING.md"; "llms.txt" ] do
    text <- text.Replace($"]({rel})", $"](https://github.com/vykrum/Hywe/blob/main/{rel})")

File.WriteAllText(dst, text.Replace("\r\n", "\n"), UTF8Encoding(false))
printfn "Synced %s from %s" dst src
