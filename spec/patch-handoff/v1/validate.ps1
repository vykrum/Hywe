# Validates PatchHandoff v1.0 spec JSON files and fixture contract rules.
# Usage: powershell -ExecutionPolicy Bypass -File spec/patch-handoff/v1/validate.ps1

$ErrorActionPreference = "Stop"
$root = Split-Path -Parent $MyInvocation.MyCommand.Path

$jsonFiles = @(
    (Join-Path $root "patch-request.schema.json"),
    (Join-Path $root "patch-response.schema.json"),
    (Join-Path $root "fixtures\vr-seam.request.json"),
    (Join-Path $root "fixtures\vr-seam.response.json"),
    (Join-Path $root "fixtures\hr-seam.request.json"),
    (Join-Path $root "fixtures\hr-seam.response.json")
)

foreach ($path in $jsonFiles) {
    $null = Get-Content -Path $path -Raw | ConvertFrom-Json
    Write-Host "[OK] Parsed $(Split-Path -Leaf $path)"
}

function Assert-FixturePair([string]$reqPath, [string]$respPath) {
    $req = Get-Content -Path $reqPath -Raw | ConvertFrom-Json
    $resp = Get-Content -Path $respPath -Raw | ConvertFrom-Json

    if ($req.schemaVersion -ne "1.0" -or $resp.schemaVersion -ne "1.0") {
        throw "schemaVersion must be '1.0' for $reqPath / $respPath"
    }
    if ($req.patchId -ne $resp.patchId) {
        throw "patchId mismatch: $($req.patchId) vs $($resp.patchId)"
    }
    if ($req.orientation -ne $resp.orientation) {
        throw "orientation mismatch: $($req.orientation) vs $($resp.orientation)"
    }
    if ($req.cells.Count -ne $resp.cells.Count) {
        throw "cell count mismatch: $($req.cells.Count) vs $($resp.cells.Count)"
    }

    $reqCoords = $req.cells | ForEach-Object { "$($_.x),$($_.y)" } | Sort-Object
    $respCoords = $resp.cells | ForEach-Object { "$($_.x),$($_.y)" } | Sort-Object
    if (($reqCoords -join ";") -ne ($respCoords -join ";")) {
        throw "coordinate set mismatch in $respPath"
    }

    # Exact room area preservation
    $reqAreas = @{}
    $respAreas = @{}
    foreach ($c in $req.cells) { $reqAreas[$c.roomId] = [int]$reqAreas[$c.roomId] + 1 }
    foreach ($c in $resp.cells) { $respAreas[$c.roomId] = [int]$respAreas[$c.roomId] + 1 }
    foreach ($k in $reqAreas.Keys) {
        if ($reqAreas[$k] -ne $respAreas[$k]) {
            throw "area mismatch for roomId $k in $respPath"
        }
    }

    # Frozen cell preservation
    $respMap = @{}
    foreach ($c in $resp.cells) { $respMap["$($c.x),$($c.y)"] = $c }
    foreach ($c in $req.cells) {
        if ($c.frozen) {
            $rc = $respMap["$($c.x),$($c.y)"]
            if (-not $rc.frozen -or $rc.roomId -ne $c.roomId) {
                throw "frozen cell ($($c.x),$($c.y)) altered in $respPath"
            }
        }
    }

    Write-Host "[OK] Fixture pair valid: $($req.patchId) ($($req.orientation))"
}

Assert-FixturePair (Join-Path $root "fixtures\vr-seam.request.json") (Join-Path $root "fixtures\vr-seam.response.json")
Assert-FixturePair (Join-Path $root "fixtures\hr-seam.request.json") (Join-Path $root "fixtures\hr-seam.response.json")

Write-Host "All PatchHandoff v1.0 checks passed."
