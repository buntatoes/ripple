# SPDX-License-Identifier: MIT-CMU
# Copyright (c) 2026 buntatoes

param(
    [string]$Ghc = "ghc",
    [switch]$Clean,
    [switch]$SkipTest
)

$ErrorActionPreference = "Stop"
Set-StrictMode -Version Latest

$RepoRoot = Split-Path -Parent $PSScriptRoot
Push-Location $RepoRoot

try {
    $BuildDir = Join-Path $RepoRoot "build"
    $BinDir   = Join-Path $RepoRoot "bin"
    $Target   = Join-Path $BinDir "ripple.exe"

    if ($Clean) {
        if (Test-Path $BuildDir) { Remove-Item -Recurse -Force $BuildDir }
        if (Test-Path $Target)   { Remove-Item -Force $Target }
    }

    if (-not (Test-Path $BuildDir)) { New-Item -ItemType Directory -Path $BuildDir | Out-Null }
    if (-not (Test-Path $BinDir))   { New-Item -ItemType Directory -Path $BinDir | Out-Null }

    $GhcArgs = @(
        "-O2",
        "-threaded",
        "-rtsopts",
        "-with-rtsopts=-N",
        "-Wall",
        "-Werror",
        "-fhide-source-paths",
        "-optP-P",
        "-isrc",
        "-outputdir", "build",
        "-o", "bin\ripple.exe",
        "src\Main.hs"
    )

    Write-Host "Building bin\ripple.exe with $Ghc..."
    & $Ghc @GhcArgs
    if ($LASTEXITCODE -ne 0) {
        throw "GHC compilation failed with exit code $LASTEXITCODE."
    }

    Write-Host "Built $Target"

    if (-not $SkipTest) {
        Write-Host "Running self-test..."
        & $Target self-test
        if ($LASTEXITCODE -ne 0) {
            throw "ripple self-test failed with exit code $LASTEXITCODE."
        }
    }
}
finally {
    Pop-Location
}
