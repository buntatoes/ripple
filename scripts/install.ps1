# SPDX-License-Identifier: MIT-CMU
# Copyright (c) 2026 buntatoes
#
# Build and install ripple on Windows via PowerShell (requires GHC), add its
# bin directory to the user PATH, and create Start Menu and Desktop shortcuts.
#
# Remote usage (PowerShell):
#   irm https://raw.githubusercontent.com/buntatoes/ripple/main/scripts/install.ps1 | iex
#
# Local checkout usage:
#   .\scripts\install.ps1 -Local [-Prefix DIR] [-Ref REF] [-SkipTest] [-NoPathUpdate] [-NoShortcuts]

[CmdletBinding()]
param(
    [string]$Prefix = "",
    [string]$Ref = $(if ($env:RIPPLE_REF) { $env:RIPPLE_REF } else { "main" }),
    [string]$ArchiveUrl = $(if ($env:RIPPLE_ARCHIVE) { $env:RIPPLE_ARCHIVE } else { "" }),
    [string]$Ghc = "ghc",
    [switch]$Local,
    [switch]$SkipTest,
    [switch]$NoPathUpdate,
    [switch]$NoShortcuts
)

& {
    $ErrorActionPreference = "Stop"
    Set-StrictMode -Version Latest

    if ([string]::IsNullOrWhiteSpace($Prefix)) {
        if ($env:RIPPLE_PREFIX) {
            $Prefix = $env:RIPPLE_PREFIX
        } elseif ($env:LOCALAPPDATA) {
            $Prefix = Join-Path $env:LOCALAPPDATA "Programs\ripple"
        } elseif ($env:USERPROFILE) {
            $Prefix = Join-Path $env:USERPROFILE ".local\ripple"
        } else {
            throw "Unable to determine install prefix; pass -Prefix DIR."
        }
    }

    if (-not (Get-Command $Ghc -ErrorAction SilentlyContinue)) {
        throw "GHC compiler '$Ghc' not found in PATH. Install GHC (for example via ghcup) and re-run."
    }

    if ([string]::IsNullOrWhiteSpace($ArchiveUrl)) {
        $ArchiveUrl = "https://github.com/buntatoes/ripple/archive/$Ref.zip"
    }

    $TempDir = $null
    try {
        $ScriptDir = if ((Test-Path variable:PSScriptRoot) -and $PSScriptRoot) { $PSScriptRoot } else { "" }
        if ($Local) {
            if (-not $ScriptDir) {
                throw "ripple install: -Local requires running scripts\install.ps1 from a checkout."
            }
            $SrcDir = Split-Path -Parent $ScriptDir
        } else {
            try {
                if ($PSVersionTable.PSEdition -eq "Desktop" -or -not $PSVersionTable.PSEdition) {
                    [Net.ServicePointManager]::SecurityProtocol = [Net.ServicePointManager]::SecurityProtocol -bor [Net.SecurityProtocolType]::Tls12
                }
            } catch {
                Write-Verbose "Could not update TLS protocol settings: $_"
            }

            $TempDir = Join-Path ([System.IO.Path]::GetTempPath()) ("ripple-install-" + [System.Guid]::NewGuid().ToString("N"))
            New-Item -ItemType Directory -Force -Path $TempDir | Out-Null
            $ZipPath = Join-Path $TempDir "ripple.zip"

            Write-Host "Downloading ripple source archive ($Ref)..."
            Invoke-WebRequest -Uri $ArchiveUrl -OutFile $ZipPath -UseBasicParsing
            Expand-Archive -Path $ZipPath -DestinationPath $TempDir -Force

            $SrcDir = Get-ChildItem -Path $TempDir -Directory |
                Where-Object { (Test-Path (Join-Path $_.FullName "src\Main.hs")) -and (Test-Path (Join-Path $_.FullName "ripple.cabal")) } |
                Select-Object -First 1 -ExpandProperty FullName

            if (-not $SrcDir) {
                throw "Failed to locate extracted ripple source directory."
            }
        }

        # Build inline so remote `irm | iex` works even under ExecutionPolicy Restricted.
        Push-Location $SrcDir
        try {
            $BuildDir = Join-Path $SrcDir "build"
            $OutBinDir = Join-Path $SrcDir "bin"
            $BuiltExe = Join-Path $OutBinDir "ripple.exe"
            New-Item -ItemType Directory -Force -Path $BuildDir | Out-Null
            New-Item -ItemType Directory -Force -Path $OutBinDir | Out-Null

            $GhcArgs = @(
                "-O2",
                "-threaded",
                "-rtsopts",
                "-with-rtsopts=-N",
                "-Wall",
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

            if (-not $SkipTest) {
                Write-Host "Running self-test..."
                & $BuiltExe self-test
                if ($LASTEXITCODE -ne 0) {
                    throw "ripple self-test failed with exit code $LASTEXITCODE."
                }
            }
        } finally {
            Pop-Location
        }

        $BinDir = Join-Path $Prefix "bin"
        New-Item -ItemType Directory -Force -Path $BinDir | Out-Null
        $DestExe = Join-Path $BinDir "ripple.exe"
        $TmpExe = Join-Path $BinDir ("ripple.exe.tmp." + [System.Guid]::NewGuid().ToString("N"))
        Copy-Item -Force $BuiltExe $TmpExe
        Move-Item -Force $TmpExe $DestExe
        Write-Host "Installed ripple to $DestExe"

        if (-not $NoPathUpdate) {
            $UserPath = [Environment]::GetEnvironmentVariable("Path", "User")
            $Entries = @()
            if ($UserPath) {
                $Entries = $UserPath -split ";" | Where-Object { $_ -ne "" }
            }
            $NormalizedBin = $BinDir.TrimEnd("\")
            $AlreadyPresent = $false
            foreach ($Entry in $Entries) {
                if ($Entry.TrimEnd("\") -ieq $NormalizedBin) {
                    $AlreadyPresent = $true
                    break
                }
            }
            if (-not $AlreadyPresent) {
                $TrimmedPath = if ($UserPath) { $UserPath.TrimEnd(";") } else { "" }
                $NewPath = if ([string]::IsNullOrEmpty($TrimmedPath)) { $BinDir } else { "$TrimmedPath;$BinDir" }
                [Environment]::SetEnvironmentVariable("Path", $NewPath, "User")
                Write-Host "Added $BinDir to your user PATH. Open a new terminal to use 'ripple'."
            }
        }

        if (-not $NoShortcuts) {
            $WshShell = New-Object -ComObject WScript.Shell
            $WorkingDir = if ($env:USERPROFILE) { $env:USERPROFILE } else { $BinDir }
            $CmdTarget = if ($env:ComSpec) { $env:ComSpec } else { "cmd.exe" }
            $ShortcutArgs = "/k `"`"$DestExe`" --help`""

            if ($env:APPDATA) {
                try {
                    $StartMenuDir = Join-Path $env:APPDATA "Microsoft\Windows\Start Menu\Programs"
                    New-Item -ItemType Directory -Force -Path $StartMenuDir | Out-Null
                    $StartShortcutPath = Join-Path $StartMenuDir "ripple.lnk"
                    $StartShortcut = $WshShell.CreateShortcut($StartShortcutPath)
                    $StartShortcut.TargetPath = $CmdTarget
                    $StartShortcut.Arguments = $ShortcutArgs
                    $StartShortcut.WorkingDirectory = $WorkingDir
                    $StartShortcut.Description = "Multi-repo status matrix, dependency graph, doctor, and streaming test runner"
                    $StartShortcut.Save()
                    Write-Host "Start Menu shortcut created at $StartShortcutPath"
                } catch {
                    Write-Warning "Could not create Start Menu shortcut: $_"
                }
            }

            try {
                $DesktopDir = [Environment]::GetFolderPath("Desktop")
                if (-not $DesktopDir -and $env:USERPROFILE) {
                    $DesktopDir = Join-Path $env:USERPROFILE "Desktop"
                }
                if ($DesktopDir) {
                    New-Item -ItemType Directory -Force -Path $DesktopDir | Out-Null
                    $DesktopShortcutPath = Join-Path $DesktopDir "ripple.lnk"
                    $DesktopShortcut = $WshShell.CreateShortcut($DesktopShortcutPath)
                    $DesktopShortcut.TargetPath = $CmdTarget
                    $DesktopShortcut.Arguments = $ShortcutArgs
                    $DesktopShortcut.WorkingDirectory = $WorkingDir
                    $DesktopShortcut.Description = "Multi-repo status matrix, dependency graph, doctor, and streaming test runner"
                    $DesktopShortcut.Save()
                    Write-Host "Desktop shortcut created at $DesktopShortcutPath"
                }
            } catch {
                Write-Warning "Could not create Desktop shortcut: $_"
            }
        }
    } finally {
        if ($TempDir -and (Test-Path $TempDir)) {
            Remove-Item -Recurse -Force $TempDir -ErrorAction SilentlyContinue
        }
    }
}
