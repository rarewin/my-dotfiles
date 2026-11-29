# Windows ネイティブ環境用 セットアップスクリプト (Zed / Emacs / Vim)
# PowerShell で実行してください:
#   powershell -ExecutionPolicy Bypass -File .\install.ps1

$ErrorActionPreference = "Stop"
$DotfilesDir = Split-Path -Parent $MyInvocation.MyCommand.Definition

Add-Type -TypeDefinition @"
using System;
using System.Runtime.InteropServices;

public class Win32HardLink {
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)]
    public static extern bool CreateHardLink(
        string lpFileName,
        string lpExistingFileName,
        IntPtr lpSecurityAttributes);
}
"@

function New-DotfileHardLink {
    param (
        [string]$Source,
        [string]$Destination
    )

    $Created = [Win32HardLink]::CreateHardLink($Destination, $Source, [IntPtr]::Zero)
    if (-not $Created) {
        $ErrorCode = [Runtime.InteropServices.Marshal]::GetLastWin32Error()
        throw "CreateHardLink failed with Win32 error $ErrorCode"
    }
}

function Set-DotfileLink {
    param (
        [string]$Source,
        [string]$Destination
    )

    if (-not (Test-Path -LiteralPath $Source)) {
        Write-Warning "[SKIP] Source not found: $Source"
        return
    }

    $SourceItem = Get-Item -LiteralPath $Source -Force
    if ($SourceItem.LinkType -eq "SymbolicLink" -or $SourceItem.LinkType -eq "Junction") {
        $ResolvedSource = (Resolve-Path -LiteralPath $Source -ErrorAction SilentlyContinue).Path
        if (-not $ResolvedSource -or
            [IO.Path]::GetFullPath($ResolvedSource).TrimEnd('\') -eq [IO.Path]::GetFullPath($Source).TrimEnd('\')) {
            Write-Warning "[SKIP] Source is a broken or self-referencing link: $Source"
            return
        }
        $Source = $ResolvedSource
    }
    else {
        $Source = $SourceItem.FullName
    }

    $ParentDir = Split-Path -Parent $Destination
    if (-not (Test-Path -LiteralPath $ParentDir)) {
        New-Item -ItemType Directory -Path $ParentDir -Force | Out-Null
    }

    if (Test-Path -LiteralPath $Destination) {
        $DestinationItem = Get-Item -LiteralPath $Destination -Force
        $ResolvedDestination = $DestinationItem.FullName
        if ($DestinationItem.LinkType) {
            $ResolvedDestination = (Resolve-Path -LiteralPath $Destination -ErrorAction SilentlyContinue).Path
        }

        if ($ResolvedDestination -and
            [IO.Path]::GetFullPath($ResolvedDestination).TrimEnd('\') -eq [IO.Path]::GetFullPath($Source).TrimEnd('\')) {
            Write-Host "[OK]      $Destination already linked to $Source"
            return
        }

        if ($DestinationItem.LinkType -eq "SymbolicLink" -or $DestinationItem.LinkType -eq "HardLink") {
            Remove-Item -LiteralPath $Destination -Force
        } else {
            $Timestamp = Get-Date -Format "yyyyMMddHHmmss"
            $Backup = "$Destination.bak.$Timestamp"
            Write-Host "[BACKUP]  $Destination -> $Backup"
            Move-Item -LiteralPath $Destination -Destination $Backup -Force
        }
    }

    try {
        New-DotfileHardLink -Source $Source -Destination $Destination
        Write-Host "[LINKED]  $Destination -> $Source (HardLink)"
    } catch {
        # 異なるドライブや対応していないファイルシステムではコピーにフォールバック
        try {
            Copy-Item -LiteralPath $Source -Destination $Destination -Force
            Write-Host "[COPIED]  $Destination <- $Source (Copied)"
        } catch {
            New-Item -ItemType SymbolicLink -Path $Destination -Target $Source -Force | Out-Null
            Write-Host "[LINKED]  $Destination -> $Source (SymbolicLink)"
        }
    }
}

Write-Host "=== Deploying Windows native configs from $DotfilesDir ==="

# 1. Zed (%APPDATA%\Zed)
$ZedAppData = Join-Path $env:APPDATA "Zed"
Set-DotfileLink -Source (Join-Path $DotfilesDir ".config\zed\settings.json") -Destination (Join-Path $ZedAppData "settings.json")
Set-DotfileLink -Source (Join-Path $DotfilesDir ".config\zed\keymap.json")   -Destination (Join-Path $ZedAppData "keymap.json")

# 2. Emacs (%APPDATA%\.emacs.d\init.el および %USERPROFILE%\.emacs.d\init.el)
$EmacsAppDataDir = Join-Path $env:APPDATA ".emacs.d"
$EmacsHomeDir    = Join-Path $env:USERPROFILE ".emacs.d"
foreach ($EmacsDir in @($EmacsAppDataDir, $EmacsHomeDir)) {
    if (Test-Path -LiteralPath $EmacsDir) {
        $EmacsDirItem = Get-Item -LiteralPath $EmacsDir -Force
        if ($EmacsDirItem.LinkType -eq "SymbolicLink" -or $EmacsDirItem.LinkType -eq "Junction") {
            Remove-Item -LiteralPath $EmacsDir -Force
            New-Item -ItemType Directory -Path $EmacsDir -Force | Out-Null
        }
    }
}
Set-DotfileLink -Source (Join-Path $DotfilesDir ".emacs.d\init.el") -Destination (Join-Path $EmacsAppDataDir "init.el")
if ($EmacsHomeDir -ne $EmacsAppDataDir) {
    Set-DotfileLink -Source (Join-Path $DotfilesDir ".emacs.d\init.el") -Destination (Join-Path $EmacsHomeDir "init.el")
}

# 3. Vim (%USERPROFILE%\_vimrc および %USERPROFILE%\.vimrc)
Set-DotfileLink -Source (Join-Path $DotfilesDir ".vimrc") -Destination (Join-Path $env:USERPROFILE "_vimrc")
Set-DotfileLink -Source (Join-Path $DotfilesDir ".vimrc") -Destination (Join-Path $env:USERPROFILE ".vimrc")

Write-Host "=== Windows setup complete ==="
