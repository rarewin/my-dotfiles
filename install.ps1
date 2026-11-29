# Windows ネイティブ環境用 セットアップスクリプト (Zed / Emacs / Vim)
# PowerShell で実行してください:
#   powershell -ExecutionPolicy Bypass -File .\install.ps1

$ErrorActionPreference = "Stop"
$DotfilesDir = Split-Path -Parent $MyInvocation.MyCommand.Definition

function Set-DotfileLink {
    param (
        [string]$Source,
        [string]$Destination
    )

    if (-not (Test-Path $Source)) {
        Write-Warning "[SKIP] Source not found: $Source"
        return
    }

    $ParentDir = Split-Path -Parent $Destination
    if (-not (Test-Path $ParentDir)) {
        New-Item -ItemType Directory -Path $ParentDir -Force | Out-Null
    }

    if (Test-Path $Destination) {
        $Item = Get-Item $Destination -Force
        if ($Item.LinkType -eq "SymbolicLink" -or $Item.LinkType -eq "HardLink") {
            Remove-Item $Destination -Force
        } else {
            $Timestamp = Get-Date -Format "yyyyMMddHHmmss"
            $Backup = "$Destination.bak.$Timestamp"
            Write-Host "[BACKUP]  $Destination -> $Backup"
            Move-Item $Destination $Backup -Force
        }
    }

    try {
        New-Item -ItemType SymbolicLink -Path $Destination -Target $Source -Force | Out-Null
        Write-Host "[LINKED]  $Destination -> $Source (SymbolicLink)"
    } catch {
        # 開発者モード無効または管理者権限なしの場合、同一ドライブならハードリンク、異なればコピーにフォールバック
        try {
            New-Item -ItemType HardLink -Path $Destination -Target $Source -Force | Out-Null
            Write-Host "[LINKED]  $Destination -> $Source (HardLink)"
        } catch {
            Copy-Item -Path $Source -Destination $Destination -Force
            Write-Host "[COPIED]  $Destination <- $Source (Copied; enable Windows Developer Mode for symlinks)"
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
Set-DotfileLink -Source (Join-Path $DotfilesDir ".emacs.d\init.el") -Destination (Join-Path $EmacsAppDataDir "init.el")
if ($EmacsHomeDir -ne $EmacsAppDataDir) {
    Set-DotfileLink -Source (Join-Path $DotfilesDir ".emacs.d\init.el") -Destination (Join-Path $EmacsHomeDir "init.el")
}

# 3. Vim (%USERPROFILE%\_vimrc および %USERPROFILE%\.vimrc)
Set-DotfileLink -Source (Join-Path $DotfilesDir ".vimrc") -Destination (Join-Path $env:USERPROFILE "_vimrc")
Set-DotfileLink -Source (Join-Path $DotfilesDir ".vimrc") -Destination (Join-Path $env:USERPROFILE ".vimrc")

Write-Host "=== Windows setup complete ==="
