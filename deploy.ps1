#Requires -Version 7.0
<#
.SYNOPSIS
    根据 linkfile.txt 创建 / 检查 / 移除配置符号链接。

.DESCRIPTION
    默认只做计划展示（dry-run）。确认无误后加 -Apply 才会真正修改文件系统。
    默认只处理目标位于本仓库内的条目；external 条目需显式加 -IncludeExternal。

.PARAMETER Apply
    真正执行修改。不加时仅打印计划。

.PARAMETER Force
    当链接位置已被普通文件/目录或其他链接占用时，先备份（.bak-时间戳）再替换。

.PARAMETER Uninstall
    移除指向本仓库的符号链接（不会删除仓库内容）；普通文件/目录不会被删除。

.PARAMETER IncludeExternal
    同时处理目标不在本仓库内的条目（即 linkfile.txt 中指向其他磁盘的映射）。

.PARAMETER LinkFile
    linkfile.txt 路径，默认仓库根目录下的 linkfile.txt。

.EXAMPLE
    .\deploy.ps1
    .\deploy.ps1 -Apply
    .\deploy.ps1 -Apply -Force
    .\deploy.ps1 -Uninstall -Apply
#>
param(
    [switch]$Apply,
    [switch]$Force,
    [switch]$Uninstall,
    [switch]$IncludeExternal,
    [string]$LinkFile = (Join-Path $PSScriptRoot 'linkfile.txt')
)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

$repoRoot = [IO.Path]::GetFullPath($PSScriptRoot).TrimEnd('\', '/')

function Write-Cyan { param($msg) Write-Host $msg -ForegroundColor Cyan }
function Write-Yellow { param($msg) Write-Host $msg -ForegroundColor Yellow }
function Write-Green { param($msg) Write-Host $msg -ForegroundColor Green }
function Write-Red { param($msg) Write-Host $msg -ForegroundColor Red }

function Expand-LinkPath {
    param([string]$RawPath)
    $path = $RawPath
    $path = $path.Replace('USERPROFILE', $env:USERPROFILE)
    $path = $path.Replace('APPDATA', $env:APPDATA)
    $path = $path.Replace('DATALOCAL', $env:LOCALAPPDATA)
    return [IO.Path]::GetFullPath($path)
}

function Normalize-Path {
    param([string]$Path)
    return [IO.Path]::GetFullPath($Path).TrimEnd('\', '/')
}

function Test-PathUnderRepo {
    param([string]$Path)
    $full = Normalize-Path $Path
    return $full.Equals($repoRoot, [StringComparison]::OrdinalIgnoreCase) -or
        $full.StartsWith($repoRoot + [IO.Path]::DirectorySeparatorChar, [StringComparison]::OrdinalIgnoreCase)
}

function Read-LinkMap {
    param([string]$Path)

    if (-not (Test-Path -LiteralPath $Path)) {
        throw "linkfile not found: $Path"
    }

    $entries = [System.Collections.Generic.List[object]]::new()
    $section = 'DIR'
    $lineNo = 0

    foreach ($rawLine in Get-Content -LiteralPath $Path) {
        $lineNo++
        $line = $rawLine.Trim()
        if (-not $line -or $line.StartsWith('#')) { continue }

        if ($line -match '^\[(DIR|FILE)\]$') {
            $section = $Matches[1]
            continue
        }

        if ($line -notmatch '^(?<link>\S+)\s+(?<target>.+)$') {
            Write-Yellow "  skip malformed line ${lineNo}: $line"
            continue
        }

        $entries.Add([pscustomobject]@{
            Kind   = $section
            Link   = Expand-LinkPath $Matches['link']
            Target = Normalize-Path $Matches['target']
        })
    }

    return $entries
}

function Get-LinkTarget {
    param([string]$Path)
    $item = Get-Item -LiteralPath $Path -Force -ErrorAction SilentlyContinue
    if (-not $item) { return $null }
    if (-not $item.LinkType) { return $null }
    $target = @($item.Target)[0]
    if (-not $target) { return $null }
    if (-not [IO.Path]::IsPathRooted($target)) {
        $target = Join-Path (Split-Path -Parent $Path) $target
    }
    return (Normalize-Path $target)
}

$mode = if ($Uninstall) { 'UNINSTALL' } elseif ($Apply) { 'APPLY' } else { 'DRY-RUN' }
Write-Cyan "======================================"
Write-Cyan "  Dotfiles link deploy ($mode)"
Write-Cyan "======================================"
Write-Host "Repo: $repoRoot"

$entries = Read-LinkMap -Path $LinkFile
$ok = 0
$changed = 0
$skipped = 0
$failed = 0

foreach ($entry in $entries) {
    $link = $entry.Link
    $target = $entry.Target
    $inRepo = Test-PathUnderRepo $target

    if (-not $inRepo -and -not $IncludeExternal) {
        $skipped++
        continue
    }

    if ($Uninstall) {
        $currentTarget = Get-LinkTarget -Path $link
        if (-not $currentTarget) {
            if (Test-Path -LiteralPath $link) {
                Write-Yellow "  skip (not a link): $link"
            } else {
                Write-Host "  absent: $link" -ForegroundColor DarkGray
            }
            continue
        }

        if (-not (Test-PathUnderRepo $currentTarget)) {
            Write-Yellow "  skip (external link): $link -> $currentTarget"
            continue
        }

        if (-not $Apply) {
            Write-Host "  [DRY-RUN] would remove link: $link -> $currentTarget"
            $changed++
            continue
        }

        try {
            Remove-Item -LiteralPath $link -Force
            Write-Green "  ✓ removed link: $link"
            $changed++
        } catch {
            Write-Red "  ✗ failed to remove ${link}: $($_.Exception.Message)"
            $failed++
        }
        continue
    }

    if (-not (Test-Path -LiteralPath $target)) {
        Write-Red "  ✗ target missing, skip: $link -> $target"
        $failed++
        continue
    }

    $existingItem = Get-Item -LiteralPath $link -Force -ErrorAction SilentlyContinue
    if ($existingItem) {
        $currentTarget = Get-LinkTarget -Path $link
        if ($currentTarget -and $currentTarget.Equals($target, [StringComparison]::OrdinalIgnoreCase)) {
            Write-Host "  ok: $link -> $target" -ForegroundColor DarkGray
            $ok++
            continue
        }

        $desc = if ($currentTarget) { "link -> $currentTarget" } else { "real $($existingItem.PSIsContainer ? 'directory' : 'file')" }
        if (-not $Force) {
            Write-Yellow "  conflict ($desc): $link  (re-run with -Force to back up and replace)"
            $failed++
            continue
        }

        if (-not $Apply) {
            if ($currentTarget) {
                Write-Host "  [DRY-RUN] would replace link: $link ($desc) -> $target"
            } else {
                Write-Host "  [DRY-RUN] would back up $desc and link: $link -> $target"
            }
            $changed++
            continue
        }

        try {
            if ($currentTarget) {
                Remove-Item -LiteralPath $link -Force
            } else {
                $stamp = Get-Date -Format 'yyyyMMdd-HHmmss'
                $backup = "$link.bak-$stamp"
                Move-Item -LiteralPath $link -Destination $backup -Force
                Write-Yellow "  backed up: $link -> $backup"
            }
        } catch {
            Write-Red "  ✗ failed to clear ${link}: $($_.Exception.Message)"
            $failed++
            continue
        }
    }

    if (-not $Apply) {
        Write-Host "  [DRY-RUN] would link: $link -> $target"
        $changed++
        continue
    }

    $parent = Split-Path -Parent $link
    if ($parent -and -not (Test-Path -LiteralPath $parent)) {
        New-Item -ItemType Directory -Path $parent -Force | Out-Null
    }

    try {
        New-Item -ItemType SymbolicLink -Path $link -Target $target -Force | Out-Null
        Write-Green "  ✓ linked: $link -> $target"
        $changed++
    } catch {
        Write-Red "  ✗ failed to create link ${link}: $($_.Exception.Message)"
        Write-Yellow "    hint: enable Windows Developer Mode or run PowerShell as Administrator."
        $failed++
    }
}

Write-Host ""
Write-Host "Summary: ok=$ok, $(if ($Apply) { 'changed' } else { 'planned' })=$changed, skipped(external)=$skipped, failed=$failed"
if (-not $Apply) {
    Write-Yellow "Dry-run only. Re-run with -Apply to make changes."
}
if ($failed -gt 0) { exit 1 }