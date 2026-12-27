# ============================================================================
# 工具函数模块
# 作者: mcge <mcgeq@outlook.com>
# ============================================================================

function New-Directory {
    <#
    .SYNOPSIS
        创建目录（类似 mkdir -p）
    .PARAMETER Path
        一个或多个目录路径
    #>
    [CmdletBinding()]
    param(
        [Parameter(Mandatory, Position = 0, ValueFromRemainingArguments)]
        [string[]]$Path
    )

    foreach ($item in $Path) {
        New-Item -ItemType Directory -Path $item -Force | Out-Null
        Write-Host "✓ Created directory: $item" -ForegroundColor Green
    }
}

function New-File {
    <#
    .SYNOPSIS
        创建文件或更新时间戳（类似 touch）
    .PARAMETER Path
        一个或多个文件路径
    #>
    [CmdletBinding()]
    param(
        [Parameter(Mandatory, Position = 0, ValueFromRemainingArguments)]
        [string[]]$Path
    )

    foreach ($item in $Path) {
        if (-not (Test-Path -LiteralPath $item)) {
            New-Item -ItemType File -Path $item -Force | Out-Null
            Write-Host "✓ Created file: $item" -ForegroundColor Green
        } else {
            (Get-Item -LiteralPath $item).LastWriteTime = Get-Date
            Write-Host "✓ Updated timestamp: $item" -ForegroundColor Yellow
        }
    }
}

function Remove-ItemSafe {
    <#
    .SYNOPSIS
        安全删除文件或目录
    .PARAMETER Path
        要删除的一个或多个路径
    .PARAMETER Force
        强制删除
    .PARAMETER Recurse
        递归删除
    #>
    [CmdletBinding(SupportsShouldProcess)]
    param(
        [Parameter(Mandatory, Position = 0, ValueFromRemainingArguments)]
        [string[]]$Path,

        [switch]$Force,
        [switch]$Recurse
    )

    foreach ($item in $Path) {
        if (-not (Test-Path -LiteralPath $item)) {
            Write-Warning "Path does not exist: $item"
            continue
        }

        $params = @{
            LiteralPath = $item
        }

        if ($Force) { $params['Force'] = $true }
        if ($Recurse) { $params['Recurse'] = $true }

        if ($PSCmdlet.ShouldProcess($item, "Delete")) {
            Remove-Item @params
            Write-Host "✓ Deleted: $item" -ForegroundColor Green
        }
    }
}

function Open-ExplorerHere {
    <#
    .SYNOPSIS
        在资源管理器中打开当前目录
    .PARAMETER Path
        要打开的路径，默认当前目录
    #>
    [CmdletBinding()]
    param(
        [string]$Path = '.'
    )

    if (Test-Path -LiteralPath $Path) {
        Invoke-Item -LiteralPath $Path
    } else {
        Write-Error "Path does not exist: $Path"
    }
}

function Get-DirectoryList {
    <#
    .SYNOPSIS
        列出目录内容（仅名称，类似简洁版 ls）
    .PARAMETER Path
        要列出的一个或多个目录，默认当前目录
    #>
    [CmdletBinding()]
    param(
        [Parameter(Position = 0, ValueFromRemainingArguments)]
        [string[]]$Path
    )

    if (-not $Path -or $Path.Count -eq 0) {
        $Path = @('.')
    }

    foreach ($item in $Path) {
        if (-not (Test-Path -LiteralPath $item)) {
            Write-Warning "Path does not exist: $item"
            continue
        }

        Get-ChildItem -LiteralPath $item | ForEach-Object { $_.Name }
    }
}

function Invoke-PdmPython {
    <#
    .SYNOPSIS
        使用 PDM 运行 Python 脚本
    #>
    [CmdletBinding()]
    param(
        [Parameter(ValueFromRemainingArguments)]
        [string[]]$Arguments
    )

    if (Get-Command pdm -ErrorAction SilentlyContinue) {
        pdm run python @Arguments
    } else {
        Write-Error "PDM not found! Please install it first."
    }
}

function Invoke-UvPython {
    <#
    .SYNOPSIS
        使用 UV 运行 Python 脚本
    #>
    [CmdletBinding()]
    param(
        [Parameter(ValueFromRemainingArguments)]
        [string[]]$Arguments
    )

    if (Get-Command uv -ErrorAction SilentlyContinue) {
        uv run python @Arguments
    } else {
        Write-Error "UV not found! Please install it first."
    }
}

# 导出函数
Export-ModuleMember -Function @(
    'New-Directory',
    'New-File',
    'Remove-ItemSafe',
    'Open-ExplorerHere',
    'Get-DirectoryList',
    'Invoke-PdmPython',
    'Invoke-UvPython'
)