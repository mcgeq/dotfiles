# ============================================================================
# Git 功能模块
# 作者: mcge <mcgeq@outlook.com>
# ============================================================================

$script:SettingsPath = Join-Path (Split-Path -Parent $PSScriptRoot) 'config\settings.psd1'

function Get-GitModuleSettings {
    if (Test-Path -LiteralPath $script:SettingsPath) {
        $settings = Import-PowerShellDataFile -Path $script:SettingsPath
        if ($settings.ContainsKey('Git')) {
            return $settings.Git
        }
    }
    return @{}
}

#region 基础 Git 操作

function Invoke-GitAdd {
    <#
    .SYNOPSIS
        暂存所有更改
    #>
    git add .
}

function Invoke-GitStatus {
    <#
    .SYNOPSIS
        查看 Git 状态
    #>
    git status
}

function Invoke-GitPush {
    <#
    .SYNOPSIS
        推送到远程仓库
    #>
    [CmdletBinding()]
    param(
        [switch]$All,
        [switch]$Force
    )

    $params = @()
    if ($All) { $params += "--all" }
    if ($Force) { $params += "--force-with-lease" }

    git push @params
}

function Invoke-GitPull {
    <#
    .SYNOPSIS
        从远程仓库拉取
    #>
    [CmdletBinding()]
    param(
        [switch]$Rebase
    )

    if ($Rebase) {
        git pull --rebase
    } else {
        git pull
    }
}

function Invoke-GitCommit {
    <#
    .SYNOPSIS
        提交更改
    #>
    [CmdletBinding()]
    param(
        [Parameter(Mandatory)]
        [string]$Message
    )

    git commit -m $Message
}

#endregion

#region 分支管理

function New-GitBranch {
    <#
    .SYNOPSIS
        创建并切换到新分支
    #>
    [CmdletBinding()]
    param(
        [Parameter(Mandatory)]
        [string]$BranchName
    )

    git checkout -b $BranchName
}

function Switch-GitBranch {
    <#
    .SYNOPSIS
        切换分支
    #>
    [CmdletBinding()]
    param(
        [Parameter(Mandatory)]
        [string]$BranchName
    )

    git checkout $BranchName
}

function Get-GitBranches {
    <#
    .SYNOPSIS
        列出所有分支
    #>
    [CmdletBinding()]
    param(
        [switch]$All,
        [switch]$Remote
    )

    $params = @()
    if ($All) { $params += "-a" }
    if ($Remote) { $params += "-r" }

    git branch @params
}

function Merge-GitBranch {
    <#
    .SYNOPSIS
        合并分支（no-ff 模式）
    #>
    [CmdletBinding()]
    param(
        [Parameter(Mandatory)]
        [string]$BranchName
    )

    git merge --no-ff $BranchName
}

function Sync-AllBranches {
    <#
    .SYNOPSIS
        拉取所有远程分支信息（只 fetch + prune，不会改动本地分支）
    #>
    [CmdletBinding()]
    param(
        [string]$RepositoryPath = $PWD
    )

    Push-Location $RepositoryPath
    try {
        Write-Host "Fetching all remotes (prune)..." -ForegroundColor Cyan
        git fetch --all --prune
        if ($LASTEXITCODE -eq 0) {
            Write-Host "✓ Remote refs updated; local branches were not modified." -ForegroundColor Green
        } else {
            Write-Warning "git fetch failed with exit code $LASTEXITCODE"
        }
    }
    finally {
        Pop-Location
    }
}

#endregion

#region Submodule 管理

function Initialize-GitSubmodules {
    <#
    .SYNOPSIS
        初始化所有子模块
    #>
    Write-Host "Step 1: Initializing all submodules..." -ForegroundColor Cyan
    git submodule update --init --recursive
    Write-Host "✓ Submodules initialized!" -ForegroundColor Green
}

function Update-GitSubmoduleBranches {
    <#
    .SYNOPSIS
        切换所有子模块到主分支
    #>
    [CmdletBinding()]
    param(
        [string[]]$Branches
    )

    if (-not $Branches -or $Branches.Count -eq 0) {
        $Branches = (Get-GitModuleSettings).SubmoduleBranches
    }
    if (-not $Branches -or $Branches.Count -eq 0) {
        $Branches = @("main", "master", "trunk")
    }

    Write-Host "Step 2: Switching all submodules to main branch..." -ForegroundColor Cyan

    # 使用 sh/bash 语法（git submodule foreach 使用 sh 执行）
    $branchChecks = $Branches | ForEach-Object {
        "git show-ref --verify --quiet refs/remotes/origin/$_ && { git checkout $_ && exit 0; }"
    } | Join-String -Separator " || "

    git submodule foreach "
        $branchChecks || echo '⚠ No suitable branch found for' `$name
    "

    Write-Host "✓ Submodules branch switched!" -ForegroundColor Green
}

function Update-GitSubmodules {
    <#
    .SYNOPSIS
        更新所有子模块
    #>
    Write-Host "Step 3: Pulling latest updates for all submodules..." -ForegroundColor Cyan
    git submodule foreach 'git pull --rebase 2>/dev/null || echo "⚠ Failed to pull $name"'
    Write-Host "✓ All submodules updated!" -ForegroundColor Green
}

function Sync-GitSubmodules {
    <#
    .SYNOPSIS
        一键同步所有子模块（初始化 + 切换分支 + 更新）
    #>
    Write-Host "`n=== Syncing All Submodules ===" -ForegroundColor Magenta

    Initialize-GitSubmodules
    Write-Host ""

    Update-GitSubmoduleBranches
    Write-Host ""

    Update-GitSubmodules
    Write-Host ""

    Write-Host "=== ✓ All Done! ===" -ForegroundColor Magenta
}

function Reset-GitSubmodules {
    <#
    .SYNOPSIS
        重置所有子模块到远程 HEAD
    #>
    Write-Host "Resetting all submodules..." -ForegroundColor Cyan
    git submodule foreach 'git reset --hard origin/$(git rev-parse --abbrev-ref HEAD)'
    Write-Host "✓ Submodules reset completed!" -ForegroundColor Green
}

#endregion

#region 高级功能

function Push-AllGitBranches {
    <#
    .SYNOPSIS
        推送所有分支到远程
    #>
    Write-Host "Pushing all branches..." -ForegroundColor Cyan
    git push --all origin -u
    Write-Host "✓ All branches pushed!" -ForegroundColor Green
}

function Invoke-ConventionalCommit {
    <#
    .SYNOPSIS
        使用 commitizen 进行规范提交（需当前项目已引入 commit/ 下的配置）
    #>
    if (-not (Test-Path -LiteralPath "package.json")) {
        Write-Warning "当前目录没有 package.json；请先按 commit/README.md 将提交规范配置复制到项目中，或手动执行 npx cz。"
        return
    }

    if (Get-Command pnpm -ErrorAction SilentlyContinue) {
        pnpm run commit
    } else {
        Write-Warning "pnpm not found! Please install it first."
    }
}

#endregion

# 导出函数
Export-ModuleMember -Function @(
    # 基础操作
    'Invoke-GitAdd',
    'Invoke-GitStatus',
    'Invoke-GitPush',
    'Invoke-GitPull',
    'Invoke-GitCommit',

    # 分支管理
    'New-GitBranch',
    'Switch-GitBranch',
    'Get-GitBranches',
    'Merge-GitBranch',
    'Sync-AllBranches',

    # Submodule 管理
    'Initialize-GitSubmodules',
    'Update-GitSubmoduleBranches',
    'Update-GitSubmodules',
    'Sync-GitSubmodules',
    'Reset-GitSubmodules',

    # 高级功能
    'Push-AllGitBranches',
    'Invoke-ConventionalCommit'
)