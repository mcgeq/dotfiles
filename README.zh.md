[English](README.md)

# Dotfiles

个人跨平台开发环境配置文件。以 Windows 为主，覆盖多 Shell 和多编辑器。

## 概览

| 类别 | 组件 | 说明 | 文档 |
|------|------|------|------|
| **Shell** | [PowerShell](powershell/) | 模块化 `$PROFILE`，提示符，别名，PSReadLine | [README](powershell/README.md) |
| | [Nushell](nushell/) | （已弃用 — 现主要使用 pwsh） | [README](nushell/README.md) |
| | [Fish](fish/) | 轻量级跨平台备用 | — |
| **终端** | [WezTerm](wezterm/) | 模块化 wezterm 配置，标签栏，快捷键，主题 | [README](wezterm/README.md) |
| | [Alacritty](alacritty/) | GPU 加速终端配置 | — |
| | [tmux](tmux/) | 终端复用器配置 | — |
| **提示符** | [Starship](starship/) | 跨 Shell 提示符（pwsh / nushell / fish） | [README](starship/README.md) |
| | [oh-my-posh](ohmyposh/) | 备选提示符主题（目前仅 nushell） | — |
| **编辑器** | [Neovim](nvim/) | Neovim 0.12+ 配置，`vim.pack`，snacks，blink.cmp | [README](nvim/README.md) |
| | [Vim](vimrc/) | 传统 vimrc，pack 插件 | [README](vimrc/README.md) |
| | [Emacs](emacs/) | Emacs 配置，lsp-bridge，org-mode | [README](emacs/README.org) |
| | [Zed](Zed/) | Zed 编辑器设置 | [README](Zed/README.md) |
| **Git** | [Gitconfig](gitconfig/) | 全局 git 配置（用户、换行、lfs、别名） | [README](gitconfig/README.md) |
| | [Jujutsu](jj/) | `jj` 版本控制配置 | — |
| | [Lazygit](lazygit/) | Git 终端 UI | — |
| **包管理** | [Scoop](scoop/) | Windows 包管理器桶/应用配置 | [README](scoop/README.md) |

### 自动化与工具

| 组件 | 说明 |
|------|------|
| [AutoHotkey](autohotkey/) | Windows 桌面自动化（热字符串、宏） |
| [lf](lf/) | 终端文件管理器配置 |
| [commit/](commit/) | Commitizen + commitlint + husky，标准化提交信息 |
| [deploy.ps1](deploy.ps1) | 链接管理 — 按 `linkfile.txt` 创建/检查/移除配置符号链接 |
| [init.ps1](init.ps1) | 子模块工具 — 添加/启用 git 子模块（不负责符号链接） |
| [deinit.ps1](deinit.ps1) | 子模块工具 — 移除 git 子模块 |
| [install.bat](install.bat) | 传统入口 — 转发到 `deploy.ps1` |

## 快速开始

```powershell
# 克隆到统一位置（如 ~/dotfiles 或 D:\config\dotfiles）
git clone <repo-url> D:\config\dotfiles

# 预览将创建/更新的符号链接（默认 dry-run，不改动文件）
.\deploy.ps1

# 实际执行；-Force 会先把冲突的真实文件/目录备份为 *.bak-<时间戳> 再替换
.\deploy.ps1 -Apply -Force

# 移除指向本仓库的符号链接
.\deploy.ps1 -Uninstall -Apply
```

`deploy.ps1` 读取 `linkfile.txt`，其中记录预期配置位置到仓库内路径的映射（如 `$env:USERPROFILE\.config\wezterm` → `wezterm\`）。

Git 子模块（编辑器/插件）请单独使用 `init.ps1` / `deinit.ps1`。

WSL 内在 Linux 家目录中创建对应符号链接（fish、tmux、starship、lazygit 等），指向仓库检出目录即可。

## 目录结构

```
dotfiles/
├── deploy.ps1           # 链接管理（按 linkfile.txt 创建符号链接）
├── linkfile.txt         # 链接路径 -> 仓库目标映射
├── init.ps1             # 添加/启用 git 子模块
├── deinit.ps1           # 移除 git 子模块
├── install.bat          # 传统入口（转发到 deploy.ps1）
├── .gitattributes       # 行尾规范化规则
├── .gitmodules          # 插件子模块
├── alacritty/           # Alacritty 终端
├── autohotkey/          # AutoHotkey（Windows）
├── commit/              # Commitizen 配置
├── emacs/               # Emacs（site-lisp + config-org）
├── fish/                # Fish shell
├── gitconfig/           # 全局 .gitconfig
├── jj/                  # Jujutsu 版本控制
├── lazygit/             # Lazygit 终端 UI
├── lf/                  # lf 文件管理器
├── nushell/             # Nushell（已弃用）
├── nvim/                # Neovim 0.12+
├── ohmyposh/            # oh-my-posh 提示符
├── powershell/          # PowerShell $PROFILE
├── scoop/               # Scoop 配置
├── starship/            # Starship 提示符
├── tmux/                # tmux（跨平台）
├── vimrc/               # 传统 Vim
├── wezterm/             # WezTerm
└── Zed/                 # Zed 编辑器
```

## 平台说明

- **主操作系统**：Windows（PowerShell 7.5+）
- **跨平台组件**：WezTerm、Neovim、Vim、Emacs、Starship、Git、tmux、fish
- **仅 Windows**：AutoHotkey、PowerShell profile
- **macOS/Linux 备用**：WezTerm、Fish shell、tmux
