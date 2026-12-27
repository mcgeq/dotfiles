[中文](README.zh.md)

# Dotfiles

Personal cross-platform configuration files for development environment. Windows-centric, with cross-shell and cross-editor coverage.

## Overview

| Category | Component | Description | Docs |
|----------|-----------|-------------|------|
| **Shell** | [PowerShell](powershell/) | Module-based `$PROFILE`, prompt, aliases, PSReadLine | [README](powershell/README.md) |
| | [Nushell](nushell/) | (Deprecated — pwsh is now primary) | [README](nushell/README.md) |
| | [Fish](fish/) | Minimal cross-platform fallback | — |
| **Terminal** | [WezTerm](wezterm/) | Modular wezterm config with tab bar, keybindings, themes | [README](wezterm/README.md) |
| | [Alacritty](alacritty/) | GPU-accelerated terminal config | — |
| | [tmux](tmux/) | Terminal multiplexer config | — |
| **Prompt** | [Starship](starship/) | Cross-shell prompt for pwsh, nushell, fish | [README](starship/README.md) |
| | [oh-my-posh](ohmyposh/) | Alternative prompt theme (currently nushell only) | — |
| **Editor** | [Neovim](nvim/) | Neovim 0.12+ config with `vim.pack`, snacks, blink.cmp | [README](nvim/README.md) |
| | [Vim](vimrc/) | Legacy vimrc with pack plugins | [README](vimrc/README.md) |
| | [Emacs](emacs/) | Emacs config with lsp-bridge, org-mode | [README](emacs/README.org) |
| | [Zed](Zed/) | Zed editor settings | [README](Zed/README.md) |
| **Git** | [Gitconfig](gitconfig/) | Global git config (user, line endings, lfs, aliases) | [README](gitconfig/README.md) |
| | [Jujutsu](jj/) | `jj` version control config | — |
| | [Lazygit](lazygit/) | Terminal UI for git | — |
| **Package** | [Scoop](scoop/) | Windows package manager bucket/app config | [README](scoop/README.md) |

### Automation & Tools

| Component | Description |
|-----------|-------------|
| [AutoHotkey](autohotkey/) | Windows desktop automation (hotstrings, macros) |
| [lf](lf/) | Terminal file manager config |
| [commit/](commit/) | Commitizen + commitlint + husky for standardized commits |
| [deploy.ps1](deploy.ps1) | Link manager — create/check/remove config symlinks from `linkfile.txt` |
| [init.ps1](init.ps1) | Submodule helper — add/enable git submodules (not symlinks) |
| [deinit.ps1](deinit.ps1) | Submodule helper — remove git submodules |
| [install.bat](install.bat) | Legacy entry point — delegates to `deploy.ps1` |

## Quick Start

```powershell
# Clone to a central location (e.g. ~/dotfiles or D:\config\dotfiles)
git clone <repo-url> D:\config\dotfiles

# Preview which symlinks would be created/updated (default is dry-run)
.\deploy.ps1

# Apply changes; -Force backs up conflicting real files/dirs (*.bak-<timestamp>) before linking
.\deploy.ps1 -Apply -Force

# Remove symlinks that point into this repository
.\deploy.ps1 -Uninstall -Apply
```

`deploy.ps1` reads `linkfile.txt`, which maps expected config locations to paths in this repository (e.g. `$env:USERPROFILE\.config\wezterm` → `wezterm\`).

For git submodules (editors/plugins), use `init.ps1` / `deinit.ps1` separately.

For WSL, create matching symlinks inside the Linux home (e.g. fish, tmux, starship, lazygit), pointing at the repository checkout.

## Structure

```
dotfiles/
├── deploy.ps1           # Link manager (symlinks from linkfile.txt)
├── linkfile.txt         # Link path -> repository target map
├── init.ps1             # Add/enable git submodules
├── deinit.ps1           # Remove git submodules
├── install.bat          # Legacy wrapper for deploy.ps1
├── .gitattributes       # Line-ending normalization rules
├── .gitmodules          # Plugin submodules
├── alacritty/           # Alacritty terminal
├── autohotkey/          # AutoHotkey (Windows)
├── commit/              # Commitizen config
├── emacs/               # Emacs (site-lisp + config-org)
├── fish/                # Fish shell
├── gitconfig/           # Global .gitconfig
├── jj/                  # Jujutsu VCS
├── lazygit/             # Lazygit TUI
├── lf/                  # lf file manager
├── nushell/             # Nushell (deprecated)
├── nvim/                # Neovim 0.12+
├── ohmyposh/            # oh-my-posh prompt
├── powershell/          # PowerShell $PROFILE
├── scoop/               # Scoop config
├── starship/            # Starship prompt
├── tmux/                # tmux (cross-platform)
├── vimrc/               # Legacy Vim
├── wezterm/             # WezTerm
└── Zed/                 # Zed editor
```

## Platform Notes

- **Primary OS**: Windows (PowerShell 7.5+)
- **Cross-platform components**: WezTerm, Neovim, Vim, Emacs, Starship, Git, tmux, fish
- **Windows-only**: AutoHotkey, PowerShell profile
- **macOS/Linux fallback**: WezTerm, Fish shell, tmux
