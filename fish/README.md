[中文](README.zh.md)

# Fish Shell Configuration

Lightweight fish configuration used as a fallback shell, primarily on Arch Linux (WSL).

## File

- `config.fish` — shell configuration

## Features

- **PATH**: deduplicated with `fish_add_path` for existing `~/.cargo/bin`, `$PNPM_HOME`, and `~/emacs/bin` directories
- **Emacs**: `e` → `emacs -nw`; sets `EDITOR`/`VISUAL` to `emacsclient -t -a emacs` when `emacsclient` is available
- **Arch package management**: `pry` (paru update), `prs` (search), `pri` (install), `prr` (remove)
- **Git abbreviations**: `gad`, `gpl`, `gplr`, `gph`, `gst`, `gsi`, `gsh`, `gsm`
- **Starship**: prompt initialized only when `starship` is installed
- **pnpm**: `PNPM_HOME` defaults to `$HOME/.local/share/pnpm` and is added to PATH
- **tmux**: auto-starts session `main` only in an interactive TTY outside tmux; skipped for non-interactive shells and when `NO_TMUX=1`

See [config.fish](config.fish) for full details.