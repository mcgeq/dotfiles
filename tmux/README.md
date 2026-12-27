[中文](README.zh.md)

# tmux Configuration

Forked from [gpakosz/.tmux](https://github.com/gpakosz/.tmux). Customized status bar, keybindings, and defaults.

## Highlights

- **Prefix**: `C-b` (default)
- **History**: 100000 lines
- **Indexing**: Windows and panes start at 1
- **Mouse**: Enabled by default, toggle with `C-b m`
- **Terminal**: `tmux-256color` on tmux 3.2+ (falls back to `screen-256color`); enables 24-bit color (`RGB`), `clipboard`, `extkeys`, `hyperlinks` (3.4+), and `allow-passthrough` (3.3+)
- **Clipboard**: `set-clipboard on`; `C-b y` copies the current tmux buffer to the system clipboard
- **Copy mode**: vi keys; `y` pipes the selection directly to the system clipboard (`iconv | clip.exe` on WSL, otherwise `wl-copy`/`xsel`/`xclip`)
- **Local config**: `~/.config/tmux/tmux.conf.local` is loaded automatically when present

## Custom Keybindings

### Pane management
| Binding | Action |
|---------|--------|
| `C-b s` | Split vertically |
| `C-b v` | Split horizontally |
| `C-b x` | Kill pane |
| `C-b +` | Maximize/restore pane (`resize-pane -Z`) |
| `C-b h/j/k/l` | Select pane (vim style) |
| `C-b H/J/K/L` | Resize pane by 2 cells |

### Window management
| Binding | Action |
|---------|--------|
| `C-b C-h` | Previous window |
| `C-b C-l` | Next window |
| `C-b Tab` | Last window |

### Other
| Binding | Action |
|---------|--------|
| `C-b r` | Reload `~/.config/tmux/tmux.conf` |
| `C-b e` | Edit and reload `~/.config/tmux/tmux.conf.local` |
| `C-b m` | Toggle mouse |
| `C-b y` | Copy the current tmux buffer to the system clipboard |
| `C-b Enter` | Enter copy mode (vi keys) |
| `C-b b` | List buffers |
| `C-b p` | Paste buffer |
| `C-b P` | Choose buffer |