[English](README.md)

# tmux 配置

Fork 自 [gpakosz/.tmux](https://github.com/gpakosz/.tmux)。自定义了状态栏、快捷键和默认行为。

## 要点

- **前缀键**：`C-b`（默认）
- **历史**：100000 行
- **索引**：窗口和面板从 1 开始
- **鼠标**：默认启用，`C-b m` 切换
- **终端**：tmux 3.2+ 使用 `tmux-256color`（旧版回退 `screen-256color`），启用 24 位色（`RGB`）、`clipboard`、`extkeys`、`hyperlinks`（3.4+）和 `allow-passthrough`（3.3+）
- **剪贴板**：`set-clipboard on`；窗口/面板缓冲区可用 `C-b y` 写入系统剪贴板
- **复制模式**：vi 键位；`y` 直接把选区写入剪贴板（WSL 用 `iconv | clip.exe`，其他环境回退 `wl-copy`/`xsel`/`xclip`）
- **本地配置**：存在 `~/.config/tmux/tmux.conf.local` 时自动加载

## 自定义快捷键

### 面板管理
| 快捷键 | 动作 |
|--------|------|
| `C-b s` | 垂直分割 |
| `C-b v` | 水平分割 |
| `C-b x` | 关闭面板 |
| `C-b +` | 最大化/恢复面板（`resize-pane -Z`） |
| `C-b h/j/k/l` | 选择面板（vim 风格） |
| `C-b H/J/K/L` | 调整面板大小（2 格） |

### 窗口管理
| 快捷键 | 动作 |
|--------|------|
| `C-b C-h` | 上一个窗口 |
| `C-b C-l` | 下一个窗口 |
| `C-b Tab` | 上一个窗口 |

### 其他
| 快捷键 | 动作 |
|--------|------|
| `C-b r` | 重新加载 `~/.config/tmux/tmux.conf` |
| `C-b e` | 编辑并重新加载本地配置 `~/.config/tmux/tmux.conf.local` |
| `C-b m` | 切换鼠标 |
| `C-b y` | 将当前 tmux 缓冲区写入系统剪贴板 |
| `C-b Enter` | 进入复制模式（vi 键位） |
| `C-b b` | 列出缓冲区 |
| `C-b p` | 粘贴缓冲区 |
| `C-b P` | 选择缓冲区 |