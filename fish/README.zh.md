[English](README.md)

# Fish Shell 配置

轻量级 fish 配置，作为跨平台备用 shell，主要在 Arch Linux（WSL）上使用。

## 文件

- `config.fish` — 交互式 Shell 配置

## 功能

- **PATH**：通过 `fish_add_path` 去重加入已存在的 `~/.cargo/bin`、`$PNPM_HOME`、`~/emacs/bin`
- **Emacs**：`e` → `emacs -nw`；检测到 `emacsclient` 时设置 `EDITOR`/`VISUAL` 为 `emacsclient -t -a emacs`
- **Arch 包管理**：`pry`（paru 更新）、`prs`（搜索）、`pri`（安装）、`prr`（移除）
- **Git 缩写**：`gad`、`gpl`、`gplr`、`gph`、`gst`、`gsi`、`gsh`、`gsm`
- **Starship**：仅在已安装 `starship` 时初始化提示符
- **pnpm**：`PNPM_HOME` 默认 `$HOME/.local/share/pnpm` 并加入 PATH
- **tmux**：仅在交互式 TTY 且不在 tmux 中时自动启动会话 `main`；非交互调用及设置 `NO_TMUX=1` 时不启动

详见 [config.fish](config.fish)。