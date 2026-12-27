# Windows Terminal Preview

Scoop 全局安装（便携模式）的 Windows Terminal Preview 1.26 配置。

## 部署位置

`linkfile.txt` 中映射为：

```
D:\scoop\ScoopGlobalApp\apps\windows-terminal-preview\current\settings\settings.json -> win-terminal\settings.json
```

`current\settings` 是 junction，实际落在 Scoop 持久化目录：

```
D:\scoop\ScoopGlobalApp\persist\windows-terminal-preview\settings\settings.json
```

`deploy.ps1` 会创建符号链接。若 Windows Terminal 在设置界面保存时覆盖掉链接，改为由部署脚本复制本目录下的 `settings.json`。

## 配置要点

- 主题 `mcgeq-acrylic`：深色，标签行 `#181825` 实色，激活标签页 `#313244`，Preview 专属的 `frame` / `unfocusedFrame` 边框色；`useMica: false`（背景改用亚克力 + 壁纸）
- 背景：`wezterm/backdrops/space.jpg`（`backgroundImageOpacity: 0.35`、`uniformToFill`），`useAcrylic: true`、`opacity: 92`，顶层 `experimental.useBackgroundImageForWindow: true` 铺满整窗
- 配色方案 `Catppuccin Mocha (mcgeq)`：取自 `alacritty/colors.toml`
- 全局默认：`JetBrainsMono Nerd Font Mono` 12pt、连字、隐藏滚动条、bar 光标
- 默认 profile：`pwsh`（`D:\scoop\ScoopGlobalApp\shims\pwsh.exe -NoLogo`，不打印 PowerShell 版本横幅；配合用户环境变量 `DOTFILES_NO_BANNER=1` 静默 profile 自带的 banner）
- 提示符（`starship/starship.toml`）：与终端同源的 `catppuccin-mocha` 调色板，第二行指示符为 `❯`
- 隐藏未使用的 profile：Windows PowerShell 5.1、Azure Cloud Shell、VS Developer Prompt、重复的 Arch