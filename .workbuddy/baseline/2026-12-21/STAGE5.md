# 阶段 5 验收：三个插件迁至 opt/ 并按需加载

## 边界与提交

- 阶段 5 目标：把 `vim-clap`、`vista.vim`、`vim-floaterm` 从 `pack/mcge/start/` 迁到 `pack/mcge/opt/`，补上懒命令桩与映射 `lazy`，冷启动不再加载三者。
- 代码提交：`be8bdf3` `refactor(vimrc): move three lazy plugins to opt and trigger on demand`
- 改动文件：`.gitmodules`、三个子模块目录、`config/plugins.vim`、`core/spec.vim`、`init.vim`、`config/mapping/{navigation,terminal}.vim`、`autoload/mcge/layer/{clap,vista,floaterm,airline}.vim`、`config/layers/airline.vim`。
- `.gitmodules` 与 `.git/modules/*/config` 的 `worktree` 已随 `git mv` 自动更新，`git submodule status` 三项路径为 `vimrc/pack/mcge/opt/...`；`restore-submodules.ps1` 动态读 `.gitmodules`，无需修改。

## 关键实现

1. **迁移与分区**：`git mv` 三个子模块到 `vimrc/pack/mcge/opt/`；`.gitmodules` 对应 `path` 更新。`config/plugins.vim` 三项改为 `start: false`，`vim-floaterm` 的 `on_cmd` 展开为 11 个完整命令（`FloatermNew/Update/Show/Hide/Kill/Toggle/Send/Prev/Next/First/Last`），`vim-clap` 保留 `after: 'clap#provider#yanks#init'`。
2. **延迟命令桩**：`core/spec.vim` 新增 `g:RegisterLazyPluginCommands()` 与 `g:DispatchLazyPluginCommand()`。启动时在 `user/config.vim` 之后遍历 `start: false` 且启用的 spec，为其 `on_cmd` 注册同名命令桩（`-nargs=* -bang -bar -range`，参数/bang/range 完整保留）；首次调用先 `g:EnsurePlugin()`，随后分派给被 `packadd` 覆写的真实命令。`appearance`/`tabsize` 不涉及。
3. **映射 `lazy`**：`navigation.vim` 的 `search_cmd_defaults` / `search_nowait_cmd_defaults` / `visual_search_cmd_defaults` 加 `lazy: 'vim-clap'`（覆盖 31 条 Clap 映射），`vista_cmd_defaults` 加 `lazy: 'vista.vim'`（12 条）；`terminal.vim` 的 `terminal_cmd_defaults` 加 `lazy: 'vim-floaterm'`（4 条）。生成文档、which-key、registry 仍记录原始命令。
4. **启动不再预热**：`init.vim` 的 `layer_load_plan` 移除 `clap`/`vista`/`floaterm` 三组；三者仅在首次触发时经 `EnsurePlugin → LoadLayer → packadd → after` 加载。
5. **airline vista 扩展兼容（新增发现）**：airline 的 `extensions.vim:269` 仅检查 `exists(':Vista')` 就调用 `airline#extensions#vista#init()`，而 `extensions/vista.vim` 在 `g:loaded_vista` 缺失时会提前 `finish` 导致 `E117`。修复：`config/layers/airline.vim` 增加 `vista_extension_enabled: false`（启动时 `g:airline#extensions#vista#enabled = 0`）；`vista.vim` 注册 `after: 'mcge#layer#vista#AfterLoad'`，在 packadd 后将开关置 1 并调用 `airline#extensions#vista#init({})`。
6. **Clap health 增加 maple 字段**：`g:ClapHealthCheck()` 额外返回 `maple_available`（`pack/mcge/opt/vim-clap/bin/maple[.exe]` 或 PATH 中的 `maple`），不改变模块整体健康判定（maple 为可选加速后端）。
7. **Vim9 细节**：命令桩调用真实命令时，带 range 的调用需拼 `:<line1>,<line2>Command` 再 `execute`，否则 `execute` 内裸 range 报 `E1050`；`<q-args>` 可直接作为字符串实参；`Vista!!` 会被解析为 `bang=true` + `qargs='!'`，重建为 `Vista! !` 语义等价。

## maple.exe 状态（未安装）

- 首次执行 `vim-clap/install.ps1` 下载 `v0.55/maple-x86_64-pc-windows-msvc` 得到 `bin/maple.exe` 仅 **770,048 字节**；解析 PE 头显示 5 个段末尾约 `0x1ae4e00`（约 28 MB），文件被截断，Windows 报“不是有效的应用程序”。已删除损坏文件，子模块工作区干净（`bin/` 仅剩 `.gitkeep`，且 `/bin` 原被 `vim-clap/.gitignore` 忽略）。
- 随后用 `curl` 重试下载 3 分半仍未完成，已终止并清理临时文件；`curl` 进程退出后未再重试。是否需要换个网络/手动放置 `maple.exe` 待确认。
- 无 maple 时验证：`clap#maple#is_available() = 0`，`silent! Clap files` 在冷启动仍可加载插件与 clap 层并返回（legacy 降级路径）；`g:ClapHealthCheck().maple_available = false`。

## 验收结果

| 项目 | 结果 |
|---|---|
| 启动时未加载 | `exists('g:loaded_clap/vista/floaterm')` 均为 0；`g:IsModuleLoaded('clap'/'vista'/'floaterm')` 均为 false；`&runtimepath` 不含 `vim-clap` |
| 命令桩存在 | `:Clap`、`:Vista`、`:FloatermNew`、`:FloatermToggle`、`:FloatermPrev`、`:FloatermNext`、`:FloatermSend`、`:FloatermKill` 冷启动 `exists(':...') > 0` |
| 映射 `lazy` 注入 | `<leader>p` → `:<C-U>call g:EnsurePlugin('vim-clap')\|Clap files<CR>`；`<leader>vv` → `...('vista.vim')\|Vista!!<CR>`；`<F7>` → `:call g:EnsurePlugin('vim-floaterm')\|FloatermNew<CR>` |
| 首次触发（命令桩） | `silent! Clap debug` 后 `loaded_clap=1`、`clap` 层已加载、`#ClapYanksCollect=1`；`silent! Vista bogus` 后 `loaded_vista=1`、`vista` 层已加载、`airline#extensions#vista#enabled=1`、`exists('*airline#extensions#vista#init')=1`；`silent! FloatermPrev` 后 `loaded_floaterm=1`、`floaterm` 层已加载、`g:floaterm_shell='pwsh'` |
| 首次触发（映射） | 冷启动 `feedkeys(" vv")` 后 `loaded_vista=1`、layer=true；`feedkeys("\<F7>\<Esc>")` 后 `loaded_floaterm=1`、layer=true；`feedkeys(" p")` 后 `loaded_clap=1`、layer=true（headless `-es` 下 Clap UI 弹出因无通道仅报 E906，属环境限制；插件与层均已加载） |
| 幂等 | 三插件再次 `g:EnsurePlugin()` 均返回 true；`EnsurePlugin` 不重复 packadd |
| 加载报告 | `:VimrcLoadReport` / `g:GetLoadStats()`：`40 loaded / 41 total / 1 failed`，失败仍为 `appearance`（E954 环境限制）；三插件层不在启动加载列表，触发后为 `43 loaded / 44 total` |
| health | `g:RunHealthCheck()`：6 OK / 2 warn / 1 error（与阶段 3/4 基线一致）；`executables` warn、`module_loading` error（appearance）、`performance` warn（本机 231–287 ms 超 150 ms 阈值） |
| 键位校验 | `pwsh -File vimrc/scripts/verify_keymaps.ps1` 通过；`vimrc/docs/keymaps.md` 仅 `生成时间` 日期行变化（`2026-05-23` → `2026-12-22`），正文零 diff，已还原 |
| 启动时间（9 轮 `--startuptime`） | 810, 905, 1170, 1001, 1258, 1177, 1115, 1129, 996 ms；中位 **1115 ms**（min 810 / max 1258）；`:VimStartupTime` = **231.38 ms**。前一轮 9 轮中位 1035 ms（含 2170/1850 离群值），本机噪声明显；阶段 4 为 883 ms / 195.25 ms，本阶段不宣称提速，收益体现为启动期少加载 3 个插件与 3 个配置层（阶段 5_1 日志首轮 810 ms 与阶段 4 同量级） |

## 回滚

`git revert be8bdf3` 即可恢复 `start/` 与旧加载链；若仅回滚 maple 决策无代码影响（maple.exe 从未提交）。
