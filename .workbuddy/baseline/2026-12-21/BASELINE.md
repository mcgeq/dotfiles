# 阶段 0 基线存档（2026-12-21）

> 用途：阶段 1–7 所有性能与功能对照均须使用**同一采集命令、同一环境**。本目录只存档，不修改任何 `vimrc/` 配置。

## 1. 采集环境

| 项 | 值 |
|---|---|
| Vim | 9.2（patch 1–340，scoop `vim-nightly`），`vim_version: Vim 902` |
| 系统 / Shell | Windows，Git Bash（非 TTY 管道） |
| 环境变量 | `TERM=xterm-256color COLORTERM=truecolor` |
| 采集模式 | 静默 Ex 模式 `-Nu "$HOME/vimfiles/vimrc" -es`，`< /dev/null` |
| Python / 编码 | Python 3.13.14 / UTF-8 |

### R8 入口确认（已解决）

- 用户 `_vimrc` **不存在**；Vim 实际读取的是 **2nd user vimrc：`$HOME\vimfiles\vimrc`**（`C:/Users/mcgeq/vimfiles/vimrc`）。
- 该文件设置 `g:mcge_customvimrcdir = "D:/config/dotfiles/vimrc"`、私有路径变量与 `SetPackPath()`，最后 `execute 'source ' .. fnameescape(g:mcge_customvimrcdir .. '/init.vim')`。
- 影响：阶段 3 的「极薄 `_vimrc` 由 `<sfile>` 推导配置根」方案必须同时处理 `vimfiles/vimrc` 的私有变量与 packpath 迁移，不能简单新增 `_vimrc` 了事。

## 2. 启动耗时（`--startuptime`）

固定对照命令：

```bash
TERM=xterm-256color COLORTERM=truecolor \
  vim -Nu "C:/Users/mcgeq/vimfiles/vimrc" -es --startuptime <out.log> -c 'qall!' < /dev/null
```

| 轮次 | 退出码 | 第二段末时钟 | `init.vim` 耗时 | `loading packages` | `opening buffers` |
|---|---|---|---|---|---|
| 1 | 0 | 1076 ms | — | — | — |
| 2 | 0 | 1055 ms | 215 ms（self 56 ms） | 45 ms | 302 ms |
| 3 | 0 | 1028 ms | — | — | — |

- **中位数 1055 ms，范围 1028–1076 ms**（日志含两段记录：第一段含 `Warning delay` 2009 ms 属错误提示噪声；第二段为实际启动时钟，以此作对照口径）。
- 说明：`-es` 静默模式跳过终端 raw mode 与 `Press ENTER` 阻塞；正常交互启动因终端与 CoC 状态不同会有差异，不能与本表直接比较。

### 耗时热点（startup_2.log，剔除 Warning delay）

| 项 | elapsed | self | 备注 |
|---|---|---|---|
| `opening buffers` | 302 ms | — | 触发 airline / gitgutter / fugitive / gutentags / matchup 等 autoload |
| `ultisnips/plugin/UltiSnips.vim` | 238 ms | 238 ms | **单个最耗时插件** |
| `vimfiles/vimrc` → `init.vim` | 217 / 215 ms | 2 / 56 ms | 模块与映射同步加载 |
| `bootstrap/settings.vim` | 50 ms | 10 ms | 基础选项 |
| `loading packages` | 45 ms | — | 23 个 start 插件的 plugin 阶段汇总 |
| `vim-clap/plugin/clap.vim` | 33 ms | 9 ms | Clap 当前 start 加载 |

## 3. 内建报告（`:VimStartupTime` / `:VimrcLoadReport` / `:CheckHealth`）

固定对照命令：

```bash
TERM=xterm-256color COLORTERM=truecolor \
  vim -Nu "C:/Users/mcgeq/vimfiles/vimrc" -es \
  -c 'redir! > reports.txt' -c 'silent VimStartupTime' \
  -c 'silent VimrcLoadReport' -c 'silent CheckHealth' \
  -c 'redir END' -c 'qall!' < /dev/null
```

存档：`reports.txt`

- `:VimStartupTime`：**239.22 ms**（配置侧口径，与 `--startuptime` 的 1055 ms 不是同一统计范围；二者须各自与自身基线比）
- `:VimrcLoadReport`：Total modules **26**，Failed **1**（`modules/ui/appearance`），Total load time **106.26 ms**
- `:CheckHealth`：**OK 6 / Warnings 2 / Errors 1**
  - ✓ `vim_version: Vim 902`、`directories`、`core_files`、`python: 3.13.14`、`encoding: UTF-8`、`coc: CoC loaded with 35 extensions`
  - ⚠ `executables`: 缺可选 `bat - Better cat`
  - ⚠ `performance`: Startup time warning 239.22 ms > 阈值 150 ms
  - ✗ `module_loading`: `modules/ui/appearance` 加载失败

## 4. 环境限制与真实状态（对照时必须注意）

| 项 | 事实 | 影响 |
|---|---|---|
| `termguicolors` / E954 | Git Bash 非真彩终端下 `set termguicolors` 报 `E954: 24-bit colors are not supported on this environment`，导致 `appearance` 模块加载失败 | 这是**采集环境限制**，非配置回归；但 `:CheckHealth` 的 1 个 Error 与 `verify_keymaps.ps1` 之外的报告会带此噪声。后续对照须沿用同一环境，或在真实 ConPTY/终端复测确认 |
| CoC 未编译 | `[coc.nvim] build/index.js not found, please install dependencies and compile coc.nvim by: npm ci` | 当前测量**不含 CoC Node 服务真实开销**；若后续执行 `npm ci` 编译 CoC，启动时间会上升，须重新采集基线再比较 |
| maple 未安装 | `vim-clap/bin/` 仅 `.gitkeep`，`~/.cache/clap` 不存在，`clap#maple#is_available()` 为假 | Clap 当前走 legacy 降级路径（阶段 5 前置安装） |
| `bat` 缺失 | 可选外部工具未安装 | 不影响启动，仅健康告警 |

## 5. 键位门禁（阶段 0 校验）

- 命令：`pwsh -NoProfile -File vimrc/scripts/verify_keymaps.ps1`（通过 PowerShell 工具执行）
- 结果：**通过**（`verify_keymaps.txt`：`Regenerating keymap docs` → `Validating keymaps.md encoding` → `Running git diff --check` → `Keymap verification passed`）
- 文档差异：仅第 4 行生成时间从 `2026-05-23` 刷新为 `2026-12-21`，**正文零差异**；为保持阶段 0 工作区零配置改动，已将 `vimrc/docs/keymaps.md` 还原到 HEAD。
- `git status --short` 除本基线目录、记忆日志与重构方案文档外无其他改动。

## 6. 存档文件清单

**正式基线（后续对照只使用这组命令）**

| 文件 | 内容 |
|---|---|
| `startup_1.log` / `startup_2.log` / `startup_3.log` | 三次 `--startuptime` 原始日志 |
| `stdout_1.txt` / `stdout_2.txt` / `stdout_3.txt` | 三次启动 stdout |
| `reports.txt` / `reports_stderr.txt` | `:VimStartupTime` / `:VimrcLoadReport` / `:CheckHealth` 输出 |
| `verify_keymaps.txt` | 键位门禁输出 |
| `BASELINE.md` | 本汇总 |

**采集方式诊断样本（仅留痕，不参与对照）**

`startup_es.log`（`-es` 无 `-Nu` 跳过用户 vimrc）、`startup_run1.log` / `startup_nat.log`（交互模式在 `Press ENTER` 阻塞）、`startup_meas.log`（静默模式首次验证），及对应 `stdout_*.txt`。
