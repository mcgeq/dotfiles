# 阶段 7 验收：文档与门禁（2026-12-22）

## 范围与交付

- `vimrc/README.md`、`vimrc/README_CN.md`：
  - Vim 版本口径 9.0+ → **9.2+**（9.2.340 验证）；删除 “Smart Lazy Loading / Deferred Init / 智能懒加载 / 延迟初始化” 等模糊表述，改为准确描述 `config/plugins.vim` 单一清单、`opt/` 三插件 + 命令桩 + 映射 `lazy` 注入、原生 autoload、`Vim 9.2` 原生层。
  - 架构图、目录树、核心/配置/autoload 文件清单、`config/mapping/quickfix.vim`、`scripts/`、`tests/`、`doc/`、`vimrc.txt` 与插件数量（28 start + 3 opt = 31）全部对齐现状。
  - 运维入口补 `verify_all.ps1`、`VimNativeFeatures`、`CocOnDemand`；`opt/` 健康检查函数说明为首次触发后可用；新增 `:help mcge` 链接。
- `vimrc/doc/mcge.txt` + `vimrc/doc/tags`：新建 `:help mcge` 内置帮助（9 节，含入口、架构、插件 spec 与按需加载、Vim 9.2 原生层、键位契约、健康检查、用户覆盖、门禁、排障），用 `:helptags` 生成 tags。
- `vimrc/ARCHITECTURE.md`：新增 16 行目录所有权表（Path / Owner / Load timing / Notes），修正 `start` 20 → 28、spec 字段补 `on_event`、`user/config.vim` 覆盖函数名、门禁章节，并标注阶段 6/7 完成。
- `vimrc/vimrc.txt` 与 `$HOME/vimfiles/vimrc`：逐字节一致（1998 bytes），`install.bat` 将 `vimrc.txt` 安装到 `%USERPROFILE%\vimfiles\vimrc`；二者关系已写入 `ARCHITECTURE.md` 所有权表、`README.md` 目录树与 `doc/mcge.txt` 入口节，本阶段无需修改内容。

## 最终 `--startuptime` 对照（阶段 0 固定命令）

固定命令（与阶段 0 完全一致）：

```bash
TERM=xterm-256color COLORTERM=truecolor \
  vim -Nu "C:/Users/mcgeq/vimfiles/vimrc" -es \
  --startuptime <out.log> -c 'qall!' < /dev/null
```

| 轮次 | 退出码 | 末时钟 |
|---|---|---|
| 1 | 0 | 781 ms |
| 2 | 0 | 795 ms |
| 3 | 0 | 772 ms |
| 4 | 0 | 814 ms |
| 5 | 0 | 971 ms |
| 6 | 0 | 875 ms |
| 7 | 0 | 859 ms |
| 8 | 0 | 947 ms |
| 9 | 0 | 898 ms |

- **中位数 859 ms**（min 772 / max 971），阶段 0 基线为 **1055 ms**（1028–1076），约 **−18.6%**；本次 9 轮日志均为单段（无基线首段的 2009 ms `Warning delay` 噪声）。
- 注意：基线与最终状态之间还发生了 CoC 编译、8 个 B 档插件引入、maple 原生后端构建与 health 修复，因此这是**配置整体净变化**，不能把全部差值归因于某一项懒加载；与阶段 2 的严格 A/B 结论一致，不宣称单项提速。
- 热点变化（stage7_startup_1.log）：`init.vim` 174 ms（self 46 ms）、`loading packages` 555 ms、`opening buffers` 774 ms；启动期不再加载 `vim-clap/plugin/clap.vim`。

## 内建报告与门禁

采集存档：`stage7_reports.txt`、`stage7_reports_stderr.txt`、`stage7_startup_{1..9}.log`

| 项目 | 阶段 0 基线 | 阶段 7 最终 | 说明 |
|---|---|---|---|
| `:VimStartupTime` | 239.22 ms | **156.20 ms** | 配置侧口径，约 −34.7% |
| `:VimrcLoadReport` | 26 total / 1 failed（106.26 ms） | **43 total / 1 failed**（130.94 ms） | 唯一失败仍为 `appearance`（E954 非真彩终端环境限制）；加载文件数增加覆盖全部 bootstrap/core/config/user/local/layer/mapping |
| `:CheckHealth` 核心项 | 6 OK / 2 warn / 1 error | **6 OK / 2 warn / 1 error** | 完全一致（`executables` 缺 bat、`performance` 156.20ms > 150ms、`module_loading` 因 appearance） |
| 模块级 `g:*HealthCheck` | 0（正则 bug 未收集） | **14 项**（9 OK / 5 warn） | 已在 `06c0ea6` 修复 `GetModuleHealthFunctions()`；总报告 15 OK / 7 warn / 1 error |
| CoC 扩展 | 35 全局 | 13 核心 + 22 按需（9 组） | 阶段 2 收敛 |
| `verify_all.ps1` | — | **3/3 PASS** | 前缀即分组、205 mode+lhs 唯一、finder 无 CocList、键位文档零 diff |
| `git diff --check` | — | **OK** | 含新增 `doc/mcge.txt` / `doc/tags` |

`:help mcge` 实测可打开 `vimrc/doc/mcge.txt`（240L）；`-es` 下 `syntax/vim.vim` 的 E403 属 Vim 自带 help 语法脚本在该模式的环境噪声，与文档内容无关。

## 遗留观察（非阻断）

- 5 条模块 warn（whichkey / gutentags / match_pair / commenter / multi_cursor）来自各自 health 检查里探测的命令名（如 `GutentagsCheckModules`、`MatchupInfo`、`NERDCommenterToggle`、`VMSelectCursors`、`WhichKey`）在当前插件版本中未定义；是检查项过时，不代表模块加载失败。
- `maple.exe` 已由 `cargo build --release`（rust 1.91）构建到 `pack/mcge/opt/vim-clap/target/release/maple.exe`，`clap#maple#is_available()` 为 1；`ClapHealthCheck()` 已正确报告 `maple_available: true` 与 `maple_binary`（提交 `cb0b6d8`）。

## 回滚

`git revert` 阶段 7 提交，并删除 `vimrc/doc/mcge.txt`、`vimrc/doc/tags` 与本文件。
