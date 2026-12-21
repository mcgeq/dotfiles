# 编译 CoC 后 A/B 复测（2026-12-21）

## 编译动作与前置确认

```bash
cd vimrc/pack/mcge/start/coc.nvim
npm ci   # 221 packages；prepare: rolldown -c
```

- 产物：`build/index.js`（3,476,162 bytes），Node `v22.23.4` / npm `10.9.9`，`package.json` 版本 `0.0.82`。
- `build/` 与 `node_modules/` 均被 coc.nvim 子模块 `.gitignore` 忽略；根目录与子模块工作区均干净，未改动任何配置。
- 两侧扩展数校验：`A(真实入口) = 13`、`B(预设 g:mcge_module_overrides) = 35`；CoC `:CheckHealth` 分别报 `coc: CoC loaded with 13/35 extensions`。

## 实验 1：严格复现上次 A/B（Node job 拉起路径）

固定命令与 `AB_COMPARE.md` 完全一致，每侧 9 轮交替（前 3 轮 A 先、中 3 轮 B 先、后 3 轮 A 先），解析 `--startuptime` 第二段末时钟。

| 组 | 9 次数据 (ms) | 中位数 | 均值 | 标准差 |
|---|---|---|---|---|
| A (13) | 805, 893, 823, 795, 823, 826, 841, 825, 850 | **825** | 831.2 | 28.4 |
| B (35) | 898, 817, 856, 825, 829, 877, 810, 886, 836 | **836** | 848.2 | 32.2 |

配对差值 A−B：`[-93, +76, -33, -30, -6, -51, +31, -61, +14]`，均值 **−17.0 ms**、中位 −30 ms（方向略偏 A 快，约 0.6σ，落在噪声内）。相比编译前中位 1151 vs 1141 ms、σ≈180 ms，本轮波动显著收窄（σ≈30 ms），但仍无可证实的稳定提速。

### 内建报告（A/B 各 3 轮交替）

| 组 | `:VimStartupTime` (ms) | `:VimrcLoadReport` 总加载 (ms) | `:CheckHealth` |
|---|---|---|---|
| A (13) | 208.07 / 250.16 / 204.12（中位 208.07） | 69.99 / 103.17 / 73.11（中位 73.11） | 13 extensions |
| B (35) | 277.25 / 237.17 / 180.26（中位 237.17） | 95.59 / 82.80 / 64.52（中位 82.80） | 35 extensions |

分布重叠（A 有 250.16、B 有 180.26），不构成稳定差异。

## 实验 2：CoC Node 服务完整初始化后的扩展检查

`-es --startuptime -c 'qall!'` 会立即终止 Vim，Node 服务来不及完成握手。为覆盖 `globalExtensions` 真正被消费的阶段，用 `ab_sync2.vim` 在启动后显式 `coc#rpc#notify('VimEnter', ...)` 并用同步 RPC `loadedExtensions` 轮询至 `g:coc_workspace_initialized == v:true`，再退出；用外部墙钟计时（每侧 8 轮交替，两次独立批次）：

| 批次 | A (13) 墙钟中位 / 服务可用中位 | B (35) 墙钟中位 / 服务可用中位 | 配对墙钟均值 A−B | 配对服务可用均值 A−B |
|---|---|---|---|---|
| 1 | 1665 ms / 605 ms | 1683 ms / 612 ms | −30.8 ms | −5.5 ms |
| 2（`built_full_init.txt`） | 1735 ms / 626 ms | 1669 ms / 615 ms | +8.9 ms | +30.8 ms |

两次独立批次的配对差值方向相反，量级均在数十毫秒、远小于单轮波动。**即使让 CoC Node 服务完整初始化，13 vs 35 全局扩展仍无可测提速。**

## 根因（源码确证，而非推测）

1. **`coc#rpc#ready()` 只代表 job 已拉起**：`autoload/coc/client.vim:s:start()` 在 `job_start()` 成功后同步置 `self['running'] = 1`；`-es --startuptime -c 'qall!'` 路径下 `g:coc_service_initialized = 0`、`g:coc_workspace_initialized` 未置位，Node 服务未完成握手，因此实验 1 测的是 Node 进程拉起，而非扩展检查。
2. **`filterGlobalExtensions()` 剔除所有已安装扩展**：`build/index.js` 中，对 `coc-data/extensions/node_modules/<name>/package.json` 已存在的条目直接 `map.delete(name)`。本机 37 个扩展已全部安装，因此 13 与 35 的 `names` 传给 `installExtensions()` 时均为空列表，省不掉 npm 检查与 `loadExtension()`。
3. **扩展加载集合与 `globalExtensions` 无关**：`loadedExtensions` 返回安装目录下全部 37 个扩展，CoC 依各扩展 `package.json` 的 `activationEvents` 按 filetype 激活。缩小 `g:coc_global_extensions` 的实际价值是**减少新机器上启动时的自动安装数量、明确核心/按需分级契约**，而不是已装环境下的运行时提速。

## 结论

R10（CoC 未编译）已解决；编译后重跑严格 A/B 与完整服务初始化 A/B，**结论不变：无可测提速**。阶段 2 保留的理由是扩展分级契约与新机自动安装收敛，不应以启动提速作为验收口径。

## 存档

- `built_A_1..9.log` / `built_B_1..9.log`：编译后 18 次 `--startuptime` 原始日志
- `built_rep_A_1..3.txt` / `built_rep_B_1..3.txt`：内建报告对照
- `built_full_init.txt`：实验 2 批次 2 原始输出（批次 1 输出见上文表）
- `ab_sync2.vim` / `ab_sync_time.py`：实验 2 复现脚本
- `AB_COMPARE_BUILT.md`：本汇总
