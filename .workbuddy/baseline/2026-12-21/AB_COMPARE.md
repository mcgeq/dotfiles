# 阶段 2 扩展收敛 A/B 对照（2026-12-21）

## 方法

不改仓库文件，用共享 `core/module.vim` 的 `g:mcge_module_overrides` 机制构造对照入口：

- **A（阶段 2 现状，13 全局扩展）**：`-Nu "C:/Users/mcgeq/vimfiles/vimrc"`
- **B（阶段 1 对照，35 全局扩展）**：`-Nu "D:/config/dotfiles/.workbuddy/ab_vimrc_35.vim"`
  （与真实入口内容完全相同，仅在 `source init.vim` 前预设 `g:mcge_module_overrides = {coc: {extensions: [35 个]}}`）

校验：`len(g:coc_global_extensions)` A=13、B=35。

固定命令（两侧一致，每轮独立进程，交替执行；前 3 轮 A 先，后 3 轮 B 先）：

```bash
TERM=xterm-256color COLORTERM=truecolor \
  vim -Nu <entry> -es --startuptime <out.log> -c 'qall!' < /dev/null
```

取 `--startuptime` 第二段结束时钟（按 `BASELINE.md` 口径）。

## 结果（`--startuptime`，每侧 9 轮）

| 组 | 9 次数据 (ms) | 中位数 | 均值 | 标准差 | 范围 |
|---|---|---|---|---|---|
| A (13) | 1010, 941, 939, 1452, 1151, 1249, 1381, 1100, 1206 | **1151** | 1158.8 | 182.7 | 939–1452 |
| B (35) | 961, 825, 958, 1268, 1227, 1141, 1149, 1401, 1096 | **1141** | 1114.0 | 177.6 | 825–1401 |

配对差值 A−B：`[+49, +116, -19, +184, -76, +108, +232, -301, +110]`，均值 **+44.8 ms**，正负交替，方向甚至略偏向 B 更快。

### 内建报告（A/B 各 3 轮交替）

| 组 | `:VimStartupTime` | `:VimrcLoadReport` 总加载 |
|---|---|---|
| A (13) | 259.78 / 309.51 / 490.27 ms（中位 309.51） | 103.97 / 108.62 / 98.48 ms（中位 103.97） |
| B (35) | 294.46 / 263.68 / 293.29 ms（中位 293.29） | 125.15 / 95.03 / 114.23 ms（中位 114.23） |

同样处于噪声区间；A 的 490.27 ms 为单次离群值。

## 结论

**阶段 2 没有可测的启动提速。** 差值远小于单次运行的自然波动（σ≈180 ms），且反向顺序复测未改变结论，排除顺序效应。

原因确证（见 `ab_A_1.log`）：本机 CoC 未编译（`coc.nvim/build/index.js` 缺失），`g:coc_global_extensions` 在启动期仅是 Vim 侧的字符串列表，传给 Node 服务的 `globalExtensions` 字段从未被消费；CoC 相关开销只有 `autoload/coc.vim` 1 ms、`plugin/coc.vim` 23 ms 等 Vimscript sourcing。**22 个扩展从全局列表移出，在当前环境下没有运行时工作量可省。**

真正兑现前提是 R10：编译 CoC（`npm ci`）后再做同样 A/B 对照，测量 Node 服务按 `globalExtensions` 检查/安装/激活的开销差异。

附带提醒：阶段 0→1 报告中 1055→817 ms（-22.6%）的跨时刻对比，其幅度与本轮测得的自然波动同量级，也应谨慎解读；阶段 1 的价值主要在 `smartcase`/`undofile`/`wildoptions=pum`/内置包等能力补齐，而非已证实的启动提速。

## 存档

- `ab_A_1..9.log` / `ab_B_1..9.log`：18 次 `--startuptime` 原始日志
- `ab_rep_A_1..3.txt` / `ab_rep_B_1..3.txt`：内建报告对照
- `AB_COMPARE.md`：本汇总
