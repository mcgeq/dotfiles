# 阶段 3 验收：目录重构（等价重排）

## 边界与拍板

- 只做目录职责重排，不引入懒加载触发、不动 `start/opt`、不改键位与行为。
- `modules/` 彻底删除；`core/runner.vim`、`core/workspace.vim` 暂留 `core`；`vimrc.txt` 与 `$HOME\vimfiles\vimrc` 留到阶段 7。
- 17 个模块（+ 已删除的 `module.template.vim`）拆为 `config/layers/<id>.vim`（纯配置数据）+ `autoload/mcge/layer/<id>.vim`（实现，入口 `mcge#layer#<id>#Init()`）；module_id 全部不变。
- `user/` 覆盖契约就位：`user/config.vim`（在层之前，转发 `local/module_overrides.vim`）、`user/keymaps.vim`（在 `config/mapping/*.vim` 之后）、`user/README.md`。

## Vim 9.2 机制纠偏（重要）

1. Vim9script 禁止 `def mcge#layer#<id>#init()`（E1263），且全局 `def` 名必须以大写开头（E1267）。
   实际可用写法为 `export def Init()`，外部以 `mcge#layer#<id>#Init()` 调用，Vim 按 autoload 路径自动 source，惰性语义成立。方案中的 `init()` 小写模板据此纠偏。
2. Vim9 的 `const defaults = {...}` 会**递归锁定**嵌套 list/dict；旧 `var config` 无此行为。
   数据层改用 `var defaults` 且 getter 返回 `deepcopy(...)`，否则 `plugin/gutentags.vim:45` 的
   `let g:gutentags_project_root += [...]` 会报 `E741: Value is locked`。
3. `core/loader.vim` 的 `g:LoadFile()` 增加可选第三参数 `init_func`，使 autoload 初始化
   与文件 source 共享同一个 `try/catch` 和计时窗口，保留原有失败归属与 `:VimrcLoadReport` 统计。
4. 每个 `autoload/mcge/layer/<id>.vim` 顶部自包含 `execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/<id>.vim')`，
   保证未来阶段 5 由 Vim autoload 直接触发时无需 init.vim 预加载数据层。

## 等价性验证

| 项目 | 阶段 3 前 | 阶段 3 后 | 结论 |
|---|---|---|---|
| `:VimrcLoadReport` | 26 modules / 1 failed（`modules/ui/appearance`） | 26 modules / 1 failed（`appearance`） | 对齐；E954 环境限制不变 |
| `:CheckHealth` | 6 OK / 2 warn / 1 error（`module_loading`） | 6 OK / 2 warn / 1 error（`module_loading`） | 完全一致，见 `stage3_pre_health.txt` / `stage3_health.txt` |
| `g:` 变量快照 | 462 行 | 462 行 | 仅新增 `CONFIG_LAYERS_DIR` / `AUTOLOAD_LAYERS_DIR` / `USER_DIR`、移除 `MODULES_DIR`；其余差异仅为时间戳/性能采样噪声与 dict 键序；**`gutentags_project_root` 等插件追加结果一致** |
| `pwsh -File vimrc/scripts/verify_keymaps.ps1` | 通过 | 通过 | `docs/keymaps.md` 仅日期行变化，正文零 diff |
| 自定义命令 | — | `CocOnDemand`/`CocLspInfo`/`ToggleBackground`/`ToggleTransparency`/`Format`/`Fold`/`OR`/`CocRestart` 全部存在 | 通过 |
| `<SNR>` 过期引用 | — | autocmd 0；command 11 条全部来自第三方插件（airline、better-whitespace） | 自有层零 `<SNR>` |

## 启动时间（9 轮 `--startuptime`，同阶段 0–2 命令口径）

- 逐轮：849, 823, 830, 841, 854, 807, 795, 842, 813 ms
- 中位 **830 ms**（范围 795–854）；阶段 2 中位 883 ms，阶段 0 基线中位 1055 ms
- `:VimStartupTime` = **197.81 ms**（阶段 2 = 196.98 ms）
- 结论：阶段 3 为等价重排，启动时间无系统性变化；数值处于自然噪声范围内。

## 回滚

`git revert` 对应 4 个子提交，或按目录还原 `config/layers/`、`autoload/mcge/layer/`、`user/`、`modules/` 与 `init.vim` 等核心文件。
