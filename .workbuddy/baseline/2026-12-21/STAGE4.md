# 阶段 4 验收：单一插件 spec 与按需触发器

## 边界与子提交

- 阶段 4 目标：以 `config/plugins.vim` 为唯一插件数据源，补齐 spec 解析、`EnsurePlugin()` 触发器、`keymap` 的 lazy 注入、loader 精简、health `pending` 状态，并让启动文件进入加载报告。
- 本次子提交：
  - `94350f5` `config/plugins.vim`：23 个插件唯一清单（`name` / `layer` / `start` / `config` / `on_cmd` / `on_map` / `after`）
  - `39d4634` `core/spec.vim` + `autoload/mcge/trigger.vim` + `init.vim` 接入
  - `eada06c` `core/loader.vim` 删除零调用懒加载 API；`core/keymap.vim` 支持 `lazy` 注入；`core/health.vim` 识别 `pending`
  - `e3363c1` `init.vim` 统一走 `g:LoadFile()`；`runner` / `workspace` 在调用 Floaterm 前走 `g:EnsurePlugin('vim-floaterm')`
  - `6bb7bfb` `core/runner.vim`、`core/workspace.vim` 缩为命令入口桩，实现移到 `autoload/mcge/runner.vim` / `autoload/mcge/workspace.vim`（首次调用 `mcge#*#Activate()` 才 source）
- 未执行阶段 5 的 `start → opt` 迁移与键位 `lazy` 标记；`config/plugins.vim` 中 23 项当前仍为 `start: true`。

## 关键实现与机制纠偏

1. **`EnsurePlugin()` 顺序**：`mcge#trigger#EnsurePlugin(name, module_id?, after?)` 从 spec 解析 `config` → module_id 与 `after`；先 `LoadLayer(module_id)`，再在插件不在运行时路径时 `packadd`，最后执行 `after`；全程幂等并用 runtimepath 路径判定避免重复 `packadd`。
2. **Vim9 参数不可重新赋值**：`EnsurePlugin` 内对参数赋值报 `E1090: Cannot assign to argument module_id`，改为局部变量 `target_layer` / `hook`。
3. **全局容器初始化陷阱**：`SetPluginOverride()` 原写法用 `type(get(g:, 'mcge_plugin_overrides', {})) != v:t_dict` 判断存在性——默认值本身就是 dict，条件永远为假，随后直接读 `g:mcge_plugin_overrides` 报 `E121`；改为局部 `store` + `get()` 读取、写回赋值。
4. **autoload 函数存在性**：`exists('*clap#provider#yanks#init')` 在未触发 autoload 时为 `0`，不能用 `FunctionExists()` 判断后跳过补偿；`after` 直接 `try | call(hook, []) | catch` 触发 autoload。实测 `EnsurePlugin('vim-clap')` 后 hook 存在、`#ClapYanksCollect` 从 0→1。
5. **keymap lazy 注入**：映射 spec 增加可选 `lazy: 'plugin-name'`（或 dict `{plugin: '...'}`），仅在 `g:CmdMap()` 构造真实 rhs 时前置 `call g:EnsurePlugin('...')<Bar>`；`doc_rhs_by_mode`、registry、which-key、`docs/keymaps.md` 仍用原始命令，`g:PlugMap()` 不注入。
6. **runner/workspace 真惰性**：保留 `core/` 同名命令桩（`:RunnerRun` 等 8 条 + `:ProjectInfo` 等 13 条），命令首次调用时通过 `mcge#runner#Activate()` / `mcge#workspace#Activate()` 触发 autoload 源文件并覆盖命令定义；启动时不再求值约 1100 行工作流实现。
7. **已知既有问题（非本阶段引入，未改动基线口径）**：`core/health.vim` 的 `GetModuleHealthFunctions()` 用 `getcompletion('g:', 'function')` 后按 `^g:.\+HealthCheck$` 过滤，但当前 Vim 返回项带 `()`，导致模块级 health 检查实际从未被 `g:RunHealthCheck()` 收集（结果恒为 9 条核心检查）。`ModuleResultStatus()` 已新增 `pending` 分支（识别为 `ok`，消息 `<name> pending (lazy)`），但需后续修复收集逻辑后才能通过 `:CheckHealth` 直接观察到 `pending`；本阶段保持阶段 3 的 6 OK / 2 warn / 1 error 基线不变。

## 验收结果

| 项目 | 结果 |
|---|---|
| 插件清单完整性 | `config/plugins.vim` 23 项唯一并与 `pack/mcge/start/` 23 个目录一一对应；所有 `config` 目标层存在 |
| `g:EnsurePlugin` | `vim-clap`、`vista.vim`、`vim-floaterm` 返回 true；二次调用幂等；`vim-clap` after hook 生效（`exists('*clap#provider#yanks#init')` 0→1、`#ClapYanksCollect` 0→1） |
| spec 覆盖/合并/门禁 | `g:ResolvePluginSpec('vim-clap')` 字段完整；`g:SetPluginOverride` 后解析值变化而 raw 值不变；`g:GetEnabledPluginSpecs()` = 23 |
| keymap lazy 注入 | 合成 `<F5>` 普通映射 rhs 不变；合成 `<F6>` `lazy: 'vim-clap'` 真实 rhs 为 `:<C-U>call g:EnsurePlugin('vim-clap')|Clap grep<CR>`，registry 文档仍为 `:Clap grep` |
| `:VimrcLoadReport` | 44 modules total / 43 loaded / 1 failed（`appearance`，E954 环境限制不变）；覆盖 `bootstrap/*`、`core/*`（除 loader 自身 bootstrap）、`config/native`、`config/plugins`、`user/*`、`local/*`、9 个 mapping 与 17 个 layer |
| `:CheckHealth`（`g:RunHealthCheck`） | 6 OK / 2 warn / 1 error（`module_loading` 因 appearance E954）与阶段 3 一致 |
| `verify_keymaps.ps1` | 通过；`docs/keymaps.md` 仅日期行变化，正文零 diff（已还原） |
| runner/workspace 惰性 | 启动时 `g:FunctionExists('g:RunnerRunAction')` / `g:WorkspaceShowInfo` 为 false；命令 `:RunnerRun`/`:ProjectInfo` 存在；调用 `:ProjectInfo`、`:RunnerInfo` 后对应实现函数存在且输出非空，命令仍可解析 |
| 启动时间（9 轮 `--startuptime`） | 850, 861, 883, 980, 878, 914, 957, 899, 828 ms；中位 **883 ms**（min 828 / max 980）；`:VimStartupTime` = **195.25 ms**；阶段 3 为 830 ms / 197.81 ms。本阶段新增加载统计与懒加载基础设施，无提速宣称；差值在环境波动量级 |

## 回滚

按子提交 `git revert`：`94350f5`、`39d4634`、`eada06c`、`e3363c1`、`6bb7bfb`；或还原 5 个核心/配置/触发器文件与 `runner`/`workspace` 路径后删除 `autoload/mcge/trigger.vim`、`core/spec.vim`、`config/plugins.vim`。
