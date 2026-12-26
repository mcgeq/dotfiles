# Vimrc 现代化重构方案（Design & Execution Plan）

> 状态：**设计定稿，未实施** · 基线日期：2026-12-21 · 适用对象：`D:/config/dotfiles/vimrc`
> 本机基线：Vim 9.2（patch 1–340，scoop `vim-nightly`），`vim-clap` v0.55-7，`coc.nvim` + 35 全局扩展

---

## 0. 批准的设计决策

以下决策已在讨论中拍板，是本方案的不可协商边界：

1. **美化栈全部保留且维持 `start` 同步加载**：`vim-airline`、`vim-airline-themes`、`molokai`、`vim-gruvbox`、`vim-devicons`、`vim-startify`、`vim-which-key`、`vim-css-color`。不以「原生化」为名删改。
2. **LSP 客户端维持 CoC.nvim**，不做 `yegappan/lsp` 迁移；收敛全局扩展数量，但保留语言覆盖广度。
3. **搜索/选择器唯一选型 `vim-clap`**；通用文件/文本检索由 Clap 承担，CocList 仅保留 LSP/CoC 运行时状态类列表。不引入 `fuzzbox.vim` 或内置 fuzzy-file-picker 作为替代方案。
4. **Motion 保留 `vim-easymotion`**；不引入 `vim9-stargate`、`girishji/vimbits`、`justinmk/vim-sneak`，新增插件遵循维护状态门槛。
5. **按阶段落地、每阶段一次 commit、可独立回滚**；先补 Vim 9.2 原生能力与口径对齐，再动目录与插件位置。

### 与现有 `ARCHITECTURE.md` 的冲突声明

本方案与 `vimrc/ARCHITECTURE.md` 现有约定存在以下显式冲突，**实施阶段 3 必须同步修订该文件，不得静默推翻**：

| 现有约定 | 本方案 | 处理方式 |
|---|---|---|
| `ARCHITECTURE.md:3-7`「intentionally keeps both `modules/` and `config/`」 | 将 `modules/` 拆为 `config/layers/`（数据）+ `autoload/mcge/layer/`（实现），移除 `modules/` | 实施时重写所有权章节与决策指南 |
| `ARCHITECTURE.md:54`「If it initializes a plugin or owns feature logic, put it in `modules/`」 | 插件初始化实现归 `autoload/mcge/`，配置数据归 `config/layers/` | 同步替换 Decision Guide |
| `ARCHITECTURE.md:188`「Keep plugin setup in `modules/`」 | 同上 | 同步替换 Migration Direction |
| `ARCHITECTURE.md:141-143`「`local/module_overrides.vim` 默认入口」 | 保留兼容转发，主入口迁至 `user/config.vim` | `local/` 不删，旧文件做薄转发 |

> 保留不变的约定：`config/mapping/*.vim` 的全局键位所有权、声明式 spec 表、`g:WhichKeyGroupMany()`、`g:MarkModuleLoaded()` 守卫哲学、`after/ftplugin/` 的语言局部行为、`pwsh -File vimrc/scripts/verify_keymaps.ps1` 门禁。

---

## 1. 重构目标与范围

### 1.1 要解决的六个结构性问题

| # | 问题 | 证据 |
|---|---|---|
| P1 | **文档宣称与实现不符**：README 宣称 "Smart Lazy Loading" / "Deferred Init"，实际全量同步加载 | `README.md:7,33,36`；`init.vim:120-161` `LoadPlannedFiles` 同步加载 18 modules + 9 mappings；`core/loader.vim` 的 `LazyLoad/DeferLoad/LoadForFiletype/LoadWhen` 全配置零调用 |
| P2 | **插件清单分散四处**：`.gitmodules`、模块 `g:ApplyGlobalVars()`、`core/health.vim` 的 `category_map`、`config/mapping/*.vim`，新增插件需改多处 | `.gitmodules` 90 个子模块，其中 23 个在 `vimrc/pack/mcge/start/`，无 `opt/` |
| P3 | **启动开销结构性地重**：23 个 `start` 插件常驻 + CoC 35 全局扩展 + 30+ 扩展声明 | `modules/lsp/coc.vim:47-54` 及扩展列表 |
| P4 | **真键位冲突**：`<leader>p` 被静默覆盖 | `lsp.vim:91` `CocListResume` vs `navigation.vim:36` `Clap files`（按文件名排序后者后加载） |
| P5 | **命名空间自违**：分组前缀绑定直接动作 | `lsp.vim:10` 声明 `a=+action` 却在 `lsp.vim:84` 绑 `<space>a`；`navigation.vim:18` 声明 `o=+open` 却在 `lsp.vim:87` 绑 `<space>o` |
| P6 | **双搜索栈抢键位**：Clap 与 CocList 同义命令并存，且 Clap 已深度嵌入美化栈 | `navigation.vim` 31 条 `Clap*`；`lsp.vim:109-119` 8 条 `CocList` 搜索；`modules/ui/startify.vim:68-71`、`modules/ui/colorscheme.vim:73` 已为 Clap 定制 |
| P7 | **现代内置能力欠账** | `smartcase`、`undofile`、`wildoptions`、`completeopt`、`autocomplete`、`findfunc`、`smoothscroll`、`diffopt`、`virtualedit`、`completepopup`、`editorconfig` 在配置中均为 0 次使用 |

### 1.2 非目标

- 不把目标设成「在 Vim 里复刻 Neovim」：不追求内置 Treesitter / DAP / Lua 插件兼容，不删美化栈换取启动数字。
- 不改变 `<leader>=<Space>`、`<localleader>=,`、`<F7>/<F8>/<F9>/<F12>` 终端键、`<leader>r*` Runner 与 `<leader>P*` Workspace 的心智模型。
- 不在同一轮同时迁移目录、插件位置与 CoC 扩展；每个阶段单独可验证。

---

## 2. 现状基线

### 2.1 资产清单（精确数字）

| 项目 | 现状 |
|---|---|
| 入口链 | `vimrc.txt` → `init.vim`(212 行) → `bootstrap/`(3) → `core/`(8) → `LoadPlannedFiles`(18 modules + 9 mappings) → `local/` → `timer_start(500)` 健康检查 |
| 模块 | 18 个 + `module.template.vim`，共 1679 行，全部同步加载 |
| 映射 | 9 个文件、169 条 `lhs`，`core/keymap.vim` 725 行注册表，自动生成 `docs/keymaps.md`；`scripts/verify_keymaps.ps1` + `scripts/generate_keymaps_doc.vim` |
| 配置侧规模 | 约 6.0k 行 Vim9script（core 3241 行、modules 1679 行） |
| 插件 | `pack/mcge/start/` 下 23 个 git submodule，无 `opt/` |
| CoC | `modules/lsp/coc.vim` 声明 35 个全局扩展；`coc-settings.json` 已启用 `diagnostic.virtualText` 与 volar inlayHints |
| 后处理 | `after/ftplugin/` 6 个（python/rust/typescript/typescriptreact/vim/zig）+ 模板 |
| 根目录耦合 | `init.ps1` / `restore-submodules.ps1` **动态读取 `.gitmodules`**，无需随插件迁移改动；`linkfile.txt` 只映射 `%USERPROFILE%\vimfiles → D:\config\vimfiles`，`vimrc` 不在链接表中（入口转发方式需单独确认） |

### 2.2 启动期硬时序依赖（不可打乱）

Vim 启动顺序：`pack/*/start/*/plugin/*.vim` → `vimrc.txt` / `init.vim` → `VimEnter`。**`start` 插件先于 `init.vim` 执行**，`modules/*` 本质是「事后覆盖」：

| 模块 | 硬依赖 | 打乱后果 |
|---|---|---|
| `appearance` → `colorscheme` → `airline` | `termguicolors` 影响配色；airline 主题依赖配色高亮组 | 主题真彩色失真 / 状态栏配色错 |
| `coc` | `autoload/coc.vim:3` 在 `VimEnter` 读 `g:coc_global_extensions`；`plugin/coc.vim:389` `autocmd VimEnter` 启动服务；`set statusline^=` 与 airline 有顺序耦合 | 扩展列表变空、CoC 不启动 |
| `whichkey` | 注册 `autocmd User McgeConfigLoaded`，对应 `init.vim:210` 的 `doautocmd` | 错过事件，菜单不刷新 |
| `startify` | 启动页在 `VimEnter` 展示 | 延迟即看不到启动页 |
| `local/module_overrides.vim` | 位于 `core/` 之后、`modules/` 之前（`init.vim:93`） | 所有 `g:ResolveModuleConfig*()` 读不到覆盖值 |

---

## 3. 目标架构

### 3.1 目录树

```text
vimrc/
├── _vimrc / vimrc.txt          # 极薄入口：由 expand('<sfile>:p:h') 推导配置根，不硬编码盘符
├── init.vim                    # 只编排加载顺序，不含业务逻辑
├── config/                     # 纯声明式数据层（无副作用、无插件 API 调用）
│   ├── native.vim         ★新  # Vim 9.2 内置能力清单：选项 + packadd 内置包 + feature gate
│   ├── options.vim        ★新  # 基础选项表（由 bootstrap/settings.vim 拆出）
│   ├── features.vim       ★新  # 功能层开关表
│   ├── plugins.vim        ★新  # 唯一插件 spec：{name,layer,start,on_cmd,on_map,on_event,config,coc_ext}
│   ├── layers/            ★新  # 原 18 个 modules 的配置数据部分（一域一文件）
│   ├── keymaps/                # 现有 9 个 mapping 文件平移，按命名空间拆分
│   └── coc-settings.json
├── core/                       # 运行时基础设施（不含插件知识）
│   ├── bootstrap.vim      ★新  # 路径/packpath/runtimepath/编码/全局错误捕获
│   ├── compat.vim         ★新  # 9.0/9.1/9.2/9.3 版本门禁
│   ├── spec.vim           ★新  # spec 解析、深合并、feature gate
│   ├── loader.vim              # 精简：删零调用 LazyLoad/DeferLoad，由 spec 生成触发器
│   ├── keymap.vim / health.vim / utils.vim / error_handler.vim / module.vim
├── autoload/mcge/         ★新  # Vim 原生惰性区：首次调用函数时才 source
│   ├── trigger.vim             # EnsurePlugin(name) / LoadLayer(name) / EnsureCocExt(id)
│   ├── runner.vim / workspace.vim / terminal.vim / ui.vim
│   └── layer/<name>.vim        # 各层初始化实现（原 modules 的逻辑部分）
├── pack/mcge/{start,opt}/      # start: L1 美化 + L2 CoC + L3 事件型；opt: L4 命令触发型
├── after/ftplugin/             # 保留现有 6 个 + 模板
├── user/                  ★新  # 覆盖契约：config.vim / keymaps.vim / plugins.vim（最后加载）
├── local/                      # 原样保留，私有不提交；module_overrides.vim 做兼容转发
├── scripts/                    # 现有 2 个 + verify_all.ps1 ★新
├── tests/                 ★新  # headless 回归（vim -es -S）
├── doc/mcge.txt           ★新  # 生成的 Vim help（SpaceVim 范式），配套 docs/keymaps.md
└── ARCHITECTURE.md / README.md / docs/   # 同步修订文档口径
```

### 3.2 现状 → 目标迁移对照

| 现有 | 去向 |
|---|---|
| `bootstrap/settings.vim` | 选项拆到 `config/options.vim`，9.2 新选项补入 `config/native.vim` |
| `bootstrap/constants.vim`、`environment.vim` | 合并入 `core/bootstrap.vim` |
| `modules/ui/*`（5 个） | 数据 → `config/layers/ui/`，`colorscheme.vim` 命令逻辑 → `autoload/mcge/ui.vim`；**全部 L1 start 同步** |
| `modules/lsp/coc.vim` | 扩展分级表 → `config/layers/lsp.vim`；启动/自定义命令 → `autoload/mcge/layer/coc.vim` |
| `modules/navigation/clap.vim`、`vista.vim`、`terminal/floaterm.vim` | 配置数据先于 `packadd` 执行，实现放 `autoload/mcge/layer/` |
| `modules/editor/*`、`git/gutter.vim` | 数据 → `config/layers/`；`tabsize.vim` 部分职责由内置 `editorconfig` 包承担 |
| `core/loader.vim` 的 `LazyLoad/DeferLoad/LoadForFiletype/LoadWhen` | **删除**（含 `g:LoadBeforeCommand()` 的 `++once` 缺陷），由 `config/plugins.vim` spec + `EnsurePlugin()` 取代 |
| `core/runner.vim`、`core/workspace.vim` | 阶段 3 按拍板暂留 `core/`；阶段 4 做 spec `on_cmd` 时一并改为 `mcge#runner#*` 真惰性，`core/` 不留业务实现 |
| `local/module_overrides.vim`、`user_settings.vim` | 统一到 `user/config.vim` 覆盖契约，旧文件做兼容转发 |
| `cache/`、`coc-data/`、`tmp/`、`data/` | 运行时产物，确认 `.gitignore` 覆盖 |

### 3.3 单一数据源 spec 设计

`config/plugins.vim` 是全仓库**唯一**插件清单，一份表驱动 `packadd` 触发器、CoC 扩展生命周期、键位包装、health 分类、文档与锁文件：

```vim9script
vim9script

const plugins = [
  # L1 美化栈：start，不参与 opt 化
  {name: 'vim-airline',      layer: 'ui',     start: true,  config: 'mcge#layer#airline#init'},
  {name: 'vim-devicons',     layer: 'ui',     start: true},
  # L2 CoC：start，扩展分级另表声明
  {name: 'coc.nvim',         layer: 'lsp',    start: true,  config: 'mcge#layer#coc#init'},
  # L4 命令触发型：opt
  {name: 'vim-clap',         layer: 'search', start: false, on_cmd: ['Clap'],
   on_map: ['<leader>p', '<leader>/', '<leader>of'], config: 'mcge#layer#clap#init',
   after: 'clap#provider#yanks#init'},
  {name: 'vista.vim',        layer: 'search', start: false, on_cmd: ['Vista'],
   config: 'mcge#layer#vista#init'},
  {name: 'vim-floaterm',     layer: 'terminal', start: false, on_cmd: ['Floaterm'],
   config: 'mcge#layer#floaterm#init'},
]
```

> **阶段 3 实现纠偏**：Vim9script 中 autoload 入口须写 `export def Init()`（调用名 `mcge#layer#<id>#Init()`，不可小写 `init`，见 E1263/E1267）；配置默认表用 `var defaults` + `deepcopy` 返回，避免 `const` 递归锁触发 E741。阶段 4 编写 spec 时请沿用 `config: 'mcge#layer#clap#Init'`。

**`g:EnsurePlugin(name, module_id, after?)` 契约**（实现于 `autoload/mcge/trigger.vim`）：

```text
1. 若已加载则直接返回（幂等，避免重复 packadd）
2. g:LoadFile(module_id)   # 先设置 g:clap_* / g:vista_* / g:floaterm_*
3. packadd <name>          # 再让 plugin/*.vim 执行，get(g:, 'xxx', default) 读到我们的值
4. call after()            # 可选补偿，如 clap#provider#yanks#init()
```

> **顺序与直觉相反**：`vista.vim/plugin/vista.vim:12-26`、`vim-floaterm/plugin/floaterm.vim:16-29` 在 plugin 阶段就用 `get(g:, ..., default)` 把默认值写回 `g:`；先模块后 `packadd` 才能让覆盖生效。三款插件均有 `g:loaded_clap` / `g:loaded_vista` / `g:loaded_floaterm` 保护。

**`core/keymap.vim` 注入方式**：给 spec 增加可选 `lazy` 字段，只在 `g:CmdMap()` 的 `BuildCommandRhs` 回调中把真实 rhs 前置 `call g:EnsurePlugin(...)`；`doc_rhs_by_mode`、`RegisterKeymapEntry()`、`RegisterWhichKeySpec()` 吃的仍是原始 spec。结果：`docs/keymaps.md`、which-key 菜单、`verify_keymaps.ps1` 的冲突/编码校验全部零变化。`g:PlugMap()` 不做 lazy 包装。

**`core/health.vim` 联动**：`ModuleResultStatus()`（`core/health.vim:119-121`）目前把 `status ==# 'not loaded'` 判为 `warning`，需新增 `pending`（延迟待命）状态，区分「尚未触发」与「加载失败」。同时让 `bootstrap/`、`core/`、`local/` 也走 `g:LoadFile()`，使 `:VimrcLoadReport` 覆盖全量文件。

---

## 4. 功能分层矩阵

| 层 | 内容 | 加载时机 | 说明 |
|---|---|---|---|
| **L0 基础** | 选项、编码、runtimepath、错误捕获、工具函数 | 启动同步 | 纯 Vim9script，不含插件知识 |
| **L0.5 原生层** ★ | Vim 9.2 内置选项、`packadd` 内置 opt 包、feature gate | 启动同步 | 把内置能力当作「第一层插件」显式声明 |
| **L1 外观（美化栈）** | 配色、airline + themes、devicons、startify、which-key、css-color | 启动同步 | 一等公民；which-key 从注册表刷新 |
| **L2 语言服务** | CoC + 分级扩展 + `coc-settings.json` | 同步设变量，`VimEnter` 启动 | 承认 Vim 内核边界 |
| **L3 事件增强** | gitgutter、matchup、better-whitespace、gutentags、tabsize、内置 EditorConfig | `FileType`/`BufRead`/`CursorHold` | 事件驱动或 autoload 惰性 |
| **L4 按需工具** | vim-clap、vista.vim、vim-floaterm、fugitive（可选） | `opt/` + `on_cmd`/`on_map` 触发 | `EnsurePlugin()` 统一先配置后 `packadd` |
| **L5 工作流** | Runner、Workspace、Session、Context Terminal | `autoload` 惰性 | 仅在 `:Runner*` / `<leader>r*` 调用时加载 |
| **L6 语言专属** | `after/ftplugin/<ft>.vim` + 对应 CoC 语言配置 | 按 filetype | 全走 Vim 原生 `after/` 机制 |
| **L7 用户层** | `user/config.vim`、`user/keymaps.vim`、`user/plugins.vim` | 最后 | 层序保证用户覆盖默认；不直接编辑共享层 |

---

## 5. 插件总清单

### 5.1 现有 23 个逐项处置

> 🔒 = 美化栈，**全部保留 start、不动**

| 插件 | 层 | 目标 | 触发/依赖 | 说明 |
|---|---|---|---|---|
| 🔒 `vim-airline` / `vim-airline-themes` | L1 | start | — | 状态栏，依赖 `coc#status()`、gitgutter、matchup |
| 🔒 `molokai` / `vim-gruvbox` | L1 | start | `ToggleBackground` | 配色，先于 airline |
| 🔒 `vim-devicons` | L1 | start | — | airline / startify / clap / vista 图标 |
| 🔒 `vim-startify` | L1 | start | `VimEnter` | 启动页；`:68-71` 4 个入口已指向 Clap |
| 🔒 `vim-which-key` | L1 | start | `User McgeConfigLoaded` | 菜单由 keymap 注册表刷新 |
| 🔒 `vim-css-color` | L1 | start | — | 内置 `document_color` 覆盖不了 |
| `coc.nvim` | L2 | start | `VimEnter` 启动 | 35 全局扩展分级收敛 |
| `vim-gitgutter` / `vim-matchup` | L3 | start | `BufRead`/`FileType` | 事件型，airline 扩展依赖 |
| `vim-better-whitespace` / `vim-gutentags` | L3 | start | `BufWrite`/`FileType` | 事件型，gutentags 配 `modules/editor/tags.vim` |
| `vim-surround` | L3 | start | 默认键 `cs/ys/ds` | 无映射表条目，不宜 opt |
| `vim-snippets` / `ultisnips` | L3 | start | 与 `coc-snippets` 联动 | 默认键位 + 片段展开时序 |
| `vim-visual-multi` | L3 | start | `au VimEnter * s:vm_registers()` | script-local 初始化，VimEnter 后 packadd 无法补偿 |
| `vim-easymotion` | L3 | start | 插件自带默认键 | **拍板保留**，不换 stargate/vimbits/sneak |
| **`vim-clap`** | L4 | **→ `opt/`** | `navigation.vim` 31 条 `Clap*` | 需 `EnsurePlugin` + 补 `clap#provider#yanks#init()` + 装 `maple.exe` |
| **`vista.vim`** | L4 | **→ `opt/`** | `navigation.vim` 12 条 `Vista*` | 无 `VimEnter` 依赖，最平滑 |
| **`vim-floaterm`** | L4 | **→ `opt/`** | `terminal.vim` 4 键 + runner 后端 | ⚠️ runner 调用前必须 `EnsurePlugin('vim-floaterm','floaterm')` |
| `fugitive` | L4 | 可选 → opt | `git.vim` 8 条 `G/Git/Gdiffsplit` | 体量小、收益有限，可留 start |
| `nerdcommenter` | L4 | 暂留 start | 映射表无条目，全靠默认键 | opt 化需先新造触发映射，属于改键位习惯 |

**结果**：start 23 → 19~20，迁走的恰是体量最大的 3 个非美化插件。

### 5.2 CoC 35 个全局扩展分级

| 级别 | 数量 | 扩展 | 加载方式 |
|---|---|---|---|
| **通用核心** | 8 | `coc-explorer`, `coc-git`, `coc-lists`, `coc-pairs`, `coc-snippets`, `coc-yank`, `coc-highlight`, `coc-lightbulb` | `g:coc_global_extensions` |
| **主力语言**（按实际项目挑 3~5） | 3~5 | 如 `coc-json`, `coc-yaml`, `coc-toml`, `coc-eslint`, `@yaegassy/coc-volar` | `g:coc_global_extensions` |
| **按需语言/工具** | 22 | `coc-clangd`, `@yaegassy/coc-ty`, `coc-rust-analyzer`, `coc-java`, `coc-lua`, `coc-vimlsp`, `coc-zig`, `coc-sh`, `coc-clojure`, `coc-html`, `coc-css`, `coc-cssmodules`, `coc-prettier`, `@yaegassy/coc-tailwindcss3`, `coc-unocss`, `coc-xml`, `coc-cmake`, `coc-sql`, `coc-markdownlint`, `coc-markdown-preview-enhanced`, `coc-webview`, `coc-tabnine`* | 不进入 `g:coc_global_extensions`；已安装扩展由 CoC 依 `activationEvents` 按 filetype 激活，缺失时用 `:CocOnDemand <group>` / `:CocInstall` 或项目级 `.vim/coc-settings.json` |

\* `coc-tabnine` 为 AI 补全；按「暂不需要 AI 内联补全」偏好归入 `misc` 组，默认不出现在全局列表。

**实测纠偏（阶段 2）**：CoC 并不存在 `coc#load()`（`coc#add_extension()` 亦已废弃，仅 `extend(g:coc_global_extensions)`）。`g:coc_global_extensions` 的官方语义是「启动时检查并安装列表中缺失的扩展」（`doc/coc.txt:1912`）；已安装在 `g:coc_data_home/extensions/node_modules` 的扩展按各自 `package.json` 的 `activationEvents` 激活。因此「按需」由**缩小全局自动安装列表 + 分组清单/安装入口**兑现，而非 Vim 侧自定义 `FileType` 加载器。

### 5.3 新增插件分档与禁止清单

| 档 | 插件 | 理由 | 冲突检查 |
|---|---|---|---|
| **A 零插件先行** | 无 | 用 9.2 内置选项 + `packadd editorconfig/hlyank/nohlsearch/osc52/cfilter/comment` | 无 |
| **B 高价值小插件** | `bfrg/vim-qf-preview` | quickfix 弹窗预览错误上下文 | 无默认映射，需自绑 |
| | `bfrg/vim-qf-history` | quickfix/loclist 历史 | 无 |
| | `tpope/vim-repeat` | 让 `surround`/`nerdcommenter`/`easymotion` 支持 `.` 重复 | 无 |
| | `wellle/targets.vim` | 增强 `i`/`a` 文本对象与参数/引号选择 | 无 |
| | `chaoren/vim-wordmotion` | camelCase / snake_case 词跳转 | 改 `w/b/e` 语义，需试用 |
| | `tpope/vim-unimpaired` | `[x`/`]x` 成对导航 | `[d`/`]d` 与 CoC 诊断键重叠，CoC 优先 |
| | `junegunn/vim-easy-align` | 按分隔符对齐 | 无 |
| | `mbbill/undotree` 或 `mao-yining/undotree.vim`(Vim9) | 撤销树可视化 | 无 |
| **C 可选叠加（不引入同类竞争）** | `noscript/elevator.vim`、`mattn/vim-smear-cursor`、`ycm/poplar.vim`、`DanBradbury/tokyonight.vim` | 滚动条 / 丝滑光标 / popup 文件树 / 并列主题 | 可选叠加美化栈，不替换既有栈 |
| | `bfrg/vim-jqplay`、`habamax/vim-shout`、`mao-yining/gv.vim` | jq 交互 / shell 输出 / commit 浏览器 | 按需求 |
| | `yegappan/lsp` | 战略备选替 CoC（纯 Vim9、无 Node） | **不可与 CoC 同 ft 双开**，本轮不引入 |
| **🚫 明确不装** | `girishji/vimcomplete`、`girishji/vimsuggest` | 已废弃，能力进 Vim 9.2 内核 | — |
| | `ALE`、`prabirshrestha/vim-lsp` | 与 CoC 双客户端冲突 | — |
| | `Bakudankun/minimap.vim` | 需 Vim 9.2 `+image`，本机 `has('image')=0` | — |
| | `monkoose/vim9-stargate`、`girishji/vimbits`、`justinmk/vim-sneak` | 已拍板保留 easymotion | — |
| | `vim-fuzzbox/fuzzbox.vim` | 已拍板选 Clap，不叠第三套 finder | — |
| | 任何 Neovim-only Lua 插件 | Vim 无对应 Lua API | — |

**选型硬门槛**：新增插件优先选近 12 个月有提交、或有大规模稳定使用基础的；避免「停更 + 小众」双重风险。

### 5.4 Clap 主搜的前置条件与分工

- **前置动作（必须）**：本机 `vim-clap` 为 v0.55-7，但 `bin/` 只有 `.gitkeep`、`~/.cache/clap` 不存在，`clap#maple#is_available()` 为假，当前走 legacy 降级路径（丢掉 Rust 并行过滤、`autoload/clap/provider/files.vim:10` 的图标增强等）。实施阶段 5 前须运行 `vim-clap/install.ps1` 下载 v0.55 `maple.exe` 到 `bin/`（或放 PATH / 独立目录，避免污染 git 子模块工作区），并做 `:Clap files` / `:Clap grep` 对照。
- **Clap vs CocList 分工**：通用文件/文本检索 Clap 强；LSP 诊断、符号、outline、扩展/命令管理、coc-yank、coc-explorer 等「查询 CoC 运行时状态」CocList 不可替代，保留并收进专用命名空间。

---

## 6. 快捷键重构清单

### 6.1 已诊断的冲突与自违

| 位置 | 问题 |
|---|---|
| `lsp.vim:91` vs `navigation.vim:36` | **真冲突**：`<leader>p` 同时为 `CocListResume` 与 `Clap files`，后者静默覆盖前者 |
| `lsp.vim:10` vs `lsp.vim:84` | `<space>a` 在 `+action` 分组前缀上绑直接动作 `CocList diagnostics` |
| `navigation.vim:18` vs `lsp.vim:87` | `<space>o` 在 `+open` 分组前缀上绑直接动作 `CocList outline` |

> 其余 7 处重复均为 mode 特定重载（`<M-f>/<M-b>`、`<c-h/j/l>`、`Q`、`<leader>sg/sw` 的 n/v 分 mode），属合法设计，不动。

### 6.2 CocList → Clap 迁移对照

| 现有映射 | 处置 | 去向 |
|---|---|---|
| `lsp.vim:110` `<leader>ff` `CocList files` | 删除 | `<leader>p` / `<leader><Space>` / `<leader>of` `Clap files` |
| `lsp.vim:111` `<leader>fw` `CocList grep` | 删除 | `<leader>/` / `<leader>sg` `Clap grep`、`<leader>st` `Clap igrep` |
| `lsp.vim:112` `<leader>fo` `CocList outline` | 删除 | `<leader>vf` `Vista finder` / `<leader>vv` `Vista!!` |
| `lsp.vim:113` `<leader>fb` `CocList buffers` | 删除 | `<leader>bb` / `<leader>ob` `Clap buffers` |
| `lsp.vim:114` `<leader>fr` `CocList mru` | 删除 | `<leader>or` `Clap recent_files` / `<leader>oh` `Clap history` |
| `lsp.vim:115` `<leader>fc` `CocList cmdhistory` | 删除 | `<leader>;` `Clap command_history` |
| `lsp.vim:116` `<leader>gf` `CocList gfiles` | 删除 | `<leader>df` `Clap filer`（或按需补 `Clap git_files`） |
| `lsp.vim:117` `<leader>fl` `CocListResume` | 删除 | 不再保留通用 resume |
| `lsp.vim:91` `<space>p` `CocListResume` | **删除** | 消除 `<leader>p` 真冲突，`<leader>p` 归 Clap |
| `lsp.vim:84` `<space>a` diagnostics、`:87` `<space>o` outline | **迁出** | 收进 `<leader>lc*` 专用组 |
| `lsp.vim:85-90` `<space>l/c/s/j/k`、`:25` `<leader>y` yank、`explorer_maps` `<leader>e*` | 保留 | CoC 特有状态查询，非通用 finder |

### 6.3 目标命名空间（`<leader>=<Space>` 不变）

| 前缀 | 语义 | 代表动作 |
|---|---|---|
| `<leader>f` | File 找文件（单一搜索栈） | `fh` history、`fL` lines、`fm` marks、`fj` jumps |
| `<leader>s` / `g` | Search 搜内容 / Git | `sg`/`sw`（n/v 分 mode 合法）、`st` smart-grep |
| `<leader>o` | Open / Picker（Clap 主入口） | `op` providers、`of` files、`og` grep、`ob` buffers、`or` recent、`oq` quickfix |
| `<leader>p` | **Project / Find Files**（Clap） | `<leader>p`、`<leader><Space>` 均 `Clap files` |
| `<leader>v` | Vista 大纲 | `vv/vb/vq/ve/vf/vF/vr/vc/vt/vl/vi/vI` 原样 |
| `<leader>b` / `w` / `t` | Buffer / Window / Tab | 现有 `basic.vim` 原样 |
| `<leader>l` + `K`/`gd`/`gr` | LSP 动作与 CoC 特有列表 | `K` hover、`gd/gr/gi/gy`、`aa/af/ac/as`；`<leader>lc*` 收拢 diagnostics/outline/symbols/extensions/commands |
| `<leader>e` / `y` | CoC Explorer / Yank | 原样 |
| `<leader>g` / `h` | Git / Hunk | `gg` fugitive、`gs` status、`]g/[g` 诊断、`]h/[h` hunk |
| `<leader>r` / `P` | Runner / Workspace | 与现有完全一致 |
| `<leader>T` + `<F7>/<F8>/<F9>/<F12>` | Terminal | 原样 |
| `<leader>q` / `U` | Quickfix 预览 / Undo tree | 随 B 档插件新增 |
| `<c-h/j/l>`、`Q`、`[d`/`]d` | 窗口导航 / Ex 模式 / 诊断 | 保持 CoC 优先，避免 unimpaired 覆盖 |

### 6.4 三条 CI 断言（`scripts/verify_all.ps1`）

1. **前缀即分组**：一旦某键成为命名空间，禁止在它上面绑直接动作。
2. **同 mode 下 `lhs` 唯一**，并额外断言 `f*` / `o*` / `p` 内不出现 `CocList` 通用搜索命令。
3. **单一数据源零 diff**：`docs/keymaps.md` 与 `doc/mcge.txt` 由 `g:mcge_keymap_registry` 生成且校验零 diff。

---

## 7. Vim 9.2 原生启用清单（`config/native.vim`）

| 类别 | 条目 | 门禁 |
|---|---|---|
| 搜索/补全 | `smartcase`、`undofile`+`undodir`、`wildoptions=pum`、`wildmode=noselect:lastused,full`、`completeopt=menuone,popup,noselect,fuzzy,nearest` | `exists('+wildtrigger')` |
| 自动补全 | `autocomplete` + `autocompletedelay` + `complete=.^5,w^5,b^5,u^5` | ⚠️ 先在非 LSP filetype 试验，避免与 CoC 双弹窗 |
| 命令行 | `autocmd CmdlineChanged [:\/\?] call wildtrigger()`、`<Up>/<Down>` 保历史、`CmdlineLeavePre` 首项选中 | `exists('*wildtrigger')`；`:h cmdline-autocompletion` 配方 |
| Diff/浏览 | `smoothscroll`、`scrolloff=5`、`virtualedit=block`；`inline:char` 已是 9.2 `diffopt` 默认值（`linematch` 系 Neovim 专有，Vim 无此值）；`colorcolumn`/`listchars` 不设以免改动视觉栈 | 9.2 实测校准 |
| 内置包 | `packadd editorconfig \| hlyank \| nohlsearch \| cfilter \| osc52 \| comment` | 逐项 patch gate |
| 暂不启用 | `winborder`（Neovim 专属）、`tabpanel`/`statuslineopt`/`winhighlight`/`dap` channel（9.3 未正式发布） | 9.3 正式版后再评 |

> 注意：`autocomplete` 与 CoC 的补全弹窗可能双触发，必须独立 feature gate 并单独验证，不要默认全 filetype 开启。

---

## 8. 分阶段实施计划

每阶段独立一次 commit，验证通过再进入下一阶段；**禁止跨阶段合并改动**。

| 阶段 | 目标 | 关键文件动作 | 验收命令/标准 | 回滚 |
|---|---|---|---|---|
| **0 基线** ✅ 已完成 2026-12-21 | 存档现状数字，避免「感觉变快」 | 无配置修改；基线存档于 `.workbuddy/baseline/2026-12-21/BASELINE.md` | 中位数 1055 ms（1028–1076）、`:VimStartupTime` 239.22 ms、26 modules / 1 failed、health 6 OK / 2 warn / 1 error、`verify_keymaps.ps1` 通过（正文零 diff）；R8 入口已确认为 `$HOME\vimfiles\vimrc`；发现 CoC 未编译（`build/index.js` 缺失），当前不含 Node 服务开销 | — |
| **1 原生层** ✅ 已完成 2026-12-21 | 补 9.2 内置能力与 feature gate | 新建 `core/compat.vim`、`config/native.vim`；`init.vim` +2 行接入；按单一数据源原则 `smartcase`/`undofile` 统一归 `native.vim`，未改 `bootstrap/settings.vim` | 启动中位 **817 ms**（基线 1055 ms，-22.6%）、`:VimStartupTime` **184.73 ms**（基线 239.22 ms）、load time **72.23 ms**（基线 106.26 ms）；`:CheckHealth` 同基线 6 OK / 2 warn / 1 error（appearance 环境限制未变）；`verify_keymaps.ps1` 通过；`:VimNativeFeatures` 与选项核验见 `.workbuddy/baseline/2026-12-21/stage1_options.txt`；`autocomplete` 默认关闭避免与 CoC 双弹窗 | 还原 `init.vim` + 删除 2 个新文件 + 删除 `vimrc/undo`（已被 gitignore） |
| **2 CoC 收敛** ✅ 已完成 2026-12-21 | 35 全局扩展 → 13 核心 + 22 按需分组 | 改 `modules/lsp/coc.vim`：`config.extensions` 13 个、新增 `config.ondemand_groups`（9 组 22 个）、`:CocOnDemand [group]`、`:CocLspInfo`、`g:CocHealthCheck` 补按需统计；命令 `CocInfo` 改名避免与 CoC 自带命令冲突 | `:CheckHealth` `coc: CoC loaded with 13 extensions`、6 OK / 2 warn / 1 error（appearance 环境限制未变）；`defcompile` 通过；`:CocOnDemand` 列出 9 组、安装路径判定 22/22 已装；`verify_keymaps.ps1` 通过。启动中位 883 ms、`:VimStartupTime` 196.98 ms；**A/B 严格对照确认无可测提速**：编译前 13 vs 35 各 9 轮交替中位 1151 vs 1141 ms、配对均值 +44.8 ms、σ≈180 ms（`AB_COMPARE.md`）；编译 CoC 后同口径 9 轮中位 825 vs 836 ms、配对均值 −17.0 ms、σ≈30 ms，另做「CoC 服务完整初始化」A/B 各 8 轮 × 2 批次配对均值 −30.8 / +8.9 ms、方向反转（`AB_COMPARE_BUILT.md`）。根因：`filterGlobalExtensions()` 剔除全部已装扩展，扩展加载集合来自 `coc-data/extensions/node_modules` 并按 `activationEvents` 激活；阶段 2 的价值是扩展分级契约与新机自动安装收敛，而非已装环境下的启动提速 | 还原 `modules/lsp/coc.vim` |
| **3 目录重构** ✅ 已完成 2026-12-21 | 数据与实现分离、用户覆盖契约就位（纯等价重排） | 17 个模块拆为 `config/layers/<id>.vim`（纯数据）+ `autoload/mcge/layer/<id>.vim`（`export def Init()`）；`modules/` 彻底删除（含 `module.template.vim`）；`user/` 覆盖契约就位；`bootstrap/constants.vim`、`core/loader.vim`（`g:LoadFile` 可选 `init_func`）、`core/health.vim`、`core/module.vim`、`verify_keymaps.ps1` 联动；同步重写 `ARCHITECTURE.md` / `README.md` / `README_CN.md`。按拍板：`core/runner.vim`/`core/workspace.vim` 暂留 `core`（阶段 4 再改 `mcge#runner#*`），`vimrc.txt` 与 `$HOME\vimfiles\vimrc` 留阶段 7 | `verify_keymaps.ps1` 通过且 `docs/keymaps.md` 正文零 diff；`:VimrcLoadReport` 26 modules / 1 failed（`appearance`，E954 环境限制）；`:CheckHealth` 6 OK / 2 warn / 1 error（与基线一致）；`g:` 变量快照等价（仅 3 个新目录常量 / 1 个旧常量删除与噪声）；自定义命令齐全、自有层零 `<SNR>`；启动 9 轮中位 **830 ms**、`:VimStartupTime` **197.81 ms**（等价重排无系统性变化）。机制纠偏：Vim9script 禁止 `def mcge#...#init()`（E1263）须用 `export def Init()`；`const defaults` 递归锁嵌套 list 会触发 `E741`，数据层改 `var defaults` + `deepcopy`；详见 `.workbuddy/baseline/2026-12-21/STAGE3.md` | `git revert` 4 个子提交：`bbf2ee6`、`0a375ac`、`9478b89`、文档提交 |
| **4 spec 驱动** ✅ 已完成 2026-12-21 | 单一插件数据源 + 按需触发 | 提交 `94350f5`、`39d4634`、`eada06c`、`e3363c1`、`6bb7bfb`：新建 `config/plugins.vim`（23 插件唯一清单）、`core/spec.vim`（解析/深合并/feature gate/`g:EnsurePlugin` 门面）、`autoload/mcge/trigger.vim`（先层配置→后 `packadd`→`after` 补偿，幂等）；精简 `core/loader.vim` 删除零调用懒加载 API；`core/keymap.vim` 支持映射 `lazy` 注入；`core/health.vim` 识别 `pending`；`init.vim` 将 bootstrap/core/user/local 统一走 `g:LoadFile()`；`runner`/`workspace` 改为 `core/` 命令桩 + `autoload/mcge/{runner,workspace}.vim` 真惰性；runner/workspace 调 Floaterm 前 `EnsurePlugin('vim-floaterm')` | 插件表 23 项与 `pack/mcge/start/` 目录一一对应；`:VimrcLoadReport` 44 total / 43 loaded / 1 failed（`appearance` E954）；`:CheckHealth` 6 OK / 2 warn / 1 error 与阶段 3 一致；`verify_keymaps.ps1` 通过且 `docs/keymaps.md` 正文零 diff；`EnsurePlugin('vim-clap')` 后 `clap#provider#yanks#init` 与 `#ClapYanksCollect` 生效；`RunnerInfo`/`ProjectInfo` 首次调用惰性激活；启动 9 轮中位 **883 ms**、`:VimStartupTime` **195.25 ms**（无提速宣称）。已知既有问题：`GetModuleHealthFunctions()` 因 `getcompletion()` 返回带 `()` 导致模块 health 未被收集（本阶段未改基线口径）。详见 `.workbuddy/baseline/2026-12-21/STAGE4.md` | `git revert` 5 个子提交，或还原 5 个核心/配置/触发器文件与 runner/workspace 路径 |
| **5 插件迁移** ✅ 主体完成 2026-12-22（maple 待定） | 3 个 `start → opt`，冷启动不再加载 | 提交 `be8bdf3`：`git mv` `vim-clap` / `vista.vim` / `vim-floaterm` 到 `opt/`（`.gitmodules` 与子模块 worktree 自动同步）；`config/plugins.vim` 三项改 `start: false`、`on_cmd` 列全（`Clap` / `Vista` / `Floaterm*` 11 命令）；`core/spec.vim` 新增 `g:RegisterLazyPluginCommands()` + `g:DispatchLazyPluginCommand()` 延迟命令桩（参数/bang/range 保留）；`navigation.vim` / `terminal.vim` defaults 加 `lazy`；`init.vim` 移除三层预热并在 `user/config.vim` 后注册命令桩；airline vista 扩展启动禁用、`mcge#layer#vista#AfterLoad()` 于 packadd 后重启用并初始化；clap health 增加 `maple_available` | 启动 `40/41` loaded（`clap`/`vista`/`floaterm` 层未加载；`appearance` E954 失败不变）；三插件冷启动命令桩存在、`loaded_*` 均为 0；经命令桩/映射首触后 `loaded_*`=1、layer=true、`#ClapYanksCollect` 与 airline vista 扩展生效；`verify_keymaps.ps1` 通过且 `docs/keymaps.md` 正文零 diff；health 6 OK / 2 warn / 1 error；启动 9 轮 810–1258 ms（中位 1115 ms）、`:VimStartupTime` 231.38 ms（环境噪声明显，无提速宣称）。**maple.exe 未安装**：首次 `install.ps1` 下载被截断（770 KB，PE 段需约 28 MB，无法执行），已删除；无 maple 时 Clap 降级可加载（`maple_available=false`），是否重下待拍板。详见 `.workbuddy/baseline/2026-12-21/STAGE5.md` | `git revert be8bdf3` + 还原文档与 `.gitmodules`（`opt/ → start/`） |
| **6 键位与新增插件** ✅ 已完成 2026-12-22 | 消除冲突、引入 B 档、补门禁 | 提交 `8d9c6b3`：`lsp.vim` 删 8 条 CocList 通用搜索与 `<space>p` resume，原 `<space>a/l/c/o/s/j/k` 全部收进 `<leader>lc*`（`lcd/lco/lcs/lce/lcc/lcj/lck`），新增 which-key `l=+lsp`、`lc=+coc`；`workspace.vim` 终端分组由 `l` 改为 `T`（`<leader>Tt/Tp/Tb`）以对齐 6.3；新增 `scripts/verify_all.ps1`、`tests/keymap_contract.vim`（前缀即分组 / 同 mode lhs 唯一 / `f*`/`o*`/`p` 无 CocList）并同步 README/键位文档。提交 `784fc61`：新增 8 个 B 档子模块（`vim-qf-preview`、`vim-qf-history`、`vim-repeat`、`targets.vim`、`vim-wordmotion`、`vim-unimpaired`、`vim-easy-align`、`undotree`）并登记入 `config/plugins.vim`（31 项）；修正 matchup 误占 bare `i`/`a` 为 `i%`/`a%`，`i`/`a` 交给 targets；qa `ga`→EasyAlign、`U`→UndotreeToggle、`qh`/`ql`→Chistory/Lhistory、`after/ftplugin/qf.vim` qf 窗口 `p` 预览；新增 `wordmotion` 层与预热 | `verify_all.ps1` 3/3 断言通过（205 mode+lhs 唯一、`docs/keymaps.md` 零 diff）；31 项 spec 与 28 start + 3 opt 目录一一对应；`:VimrcLoadReport` 42/43 loaded（`appearance` E954 失败不变）；health 6 OK / 2 warn / 1 error；实测 `diw`/`di"`/`da"`/`ci(`、camelCase `w`、qf 预览 popup、命令 `Chistory/Lhistory/UndotreeToggle/EasyAlign` 均生效。详见 `.workbuddy/baseline/2026-12-21/STAGE6.md` | `git revert 8d9c6b3 9cb1f12 784fc61` 并 `git submodule deinit -f` 清理 8 个新子模块 |
| **7 文档与门禁** ✅ 已完成 2026-12-22 | 口径准确、可复现 | 更新 `README.md` / `README_CN.md`（Vim 9.2+、以单一 spec 与原生按需加载替换 Smart Lazy Loading / Deferred Init）；新增 `doc/mcge.txt` + `doc/tags`；`ARCHITECTURE.md` 补目录所有权表并修正 28 start + 3 opt；核对 `vimrc.txt` 与 `$HOME\vimfiles\vimrc` 一致 | `git diff --check` 通过；`verify_all.ps1` 3/3、键位文档零 diff；`:help mcge` 可打开；9 轮 `--startuptime` 中位 **859 ms**（阶段 0 基线 1055 ms，约 −18.6%）、`:VimStartupTime` **156.20 ms**（基线 239.22 ms）；核心 health 6 OK / 2 warn / 1 error 不变，模块级 14 项已由 `06c0ea6` 修复收集。详见 `.workbuddy/baseline/2026-12-21/STAGE7.md` | 阶段 7 提交回滚并删除 `vimrc/doc/{mcge.txt,tags}` |

---

## 9. 风险登记册

| 风险 | 影响 | 缓解 |
|---|---|---|
| **R1 `VimEnter` 后 packadd 错过启动事件** | `vim-clap/plugin/clap.vim:88` `autocmd VimEnter * clap#provider#yanks#init()` 不会触发；CoC `plugin/coc.vim:389` 同理 | Clap 在 `after` 中显式调用 `clap#provider#yanks#init()`（**不用 `doautocmd VimEnter`**，副作用不可控）；**CoC 明确维持 start** |
| **R2 先 packadd 后设配置导致默认值写回** | `vista.vim/plugin/vista.vim:12-26`、`vim-floaterm/plugin/floaterm.vim:16-29` 将默认值写回 `g:` | `EnsurePlugin` 严格执行「先 `g:LoadFile(module)`，后 `packadd`」 |
| **R3 runner 后端依赖 Floaterm** | `core/runner.vim` 在 Floaterm opt 化后可能调用不存在的命令 | runner 调用前插入 `EnsurePlugin('vim-floaterm','floaterm')` |
| **R4 lazy 模块 health 假警告** | `core/health.vim:119-121` 把 `not loaded` 判为 `warning` | 增加 `pending` 状态，区分延迟待命与加载失败 |
| **R5 maple 二进制缺失** | Clap 静默降级，性能与图标收益落空 | 阶段 5 前置安装 `maple.exe` 并把 `clap#maple#is_available()` 纳入 health 检查 |
| **R6 `autocomplete` 与 CoC 双弹窗** |  inserting 时两套补全 UI 冲突 | 独立 feature gate，仅非 LSP filetype 试验；出问题立即关 |
| **R7 `core/loader.vim:LoadBeforeCommand()` 缺陷** | `command! ... ++once ...` 把 `++once` 拼进 rhs（`++once` 是 autocmd 修饰符，不是 `:command` 的） | 阶段 4 直接删除该 API，不沿用现有实现 |
| **R8 入口链接关系（阶段 0 已确认）** | `linkfile.txt` 只映射 `%USERPROFILE%\vimfiles → D:\config\vimfiles`；实际入口为 2nd user vimrc `$HOME\vimfiles\vimrc`，内含私有变量与 `SetPackPath()` 后 source `vimrc/init.vim` | 阶段 3 迁移 `_vimrc` 时必须一并迁移私有变量与 packpath，不能简单新增 `_vimrc`；基线见 `.workbuddy/baseline/2026-12-21/BASELINE.md` |
| **R10 CoC 未编译（阶段 0 发现，2026-12-21 已解决）** | 编译前 `coc.nvim/build/index.js` 缺失，启动数字不含 Node 服务开销 | 已 `npm ci` 编译出 `build/index.js`（3.48 MB，被 gitignore 忽略）；复跑严格 A/B 与完整 Node 服务初始化 A/B，结论仍无可测提速，详见 `.workbuddy/baseline/2026-12-21/AB_COMPARE_BUILT.md` |
| **R9 `.gitmodules` 同步不一致** | 迁移后 `git submodule update` 失败 | `git mv` + 改 `.gitmodules` path + `git submodule sync` 三步一并提交；`restore-submodules.ps1` 动态读取，无需改 |

---

## 10. 验证与回滚总表

### 10.1 基线/对照命令

```bash
vim --startuptime D:/config/dotfiles/.workbuddy/vim-startuptime.log
# Vim 内：
:VimStartupTime
:VimrcLoadReport
:CheckHealth
# PowerShell：
pwsh -File vimrc/scripts/verify_keymaps.ps1
```

### 10.2 功能回归清单（每阶段结束后逐项勾选）

- [ ] 冷启动首按 `<leader>p` / `<leader><Space>` → `Clap files`（含 `maple` 加速与图标）
- [ ] 冷启动首按 `<leader>/` / `<leader>sg` / `<leader>st` → `Clap grep` / `Clap igrep`
- [ ] `:Clap yanks` 及 `<leader>y` 分别正常（yanks 初始化补偿生效）
- [ ] 冷启动首按 `<leader>vv` → `Vista!!`；`<leader>vf` → `Vista finder`
- [ ] 冷启动首按 `<F7>` → Floaterm；`<leader>r*` Runner 链路不报未知命令
- [ ] CoC hover / definition / diagnostics / format 在主力语言正常
- [ ] airline 配色、startify 首页 4 入口、which-key 菜单与 `docs/keymaps.md` 一致
- [ ] `verify_keymaps.ps1` 零 diff；`verify_all.ps1` 三条断言全过
- [ ] `--startuptime` 与阶段 0 对照，记录真实收益（不预设数量级下降）

### 10.3 诚实预期

主要削减 Clap（provider 注册）、Vista、Floaterm 的启动期 `plugin/*.vim` 解析与 CoC 全局扩展开销；**只要 CoC 仍在 `VimEnter` 启动，`:VimStartupTime` 不会数量级下降**。收益更明显地体现在启动期 CPU/插件解析负担与冷启动体感。代价是首次按键的一次 `packadd` 停顿，以及 `.gitmodules` 与 4~5 个核心文件的维护面。

---

## 附录 A：关键文件路径速查

| 用途 | 路径 |
|---|---|
| 层加载计划 | `vimrc/init.vim` 的 `layer_load_plan` / `LoadPlannedLayers` |
| 声明式键位注册表 | `vimrc/core/keymap.vim` |
| 未调用的懒加载 API | `vimrc/core/loader.vim`（阶段 4 删除） |
| 健康检查状态判定 | `vimrc/core/health.vim`（`GetModuleHealthFunctions` 于 `06c0ea6` 修复） |
| Clap 映射（31 条） | `vimrc/config/mapping/navigation.vim:18-58` |
| Clap 配置数据 / 实现 | `vimrc/config/layers/clap.vim` / `vimrc/autoload/mcge/layer/clap.vim` |
| Clap `VimEnter` 补偿点 | `vimrc/pack/mcge/opt/vim-clap/plugin/clap.vim:88` |
| CoC 扩展清单 | `vimrc/config/layers/coc.vim` |
| CoC 搜索/列表映射 | `vimrc/config/mapping/lsp.vim:83-119` |
| startify Clap 入口 | `vimrc/autoload/mcge/layer/startify.vim` |
| Clap 高亮集成 | `vimrc/autoload/mcge/layer/colorscheme.vim` |
| 子模块恢复 | `restore-submodules.ps1:85`（动态读 `.gitmodules`） |
| README 口径 | 阶段 7 已对齐 Vim 9.2+ 与原生按需加载（`vimrc/README.md`、`README_CN.md`） |

## 附录 B：决策记录（ADR 风格）

| ID | 决策 | 理由 |
|---|---|---|
| ADR-V1 | 美化栈全部保留 start，不参与 opt 化 | 用户明确偏好；且与 startify/airline/colorscheme 深度联动 |
| ADR-V2 | LSP 维持 CoC，扩展 35 → ~12 分级加载 | Vim 9.2 无内置 LSP 客户端；CoC 活跃维护且语言覆盖最广；收敛扩展是零目录改动下最大收益 |
| ADR-V3 | finder 唯一选 `vim-clap`，CocList 仅保留状态类列表 | Clap 最后提交 2026-02-18、性能与 UI 更强且已嵌入美化栈；CocList 在 LSP 状态查询不可替代 |
| ADR-V4 | motion 保留 `vim-easymotion` | `vim9-stargate` 停更近 3 年且小众；easymotion 7.7k★ 稳定，配合 `vim-repeat` 足够 |
| ADR-V5 | 删除 `modules/`，拆 `config/layers/` + `autoload/mcge/` | 用 Vim 原生 autoload 承担惰性，消除「loader 写好了却零调用」；配置数据与实现职责分离 |
| ADR-V6 | `config/plugins.vim` 作为唯一插件 spec | 消除 `.gitmodules` / 模块变量 / health / 映射四处手写清单不同步 |
| ADR-V7 | 仅 `vim-clap` / `vista.vim` / `vim-floaterm` 迁 `opt/` | 三者在映射表有明确命令入口、无 script-local VimEnter 依赖；其余靠插件默认键或事件型，opt 化会改键位习惯或引入时序风险 |
