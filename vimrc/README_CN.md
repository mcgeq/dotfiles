# mcge 的 Vim 配置

> 现代化、模块化、显式分层

[English Documentation](./README.md)

基于 **Vim 9.2+** 与 **Vim9script** 的生产级 Vim 配置，采用单一声明式插件清单、基于 Vim 原生 `autoload`/`packadd` 的按需加载，以及完整的 CoC.nvim LSP 支持。在 Vim 中执行 `:help mcge` 可查看内置帮助文档。

---

## ✨ 特性

### 🏗️ 混合架构

```
Bootstrap → Core → Config + User → Layers → Mappings → Local
   ↓         ↓          ↓           ↓         ↓         ↓
 环境选项   运行时    清单与门禁   数据与实现  按键映射  机器本地
```

- **Bootstrap** - 环境初始化、常量定义、基础设置
- **Core** - 文件加载器、兼容门禁、声明式按键注册表、插件 spec 与 `EnsurePlugin()`、健康检查，以及 `runner`/`workspace` 命令入口桩
- **Config** - 单一插件清单（`plugins.vim`）、Vim 9.2 原生层（`native.vim`）、各层配置数据（`layers/`）、共享按键映射（`mapping/`）
- **Autoload** - 各层初始化实现（`mcge#layer#<id>#Init()`）、按需插件触发器（`mcge#trigger#EnsurePlugin()`）、惰性 runner/workspace 实现
- **User / Local** - 稳定的用户覆盖契约（`user/`）与机器本地变量（`local/`）

语言相关行为统一放在 `after/ftplugin`，通过 Vim 原生运行时机制按文件类型加载，而不是额外维护一套自定义语言加载器。

目录职责约定见 [ARCHITECTURE.md](./ARCHITECTURE.md)。

### ⚡ 性能与按需加载

- **单一插件清单** - `config/plugins.vim` 是唯一插件数据源（31 项：28 `start` + 3 `opt`）
- **原生按需加载** - `vim-clap`、`vista.vim`、`vim-floaterm` 位于 `pack/mcge/opt/`，由冷启动命令桩或带 `lazy` 标记的映射在首次使用时经 `EnsurePlugin()` 加载；`runner`/`workspace` 实现在首次命令时经 autoload 加载
- **Vim 9.2 原生层** - `config/native.vim` + `core/compat.vim` 提供原生选项、内置 opt 包与命令行补全的能力门禁
- **性能监控** - 内置启动时间追踪和模块加载统计
- **健康检查** - 自动检测配置、依赖、模块状态与插件状态

### 🗂️ 工作区流

- **项目根识别** - 统一识别 Git、Python、Node、Rust、Go、Zig、CMake 等项目根目录
- **工作区会话** - 基于 Startify 按项目根保存和加载会话
- **上下文终端** - 用 Floaterm 在 cwd、项目根或当前文件目录打开终端
- **统一快捷键** - 提供独立的 `<leader>P*`、`<leader>m*`、`<leader>T*` 命名空间

### ▶ 运行与测试流

- **统一命令** - `:RunnerInfo`、`:RunnerBuild`、`:RunnerRun`、`:RunnerTest`、`:RunnerTestFile`、`:RunnerRepeat`、`:RunnerClean`
- **统一快捷键** - 全局使用 `<leader>r*` 命名空间，不再把运行键分散在各个 filetype 局部映射里
- **Python 默认策略** - 优先使用 `uv + ty`，缺失时再回退到 `uv + python` 或本地/系统 Python
- **前端脚本复用** - 自动识别 pnpm、bun、yarn、npm，并复用 `package.json` 中的脚本

### 🌐 基于 CoC 的语言支持

- **系统级**：C/C++ (clangd), Java, CMake, Zig
- **Web**：TypeScript/JavaScript, HTML, CSS/SCSS, Vue 2/3, React, TailwindCSS v3
- **动态**：Python (Pyright), Lua, Clojure, Shell
- **系统**：Rust (rust-analyzer)
- **数据**：JSON, YAML, TOML, XML, SQL
- **工具**：Git, Prettier, ESLint, AI 补全 (TabNine)

### 🔧 核心插件

**LSP 与补全**
- CoC.nvim - 完整的 LSP 支持，可按项目安装扩展

**搜索与导航**
- **Clap** - 现代化模糊搜索（比 FZF 快）
- **Vista** - 代码大纲和符号导航
- **CoC Explorer** - 文件浏览器

**UI 与外观**
- **Startify** - 启动界面
- **Airline** - 状态栏
- **Which-key** - 快捷键提示

**编辑增强**
- **Floaterm** - 浮动终端
- **vim-visual-multi** - 多光标编辑
- **NERDCommenter** - 注释
- **vim-matchup** - 增强匹配

---

## 📦 安装

### 系统要求

**必需**
- Vim 9.2+（已在 9.2.340 验证；使用 `vim9script` 与 Vim 9.2 原生选项；Neovim 请使用单独的 `nvim/` 配置）
- Node.js 16+ (CoC.nvim)
- Git

**推荐**
- `ripgrep` (rg) - 快速文本搜索
- `fd` - 快速文件查找
- `ctags` - 代码标签（Vista）

### Windows 安装

```powershell
# 1. 安装推荐工具
winget install BurntSushi.ripgrep.MSVC
winget install sharkdp.fd
winget install UniversalCtags.UniversalCtags

# 2. 克隆配置
git clone <your-repo> vimrc

# 3. 运行安装脚本
cd vimrc
.\install.bat
```

### Linux/macOS 安装

```bash
# 1. 安装推荐工具
# Ubuntu/Debian
sudo apt install ripgrep fd-find universal-ctags

# macOS
brew install ripgrep fd ctags

# 2. 克隆配置
git clone <your-repo> vimrc

# 3. 运行安装脚本
cd vimrc
chmod +x install.sh
./install.sh
```

### 首次启动

1. 启动 Vim：`vim`
2. CoC 扩展会自动安装（首次启动需要几分钟）
3. 运行健康检查：`:VimrcLoadReport`
4. 查看启动时间：`:VimStartupTime`

---

## 🗂️ 目录结构

### 混合架构

```
vimrc/
├── init.vim                    # 主配置入口
├── ARCHITECTURE.md             # 目录职责约定
├── bootstrap/                  # 环境初始化与基础设置
│   ├── constants.vim           # 全局常量
│   ├── environment.vim         # 环境检测
│   └── settings.vim            # 基础 Vim 设置
├── core/                       # 核心功能
│   ├── compat.vim              # Vim 9.x 版本与特性门禁
│   ├── error_handler.vim       # 错误处理
│   ├── utils.vim               # 工具函数
│   ├── loader.vim              # 文件加载与统计
│   ├── keymap.vim              # 声明式按键映射注册表
│   ├── module.vim              # 共享模块与健康检查辅助
│   ├── spec.vim                # 单一插件清单与 EnsurePlugin()
│   ├── workspace.vim           # 项目根命令入口桩
│   ├── runner.vim              # 统一 build/run/test 命令入口桩
│   └── health.vim              # 健康检查系统
├── config/                     # 声明式配置数据
│   ├── plugins.vim             # 单一插件清单（31 项）
│   ├── layers/                 # 各层配置数据（<id>.vim，一层一文件）
│   ├── native.vim              # Vim 9.2 原生能力与 feature gate
│   ├── mapping/                # 统一的按键映射归属
│   │   ├── basic.vim           # 基础全局快捷键
│   │   ├── editor.vim          # 编辑插件快捷键
│   │   ├── git.vim             # Git 快捷键
│   │   ├── lsp.vim             # CoC/LSP 快捷键
│   │   ├── navigation.vim      # Clap/Vista 快捷键
│   │   ├── quickfix.vim        # Quickfix 快捷键
│   │   ├── runner.vim          # 共享运行/测试快捷键
│   │   ├── terminal.vim        # Floaterm 快捷键
│   │   ├── workspace.vim       # 项目/会话/终端上下文快捷键
│   │   └── ui.vim              # Which-key 触发键
│   └── coc-settings.json       # CoC JSON 配置
├── autoload/mcge/
│   ├── layer/                  # 各层实现（mcge#layer#<id>#Init()）
│   ├── trigger.vim             # EnsurePlugin() / LoadLayer() / EnsureCocExt()
│   ├── runner.vim              # 惰性 runner 工作流实现
│   └── workspace.vim           # 惰性 workspace 工作流实现
├── user/                       # 用户覆盖契约（config.vim、keymaps.vim）
├── local/                      # 用户自定义配置
│   ├── user_env.vim            # 用户环境变量
│   ├── user_settings.vim       # 用户设置
│   └── *.example.vim           # 覆盖示例
├── after/
│   └── ftplugin/               # 标准文件类型局部配置
│       ├── ftplugin.template.vim
│       ├── python.vim
│       ├── qf.vim
│       ├── rust.vim
│       ├── typescript.vim
│       ├── typescriptreact.vim
│       ├── vim.vim
│       └── zig.vim
├── doc/
│   └── mcge.txt                # :help mcge 内置帮助
├── scripts/                    # 键位文档生成与验收门禁
├── tests/                      # 无头 Vim 键位契约断言
├── vimrc.txt                   # 安装到 %USERPROFILE%\vimfiles\vimrc 的模板
└── pack/mcge/
    ├── start/                  # 启动时加载插件（28）
    └── opt/                    # 按需加载插件：vim-clap、vista.vim、vim-floaterm（3）
```

**设计原则：**
- **config/plugins.vim** - 唯一插件数据源（`start`/`opt`、`on_cmd`、`after` 钩子）
- **config/layers/** - 声明式各层配置数据（`g:Get<Name>LayerConfig()`）
- **autoload/mcge/layer/** - 各层初始化实现（`mcge#layer#<id>#Init()`）
- **config/mapping/** - 集中管理共享映射，通过 `core/keymap.vim` 注册
- **after/ftplugin/** - 使用 Vim 标准运行时机制承载文件类型局部行为
- **user/** - 稳定的用户覆盖契约（`config.vim` 在层之前、`keymaps.vim` 在映射之后）
- **local/** - 放个人覆盖项，不破坏共享层边界

新增层、文件类型局部配置或本地覆盖时，请参考
[ARCHITECTURE.md](./ARCHITECTURE.md) 的双文件模板，以及
`after/ftplugin/ftplugin.template.vim`、
`local/module_overrides.example.vim`、`local/user_settings.example.vim`、
`local/user_mappings.example.vim`。

**落点规则：**
- 层配置数据放 `config/layers/<id>.vim`，初始化与命令/autocmd 放 `autoload/mcge/layer/<id>.vim`
- 全局共享按键放 `config/mapping/`，并通过 `core/keymap.vim` 统一注册
- 文件类型局部设置放 `after/ftplugin/`
- 个人配置覆盖放 `user/config.vim`，个人映射放 `user/keymaps.vim`
- `config/` 保持精简、声明式

---

## ⌨️ 快捷键

### Leader 键：`<Space>`

完整快捷键列表由运行时 keymap 注册表自动生成：

- [docs/keymaps.md](./docs/keymaps.md)

该文件是共享映射的单一事实来源。修改
`config/mapping/*.vim` 或 `core/keymap.vim` 后，请执行：

```powershell
pwsh -File vimrc/scripts/verify_keymaps.ps1
```

后续新增 `config/mapping/*.vim` 时，建议统一保持这种文件结构：
先定义共享的 `const ..._defaults`，再定义 which-key 分组，再声明各组 spec
表，最后分别调用一次 `g:MapMany()` / `g:CmdMapMany()` /
`g:PlugMapMany()`。如果某个文件仍需要少量单条映射，优先用
`g:MapSpec(spec, defaults)` 复用默认项，不要把重复参数再写回每条映射里。

代表性命名空间：

- 搜索与导航：`<leader>p`、`<leader>/`、`<leader>sg`、`<leader>sw`
- 运行与测试：`<leader>ri`、`<leader>rb`、`<leader>rr`、`<leader>rt`、`<leader>rT`
- 工作区与会话：`<leader>Pi`、`<leader>Pr`、`<leader>ms`、`<leader>ml`
- LSP 与代码动作：`gd`、`gr`、`<leader>rn`、`<leader>af`、`<leader>aa`、`<leader>lc*` CoC 列表
- 浏览器与大纲：`<leader>ee`、`<leader>vv`、`<leader>vf`
- 窗口与缓冲区：`<C-h/j/l>`、`<C-tab>`、`<C-x><C-s>`
- 终端：`<F7>`、`<F8>`、`<F9>`、`<F12>`、`<leader>Tt`、`<leader>Tp`、`<leader>Tb`
- 界面与配置：`<leader>`、`<leader>ur`

---

## ⚙️ 配置

### 用户环境变量

编辑 `local/user_env.vim`：

```vim
vim9script

# 作者信息
g:mcge_custom_author = "你的名字"
g:mcge_custom_email = "<your@email.com>"

# Vista 后端（coc 或 ctags）
g:mcge_custom_vista_executive = "coc"

# Windows 路径
if has('win32') || has('win64')
  g:mcge_custom_project = "E:/MyProjects"
  g:mcge_custom_workspace = "E:/Workspaces"
endif
```

### 用户设置

编辑 `local/user_settings.vim`：

```vim
vim9script

def ApplyUserEditorOverrides()
  set number
  set relativenumber
enddef

def ApplyUserUiOverrides()
  set cursorline
enddef

def RegisterUserAutocmds()
  augroup mcge_local_user_custom
    autocmd!
    autocmd BufEnter *.md setlocal wrap
  augroup END
enddef
```

大多数个人覆盖项都建议直接放在 `local/user_settings.vim`。
建议继续按固定 hook 分区：
`ApplyUserEditorOverrides()`、`ApplyUserUiOverrides()`、
`RegisterUserCommands()`、`RegisterUserAutocmds()`。
如果你希望把个人映射单独隔离出来，也可以自行创建
`local/user_mappings.vim`，但它不是共享架构里的必需文件。

### 模块配置覆盖

如果你只想覆盖共享层的 `config` 字段，不想直接改 `config/layers/*`，
请使用 `user/config.vim`（`local/module_overrides.vim` 仍由其兼容转发）：

```vim
vim9script

g:SetModuleOverride('colorscheme', {scheme: 'desert'})
g:SetModuleOverride('clap', {layout: {width: '90%'}})
```

可以从 `local/module_overrides.example.vim` 复制开始。这是共享模块配置的
首选用户覆盖入口。

### 文件类型局部配置

语言相关的局部配置统一放在 `after/ftplugin/<filetype>.vim`。
这样启动阶段更轻，只有真正打开对应文件类型时，相关设置才会被加载。

### CoC 配置

编辑 `config/coc-settings.json`：

```json
{
  "python.linting.enabled": true,
  "python.formatting.provider": "black",
  "rust-analyzer.checkOnSave.command": "clippy"
}
```

---

## 🔧 运维与维护

### 共享入口

对共享映射、报告和整体状态，优先使用这些统一入口：

```vim
:CheckHealth             " 共享健康检查（核心 + 模块检查）
:VimrcLoadReport         " 模块加载报告
:VimStartupTime          " 启动耗时
:VimNativeFeatures       " Vim 9.2 原生能力汇总
:CocOnDemand             " 列出 CoC 按需扩展分组
```

`CheckHealth` 会直观显示 `module_id`、本地 override 键与配置键摘要。懒加载的
`opt/` 插件健康检查函数（`g:ClapHealthCheck()`、`g:VistaHealthCheck()`、
`g:FloatermHealthCheck()`）在该插件首次触发后才可用。

修改 `config/mapping/*.vim`、`core/keymap.vim` 或 which-key 注册表行为后，
请执行：

```powershell
pwsh -File vimrc/scripts/verify_all.ps1      # 3/3 断言（键位契约 + 文档零 diff）
pwsh -File vimrc/scripts/verify_keymaps.ps1  # 仅重新生成 docs/keymaps.md
```

`verify_all.ps1` 校验前缀即分组、同 mode lhs 唯一、finder 命名空间无 `CocList`，
以及生成的键位文档零 diff。

### 插件级状态

调试具体插件时，再使用插件原生命令，例如 `:CocInfo`、`:Vista info`、`:Clap files`。
`opt/` 插件的首个命令或映射会自动先执行 `EnsurePlugin()`，再分派真实命令。

---

## 🐛 故障排除

1. 先运行 `:CheckHealth` 和 `:VimrcLoadReport`，区分依赖问题和模块加载问题。
2. 如果是快捷键文档或注册表漂移，重新执行
   `pwsh -File vimrc/scripts/verify_keymaps.ps1`。
3. 如果是 CoC、Vista、Clap 相关问题，先确认 `node`、`rg`、`fd`、`ctags`
   等外部工具可用，再查看 `:CocInfo`、`:Vista info` 等插件状态命令。

---

## 📚 扩展配置

### 添加插件

1. 在 `pack/mcge/start/`（或按需插件用 `pack/mcge/opt/`）添加 git submodule。
2. 在 `config/plugins.vim` 登记一条 spec（`name`、`layer`、`start`、`config`，`start: false` 时补 `on_cmd`）。
3. 按 [ARCHITECTURE.md](./ARCHITECTURE.md) 的层约定，分别在 `config/layers/<id>.vim`
   与 `autoload/mcge/layer/<id>.vim` 落地，再接入 `init.vim` 的 `layer_load_plan`
   （`opt/` 插件由 `EnsurePlugin()` 自动加载）。

### 添加 CoC 扩展

```vim
:CocInstall coc-extension-name
```

### 检查模块状态

可以通过共享健康检查入口，以及部分模块暴露的辅助函数查看状态，例如：

```vim
:CheckHealth
:call g:AirlineHealthCheck()
```

`opt/` 层请先触发插件（如 `:Clap files`），再调用 `g:ClapHealthCheck()` /
`g:VistaHealthCheck()` / `g:FloatermHealthCheck()`。

---

## 🔗 相关资源

- [`:help mcge`](./doc/mcge.txt) - Vim 内置帮助文档
- [Vim 9 文档](https://vimhelp.org/vim9.txt.html)
- [CoC.nvim](https://github.com/neoclide/coc.nvim)
- [vim-clap](https://github.com/liuchengxu/vim-clap)
- [Vista.vim](https://github.com/liuchengxu/vista.vim)
- [vim-airline](https://github.com/vim-airline/vim-airline)
- [vim-startify](https://github.com/mhinz/vim-startify)

---

## 📄 许可证

MIT License

## 🙏 致谢

- CoC.nvim 团队
- 所有插件作者
- Vim 社区
