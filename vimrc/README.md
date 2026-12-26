# mcge's Vim Configuration

> Modern, modular, and explicit

[中文文档](./README_CN.md)

A production-ready **Vim 9.2+** configuration written in **Vim9script**, built around a single declarative plugin spec, native `autoload`/`packadd` on-demand loading, and comprehensive LSP support via CoC.nvim. Run `:help mcge` inside Vim for the built-in reference.

---

## ✨ Features

### 🏗️ Hybrid Architecture

```
Bootstrap → Core → Config + User → Layers → Mappings → Local
     ↓         ↓          ↓           ↓         ↓         ↓
  Env/Opts  Runtime   Spec/Gates   Data+Impl  Keymaps   Machine
```

- **Bootstrap** - Environment detection, constants, baseline editor settings
- **Core** - Loader, compat gates, keymap registry, plugin spec & `EnsurePlugin()`, health checks, and thin `runner`/`workspace` command stubs
- **Config** - Single plugin spec (`plugins.vim`), Vim 9.2 native layer (`native.vim`), declarative per-layer config data (`layers/`), shared keymaps (`mapping/`)
- **Autoload** - Layer initialization (`mcge#layer#<id>#Init()`), lazy plugin trigger (`mcge#trigger#EnsurePlugin()`), and lazy runner/workspace implementations
- **User / Local** - Stable user override contract (`user/`) and machine-local values (`local/`)

Standard filetype behavior lives in `after/ftplugin`, so language-specific settings are loaded by Vim's native runtime mechanism instead of a custom loader.

Directory ownership rules live in [ARCHITECTURE.md](./ARCHITECTURE.md).

### ⚡ Performance & On-Demand Loading

- **Single Plugin Spec** - `config/plugins.vim` is the only plugin list (31 plugins: 28 `start` + 3 `opt`)
- **Native On-Demand Loading** - `vim-clap`, `vista.vim`, and `vim-floaterm` live in `pack/mcge/opt/`; cold-start command stubs and `lazy` mapping triggers load them through `EnsurePlugin()` on first use. `runner`/`workspace` implementations are autoloaded on first command.
- **Vim 9.2 Native Layer** - `config/native.vim` + `core/compat.vim` gate native options, built-in `opt` packages, and cmdline autocompletion
- **Performance Monitoring** - Built-in startup time tracking & module stats
- **Health Checks** - Auto-detect config, dependencies, module state, and plugin status

### 🗂️ Workspace Flow

- **Project Root Detection** - Shared root detection for Git, Python, Node, Rust, Go, Zig, and CMake projects
- **Workspace Sessions** - Startify-backed session save/load per detected project root
- **Context Terminal** - Open Floaterm in cwd, project root, or current buffer directory
- **Unified Keymaps** - Dedicated `<leader>P*`, `<leader>m*`, and `<leader>T*` namespaces

### ▶ Runner Flow

- **Unified Commands** - `:RunnerInfo`, `:RunnerBuild`, `:RunnerRun`, `:RunnerTest`, `:RunnerTestFile`, `:RunnerRepeat`, `:RunnerClean`
- **Shared Keymaps** - Global `<leader>r*` runner namespace instead of scattered per-filetype mappings
- **Python Default** - Prefer `uv + ty`; fall back to `uv + python` or local/system Python when needed
- **Frontend Scripts** - Reuse `package.json` scripts with package-manager detection for pnpm, bun, yarn, and npm

### 🌐 CoC-Based Language Support

- **System**: C/C++ (clangd), Java, CMake, Zig
- **Web**: TypeScript/JavaScript, HTML, CSS/SCSS, Vue 2/3, React, TailwindCSS v3
- **Dynamic**: Python (Pyright), Lua, Clojure, Shell
- **Systems**: Rust (rust-analyzer)
- **Data**: JSON, YAML, TOML, XML, SQL
- **Tools**: Git, Prettier, ESLint, AI Completion (TabNine)

### 🔧 Core Plugins

**LSP & Completion**
- CoC.nvim - Full LSP support with project-specific extensions

**Search & Navigation**
- **Clap** - Modern fuzzy finder (faster than FZF)
- **Vista** - Code outline and symbol navigation
- **CoC Explorer** - File browser

**UI & Appearance**
- **Startify** - Start screen
- **Airline** - Status line
- **Which-key** - Key binding hints

**Editing Enhancements**
- **Floaterm** - Floating terminal
- **vim-visual-multi** - Multi-cursor editing
- **NERDCommenter** - Comments
- **vim-matchup** - Enhanced matching

---

## 📦 Installation

### Requirements

**Required**
- Vim 9.2+ (tested on 9.2.340; `vim9script` and Vim 9.2 native options; use the separate `nvim/` config for Neovim)
- Node.js 16+ (for CoC.nvim)
- Git

**Recommended**
- `ripgrep` (rg) - Fast text search
- `fd` - Fast file finding
- `ctags` - Code tags (for Vista)

### Windows Installation

```powershell
# 1. Install recommended tools
winget install BurntSushi.ripgrep.MSVC
winget install sharkdp.fd
winget install UniversalCtags.UniversalCtags

# 2. Clone configuration
git clone <your-repo> vimrc

# 3. Run install script
cd vimrc
.\install.bat
```

### Linux/macOS Installation

```bash
# 1. Install recommended tools
# Ubuntu/Debian
sudo apt install ripgrep fd-find universal-ctags

# macOS
brew install ripgrep fd ctags

# 2. Clone configuration
git clone <your-repo> vimrc

# 3. Run install script
cd vimrc
chmod +x install.sh
./install.sh
```

### First Launch

1. Start Vim: `vim`
2. CoC extensions will auto-install (takes a few minutes on first launch)
3. Run health check: `:VimrcLoadReport`
4. View startup time: `:VimStartupTime`

---

## 🗂️ Directory Structure

### Hybrid Architecture

```
vimrc/
├── init.vim                    # Main entry point
├── ARCHITECTURE.md             # Directory ownership rules
├── bootstrap/                  # Environment & basic settings
│   ├── constants.vim           # Global constants
│   ├── environment.vim         # Environment detection
│   └── settings.vim            # Basic Vim settings
├── core/                       # Core functionality
│   ├── compat.vim              # Vim 9.x version & feature gates
│   ├── error_handler.vim       # Error handling
│   ├── utils.vim               # Utility functions
│   ├── loader.vim              # File loading & load stats
│   ├── keymap.vim              # Declarative keymap registry
│   ├── module.vim              # Shared module/health helpers
│   ├── spec.vim                # Single-source plugin spec & EnsurePlugin()
│   ├── workspace.vim           # Project root command stub
│   ├── runner.vim              # Unified build/run/test command stub
│   └── health.vim              # Health check system
├── config/                     # Declarative configuration data
│   ├── plugins.vim             # Single declarative plugin spec (31 entries)
│   ├── layers/                 # Per-layer config data (<id>.vim, one per layer)
│   ├── native.vim              # Vim 9.2 native capabilities & feature gates
│   ├── mapping/                # Centralized keymap ownership
│   │   ├── basic.vim           # Core global mappings
│   │   ├── editor.vim          # Editor plugin mappings
│   │   ├── git.vim             # Git mappings
│   │   ├── lsp.vim             # CoC/LSP mappings
│   │   ├── navigation.vim      # Clap/Vista mappings
│   │   ├── quickfix.vim        # Quickfix mappings
│   │   ├── runner.vim          # Shared build/run/test mappings
│   │   ├── terminal.vim        # Floaterm mappings
│   │   ├── workspace.vim       # Project/session/terminal context mappings
│   │   └── ui.vim              # Which-key trigger mappings
│   └── coc-settings.json       # CoC JSON config
├── autoload/mcge/
│   ├── layer/                  # Layer implementations (mcge#layer#<id>#Init())
│   ├── trigger.vim             # EnsurePlugin() / LoadLayer() / EnsureCocExt()
│   ├── runner.vim              # Lazy runner workflow implementation
│   └── workspace.vim           # Lazy workspace workflow implementation
├── user/                       # User override contract (config.vim, keymaps.vim)
├── local/                      # User customizations
│   ├── user_env.vim            # User environment variables
│   ├── user_settings.vim       # User settings
│   └── *.example.vim           # Override examples
├── after/
│   └── ftplugin/               # Standard filetype-local overrides
│       ├── ftplugin.template.vim
│       ├── python.vim
│       ├── qf.vim
│       ├── rust.vim
│       ├── typescript.vim
│       ├── typescriptreact.vim
│       ├── vim.vim
│       └── zig.vim
├── doc/
│   └── mcge.txt                # :help mcge reference
├── scripts/                    # Keymap doc generation & verification gates
├── tests/                      # Headless keymap contract assertions
├── vimrc.txt                   # Template installed to %USERPROFILE%\vimfiles\vimrc
└── pack/mcge/
    ├── start/                  # Start-time plugins (28)
    └── opt/                    # Lazy plugins: vim-clap, vista.vim, vim-floaterm (3)
```

**Design Principles:**
- **config/plugins.vim** - Single source of truth for plugin specs (`start`/`opt`, `on_cmd`, `lazy` hooks)
- **config/layers/** - Declarative per-layer config data (`g:Get<Name>LayerConfig()`)
- **autoload/mcge/layer/** - Layer implementations (`mcge#layer#<id>#Init()`)
- **config/mapping/** - Centralized shared mappings registered through `core/keymap.vim`
- **after/ftplugin/** - Filetype-local behavior using Vim's standard runtime mechanism
- **user/** - Stable user override contract (`config.vim` before layers, `keymaps.vim` after mappings)
- **local/** - Personal overrides without changing shared layer ownership

See [ARCHITECTURE.md](./ARCHITECTURE.md) for the layer template and header rules;
also consult `after/ftplugin/ftplugin.template.vim`,
`local/module_overrides.example.vim`, `local/user_settings.example.vim`, and
`local/user_mappings.example.vim` when adding new layers or local customizations.

**Decision Guide**
- Put plugin config data in `config/layers/<id>.vim` and initialization logic in `autoload/mcge/layer/<id>.vim`.
- Put shared global mappings in `config/mapping/` and register them through `core/keymap.vim`.
- Put filetype-local settings in `after/ftplugin/`.
- Put personal config overrides in `user/config.vim` and personal mappings in `user/keymaps.vim`.
- Keep `config/` small and declarative; keep `init.vim` declarative too.

---

## ⌨️ Key Bindings

### Leader Key: `<Space>`

The complete shortcut list is generated from the runtime keymap registry:

- [docs/keymaps.md](./docs/keymaps.md)

That file is the single source of truth for shared mappings. After changing
`config/mapping/*.vim` or `core/keymap.vim`, regenerate and verify it with:

```powershell
pwsh -File vimrc/scripts/verify_all.ps1
```

When adding a new `config/mapping/*.vim` file, keep the file shape consistent:
put shared `const ..._defaults` tables at the top, then which-key groups, then
spec lists, and finally one `g:MapMany()` / `g:CmdMapMany()` /
`g:PlugMapMany()` call per list. If a file still needs one-off mappings, use
`g:MapSpec(spec, defaults)` so repeated options do not spread back into every
entry.

Representative namespaces:

- Search and navigation: `<leader>p`, `<leader>/`, `<leader>sg`, `<leader>sw`
- Runner: `<leader>ri`, `<leader>rb`, `<leader>rr`, `<leader>rt`, `<leader>rT`
- Workspace and session: `<leader>Pi`, `<leader>Pr`, `<leader>ms`, `<leader>ml`
- LSP and actions: `gd`, `gr`, `<leader>rn`, `<leader>af`, `<leader>aa`, `<leader>lc*` CoC lists
- Explorer and outline: `<leader>ee`, `<leader>vv`, `<leader>vf`
- Windows and buffers: `<C-h/j/l>`, `<C-tab>`, `<C-x><C-s>`
- Terminal: `<F7>`, `<F8>`, `<F9>`, `<F12>`, `<leader>Tt`, `<leader>Tp`, `<leader>Tb`
- UI and config: `<leader>`, `<leader>ur`

---

## ⚙️ Configuration

### User Environment Variables

Edit `local/user_env.vim`:

```vim
vim9script

# Author info
g:mcge_custom_author = "Your Name"
g:mcge_custom_email = "<your@email.com>"

# Vista backend (coc or ctags)
g:mcge_custom_vista_executive = "coc"

# Windows paths
if has('win32') || has('win64')
  g:mcge_custom_project = "E:/MyProjects"
  g:mcge_custom_workspace = "E:/Workspaces"
endif
```

### User Settings

Edit `local/user_settings.vim`:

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

Put most personal overrides in `local/user_settings.vim`.
Prefer keeping it split into `ApplyUserEditorOverrides()`,
`ApplyUserUiOverrides()`, `RegisterUserCommands()`, and
`RegisterUserAutocmds()`.
If you want to keep personal mappings isolated, you can optionally create
`local/user_mappings.vim`, but it is not required by the shared architecture.

### Module Overrides

Use `user/config.vim` when you want to change a shared layer's config fields
without editing `config/layers/*`. `local/module_overrides.vim` is still
forwarded by `user/config.vim` for backward compatibility.

```vim
vim9script

g:SetModuleOverride('colorscheme', {scheme: 'desert'})
g:SetModuleOverride('clap', {layout: {width: '90%'}})
```

See `local/module_overrides.example.vim` as a starting point.

### Filetype Overrides

Put language-local settings in `after/ftplugin/<filetype>.vim`.
This keeps startup config smaller and lets Vim load filetype behavior only when the matching buffer is opened.

### CoC Configuration

Edit `config/coc-settings.json`:

```json
{
  "python.linting.enabled": true,
  "python.formatting.provider": "black",
  "rust-analyzer.checkOnSave.command": "clippy"
}
```

---

## 🔧 Operations

### Shared Reports

After changing `config/mapping/*.vim`, `core/keymap.vim`, or which-key registry
behavior, run:

```powershell
pwsh -File vimrc/scripts/verify_all.ps1      # 3/3 assertions (keymap contract + doc zero diff)
pwsh -File vimrc/scripts/verify_keymaps.ps1  # regenerate docs/keymaps.md only
```

`verify_all.ps1` checks prefix-as-group, same-mode lhs uniqueness, no `CocList`
in the finder namespaces, and zero diff for the generated keymap doc.

For runtime inspection, use the shared entry points first:

```vim
:CheckHealth             " Shared health report (core + module checks)
:VimrcLoadReport         " Module loading report
:VimStartupTime          " Startup timing
:VimNativeFeatures       " Vim 9.2 native capability summary
:CocOnDemand             " List on-demand CoC extension groups
```

`CheckHealth` shows module override/config metadata including `module_id`,
override keys, and config key summaries for managed modules. Lazy `opt/` plugin
health functions (`g:ClapHealthCheck()`, `g:VistaHealthCheck()`,
`g:FloatermHealthCheck()`) become available after their plugin is triggered.

### Plugin-Specific Status

Use plugin-native commands when you are debugging a specific feature. Common
examples are `:CocInfo`, `:Vista info`, and `:Clap files`. For `opt/` plugins,
the first command or mapped key automatically runs `EnsurePlugin()` before the
real command executes.

---

## 🐛 Troubleshooting

1. Start with `:CheckHealth` and `:VimrcLoadReport` to separate dependency
   failures from module-load failures.
2. For keymap/doc drift, rerun `pwsh -File vimrc/scripts/verify_keymaps.ps1`.
3. For CoC/Vista/Clap issues, verify external tools such as `node`, `rg`,
   `fd`, and `ctags`, then inspect plugin-native status commands like
   `:CocInfo` or `:Vista info`.

---

## 📚 Extending

### Add Plugins

1. Add the git submodule under `pack/mcge/start/` (or `pack/mcge/opt/` for on-demand plugins).
2. Register one entry in `config/plugins.vim` (`name`, `layer`, `start`, `config`, and `on_cmd` when `start: false`).
3. Follow the layer pattern in [ARCHITECTURE.md](./ARCHITECTURE.md): add `config/layers/<id>.vim` for config data and `autoload/mcge/layer/<id>.vim` for initialization, then wire it into `init.vim`'s `layer_load_plan` (or rely on `EnsurePlugin()` for `opt/` plugins).

### Add CoC Extensions

```vim
:CocInstall coc-extension-name
```

### Inspect Module State

Use the shared health report and selected module helpers to inspect runtime
state, for example:

```vim
:CheckHealth
:call g:AirlineHealthCheck()
```

For `opt/` layers, trigger the plugin first (for example `:Clap files`) and then
call `g:ClapHealthCheck()` / `g:VistaHealthCheck()` / `g:FloatermHealthCheck()`.

---

## 🔗 Resources

- [`:help mcge`](./doc/mcge.txt) - Built-in Vim help reference
- [Vim 9 Documentation](https://vimhelp.org/vim9.txt.html)
- [CoC.nvim](https://github.com/neoclide/coc.nvim)
- [vim-clap](https://github.com/liuchengxu/vim-clap)
- [Vista.vim](https://github.com/liuchengxu/vista.vim)
- [vim-airline](https://github.com/vim-airline/vim-airline)
- [vim-startify](https://github.com/mhinz/vim-startify)

---

## 📄 License

MIT License

## 🙏 Acknowledgments

- CoC.nvim team
- All plugin authors
- Vim community

---

**Enjoy your Vim journey!** 🎉
