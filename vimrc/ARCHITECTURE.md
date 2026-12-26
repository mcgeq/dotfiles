# Vimrc Architecture

This repository separates **declarative layer data** from **layer initialization
logic**. `modules/` has been removed (stage 3); `config/` and `autoload/mcge/`
now own that responsibility.

The goal is to keep ownership clear, let Vim's native `autoload/` mechanism
provide laziness where needed, reduce keymap conflicts, and avoid custom loading
systems where Vim already provides a native mechanism.

## Ownership

| Path | Owner | Load timing | Notes |
|---|---|---|---|
| `vimrc.txt` | 2nd user vimrc template | Installed once by `install.bat` / `install.sh` | Copied to `%USERPROFILE%\vimfiles\vimrc` (or `~/.vimrc`); sets private paths, `SetPackPath()`, then sources `init.vim`. Keep in sync with the machine-local entry file. |
| `init.vim` | Declarative startup entry | Every Vim start | Adds config root to `&runtimepath`; loads all files via `g:LoadFile()`; pre-warms start-time layers, then registers lazy command stubs. |
| `bootstrap/` | Environment, constants, baseline options | Startup, first | No plugin setup. |
| `core/` | Runtime infrastructure & command stubs | Startup, second | `runner.vim` / `workspace.vim` are stubs; implementations live in `autoload/mcge/`. |
| `config/plugins.vim` | Single plugin spec (31 entries) | Startup, before layers | Sole source of truth for `start`/`opt`, `on_cmd`, `on_map`, `on_event`, `after`. |
| `config/native.vim` | Vim 9.2 native options & feature gates | Startup, after `core/compat.vim` | Overridable via `g:mcge_native_config`. |
| `config/layers/<id>.vim` | Pure per-layer config data | On layer init | `var defaults` + `g:Get<Name>LayerConfig()` returning `deepcopy(...)`; no side effects. |
| `autoload/mcge/layer/<id>.vim` | Layer side effects | `mcge#layer#<id>#Init()` | `export def Init()` + `g:MarkModuleLoaded()` guard; `g:*HealthCheck()`. |
| `autoload/mcge/trigger.vim` | `EnsurePlugin()` / `LoadLayer()` / `EnsureCocExt()` | First opt-plugin trigger | Strict order: config layer → `packadd` → `after` hook; idempotent. |
| `config/mapping/*.vim` | Shared global keymaps | Startup, after layers | Registered via `core/keymap.vim`; `lazy` field injects `EnsurePlugin()` into real rhs only. |
| `user/` | Stable user override contract | `config.vim` before layers, `keymaps.vim` after mappings | `g:SetModuleOverride(s)`; forwards `local/module_overrides.vim`. |
| `local/` | Machine-local / private overrides | Startup, after `user/config.vim` and mappings | `user_env.vim`, `user_settings.vim`, `user_mappings.vim`. |
| `after/ftplugin/` | Filetype-local behavior | Vim-native `filetype plugin` | Indentation, `makeprg`, buffer-local mappings. |
| `doc/`, `scripts/`, `tests/` | Docs and verification gates | Manual / CI | `doc/mcge.txt` (`:help mcge`), `verify_all.ps1`, `verify_keymaps.ps1`, `tests/keymap_contract.vim`. |
| `pack/mcge/start/` | 28 start-time plugin submodules | Startup `packadd` equivalent | Listed in `config/plugins.vim` with `start: true`. |
| `pack/mcge/opt/` | 3 on-demand plugin submodules | First command stub / `lazy` mapping / `EnsurePlugin()` | `vim-clap`, `vista.vim`, `vim-floaterm` (`start: false`). |

Details per path:

- `bootstrap/`
  Environment detection, constants, and baseline editor settings.
  This layer stays simple and should not contain plugin setup.

- `core/`
  Shared runtime infrastructure: `loader.vim` (file loading and load stats),
  `keymap.vim` (declarative keymap registry), `spec.vim` (plugin spec
  resolution, deep-merged overrides, feature gate, `g:EnsurePlugin()` facade),
  `module.vim` (config merge and health builders), `compat.vim` (version
  gates), `error_handler.vim`, `utils.vim`, and `health.vim`.
  `runner.vim` and `workspace.vim` are thin command stubs; their
  implementations live in `autoload/mcge/runner.vim` and
  `autoload/mcge/workspace.vim` and are sourced on first command use.

- `config/layers/`
  Pure per-layer configuration data, one file per `<id>`:
  `var defaults = {...}` plus `g:Get<Name>LayerConfig(user_config)` which merges
  `g:mcge_module_overrides` and returns a `deepcopy(...)`.
  No side effects, no `:command`, no `autocmd`, no plugin API calls.

- `autoload/mcge/layer/`
  Layer initialization implementations, one file per `<id>` matching
  `config/layers/<id>.vim`. Each file sources its data file and exposes
  `export def Init()`, callable as `mcge#layer#<id>#Init()`. Vim sources the
  file on first call, so laziness is native. `init.vim` pre-warms the start-
  time layers in dependency order via `g:LoadFile(..., init_func)`; the three
  `opt/` plugin layers (`clap`, `vista`, `floaterm`) are loaded on demand by
  `EnsurePlugin()`.

- `autoload/mcge/trigger.vim`
  Plugin trigger implementation used by `g:EnsurePlugin()`:
  `mcge#trigger#EnsurePlugin()`, `mcge#trigger#LoadLayer()`, and
  `mcge#trigger#EnsureCocExt()`. Guarantees the order config layer →
  `packadd` → optional `after` hook, and stays idempotent.
  `autoload/mcge/runner.vim` and `autoload/mcge/workspace.vim` hold the lazy
  workflow implementations behind the thin `core/runner.vim` /
  `core/workspace.vim` command entry points.

- `config/`
  Declarative shared configuration with little or no runtime logic:
  - `config/native.vim` — Vim 9.2 native options, built-in opt packages,
    feature gates, and `:VimNativeFeatures`
  - `config/mapping/*.vim` — centralized owner of global keymaps registered
    through `core/keymap.vim`
  - `config/coc-settings.json` — static plugin config
  - `config/plugins.vim` — single declarative plugin spec source of truth
    (`name`, `layer`, `start`, `config`, `on_cmd`, `on_map`, `on_event`, `after`);
    resolved by `core/spec.vim` and applied through `EnsurePlugin()`

  Not the right place for plugin bootstrap code or stateful feature logic.

- `user/`
  Stable user override contract:
  - `user/config.vim` loads before all layers; use `g:SetModuleOverride()` or
    `g:SetModuleOverrides()` here, and it forwards `local/module_overrides.vim`
    for compatibility
  - `user/keymaps.vim` loads after `config/mapping/*.vim` and before `local/`
  - `user/README.md` documents the contract

- `local/`
  User-specific and machine-local overrides that are not committed.
  Use `local/user_env.vim`, `local/module_overrides.vim`,
  `local/user_settings.vim`, and `local/user_mappings.vim` rather than editing
  shared layer files.

- `after/ftplugin/`
  Filetype-local behavior. Put indentation, `makeprg`, compiler settings, and
  buffer-local mappings here. Prefer this over custom language autoload logic.
  Start from `after/ftplugin/ftplugin.template.vim`.

- `pack/mcge/{start,opt}/`
  Git submodules for Vim plugins. `start/` holds the 28 start-time plugins;
  `opt/` holds the 3 on-demand plugins (`vim-clap`, `vista.vim`,
  `vim-floaterm`). Their `config/plugins.vim` entries are `start: false` and
  declare `on_cmd`; `core/spec.vim` registers lazy command stubs so typing
  `:Clap`, `:Vista`, or `:Floaterm*` on a cold start runs `EnsurePlugin()` and
  then the real command. Mapping specs use `lazy: '<plugin-name>'` instead.

## Decision Guide

1. If it declares default values for a layer, put it in `config/layers/<id>.vim`.
2. If it initializes a plugin, registers `:command` / `autocmd`, or owns state,
   put it in `autoload/mcge/layer/<id>.vim` and expose `export def Init()`.
3. If it is a shared global keymap or static plugin config, put it in `config/`.
4. If it only applies to one filetype or buffer, put it in `after/ftplugin/`.
5. If it is a personal config override or personal mapping, put it in `user/`.
6. If it is machine-specific or private, put it in `local/`.

## Rules

- Do not reintroduce `config/lang/*` or `modules/*`.
- Do not scatter global mappings back into layer files.
- Keep `config/` and `init.vim` small and declarative: prefer explicit layer
  ID lists and small loader helpers over repeated `if isdirectory(...)` blocks.
- When a layer can report useful state, expose a `g:*HealthCheck()` function so
  `core/health.vim` can include it in the shared report. Keep `module_id`
  stable so `ModuleCategory()` and `g:ResolveModuleConfig*()` keep working.
- Prefer Vim's native runtime mechanisms (`autoload/`, `after/`, `packadd`)
  over hand-rolled lazy loading.

## Layer Convention

Each layer has two files sharing the same `<id>`:

`config/layers/<id>.vim` (data):

```vim
vim9script
# 配置数据: <Category> / <Name>
# 作者: mcge <mcgeq@outlook.com>
# 说明: ...（纯配置数据层，无副作用）

var defaults = {
  enabled: true,
}

def g:Get<Name>LayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfig(g:ResolveModuleConfig('<id>', defaults), user_config))
enddef
```

`autoload/mcge/layer/<id>.vim` (implementation):

```vim
vim9script
# 层实现: <Category> / <Name>
# 作者: mcge <mcgeq@outlook.com>
# 说明: ...（入口 mcge#layer#<id>#Init()，由 init.vim 预热）

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/<id>.vim')
var config = g:Get<Name>LayerConfig()

def g:Init<Name>(user_config: dict<any> = {})
  config = g:Get<Name>LayerConfig(user_config)
  if g:ModuleIsDisabled(config, '<Name>')
    return
  endif
  g:ApplyGlobalVars({...})
enddef

def g:<Name>HealthCheck(): dict<any>
  return g:BuildManagedModuleHealth('<id>', '<Name>', config)
enddef

# autoload 惰性入口（首次调用 mcge#layer#<id>#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('<id>')
    return
  endif
  g:Init<Name>()
enddef
```

Important Vim 9.2 constraints verified during stage 3:

- In `vim9script`, `def mcge#layer#<id>#init()` is rejected (E1263), and a
  global Vim9 `def` name must start with a capital (E1267). Use
  `export def Init()` and call `mcge#layer#<id>#Init()`.
- `const defaults = {...}` recursively **locks** nested lists/dicts in Vim9,
  which breaks legacy plugins that append to our `g:` values (for example
  `gutentags` hits `E741: Value is locked`). Always use `var defaults` and
  return `deepcopy(...)` from the data getter.
- Use `g:MarkModuleLoaded('<id>')` as the only duplicate-load guard.
- `:command` and `autocmd` must call stable `g:*` wrappers, never script-local
  `<SNR>` functions, so re-sourcing cannot leave stale references.
- Use `g:ResolveModuleConfig()` for flat tables and `g:ResolveModuleConfigDeep()`
  for nested tables; prefer `g:ApplyGlobalVars()` for bulk plugin globals.
- Use `g:BuildManagedModuleHealth()` / `g:BuildManagedCommandModuleHealth()` /
  `g:BuildManagedFunctionModuleHealth()` before writing custom health checks.
- Use `user/config.vim` as the default entrypoint for config overrides; keep
  `local/user_settings.vim` for editor-local commands, autocmd, and final tweaks.
- Keep internal helpers script-local and prefer verb-first names (`Apply*`,
  `Register*`, `Configure*`, `Read*`, `Print*`, `Is*`).
- `init.vim` loads `bootstrap/`, `core/`, `config/`, `user/`, and `local/`
  files through `g:LoadFile()` so `:VimrcLoadReport` tracks them; only
  `core/loader.vim` itself is sourced directly as the loader bootstrap.
  Prefer plain `def g:*` in these directories.
- Use `模块:`, `作者:`, `说明:` headers in `config/layers/` and
  `autoload/mcge/layer/`; use `组件:`, `作者:`, `说明:` in `bootstrap/`,
  `core/`, `user/`, and `local/`.

## Declarative Keymaps

`config/mapping/*.vim` should prefer declarative spec tables over ad-hoc
mapping commands.

- Use `g:MapMany()`, `g:CmdMapMany()`, and `g:PlugMapMany()` to register
  mappings from data tables.
- Put user-facing labels in the same spec with `desc` so which-key metadata is
  generated from the mapping source instead of being duplicated elsewhere.
- Use `g:WhichKeyGroupMany()` in the same mapping file to declare stable group
  names for prefixes such as `g`, `o`, or `v`.
- Reserve bare leader prefixes for groups once they become namespaces. Put the
  direct action on an explicit second key such as `ee`, `vv`, `aa`, or `af`.
- Keep `autoload/mcge/layer/whichkey.vim` presentation-only. It should read
  the generated registry, not carry a second copy of key labels.
- Keep keymap docs generated from the mapping registry. Use `doc_section` on
  shared mappings when you want them grouped cleanly in `docs/keymaps.md`.
- `g:CmdMap()` already normalizes many common Ex/plugin command names for the
  generated action column. Use `doc_action` only when you need wording that
  should explicitly override the default command naming.
- Use `doc_action` on complex expr mappings when the real rhs is too noisy for
  the generated cheat sheet.
- Use `doc_desc` when the generated cheat sheet needs a clearer phrase than the
  short label shown in which-key. Use `whichkey_desc` only when the menu label
  itself should diverge from the default `desc`.
- At the top of each mapping file, prefer a few `const ..._defaults = {...}`
  tables for repeated `mode`, `silent`, `nowait`, `clear_cmdline`, and
  `doc_section` values instead of repeating the same options on every
  `g:*MapMany()` call.
- If a mapping file has one or two standalone `g:Map()` / `g:CmdMap()` /
  `g:PlugMap()` calls that should follow the same defaults as the bulk tables,
  prefer `g:MapSpec(spec, defaults)` rather than open-coding the repeated
  fields again.
- Keep the mapping files mostly "data first": declare defaults, declare
  which-key groups, declare spec lists, then register them with one
  `g:*MapMany()` call per list.
- After changing shared mappings or registry helpers, run
  `pwsh -File vimrc/scripts/verify_all.ps1` for the full 3/3 contract gate
  (prefix-as-group, same-mode lhs uniqueness, no CocList finder, generated
  doc zero diff), or `pwsh -File vimrc/scripts/verify_keymaps.ps1` to only
  regenerate `docs/keymaps.md` and verify encoding plus formatting checks.

## Migration Direction

- Keep `config/layers/` purely declarative and `autoload/mcge/layer/` as the
  only place with layer side effects.
- Keep global keymap ownership in `config/mapping/`.
- Keep language-local behavior in `after/ftplugin/`.
- `g:CmdMap()` supports an optional `lazy: '<plugin-name>'` field: only the
  real mapping rhs gets a leading `call g:EnsurePlugin(...)<Bar>`; registry,
  which-key metadata, and generated docs keep the original command.
- `g:PlugMap()` does not inject lazy wrappers.
- Use a `lazy` value that matches a `name` in `config/plugins.vim`;
  `EnsurePlugin()` resolves that plugin's config layer and `after` hook from
  the single spec table.
- Stage 4 (done) adds `config/plugins.vim` + `core/spec.vim` +
  `autoload/mcge/trigger.vim`, lazy workflow autoload files, loader slimming,
  mapping `lazy` injection, and health `pending` status.
- Stage 5 (done) moves `vim-clap`, `vista.vim`, and `vim-floaterm` to `opt/`,
  adds lazy command stubs from `on_cmd`, marks their mappings `lazy`, removes
  them from `init.vim` pre-warm, and re-enables Airline's Vista extension from
  `mcge#layer#vista#AfterLoad()` after `packadd`.
- Stage 6 (done) resolves leader namespace conflicts (`<leader>lc*` for CoC
  lists, `<leader>T*` for terminal), adds 8 B-tier plugin submodules, and adds
  `scripts/verify_all.ps1` + `tests/keymap_contract.vim` as the contract gate.
- Stage 7 (done) aligns README / README_CN with Vim 9.2+ and native on-demand
  loading, adds `doc/mcge.txt` (`:help mcge`), and completes the final startup
  comparison against the stage 0 baseline.

This split is about maintainable ownership boundaries and native Vim
laziness, not about satisfying a special Vim9script requirement.
