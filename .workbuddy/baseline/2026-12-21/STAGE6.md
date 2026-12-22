# 阶段 6 验收：键位收敛、契约测试与 B 档插件

## 边界与提交

- 阶段 6 目标：消除 `<leader>` 冲突与 CocList/Clap 职责重叠；补 `scripts/verify_all.ps1` 与 headless 契约测试；引入 B 档小插件。
- 代码提交：
  - `8d9c6b3` `refactor(vimrc): consolidate CocList keys under leader lc and add keymap contract tests`
  - `9cb1f12` `fix(vimrc): resolve repo root correctly in verify_all.ps1`
  - `784fc61` `feat(vimrc): add stage 6 B-tier plugins with quickfix and text-object integration`

## 键位收敛（6.2 / 6.3）

- `config/mapping/lsp.vim`
  - 删除 `coc_search_maps` 8 条（`<leader>ff/fw/fo/fb/fr/fc/gf/fl`）与 `<space>p`（`CocListResume`）。
  - 原 `<space>a/l/c/o/s/j/k` 全部收入 `<leader>lc*`：`lcd` diagnostics、`lco` outline、`lcs` symbols、`lce` extensions、`lcc` commands、`lcj` next、`lck` prev。
  - 新增 which-key 分组 `l = +lsp`、`lc = +coc`；保留 `<leader>e*` explorer 与 `<leader>y` yank 历史。
  - **实施说明**：计划 6.2 写「保留 `<space>l/c/s/j/k`」，但它们与 `<leader>l` 作为 `lc*` 前缀互斥；为满足 6.4「前缀即分组」连带将其迁入 `lc*`，没有保留直接挂在 `<leader>l` 上的动作。
- `config/mapping/workspace.vim`
  - 终端工作区分组从 `<leader>l` 改为 `<leader>T`：`<leader>Tt`/`Tp`/`Tb`（原 `lt/lp/lb`）。原因：原实现 `l = +terminal` 与计划 6.3（`l` 归 LSP，`T` 归 Terminal）冲突。
- `vimrc/README.md` / `vimrc/README_CN.md` 同步终端键位与 `<leader>lc*` 说明。
- `vimrc/docs/keymaps.md` 由 `generate_keymaps_doc.vim` 重新生成。

## 契约测试与 verify_all.ps1

- `vimrc/tests/keymap_contract.vim`（headless，`vim -Nu vimrc/init.vim -i NONE -n -es -S vimrc/tests/keymap_contract.vim -c 'qall!'`）
  1. **前缀即分组**：所有 `<leader>` 开头映射（排除 `<leader>` which-key 入口本身）中，禁止某键既有直接动作又是更长映射的前缀。
  2. **同 mode lhs 唯一**：按 `mode + lhs` 分组无重复动作。
  3. **finder 无 CocList**：`<leader>f*`、`<leader>o*`、`<leader>p` 的 rhs/action 不含 `CocList`。
  - 结果：`PASS prefix-as-group` / `PASS lhs-unique (205 mode+lhs pairs)` / `PASS no-coclist-finder`；报告写入 `vimrc/tmp/keymap_contract.txt`（被 gitignore）；失败时 `cquit 1`。
- `vimrc/scripts/verify_all.ps1`
  - 断言 1+2：运行 `tests/keymap_contract.vim`;
  - 断言 3：`generate_keymaps_doc.vim` 重新生成后 `git diff --quiet -- vimrc/docs/keymaps.md` 零 diff。
  - 结果：三条断言全部通过（`verify_all passed (3/3 assertions)`）。

## B 档插件接入

新增 8 个子模块（`vimrc/pack/mcge/start/`）：`vim-qf-preview`、`vim-qf-history`、`vim-repeat`、`targets.vim`、`vim-wordmotion`、`vim-unimpaired`、`vim-easy-align`、`undotree`。`config/plugins.vim` 增至 31 项（28 `start: true` + 3 opt），与 `pack/mcge/start`（28）与 `pack/mcge/opt`（3）目录一一对应、无重名。

集成要点：

1. **targets.vim + vim-matchup 冲突修正**：原 `config/mapping/editor.vim` 把 bare `i`/`a` 映射到 `(matchup-i%)`/`(matchup-a%)`，既挡住 targets 的 `i`/`a` 路由器，也让标准 `di"`/`da"` 失效（baseline 行为；已实测复现）。现将 matchup 映射改为其真实对象 `i%`/`a%`，`i`/`a` 交给 targets.vim。验证：`diw`、`di"`、`da"`、`ci(`、`yiwP` 全部正确。
2. **vim-qf-preview**：`after/ftplugin/qf.vim` 增加 buffer-local `p` → `<Plug>(qf-preview-open)`（插件官方推荐写法）；实测 quickfix 窗口 `normal p` 生成 popup（id 1002）。
3. **vim-qf-history**：新增 `config/mapping/quickfix.vim`，注册 which-key 分组 `q = +quickfix`，`<leader>qh` → `Chistory`、`<leader>ql` → `Lhistory`；`generate_keymaps_doc.vim` 增加 `Quickfix` 章节。
4. **vim-wordmotion**：新增 `config/layers/wordmotion.vim` + `autoload/mcge/layer/wordmotion.vim`（`default_mappings: true`，可经模块覆盖关闭），`init.vim` 预热计划加入 `wordmotion`；实测 `w` 在 `fooBarBaz` 上从 col1 → col4 → col7（camelCase 跳转）。
5. **vim-easy-align**：`ga`（n/x）映射到 `<Plug>(EasyAlign)`，加入文档 `Basic Editing` 章节。
6. **undotree**：`U`（n）映射 `UndotreeToggle`，加入文档 `Toggle` 章节。
7. **vim-unimpaired / vim-repeat**：保留默认行为；确认 unimpaired 不占用 `[g`/`]g`（CoC 诊断）与 `[c`/`]c`（GitGutter），无需额外冲突处理。

## 验收汇总

| 项目 | 结果 |
|---|---|
| `verify_all.ps1` | 3/3 断言通过；keymap contract 3 项 PASS，205 个 mode+lhs 唯一；`docs/keymaps.md` 零 diff |
| 插件清单一致性 | `SPECS=31`，start 目录 28、opt 目录 3；`NOT_IN_SPEC=[]`、`NOT_IN_DIRS=[]`、无重名；`start:false` 仅 `vim-clap`/`vista.vim`/`vim-floaterm` |
| 加载报告 | `42 loaded / 43 total / 1 failed`（失败仍为 `appearance` E954 环境限制；新增 `wordmotion` 层） |
| 健康检查 | `6 OK / 2 warn / 1 error`，与阶段 3/4/5 基线一致 |
| 冷启动键位菜单 | which-key `<Space>` 下 `l=+lsp`（含 `c=+coc`）、`T=+terminal`、`q=+quickfix`；与 `docs/keymaps.md` 一致 |
| 新功能实测 | `diw`/`di"`/`da"`/`ci(` 正确；`w` camelCase 生效；`p` qf 预览 popup 生效；`Chistory`/`Lhistory`/`UndotreeToggle`/`EasyAlign` 命令存在 |
| 启动时间 | 本阶段未单独采样；阶段 7 按计划与阶段 0 做最终 `--startuptime` 对照 |

## 回滚

- 键位与测试：`git revert 8d9c6b3 9cb1f12`（还原 `lsp.vim`/`workspace.vim`/docs/README/测试与脚本）。
- B 档插件：`git revert 784fc61`（移除 8 个子模块与集成文件），并 `git submodule deinit -f` 清理对应目录。
