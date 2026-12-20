# Project Memory

## Neovim 配置偏好（nvim/）

- 用户对视觉与交互体验要求高：**美化、UI、交互增强类插件一律保留，除非 Neovim 内置能力能达到同等效果**。不要提议删除这类插件来「原生化」。
- 已明确锁定不可删：命令行/消息浮窗（noice.nvim + nui.nvim + snacks.notifier）、Trouble 的结构化 filter 语法与 UI（trouble.nvim、todo-comments.nvim）、lualine 的组件化主题联动、bufferline 的 pin/重排/诊断角标（连带 nvim-web-devicons）、conform.nvim 的外部 CLI formatter 编排（format_on_save 本身是 lua/lang/formatting.lua 自建 BufWritePre）、blink.cmp 的多源模糊补全与美化 UI、snacks.nvim 整体（frecency picker/dashboard/indent/bigfile/notifier 等）、nvim-colorizer.lua（tailwind/names/css_fn 内置 document_color 覆盖不了）、grug-far.nvim（实时预览/历史/持久实例）、hurl.nvim（split 结果窗+jq）、nvim-ts-autotag、nvim-treesitter-textobjects、treesitter-context、cmake-tools+plenary。
- 可安全替代的仅限纯工程/基础设施层：mason-lspconfig.nvim、mason-tool-installer.nvim、SchemaStore.nvim、vim-markdown-toc（可选内化 nvim-lspconfig 的 lsp/*.lua 预设）。
- 分析时需注意不要夸大：`frecency = true` 实际在 snacks.picker.matcher，不在 blink.cmp；`format_on_save` 不是 conform 的配置项。
- 增强方向偏好：暂不需要 `copilot.lua` / AI 内联补全类插件；优先考虑升级 Neovim 到 0.13 正式版、启用 0.12 内置 LSP 增强与已装 `mini.nvim` 的闲置模块（mini.visits / mini.splitjoin / mini.align），新增插件聚焦 `diffview.nvim`、`git-conflict.nvim`、`nvim-lint`。
