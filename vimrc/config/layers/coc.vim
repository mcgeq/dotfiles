vim9script
# ============================================================================
# 配置数据: lsp / CoC
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 CoC 的扩展、命令和自动命令行为。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  config_home: g:mcge_customvimrcdir .. "/config",
  data_home: g:mcge_customvimrcdir .. "/coc-data",
  # 启动期全局扩展：仅通用核心 + 高频主力语言；其余放 ondemand_groups
  # 由 CoC 依据扩展 package.json 的 activationEvents 按 filetype 激活
  extensions: [
    # 通用核心 (8)
    "coc-explorer",            # 文件浏览器
    "coc-git",                 # Git 集成
    "coc-highlight",           # 高亮
    "coc-lightbulb",           # 代码操作提示
    "coc-lists",               # 列表增强
    "coc-pairs",               # 自动配对
    "coc-snippets",            # 代码片段
    "coc-yank",                # 剪贴板历史

    # 主力语言 (5)
    "coc-json",                # JSON
    "coc-yaml",                # YAML
    "coc-toml",                # TOML
    "coc-eslint",              # ESLint
    "@yaegassy/coc-volar",     # Vue 3 (Volar)
  ],

  # 按需扩展分组：不进入 g:coc_global_extensions，避免启动期全量检查/安装
  # 已安装扩展仍由 CoC 按 activationEvents 激活；缺失时用 :CocOnDemand <group> 安装
  ondemand_groups: [
    {name: 'c_cpp',       filetypes: 'c,cpp', desc: 'C/C++ (clangd)', extensions: ['coc-clangd']},
    {name: 'python',      filetypes: 'python', desc: 'Python (ty)', extensions: ['@yaegassy/coc-ty']},
    {name: 'rust',        filetypes: 'rust', desc: 'Rust', extensions: ['coc-rust-analyzer']},
    {name: 'jvm_clojure', filetypes: 'java,clojure', desc: 'Java / Clojure', extensions: ['coc-java', 'coc-clojure']},
    {name: 'script',      filetypes: 'lua,vim,vimscript,sh,zig', desc: 'Lua / Vim / Shell / Zig', extensions: ['coc-lua', 'coc-vimlsp', 'coc-sh', 'coc-zig']},
    {name: 'web_style',   filetypes: 'html,css,scss,less,sass,vue', desc: 'HTML / CSS / Tailwind / UnoCSS', extensions: ['coc-html', 'coc-css', 'coc-cssmodules', '@yaegassy/coc-tailwindcss3', 'coc-unocss']},
    {name: 'formatter',   filetypes: 'javascript,typescript,json,css,html,markdown,vue', desc: 'Prettier (默认关闭)', extensions: ['coc-prettier']},
    {name: 'data_docs',   filetypes: 'xml,markdown,cmake,sql', desc: 'XML / Markdown / CMake / SQL', extensions: ['coc-xml', 'coc-markdownlint', 'coc-markdown-preview-enhanced', 'coc-cmake', 'coc-sql']},
    {name: 'misc',        filetypes: '*', desc: 'Webview / AI 补全 (按偏好默认停用)', extensions: ['coc-webview', 'coc-tabnine']},
  ],
  # 注意：coc-clang-format-style-options 已移除，clang-format 由 clangd 内置提供
}

def g:GetCocLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfig(g:ResolveModuleConfig('coc', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
