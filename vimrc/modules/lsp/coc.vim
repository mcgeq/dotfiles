vim9script
# ============================================================================
# 模块: LSP / CoC
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 CoC 的扩展、命令和自动命令行为。
# ============================================================================

# 防止重复加载
if g:MarkModuleLoaded('coc')
  finish
endif

# 配置
var config = {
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

# 检查 CoC 是否可用
def IsCocLoaded(): bool
  return exists('g:did_coc_loaded')
enddef

def g:CocHighlightCursorHold()
  if exists('*CocActionAsync')
    call('CocActionAsync', ['highlight'])
  endif
enddef

def g:CocShowJumpSignatureHelp()
  if exists('*CocActionAsync')
    call('CocActionAsync', ['showSignatureHelp'])
  endif
enddef

def g:CocFormatBuffer()
  if exists('*CocActionAsync')
    call('CocActionAsync', ['format'])
  endif
enddef

def g:CocOrganizeImports()
  if exists('*CocActionAsync')
    call('CocActionAsync', ['runCommand', 'editor.action.organizeImport'])
  endif
enddef

def g:CocRestartService()
  if exists('*CocActionAsync')
    call('CocActionAsync', ['restart'])
  endif
enddef

def g:CocFoldRange(...args: list<any>)
  if exists('*CocAction')
    call('CocAction', ['fold'] + args)
  endif
enddef

def g:CocFormatSelectedExpr(): number
  if exists('*CocAction')
    return call('CocAction', ['formatSelected'])
  endif

  return 0
enddef

def g:ApplyCocFormatExpr()
  &l:formatexpr = 'g:CocFormatSelectedExpr()'
enddef

def g:ConfigureVueCocBuffer()
  b:coc_root_patterns = [
    '.git',
    '.env',
    'package.json',
    'tsconfig.json',
    'jsconfig.json',
    'vite.config.ts',
    'vite.config.js',
    'vue.config.js',
    'nuxt.config.ts',
  ]
  setlocal iskeyword+=-
enddef

# 初始化 CoC
def g:InitCoc(user_config: dict<any> = {})
  config = g:ResolveModuleConfig('coc', config, user_config)

  if g:ModuleIsDisabled(config, 'CoC')
    return
  endif

  # 设置路径
  g:ApplyGlobalVars({
    coc_config_home: config.config_home,
    coc_data_home: config.data_home,
    coc_global_extensions: config.extensions,
  })

  # 设置自动命令
  RegisterCocAutocmds()

  # 设置自定义命令
  DefineCocCommands()

  # 集成状态栏
  set statusline^=%{coc#status()}%{get(b:,'coc_current_function','')}

  call g:ErrDebug('CoC LSP initialized')
enddef

# 设置自动命令
def RegisterCocAutocmds()
  augroup mcge_coc_lsp
    autocmd!

    # 高亮光标下的符号和引用
    autocmd CursorHold * silent call g:CocHighlightCursorHold()

    # 特定文件类型的格式化表达式
    autocmd FileType typescript,json call g:ApplyCocFormatExpr()

    # 跳转占位符时更新签名帮助
    autocmd User CocJumpPlaceholder call g:CocShowJumpSignatureHelp()

    # Vue 文件：设置 workspace root 模式
    autocmd FileType vue call g:ConfigureVueCocBuffer()
  augroup END
enddef

# 设置自定义命令
def DefineCocCommands()
  # 格式化当前文件
  command! -nargs=0 Format call g:CocFormatBuffer()
  
  # 折叠代码
  command! -nargs=? Fold call g:CocFoldRange(<f-args>)
  
  # 组织导入
  command! -nargs=0 OR call g:CocOrganizeImports()
  
  # 重启 CoC
  command! -nargs=0 CocRestart call g:CocRestartService()
  
  # 显示配置侧 CoC 分级信息（避免与 CoC 自带 :CocInfo 冲突）
  command! -nargs=0 CocLspInfo call g:PrintCocInfo()

  # 查询/安装按需扩展分组
  command! -nargs=? -complete=customlist,g:CocOndemandComplete CocOnDemand call g:CocInstallOndemand(<q-args>)
enddef

# 返回全部按需扩展 ID（去重）
def g:CocOndemandExtensionIds(): list<string>
  var ids: list<string> = []
  for group in config.ondemand_groups
    for id in group.extensions
      if index(ids, id) == -1
        add(ids, id)
      endif
    endfor
  endfor
  return ids
enddef

def g:CocExtensionInstalled(id: string): bool
  return isdirectory(config.data_home .. '/extensions/node_modules/' .. id)
enddef

def g:CocOndemandComplete(arglead: string, cmdline: string, cursorpos: number): list<string>
  return filter(map(copy(config.ondemand_groups), (_, grp) => grp.name), (_, name) => name =~# '^' .. arglead)
enddef

# 无参数列出按需分组；带组名安装该组尚未安装的扩展
def g:CocInstallOndemand(group_name: string = '')
  if group_name ==# '' || group_name ==# '?'
    echo 'CoC on-demand extension groups (:CocOnDemand <group>):'
    for group in config.ondemand_groups
      echo $'  {printf("%-12s", group.name)} {printf("%-38s", group.desc)} {group.filetypes}'
    endfor
    return
  endif

  const matched = filter(copy(config.ondemand_groups), (_, grp) => grp.name ==# group_name)
  if empty(matched)
    echo $'Unknown on-demand group: {group_name} (use :CocOnDemand to list)'
    return
  endif

  if !g:CommandExists('CocInstall')
    echo 'CocInstall unavailable: CoC service not ready'
    return
  endif

  for id in matched[0].extensions
    if g:CocExtensionInstalled(id)
      echo $'  already installed: {id}'
    else
      echo $'  installing: {id}'
      execute 'CocInstall ' .. id
    endif
  endfor
enddef

# 显示 CoC 信息
def g:PrintCocInfo()
  echo '=========================================='
  echo 'CoC LSP Information'
  echo '=========================================='

  if IsCocLoaded()
    const ondemand_ids = g:CocOndemandExtensionIds()
    const installed = len(filter(copy(ondemand_ids), (_, id) => g:CocExtensionInstalled(id)))
    echo '  Status: ✓ Running'
    echo $'  Global extensions: {len(config.extensions)}'
    echo $'  On-demand groups: {len(config.ondemand_groups)}'
    echo $'  On-demand installed: {installed}/{len(ondemand_ids)}'
    echo $'  Config home: {config.config_home}'
    echo $'  Data home: {config.data_home}'
    echo '  Inspect on-demand groups: :CocOnDemand'
  else
    echo '  Status: ✗ Not loaded'
  endif

  echo '=========================================='
enddef

# 获取配置
def g:GetCocConfig(): dict<any>
  return config
enddef

# 健康检查
def g:CocHealthCheck(): dict<any>
  return g:BuildManagedModuleHealth('coc', 'CoC LSP', config, {
    available: IsCocLoaded(),
    extensions_count: len(config.extensions),
    ondemand_groups: len(config.ondemand_groups),
    ondemand_extensions: len(g:CocOndemandExtensionIds()),
    status: IsCocLoaded() ? 'running' : 'not loaded',
  })
enddef

# 立即初始化（确保 Startify 快捷键可用）
call g:InitCoc()

# 如果需要延迟初始化（启动更快但 Startify 需要等待）：
# timer_start(200, (_) => {
#   call g:InitCoc()
# })

# vim: set ft=vim sw=2 ts=2 sts=2 et:
