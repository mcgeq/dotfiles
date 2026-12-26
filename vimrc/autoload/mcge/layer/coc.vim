vim9script
# ============================================================================
# 层实现: lsp / CoC
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 CoC 的扩展、命令和自动命令行为。（入口 mcge#layer#coc#Init()，由 init.vim 预热）
# ============================================================================

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/coc.vim')
var config = g:GetCocLayerConfig()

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
  config = g:GetCocLayerConfig(user_config)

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

# autoload 惰性入口（首次调用 mcge#layer#coc#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('coc')
    return
  endif
  g:InitCoc()
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
