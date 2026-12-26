vim9script
# ============================================================================
# 层实现: editor / TabSize
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置全局与文件类型缩进参数。（入口 mcge#layer#tabsize#Init()，由 init.vim 预热）
# ============================================================================

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/tabsize.vim')
var config = g:GetTabSizeLayerConfig()

def ApplyGlobalTabOptions()
  &g:expandtab = config.expandtab
  &g:tabstop = config.tabstop
  &g:softtabstop = config.softtabstop
  &g:shiftwidth = config.shiftwidth
enddef

def ApplyLocalTabOptions(options: dict<any>)
  &l:tabstop = options.tabstop
  &l:softtabstop = get(options, 'softtabstop', options.shiftwidth)
  &l:shiftwidth = options.shiftwidth
enddef

def g:ApplyTabSizeForFiletype(filetype: string)
  if !has_key(config.filetypes, filetype)
    return
  endif

  ApplyLocalTabOptions(config.filetypes[filetype])
enddef

# 初始化 Tab 配置
def g:InitTabSize(user_config: dict<any> = {})
  config = g:GetTabSizeLayerConfig(user_config)

  if g:ModuleIsDisabled(config, 'TabSize')
    return
  endif

  # 基础设置
  ApplyGlobalTabOptions()

  # 按文件类型设置
  RegisterFileTypeAutocmds()

  call g:ErrDebug('TabSize initialized')
enddef

# 设置文件类型自动命令
def RegisterFileTypeAutocmds()
  augroup mcge_tabsize
    autocmd!
    autocmd FileType * call g:ApplyTabSizeForFiletype(expand('<amatch>'))
  augroup END
enddef

# 健康检查
def g:TabSizeHealthCheck(): dict<any>
  return g:BuildManagedModuleHealth('tabsize', 'TabSize', config, {
    tabstop: config.tabstop,
    shiftwidth: config.shiftwidth,
    filetypes_configured: len(config.filetypes),
  })
enddef

# 获取配置
def g:GetTabSizeConfig(): dict<any>
  return config
enddef

# autoload 惰性入口（首次调用 mcge#layer#tabsize#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('tabsize')
    return
  endif
  g:InitTabSize()
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
