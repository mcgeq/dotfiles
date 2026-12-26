vim9script
# ============================================================================
# 层实现: editor / UltiSnips
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 UltiSnips 片段目录和触发键。（入口 mcge#layer#snippets#Init()，由 init.vim 预热）
# ============================================================================

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/snippets.vim')
var config = g:GetUltiSnipsLayerConfig()

# 初始化 UltiSnips
def g:InitUltiSnips(user_config: dict<any> = {})
  config = g:GetUltiSnipsLayerConfig(user_config)

  if g:ModuleIsDisabled(config, 'UltiSnips')
    return
  endif

  # 设置片段目录和触发器
  g:ApplyGlobalVars({
    UltiSnipsSnippetDirectories: config.snippet_directories,
    UltiSnipsExpandTrigger: config.expand_trigger,
    UltiSnipsListSnippets: config.list_trigger,
    UltiSnipsJumpForwardTrigger: config.jump_forward_trigger,
    UltiSnipsJumpBackwardTrigger: config.jump_backward_trigger,
  })

  call g:ErrDebug('UltiSnips initialized')
enddef

# 健康检查
def g:UltiSnipsHealthCheck(): dict<any>
  var has_python = has('python3')

  return g:BuildManagedModuleHealth('snippets', 'UltiSnips', config, {
    available: has_python,
    python3_available: has_python,
    snippet_dirs: len(config.snippet_directories),
    status: has_python ? (config.enabled ? 'running' : 'disabled') : 'not loaded',
  })
enddef

# 获取配置
def g:GetUltiSnipsConfig(): dict<any>
  return config
enddef

# autoload 惰性入口（首次调用 mcge#layer#<id>#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('snippets')
    return
  endif
  g:InitUltiSnips()
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
