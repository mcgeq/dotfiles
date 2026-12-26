vim9script
# ============================================================================
# 层实现: terminal / Floaterm
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 Floaterm 浮动终端行为。（入口 mcge#layer#floaterm#Init()，由 EnsurePlugin 按需触发）
# ============================================================================

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/floaterm.vim')
var config = g:GetFloatermLayerConfig()

# 初始化 Floaterm
def g:InitFloaterm(user_config: dict<any> = {})
  config = g:GetFloatermLayerConfig(user_config)

  if g:ModuleIsDisabled(config, 'Floaterm')
    return
  endif

  # 设置 shell 和窗口外观
  g:ApplyGlobalVars({
    floaterm_shell: config.shell,
    floaterm_width: config.width,
    floaterm_height: config.height,
    floaterm_title: config.title,
    floaterm_position: config.position,
    floaterm_autofocus: config.autofocus,
    floaterm_autoinsert: config.autoinsert,
  })

  call g:ErrDebug('Floaterm initialized')
enddef

# 健康检查
def g:FloatermHealthCheck(): dict<any>
  return g:BuildManagedCommandModuleHealth('floaterm', 'Floaterm', config, 'FloatermNew', {
    shell: config.shell,
  })
enddef

# 获取配置
def g:GetFloatermConfig(): dict<any>
  return config
enddef

# autoload 惰性入口（首次调用 mcge#layer#<id>#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('floaterm')
    return
  endif
  g:InitFloaterm()
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
