vim9script
# ============================================================================
# 层实现: editor / BetterWhitespace
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置空白字符高亮和保存清理行为。（入口 mcge#layer#whitespace#Init()，由 init.vim 预热）
# ============================================================================

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/whitespace.vim')
var config = g:GetBetterWhitespaceLayerConfig()

# 初始化 Better Whitespace
def g:InitBetterWhitespace(user_config: dict<any> = {})
  config = g:GetBetterWhitespaceLayerConfig(user_config)

  if g:ModuleIsDisabled(config, 'BetterWhitespace')
    return
  endif

  # 基础设置
  g:ApplyGlobalVars({
    better_whitespace_enabled: config.enabled,
    strip_whitespace_on_save: config.strip_on_save,
    better_whitespace_filetypes_blacklist: config.filetypes_blacklist,
    better_whitespace_color: config.color,
    current_line_whitespace_disabled_actively: config.current_line_disabled,
  })

  call g:ErrDebug('BetterWhitespace initialized')
enddef

# 健康检查
def g:BetterWhitespaceHealthCheck(): dict<any>
  return g:BuildManagedCommandModuleHealth('whitespace', 'BetterWhitespace', config, 'StripWhitespace', {
    strip_on_save: config.strip_on_save,
  })
enddef

# 获取配置
def g:GetBetterWhitespaceConfig(): dict<any>
  return config
enddef

# autoload 惰性入口（首次调用 mcge#layer#<id>#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('whitespace')
    return
  endif
  g:InitBetterWhitespace()
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
