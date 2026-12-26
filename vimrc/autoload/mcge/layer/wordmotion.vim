vim9script
# ============================================================================
# 层实现: editor / WordMotion
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 camelCase / snake_case 词跳转行为。（入口 mcge#layer#wordmotion#Init()，由 init.vim 预热）
# ============================================================================

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/wordmotion.vim')
var config = g:GetWordmotionLayerConfig()

def g:InitWordmotion(user_config: dict<any> = {})
  config = g:GetWordmotionLayerConfig(user_config)

  if g:ModuleIsDisabled(config, 'Wordmotion')
    return
  endif

  g:ApplyGlobalVars({
    'wordmotion_disable_default_mappings': !config.default_mappings,
  })

  call g:ErrDebug('Wordmotion initialized')
enddef

# 获取配置
def g:GetWordmotionConfig(): dict<any>
  return config
enddef

# autoload 惰性入口（首次调用 mcge#layer#wordmotion#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('wordmotion')
    return
  endif
  g:InitWordmotion()
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
