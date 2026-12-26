vim9script
# ============================================================================
# 配置数据: ui / Colorscheme
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置主题、背景和相关高亮样式。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  scheme: 'molokai',
  background: 'dark',
  enable_italic: false,
  transparent: false,
}

def g:GetColorschemeLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfig(g:ResolveModuleConfig('colorscheme', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
