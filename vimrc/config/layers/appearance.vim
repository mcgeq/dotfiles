vim9script
# ============================================================================
# 配置数据: ui / Appearance
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 GUI 外观选项和通用界面参数。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  gui_hide_toolbar: true,
  gui_hide_menubar: true,
  gui_hide_scrollbar: true,
  terminal_truecolor: true,
  cmdheight: 2,
  pum_height: 10,
  pum_blend: 10,
}

def g:GetAppearanceLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfig(g:ResolveModuleConfig('appearance', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
