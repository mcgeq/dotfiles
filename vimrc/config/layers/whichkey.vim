vim9script
# ============================================================================
# 配置数据: ui / WhichKey
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 WhichKey 弹窗和快捷键注册行为。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  trigger: '<Space>',
  visual_trigger: '<Space>',
  popup_laststatus: 0,
  restore_laststatus: 2,
  floating_border: [1, 1, 1, 1],
  floating_borderchars: ['─', '│', '─', '│', '╭', '╮', '╯', '╰'],
  floating_title: ' Which-Key ',
  floating_highlights: 'Title:WhichKeyTitle',
  floating_padding: [0, 1, 0, 1],
  floating_zindex: 200,
}

def g:GetWhichKeyLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfig(g:ResolveModuleConfig('whichkey', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
