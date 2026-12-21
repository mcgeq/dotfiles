vim9script
# ============================================================================
# 配置数据: navigation / Vista
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 Vista 大纲视图和 ctags 集成。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  default_executive: 'coc',
  sidebar_width: 35,
  icon_indent: ["▸ ", ""],
  highlight_whole_line: 1,
  enable_icon: 1,
  cursor_delay: 200,
  floating_preview: 1,
  floating_border: 'rounded',
  focus_on_icons: 1,
  update_on_text_changed: 0,
  update_on_text_changed_delay: 500,
  echo_cursor: 1,
  close_on_jump: 0,
  stay_on_open: 0,
  sidebar_position: 'vertical topleft',
}

var icons = {
  'function': "\uf794",
  'variable': "\uf71b",
  'prototype': "\uf794",
  'macro': "\uf8a3",
  'class': "\uf0e8",
  'method': "\uf6a6",
  'struct': "\ufb44",
  'interface': "\ufa52",
  'enum': "\uf779",
  'field': "\uf93d",
  'constant': "\uf8ff",
  'module': "\uf668",
  'namespace': "\uf475",
  'package': "\ue612",
  'type': "\uf7fd",
  'typedef': "\uf7fd",
  'parameter': "\uf4a1",
  'default': "\uf29c",
}

def g:GetVistaLayerIcons(): dict<any>
  return deepcopy(icons)
enddef

def g:GetVistaLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfig(g:ResolveModuleConfig('vista', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
