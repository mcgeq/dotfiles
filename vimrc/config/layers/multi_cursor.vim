vim9script
# ============================================================================
# 配置数据: editor / VisualMulti
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 vim-visual-multi 多光标编辑行为。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  highlight_matches: 'underline',
  show_warnings: 1,
  set_statusline: 1,
  silent_exit: 1,
  skip_shorter_lines: 1,
  live_editing: 1,
  reselect_first: 0,
  mouse_mappings: 1,
}

def g:GetVisualMultiLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfig(g:ResolveModuleConfig('multi_cursor', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
