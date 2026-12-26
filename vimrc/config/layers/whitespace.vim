vim9script
# ============================================================================
# 配置数据: editor / BetterWhitespace
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置空白字符高亮和保存清理行为。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  strip_on_save: 1,
  filetypes_blacklist: ['diff', 'gitcommit', 'markdown', 'xml', 'startify'],
  color: 'CursorColumn',
  current_line_disabled: 1,
}

def g:GetBetterWhitespaceLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfig(g:ResolveModuleConfig('whitespace', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
