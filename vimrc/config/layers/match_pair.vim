vim9script
# ============================================================================
# 配置数据: editor / Matchup
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 vim-matchup 匹配与文本对象行为。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  matchparen_offscreen: {'method': 'popup'},
  matchparen_highlight: 1,
  delim_noskips: 2,
  mappings_enabled: 1,
  text_obj_enabled: 1,
}

def g:GetMatchupLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfig(g:ResolveModuleConfig('match_pair', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
