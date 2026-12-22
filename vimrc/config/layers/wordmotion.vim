vim9script
# ============================================================================
# 配置数据: editor / WordMotion
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 camelCase / snake_case 词跳转行为。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  default_mappings: true,
}

def g:GetWordmotionLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfig(g:ResolveModuleConfig('wordmotion', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
