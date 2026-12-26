vim9script
# ============================================================================
# 配置数据: terminal / Floaterm
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 Floaterm 浮动终端行为。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  shell: g:mcge_custom_shell,
  width: 0.8,
  height: 0.8,
  title: 'Floaterm',
  position: 'center',
  autofocus: 1,
  autoinsert: 1,
}

def g:GetFloatermLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfig(g:ResolveModuleConfig('floaterm', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
