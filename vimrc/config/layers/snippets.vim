vim9script
# ============================================================================
# 配置数据: editor / UltiSnips
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 UltiSnips 片段目录和触发键。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  snippet_directories: [
    'UltiSnips',
    'vim-snippets/snippets',
    g:mcge_customvimrcdir .. '/snippets',
  ],
  expand_trigger: '<tab>',
  list_trigger: '<c-tab>',
  jump_forward_trigger: '<c-b>',
  jump_backward_trigger: '<c-z>',
}

def g:GetUltiSnipsLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfig(g:ResolveModuleConfig('snippets', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
