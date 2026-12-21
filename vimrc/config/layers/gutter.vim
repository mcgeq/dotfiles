vim9script
# ============================================================================
# 配置数据: git / GitGutter
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 GitGutter 符号和预览行为。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  signs: {
    added: '│',
    modified: '┌',
    removed: '╵',
    removed_first: '█',
    modified_removed: '╜',
  },
  async: true,
  summary: true,
  override_highlight: false,
  sign_column_always: true,
  preview_floating: true,
}

def g:GetGitGutterLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfigDeep(g:ResolveModuleConfigDeep('gutter', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
