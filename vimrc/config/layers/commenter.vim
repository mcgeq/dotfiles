vim9script
# ============================================================================
# 配置数据: editor / NERDCommenter
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 NERDCommenter 注释行为。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  create_default_mappings: 1,
  space_delims: 1,
  compact_sexy_coms: 1,
  default_align: "left",
  alt_delims_java: 1,
  custom_delimiters: { "c": { "left": "/**", "right": "*/" } },
  comment_empty_lines: 1,
  trim_trailing_whitespace: 1,
  toggle_check_all_lines: 1,
}

def g:GetNERDCommenterLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfigDeep(g:ResolveModuleConfigDeep('commenter', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
