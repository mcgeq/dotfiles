vim9script
# ============================================================================
# 配置数据: ui / Airline
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 Airline 状态栏与 tabline 扩展。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  theme: 'molokai',
  powerline_fonts: 1,
  tabline_enabled: true,
  tabline_left_sep: ' ',
  tabline_left_alt_sep: '|',
  tabline_formatter: 'unique_tail',
  tabline_buffer_nr_show: true,
  battery_enabled: true,
  # vista.vim 已迁 opt：启动时禁用其扩展，待 vista 加载后由 AfterLoad 启用
  vista_extension_enabled: false,
  whitespace_mixed_indent_always: false,
  left_sep: ' ',
  left_alt_sep: '|',
}

def g:GetAirlineLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfig(g:ResolveModuleConfig('airline', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
