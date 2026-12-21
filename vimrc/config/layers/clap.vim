vim9script
# ============================================================================
# 配置数据: navigation / Clap
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 Clap 搜索界面与 provider 行为。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  theme: 'material_design_dark',
  enable_icon: 1,
  layout: {
    relative: 'editor',
    width: '85%',
    height: '50%',
    row: '15%',
    col: '7%',
  },
  enable_background_shadow: 1,
  prompt_format: '%provider_id%>>',
  enable_indicator: 1,
  preview_size: 10,
  preview_direction: 'UD',
  grep_delay: 200,
  grep_blink: [2, 100],
  cache_directory: '~/.cache/clap',
  provider_history_size: 50,
  insert_mode_only: 0,
  force_python: 0,
}

def g:GetClapLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfigDeep(g:ResolveModuleConfigDeep('clap', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
