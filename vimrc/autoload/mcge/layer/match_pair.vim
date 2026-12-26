vim9script
# ============================================================================
# 层实现: editor / Matchup
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 vim-matchup 匹配与文本对象行为。（入口 mcge#layer#match_pair#Init()，由 init.vim 预热）
# ============================================================================

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/match_pair.vim')
var config = g:GetMatchupLayerConfig()

# 初始化 Matchup
def g:InitMatchup(user_config: dict<any> = {})
  config = g:GetMatchupLayerConfig(user_config)

  if g:ModuleIsDisabled(config, 'Matchup')
    return
  endif

  # 基础设置
  g:ApplyGlobalVars({
    matchup_enabled: config.enabled,
    matchup_matchparen_offscreen: config.matchparen_offscreen,
    matchup_matchparen_highlight: config.matchparen_highlight,
    matchup_delim_noskips: config.delim_noskips,
    matchup_mappings_enabled: config.mappings_enabled,
    matchup_text_obj_enabled: config.text_obj_enabled,
  })

  call g:ErrDebug('Matchup initialized')
enddef

# 健康检查
def g:MatchupHealthCheck(): dict<any>
  return g:BuildManagedCommandModuleHealth('match_pair', 'Matchup', config, 'MatchupInfo', {
    popup_supported: has('popup'),
  })
enddef

# 获取配置
def g:GetMatchupConfig(): dict<any>
  return config
enddef

# autoload 惰性入口（首次调用 mcge#layer#<id>#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('match_pair')
    return
  endif
  g:InitMatchup()
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
