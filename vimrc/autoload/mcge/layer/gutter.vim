vim9script
# ============================================================================
# 层实现: git / GitGutter
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 GitGutter 符号和预览行为。（入口 mcge#layer#gutter#Init()，由 init.vim 预热）
# ============================================================================

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/gutter.vim')
var config = g:GetGitGutterLayerConfig()

# 初始化 Git Gutter
def g:InitGitGutter(user_config: dict<any> = {})
  config = g:GetGitGutterLayerConfig(user_config)

  if g:ModuleIsDisabled(config, 'Git Gutter')
    return
  endif

  # 基础设置和符号
  g:ApplyGlobalVars({
    gitgutter_enabled: 1,
    gitgutter_async: config.async,
    gitgutter_summary: config.summary,
    gitgutter_override_highlight: config.override_highlight,
    gitgutter_sign_column_always: config.sign_column_always,
    gitgutter_preview_win_floating: config.preview_floating,
    gitgutter_sign_added: config.signs.added,
    gitgutter_sign_modified: config.signs.modified,
    gitgutter_sign_removed: config.signs.removed,
    gitgutter_sign_removed_first_line: config.signs.removed_first,
    gitgutter_sign_modified_removed: config.signs.modified_removed,
  })

  call g:ErrDebug('Git Gutter initialized')
enddef

# 健康检查
def g:GitGutterHealthCheck(): dict<any>
  return g:BuildManagedModuleHealth('gutter', 'Git Gutter', config, {
    available: exists('g:gitgutter_enabled'),
    signs_configured: true,
  })
enddef

# 获取配置
def g:GetGitGutterConfig(): dict<any>
  return config
enddef

# autoload 惰性入口（首次调用 mcge#layer#<id>#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('gutter')
    return
  endif
  g:InitGitGutter()
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
