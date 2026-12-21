vim9script
# ============================================================================
# 层实现: editor / VisualMulti
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 vim-visual-multi 多光标编辑行为。（入口 mcge#layer#multi_cursor#Init()，由 init.vim 预热）
# ============================================================================

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/multi_cursor.vim')
var config = g:GetVisualMultiLayerConfig()

# 初始化 Visual Multi
def g:InitVisualMulti(user_config: dict<any> = {})
  config = g:GetVisualMultiLayerConfig(user_config)

  if g:ModuleIsDisabled(config, 'VisualMulti')
    return
  endif

  # 设置配置
  g:ApplyGlobalVars({
    VM_highlight_matches: config.highlight_matches,
    VM_show_warnings: config.show_warnings,
    VM_set_statusline: config.set_statusline,
    VM_silent_exit: config.silent_exit,
    VM_skip_shorter_lines: config.skip_shorter_lines,
    VM_live_editing: config.live_editing,
    VM_reselect_first: config.reselect_first,
    VM_mouse_mappings: config.mouse_mappings,
  })

  call g:ErrDebug('VisualMulti initialized')
enddef

# 健康检查
def g:VisualMultiHealthCheck(): dict<any>
  return g:BuildManagedCommandModuleHealth('multi_cursor', 'VisualMulti', config, 'VMSelectCursors', {
    mouse_mappings: config.mouse_mappings,
  })
enddef

# 获取配置
def g:GetVisualMultiConfig(): dict<any>
  return config
enddef

# autoload 惰性入口（首次调用 mcge#layer#<id>#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('multi_cursor')
    return
  endif
  g:InitVisualMulti()
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
