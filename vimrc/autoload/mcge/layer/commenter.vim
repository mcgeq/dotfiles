vim9script
# ============================================================================
# 层实现: editor / NERDCommenter
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 NERDCommenter 注释行为。（入口 mcge#layer#commenter#Init()，由 init.vim 预热）
# ============================================================================

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/commenter.vim')
var config = g:GetNERDCommenterLayerConfig()

# 初始化 NERDCommenter
def g:InitNERDCommenter(user_config: dict<any> = {})
  config = g:GetNERDCommenterLayerConfig(user_config)

  if g:ModuleIsDisabled(config, 'NERDCommenter')
    return
  endif

  # 基础设置
  g:ApplyGlobalVars({
    NERDCreateDefaultMappings: config.create_default_mappings,
    NERDSpaceDelims: config.space_delims,
    NERDCompactSexyComs: config.compact_sexy_coms,
    NERDDefaultAlign: config.default_align,
    NERDAltDelims_java: config.alt_delims_java,
    NERDCustomDelimiters: config.custom_delimiters,
    NERDCommentEmptyLines: config.comment_empty_lines,
    NERDTrimTrailingWhitespace: config.trim_trailing_whitespace,
    NERDToggleCheckAllLines: config.toggle_check_all_lines,
  })

  call g:ErrDebug('NERDCommenter initialized')
enddef

# 健康检查
def g:NERDCommenterHealthCheck(): dict<any>
  return g:BuildManagedCommandModuleHealth('commenter', 'NERDCommenter', config, 'NERDCommenterToggle', {
    mappings_configured: config.create_default_mappings,
  })
enddef

# 获取配置
def g:GetNERDCommenterConfig(): dict<any>
  return config
enddef

# autoload 惰性入口（首次调用 mcge#layer#<id>#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('commenter')
    return
  endif
  g:InitNERDCommenter()
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
