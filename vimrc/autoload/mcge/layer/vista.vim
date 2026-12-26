vim9script
# ============================================================================
# 层实现: navigation / Vista
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 Vista 大纲视图和 ctags 集成。（入口 mcge#layer#vista#Init()，由 EnsurePlugin 按需触发）
# ============================================================================

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/vista.vim')
var config = g:GetVistaLayerConfig()
var icons = g:GetVistaLayerIcons()

# 初始化 Vista
def g:InitVista(user_config: dict<any> = {})
  config = g:GetVistaLayerConfig(user_config)

  if g:ModuleIsDisabled(config, 'Vista')
    return
  endif

  # Executive 配置
  config.default_executive = get(g:, 'mcge_custom_vista_executive', config.default_executive)
  g:ApplyGlobalVars({
    vista_default_executive: config.default_executive,
    vista_executive_for: {
      'vim': 'ctags',
      'python': 'coc',
      'javascript': 'coc',
      'typescript': 'coc',
      'rust': 'coc',
      'go': 'coc',
      'c': 'coc',
      'cpp': 'coc',
      'java': 'coc',
    },
    vista_sidebar_width: config.sidebar_width,
    vista_icon_indent: config.icon_indent,
    vista_highlight_whole_line: config.highlight_whole_line,
    'vista#renderer#enable_icon': config.enable_icon,
    vista_cursor_delay: config.cursor_delay,
    vista_floating_preview: config.floating_preview,
    vista_floating_border: config.floating_border,
    vista_focus_on_icons: config.focus_on_icons,
    vista_update_on_text_changed: config.update_on_text_changed,
    vista_update_on_text_changed_delay: config.update_on_text_changed_delay,
    vista_echo_cursor: config.echo_cursor,
    vista_close_on_jump: config.close_on_jump,
    vista_stay_on_open: config.stay_on_open,
    vista_sidebar_position: config.sidebar_position,
    'vista#renderer#icons': icons,
  })

  # Ctags 配置
  ConfigureCtags()

  call g:ErrDebug('Vista initialized')
enddef

# 设置 Ctags
def ConfigureCtags()
  if executable('ctags')
    g:vista_ctags_cmd = {
      'haskell': 'hasktags -x -o - -c',
    }
    g:vista_ctags_options = '--fields=+niazS --extras=+q'
    g:vista_ctags_project_opts = '--recurse'
  endif
enddef

# 健康检查
def g:VistaHealthCheck(): dict<any>
  var ctags_available = executable('ctags')
  var coc_available = exists('*CocAction')

  return g:BuildManagedCommandModuleHealth('vista', 'Vista', config, 'Vista', {
    default_executive: config.default_executive,
    ctags_available: ctags_available,
    coc_available: coc_available,
    icons_configured: true,
  })
enddef

# 获取配置
def g:GetVistaConfig(): dict<any>
  return config
enddef

# packadd 后补偿：重新启用并初始化 airline 的 vista 扩展
# （启动时 g:loaded_vista 不存在且 Vim 命令桩使 exists(':Vista') 为真，
#   airline 会提前调用未定义的 init，故 airline 层初始禁用该扩展）
export def AfterLoad()
  g:airline#extensions#vista#enabled = 1
  if exists('g:loaded_airline')
    try
      call airline#extensions#vista#init({})
    catch
      g:ErrWarn($'airline vista extension init failed: {v:exception}')
    endtry
  endif
enddef

# autoload 惰性入口（首次调用 mcge#layer#<id>#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('vista')
    return
  endif
  g:InitVista()
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
