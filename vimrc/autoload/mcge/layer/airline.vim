vim9script
# ============================================================================
# 层实现: ui / Airline
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 Airline 状态栏与 tabline 扩展。（入口 mcge#layer#airline#Init()，由 init.vim 预热）
# ============================================================================

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/airline.vim')
var config = g:GetAirlineLayerConfig()

# 初始化 Airline
def g:InitAirline(user_config: dict<any> = {})
  config = g:GetAirlineLayerConfig(user_config)

  if g:ModuleIsDisabled(config, 'Airline')
    return
  endif

  # 主题、扩展和分隔符
  g:ApplyGlobalVars({
    airline_theme: config.theme,
    airline_powerline_fonts: config.powerline_fonts,
    'airline#extensions#tabline#enabled': config.tabline_enabled,
    'airline#extensions#tabline#left_sep': config.tabline_left_sep,
    'airline#extensions#tabline#left_alt_sep': config.tabline_left_alt_sep,
    'airline#extensions#tabline#formatter': config.tabline_formatter,
    'airline#extensions#tabline#buffer_nr_show': config.tabline_buffer_nr_show,
    'airline#extensions#battery#enabled': config.battery_enabled,
    'airline#extensions#vista#enabled': config.vista_extension_enabled,
    'airline#extensions#whitespace#mixed_indent_always': config.whitespace_mixed_indent_always,
    airline_left_sep: config.left_sep,
    airline_left_alt_sep: config.left_alt_sep,
  })

  call g:ErrDebug('Airline initialized')
enddef

# 健康检查
def g:AirlineHealthCheck(): dict<any>
  return g:BuildManagedCommandModuleHealth('airline', 'Airline', config, 'AirlineTheme', {
    theme: config.theme,
    tabline_enabled: config.tabline_enabled,
    powerline_fonts: config.powerline_fonts,
  })
enddef

# 获取配置
def g:GetAirlineConfig(): dict<any>
  return config
enddef

# autoload 惰性入口（首次调用 mcge#layer#<id>#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('airline')
    return
  endif
  g:InitAirline()
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
