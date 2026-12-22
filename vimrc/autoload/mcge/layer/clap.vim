vim9script
# ============================================================================
# 层实现: navigation / Clap
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 Clap 搜索界面与 provider 行为。（入口 mcge#layer#clap#Init()，由 EnsurePlugin 按需触发）
# ============================================================================

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/clap.vim')
var config = g:GetClapLayerConfig()

# 初始化 Clap
def g:InitClap(user_config: dict<any> = {})
  config = g:GetClapLayerConfig(user_config)

  if g:ModuleIsDisabled(config, 'Clap')
    return
  endif

  # 外观、预览和性能
  g:ApplyGlobalVars({
    clap_theme: config.theme,
    clap_enable_icon: config.enable_icon,
    clap_layout: config.layout,
    clap_enable_background_shadow: config.enable_background_shadow,
    clap_prompt_format: config.prompt_format,
    clap_enable_indicator: config.enable_indicator,
    clap_preview_size: config.preview_size,
    clap_preview_direction: config.preview_direction,
    clap_provider_grep_delay: config.grep_delay,
    clap_provider_grep_blink: config.grep_blink,
    clap_cache_directory: expand(config.cache_directory),
    clap_provider_history_size: config.provider_history_size,
    clap_insert_mode_only: config.insert_mode_only,
    clap_force_python: config.force_python,
  })

  # 设置搜索工具
  ConfigureProviders()

  call g:ErrDebug('Clap initialized')
enddef

# 设置 Provider
def ConfigureProviders()
  # 使用 ripgrep 和 fd（性能最佳）
  if executable('rg')
    g:clap_provider_grep_executable = 'rg'
    g:clap_provider_grep_opts = '--vimgrep --smart-case --hidden'
  endif

  if executable('fd')
    g:clap_provider_files_executable = 'fd'
    g:clap_provider_files_opts = '--type f --hidden --follow --exclude .git --exclude node_modules'
  endif
enddef

# 健康检查
def g:ClapHealthCheck(): dict<any>
  var rg_available = executable('rg')
  var fd_available = executable('fd')
  var bin_suffix = has('win32') ? '.exe' : ''
  var clap_dir = g:mcge_customvimrcdir .. '/pack/mcge/opt/vim-clap'
  var maple_binary = ''
  var maple_candidates = [
    clap_dir .. '/target/release/maple' .. bin_suffix,
    clap_dir .. '/bin/maple' .. bin_suffix,
  ]
  for candidate in maple_candidates
    if executable(candidate)
      maple_binary = candidate
      break
    endif
  endfor
  var maple_available = maple_binary !=# '' || executable('maple')
  if maple_available && maple_binary ==# ''
    maple_binary = 'maple'
  endif

  return g:BuildManagedCommandModuleHealth('clap', 'Clap', config, 'Clap', {
    theme: config.theme,
    rg_available: rg_available,
    fd_available: fd_available,
    maple_available: maple_available,
    maple_binary: maple_binary,
  })
enddef

# 获取配置
def g:GetClapConfig(): dict<any>
  return config
enddef

# autoload 惰性入口（首次调用 mcge#layer#<id>#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('clap')
    return
  endif
  g:InitClap()
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
