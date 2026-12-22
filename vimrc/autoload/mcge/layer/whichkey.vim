vim9script
# ============================================================================
# 层实现: ui / WhichKey
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 WhichKey 弹窗和快捷键注册行为。（入口 mcge#layer#whichkey#Init()，由 init.vim 预热）
# ============================================================================

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/whichkey.vim')
var config = g:GetWhichKeyLayerConfig()

def g:RefreshWhichKeyMaps()
  if g:ModuleIsDisabled(config, 'WhichKey')
    return
  endif

  g:which_key_map = ReadWhichKeyMap('n')
  g:which_key_map_visual = ReadWhichKeyMap('v')

  if !g:FunctionExists('which_key#register')
    return
  endif

  call('which_key#register', [config.trigger, 'g:which_key_map', 'n'])
  call('which_key#register', [config.visual_trigger, 'g:which_key_map_visual', 'v'])
enddef

def g:ApplyWhichKeyWindowOptions()
  &laststatus = config.popup_laststatus
  set noshowmode
  set noruler
enddef

def g:MaybeRestoreWhichKeyWindowOptions(bufref: any)
  const bufnr = type(bufref) == v:t_number ? bufref : str2nr(string(bufref))
  if bufnr <= 0 || getbufvar(bufnr, '&filetype') !=# 'which_key'
    return
  endif

  &laststatus = config.restore_laststatus
  set showmode
  set ruler
enddef

def ReadWhichKeyMap(mode: string): dict<any>
  if exists('*g:GetWhichKeyMap')
    const prefix = mode ==# 'v' ? config.visual_trigger : config.trigger
    return g:GetWhichKeyMap(prefix, mode)
  endif

  return {}
enddef

def RegisterWhichKeyAutocmds()
  augroup mcge_whichkey
    autocmd!
    autocmd User McgeConfigLoaded call g:RefreshWhichKeyMaps()
    autocmd FileType which_key call g:ApplyWhichKeyWindowOptions()
    autocmd BufLeave * call g:MaybeRestoreWhichKeyWindowOptions(expand('<abuf>'))
  augroup END
enddef

def ApplyWhichKeyFloatingOptions()
  if !g:VimHasFunc('popup_create')
    return
  endif
  g:which_key_use_floating_win = 1
  # 直接透传给 popup_create()：vim-which-key 的 s:apply_custom_floating_opts()
  g:which_key_floating_opts_explicit = {
    border: config.floating_border,
    borderchars: config.floating_borderchars,
    borderhighlight: ['WhichKeyBorder'],
    title: config.floating_title,
    highlights: config.floating_highlights,
    padding: config.floating_padding,
    zindex: config.floating_zindex,
  }
enddef

def ApplyWhichKeyHighlights()
  # 跟随主题：浮层背景与 Pmenu 一致（方案 A 已做主题化），边框/标题用注释与强调色
  hi! link WhichKeyFloating Pmenu
  hi! link WhichKeyBorder Comment
  hi! link WhichKeyTitle Type
  hi! link WhichKey Function
  hi! link WhichKeySeperator Comment
  hi! link WhichKeyGroup Keyword
  hi! link WhichKeyDesc Identifier
enddef

def g:InitWhichKey(user_config: dict<any> = {})
  config = g:GetWhichKeyLayerConfig(user_config)

  if g:ModuleIsDisabled(config, 'WhichKey')
    return
  endif

  g:RefreshWhichKeyMaps()
  RegisterWhichKeyAutocmds()
  ApplyWhichKeyFloatingOptions()
  ApplyWhichKeyHighlights()
enddef

def g:WhichKeyHealthCheck(): dict<any>
  return g:BuildManagedFunctionModuleHealth('whichkey', 'WhichKey', config, 'which_key#register', {
    trigger: config.trigger,
    visual_trigger: config.visual_trigger,
    registry_available: exists('*g:GetWhichKeyMap'),
  })
enddef

def g:GetWhichKeyConfig(): dict<any>
  return config
enddef

# autoload 惰性入口（首次调用 mcge#layer#whichkey#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('whichkey')
    return
  endif
  g:InitWhichKey()
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
