vim9script
# ============================================================================
# 层实现: ui / Colorscheme
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置主题、背景和相关高亮样式。（入口 mcge#layer#colorscheme#Init()，由 init.vim 预热）
# ============================================================================

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/colorscheme.vim')
var config = g:GetColorschemeLayerConfig()

def ApplyHighlight(group: string, specs: list<string>)
  execute 'highlight ' .. group .. ' ' .. join(specs, ' ')
enddef

def g:ApplyColorschemeExtras()
  if config.transparent
    highlight Normal guibg=NONE ctermbg=NONE
    highlight NonText guibg=NONE ctermbg=NONE
    highlight LineNr guibg=NONE ctermbg=NONE
    highlight SignColumn guibg=NONE ctermbg=NONE
  endif

  g:ApplyPmenuHighlights()
  ApplyClapHighlights()
enddef

# 初始化配色方案
def g:InitColorscheme(user_config: dict<any> = {}, reuse_runtime: bool = false)
  if !reuse_runtime
    config = g:GetColorschemeLayerConfig(user_config)
  endif

  if g:ModuleIsDisabled(config, 'Colorscheme')
    return
  endif

  # 设置背景
  &background = config.background

  # Molokai 特定设置
  if config.scheme == 'molokai'
    g:molokai_original = 1
  endif

  # Gruvbox 特定设置
  if config.scheme == 'gruvbox'
    g:gruvbox_italic = config.enable_italic ? 1 : 0
  endif

  # 应用配色方案
  try
    execute 'colorscheme ' .. fnameescape(config.scheme)
  catch
    call g:ErrWarn($'配色方案 {config.scheme} 未找到，使用默认方案')
    try
      colorscheme desert
    catch
      call g:ErrError('无法加载任何配色方案')
    endtry
  endtry

  g:ApplyColorschemeExtras()
enddef

# ----------------------------------------------------------------------------
# 原生补全浮层（Pmenu / WildMenu）：跟随当前主题色，消除纯黑底
# ----------------------------------------------------------------------------

def HighlightAttr(group: string, part: string): string
  const id = hlID(group)
  return id > 0 ? synIDattr(id, part .. '#') : ''
enddef

def ResolveAttr(...groups: list<string>): string
  for group in groups
    const value = HighlightAttr(group, 'fg')
    if value !=# ''
      return value
    endif
  endfor
  return ''
enddef

def IsHexColor(color: string): bool
  return color =~# '^#[0-9A-Fa-f]\{6}$'
enddef

def IsCtermColor(color: string): bool
  return color =~# '^[0-9]\{1,3}$'
enddef

def AddColorSpecs(specs: list<string>, prefix: string, color: string)
  if IsHexColor(color)
    add(specs, 'gui' .. prefix .. '=' .. color)
  elseif IsCtermColor(color)
    add(specs, 'cterm' .. prefix .. '=' .. color)
  endif
enddef

def ApplyHighlightSpecs(group: string, fg: string, bg: string, bold: bool = false)
  var specs: list<string> = []
  AddColorSpecs(specs, 'fg', fg)
  AddColorSpecs(specs, 'bg', bg)
  if bold
    add(specs, 'gui=bold')
    add(specs, 'cterm=bold')
  endif
  if empty(specs)
    return
  endif
  # 先清除旧属性，避免切换 colorscheme 或 gui/cterm 模式时残留上一套颜色
  execute 'highlight ' .. group .. ' NONE'
  execute 'highlight ' .. group .. ' ' .. join(specs, ' ')
enddef

def FallbackPalette(): dict<string>
  if &background ==# 'light'
    return {
      fg: '#24292F', surface: '#F0F2F5', select: '#DDE3EA',
      accent: '#0969DA', muted: '#6E7781',
      cterm_fg: '238', cterm_surface: '255', cterm_select: '254',
      cterm_accent: '33', cterm_muted: '243',
    }
  endif
  return {
    fg: '#F8F8F2', surface: '#3E3D32', select: '#403D3D',
    accent: '#66D9EF', muted: '#75715E',
    cterm_fg: '252', cterm_surface: '235', cterm_select: '237',
    cterm_accent: '81', cterm_muted: '241',
  }
enddef

def PaletteValue(primary: string, secondary: string, hex_fallback: string, cterm_fallback: string): string
  const value = primary !=# '' ? primary : secondary
  if value !=# ''
    return value
  endif
  return str2nr(string(&t_Co)) > 2 ? cterm_fallback : hex_fallback
enddef

def g:ApplyPmenuHighlights()
  const pal = FallbackPalette()
  const fg = PaletteValue(HighlightAttr('Normal', 'fg'), '', pal.fg, pal.cterm_fg)
  const surface = PaletteValue(HighlightAttr('CursorLine', 'bg'),
    HighlightAttr('Visual', 'bg'), pal.surface, pal.cterm_surface)
  const select = PaletteValue(HighlightAttr('Visual', 'bg'),
    HighlightAttr('CursorLine', 'bg'), pal.select, pal.cterm_select)
  const accent = PaletteValue(ResolveAttr('Type', 'Identifier', 'String'),
    '', pal.accent, pal.cterm_accent)
  const muted = PaletteValue(HighlightAttr('Comment', 'fg'), '', pal.muted, pal.cterm_muted)

  ApplyHighlightSpecs('Pmenu', fg, surface)
  ApplyHighlightSpecs('PmenuSel', accent, select, true)
  ApplyHighlightSpecs('PmenuKind', muted, surface)
  ApplyHighlightSpecs('PmenuExtra', muted, surface)
  ApplyHighlightSpecs('PmenuKindSel', muted, select)
  ApplyHighlightSpecs('PmenuExtraSel', muted, select)
  ApplyHighlightSpecs('PmenuSbar', '', select)
  ApplyHighlightSpecs('PmenuThumb', accent, '')
  ApplyHighlightSpecs('WildMenu', fg, surface)
enddef

# 手动切换 colorscheme 时同步刷新浮层配色
augroup mcge_pmenu_highlights
  autocmd!
  autocmd ColorScheme * call g:ApplyPmenuHighlights()
augroup END

# Clap 自定义高亮配置
def ApplyClapHighlights()
  # 输入框样式
  ApplyHighlight('ClapInput', ['guifg=#C0CAF5', 'ctermfg=153', 'guibg=#1f2335', 'ctermbg=235', 'gui=bold', 'cterm=bold'])
  ApplyHighlight('ClapSpinner', ['guifg=#7dcfff', 'ctermfg=117', 'gui=bold', 'cterm=bold'])
  ApplyHighlight('ClapSearchText', ['guifg=#ff9e64', 'ctermfg=215', 'gui=bold', 'cterm=bold'])

  # 显示区域
  ApplyHighlight('ClapDisplay', ['guibg=#1a1b26', 'ctermbg=234'])
  ApplyHighlight('ClapPreview', ['guibg=#24283b', 'ctermbg=236'])

  # 匹配高亮
  ApplyHighlight('ClapMatches', ['guifg=#ff9e64', 'ctermfg=215', 'gui=bold,underline', 'cterm=bold,underline'])
  ApplyHighlight('ClapNoMatchesFound', ['guifg=#f7768e', 'ctermfg=210', 'gui=bold', 'cterm=bold'])

  # 选中项
  ApplyHighlight('ClapSelected', ['guifg=#7dcfff', 'ctermfg=117', 'guibg=#283457', 'ctermbg=24', 'gui=bold', 'cterm=bold'])
  ApplyHighlight('ClapCurrentSelection', ['guifg=#7dcfff', 'ctermfg=117', 'guibg=#364A82', 'ctermbg=60', 'gui=bold', 'cterm=bold'])

  # 分隔符和边框
  ApplyHighlight('ClapSeparator', ['guifg=#565f89', 'ctermfg=60'])
  ApplyHighlight('ClapBorder', ['guifg=#565f89', 'ctermfg=60'])

  # Provider 相关
  ApplyHighlight('ClapProviderColon', ['guifg=#9d7cd8', 'ctermfg=140'])
  ApplyHighlight('ClapProviderAbout', ['guifg=#9ece6a', 'ctermfg=114'])
enddef

# 切换背景色
def g:ToggleBackground()
  if &background == 'dark'
    set background=light
  else
    set background=dark
  endif
enddef

# 切换透明度
def g:ToggleTransparency()
  config.transparent = !config.transparent
  call g:InitColorscheme({}, true)
enddef

# 获取当前配置
def g:GetColorschemeConfig(): dict<any>
  return config
enddef

def g:ColorschemeHealthCheck(): dict<any>
  return g:BuildManagedModuleHealth('colorscheme', 'Colorscheme', config, {
    scheme: config.scheme,
    background: config.background,
    transparent: config.transparent,
    active_scheme: exists('g:colors_name') ? g:colors_name : '',
  })
enddef

# 命令定义
command! ToggleBackground call g:ToggleBackground()
command! ToggleTransparency call g:ToggleTransparency()

# autoload 惰性入口（首次调用 mcge#layer#colorscheme#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('colorscheme')
    return
  endif
  g:InitColorscheme()
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
