vim9script
# ============================================================================
# 组件: Core / Compat
# 作者: mcge <mcgeq@outlook.com>
# 说明: Vim 9.x 版本与特性门禁，供 config/native.vim 与后续模块查询。
# 注意: 本文件通过 source 加载，导出全局函数 g:*。
# ============================================================================

# ----------------------------------------------------------------------------
# 特性缓存
# ----------------------------------------------------------------------------

var feature_cache: dict<bool> = {}

def g:VimHas(feature: string): bool
  if !has_key(feature_cache, feature)
    feature_cache[feature] = has(feature) == 1
  endif
  return feature_cache[feature]
enddef

def g:VimHasOption(option: string): bool
  const key = '+opt:' .. option
  if !has_key(feature_cache, key)
    feature_cache[key] = exists('+' .. option) == 1
  endif
  return feature_cache[key]
enddef

def g:VimHasFunc(funcname: string): bool
  const key = '*fn:' .. funcname
  if !has_key(feature_cache, key)
    feature_cache[key] = exists('*' .. funcname) == 1
  endif
  return feature_cache[key]
enddef

# ----------------------------------------------------------------------------
# 补丁版本门禁
# ----------------------------------------------------------------------------

# 例: g:VimPatch(2) -> patch-9.2.0000+ ; g:VimPatch(1, 1627) -> patch-9.1.1627+
def g:VimPatch(minor: number, patch: number = 0): bool
  return has(printf('patch-9.%d.%04d', minor, patch)) == 1
enddef

# ----------------------------------------------------------------------------
# 原生能力汇总
# ----------------------------------------------------------------------------

def g:VimNativeFeatures(): dict<bool>
  return {
    popupwin: g:VimHas('popupwin'),
    textprop: g:VimHas('textprop'),
    image: g:VimHas('image'),
    termguicolors: g:VimHasOption('termguicolors'),
    smartcase: g:VimHasOption('smartcase'),
    undofile: g:VimHasOption('undofile'),
    wildtrigger: g:VimHasFunc('wildtrigger'),
    autocomplete: g:VimHasOption('autocomplete'),
    findfunc: g:VimHasOption('findfunc'),
    completeopt: g:VimHasOption('completeopt'),
    smoothscroll: g:VimHasOption('smoothscroll'),
    diffanchors: g:VimHasOption('diffanchors'),
  }
enddef

def g:VimNativeFeatureSummary(): string
  const features = g:VimNativeFeatures()
  var enabled: list<string> = []
  for [name, available] in items(features)
    if available
      add(enabled, name)
    endif
  endfor
  const hint = g:VimPatch(2) ? 'Vim 9.2+' : 'Vim 9.x'
  return $'{hint} | native: {join(sort(enabled), ", ")}'
enddef
