vim9script
# ============================================================================
# 组件: Autoload / Trigger
# 作者: mcge <mcgeq@outlook.com>
# 说明: 插件按需加载触发器，保证「先配置层，后 packadd，再补偿 after」。
# 入口: mcge#trigger#EnsurePlugin() / mcge#trigger#LoadLayer() / mcge#trigger#EnsureCocExt()
# ============================================================================

var ensured_plugins: dict<bool> = {}

# ----------------------------------------------------------------------------
# 内部辅助
# ----------------------------------------------------------------------------

def NormalizeDir(path: string): string
  return substitute(fnamemodify(path, ':p'), '\\', '/', 'g')
enddef

def RuntimepathContains(dir: string): bool
  const target = NormalizeDir(dir)
  for entry in split(&runtimepath, ',')
    if empty(entry)
      continue
    endif
    if NormalizeDir(entry) ==# target
      return true
    endif
  endfor
  return false
enddef

# start/ 插件在启动时已进入 runtimepath；opt/ 插件 packadd 后才进入
def IsPluginInRuntimepath(name: string): bool
  const root = g:mcge_customvimrcdir
  for base in ['/pack/mcge/start/', '/pack/mcge/opt/']
    if RuntimepathContains(root .. base .. name)
      return true
    endif
  endfor
  return false
enddef

# 从注册的入口函数名提取 module_id，如 mcge#layer#clap#Init -> clap
def ModuleIdFromConfig(config_func: string): string
  const prefix = 'mcge#layer#'
  const suffix = '#Init'
  if stridx(config_func, prefix) != 0
    return ''
  endif
  if len(config_func) <= len(prefix) + len(suffix)
    return ''
  endif
  if strpart(config_func, len(config_func) - len(suffix)) !=# suffix
    return ''
  endif
  return strpart(config_func, len(prefix), len(config_func) - len(prefix) - len(suffix))
enddef

# ----------------------------------------------------------------------------
# 公共触发器
# ----------------------------------------------------------------------------

# 加载单个配置层实现；已加载则幂等返回
export def LoadLayer(module_id: string): bool
  if empty(module_id)
    return false
  endif
  if g:IsModuleLoaded(module_id)
    return true
  endif

  const layer_file = g:AUTOLOAD_LAYERS_DIR .. '/' .. module_id .. '.vim'
  if !filereadable(layer_file)
    g:ErrWarn($'Layer not found: {module_id}')
    return false
  endif

  return g:LoadFile(layer_file, module_id, $'mcge#layer#{module_id}#Init')
enddef

# 确保插件可用：解析/配置 →（必要时）packadd → after 补偿，全程幂等
export def EnsurePlugin(name: string, module_id: string = '', after: string = ''): bool
  if empty(name)
    return false
  endif
  if get(ensured_plugins, name, false) && IsPluginInRuntimepath(name)
    return true
  endif

  const spec = g:ResolvePluginSpec(name)
  if !empty(spec) && !g:PluginSpecEnabled(spec)
    g:ErrDebug($'Plugin disabled by feature gate: {name}')
    return false
  endif

  var target_layer = module_id
  var hook = after
  if target_layer ==# '' && !empty(spec)
    target_layer = ModuleIdFromConfig(get(spec, 'config', ''))
  endif
  if hook ==# '' && !empty(spec)
    hook = get(spec, 'after', '')
  endif

  if target_layer !=# '' && !LoadLayer(target_layer)
    g:ErrWarn($'Plugin {name} layer failed: {target_layer}')
    return false
  endif

  if !IsPluginInRuntimepath(name)
    try
      execute 'packadd ' .. fnameescape(name)
    catch
      g:ErrError($'Failed to packadd {name}: {v:exception}')
      return false
    endtry

    if !IsPluginInRuntimepath(name)
      g:ErrError($'Plugin not available: {name}')
      return false
    endif
  endif

  if hook !=# ''
    try
      call(hook, [])
    catch
      g:ErrWarn($'Plugin {name} after hook failed ({hook}): {v:exception}')
    endtry
  endif

  ensured_plugins[name] = true
  return true
enddef

# 确保单个 CoC 扩展已安装（已装直接通过；否则调用 :CocInstall）
export def EnsureCocExt(id: string): bool
  if empty(id)
    return false
  endif

  if g:IsModuleLoaded('coc') || LoadLayer('coc')
    if g:FunctionExists('g:CocExtensionInstalled') && g:CocExtensionInstalled(id)
      return true
    endif
  endif

  if !g:CommandExists('CocInstall')
    g:ErrWarn($'CoC not ready; cannot ensure extension: {id}')
    return false
  endif

  execute 'CocInstall ' .. id
  return true
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
