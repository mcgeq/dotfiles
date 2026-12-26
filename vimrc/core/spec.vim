vim9script
# ============================================================================
# 组件: Core / Spec
# 作者: mcge <mcgeq@outlook.com>
# 说明: 插件 spec 解析、深合并与 feature gate（数据源 config/plugins.vim）。
# 约定: 原始数据由 g:GetPluginSpecs()/g:GetPluginSpec(name) 提供；
#       用户覆盖通过 g:SetPluginOverride() 或 g:mcge_plugin_overrides 注入。
# ============================================================================

var specs_loaded = false

def EnsurePluginSpecsLoaded()
  if specs_loaded
    return
  endif
  if !exists('*g:GetPluginSpecs')
    g:LoadFile(g:CONFIG_DIR .. '/plugins.vim')
  endif
  specs_loaded = true
enddef

def PluginSpecOverrides(): dict<any>
  const overrides = get(g:, 'mcge_plugin_overrides', {})
  return type(overrides) == v:t_dict ? overrides : {}
enddef

# 解析单个插件 spec：基础数据 + 用户深合并覆盖（返回副本，不污染原始表）
def g:ResolvePluginSpec(name: string): dict<any>
  EnsurePluginSpecsLoaded()
  const base = g:GetPluginSpec(name)
  if empty(base)
    return {}
  endif
  const overrides = PluginSpecOverrides()
  if has_key(overrides, name) && type(overrides[name]) == v:t_dict
    return g:MergeModuleConfigDeep(base, overrides[name])
  endif
  return base
enddef

# feature gate：enabled 为假或 feature 在 g:FEATURES 中为假时停用
def g:PluginSpecEnabled(spec: dict<any>): bool
  if !get(spec, 'enabled', true)
    return false
  endif
  const feature = get(spec, 'feature', '')
  if !empty(feature)
    return get(get(g:, 'FEATURES', {}), feature, false)
  endif
  return true
enddef

def g:SetPluginOverride(name: string, override: dict<any>)
  var store: dict<any> = get(g:, 'mcge_plugin_overrides', {})
  if type(store) != v:t_dict
    store = {}
  endif
  const current = get(store, name, {})
  const base = type(current) == v:t_dict ? deepcopy(current) : {}
  store[name] = g:MergeModuleConfigDeep(base, override)
  g:mcge_plugin_overrides = store
enddef

def g:GetResolvedPluginSpecs(): list<dict<any>>
  EnsurePluginSpecsLoaded()
  return mapnew(g:GetPluginSpecs(), (_, spec) => g:ResolvePluginSpec(spec.name))
enddef

def g:GetEnabledPluginSpecs(): list<dict<any>>
  return filter(g:GetResolvedPluginSpecs(), (_, spec) => g:PluginSpecEnabled(spec))
enddef

# 供映射 rhs / runner 调用的全局入口；实际逻辑在 autoload/mcge/trigger.vim，
# 首次调用 mcge#trigger#EnsurePlugin() 时才 source。
def g:EnsurePlugin(name: string, module_id: string = '', after: string = ''): bool
  return mcge#trigger#EnsurePlugin(name, module_id, after)
enddef

# 为 start: false 且声明 on_cmd 的插件注册延迟命令桩；
# 首次调用命令时先 EnsurePlugin（配置层 → packadd → after），再分派真实命令。
def g:RegisterLazyPluginCommands()
  for spec in g:GetResolvedPluginSpecs()
    if get(spec, 'start', true) || !g:PluginSpecEnabled(spec)
      continue
    endif
    const plugin_name = spec.name
    for command_name in get(spec, 'on_cmd', [])
      if exists(':' .. command_name) > 0
        continue
      endif
      execute $'command! -nargs=* -bang -bar -range {command_name} call g:DispatchLazyPluginCommand({string(plugin_name)}, {string(command_name)}, <q-args>, <bang>0, <line1>, <line2>, <range>)'
    endfor
  endfor
enddef

def g:DispatchLazyPluginCommand(
  plugin_name: string,
  command_name: string,
  qargs: string,
  bang: bool,
  line1: number,
  line2: number,
  range_count: number,
)
  if !g:EnsurePlugin(plugin_name)
    return
  endif

  var invocation = command_name
  if bang
    invocation ..= '!'
  endif
  if range_count > 0
    invocation = $':{line1},{line2}' .. invocation
  endif
  if !empty(qargs)
    invocation ..= ' ' .. qargs
  endif
  execute invocation
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
