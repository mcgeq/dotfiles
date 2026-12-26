vim9script
# ============================================================================
# 层实现: editor / Gutentags
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 gutentags 自动生成 tags 行为。（入口 mcge#layer#tags#Init()，由 init.vim 预热）
# ============================================================================

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/tags.vim')
var config = g:GetGutentagsLayerConfig()

# 初始化 Gutentags
def g:InitGutentags(user_config: dict<any> = {})
  config = g:GetGutentagsLayerConfig(user_config)

  if g:ModuleIsDisabled(config, 'Gutentags')
    return
  endif

  # 设置缓存、生成行为和排除规则
  g:ApplyGlobalVars({
    gutentags_cache_dir: config.cache_dir,
    gutentags_project_root: config.project_root,
    gutentags_generate_on_new: config.generate_on_new,
    gutentags_generate_on_missing: config.generate_on_missing,
    gutentags_generate_on_save: config.generate_on_save,
    gutentags_generate_on_empty_buffer: config.generate_on_empty_buffer,
    gutentags_ctags_exclude: config.ctags_exclude,
    gutentags_ctags_autotag: config.ctags_autotag,
  })

  call g:ErrDebug('Gutentags initialized')
enddef

# 健康检查
def g:GutentagsHealthCheck(): dict<any>
  var cache_dir_exists = isdirectory(config.cache_dir)

  return g:BuildManagedCommandModuleHealth('tags', 'Gutentags', config, 'GutentagsCheckModules', {
    cache_dir: config.cache_dir,
    cache_dir_exists: cache_dir_exists,
    autotag_enabled: config.ctags_autotag,
  })
enddef

# 获取配置
def g:GetGutentagsConfig(): dict<any>
  return config
enddef

# autoload 惰性入口（首次调用 mcge#layer#<id>#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('tags')
    return
  endif
  g:InitGutentags()
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
