vim9script
# ============================================================================
# 配置数据: editor / Gutentags
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 gutentags 自动生成 tags 行为。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  cache_dir: g:mcge_customvimrcdir .. '/cache/tags',
  project_root: ['.git', '.hg', '.svn', 'CMakeLists.txt', 'Makefile', 'package.json'],
  generate_on_new: 1,
  generate_on_missing: 1,
  generate_on_save: 1,
  generate_on_empty_buffer: 0,
  ctags_exclude: ['*.txt', '*.md', '*.json', '*.yaml', '*.toml', '*/tmp/*', '*/node_modules/*', '*/.git/*'],
  ctags_autotag: 1,
}

def g:GetGutentagsLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfig(g:ResolveModuleConfig('tags', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
