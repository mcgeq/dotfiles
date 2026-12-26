vim9script
# ============================================================================
# 组件: User / Config
# 作者: mcge <mcgeq@outlook.com>
# 说明: 用户级配置覆盖契约；在 config/layers 与 autoload/mcge/layer 之前加载。
# ============================================================================

# 在此集中覆盖各层配置，无需修改共享的 config/layers/*.vim：
#
#   g:SetModuleOverrides({
#     appearance: {cmdheight: 1},
#     clap: {layout: {width: '90%', height: '60%'}},
#   })
#
# module_id 与 config/layers/<id>.vim 一一对应，也用于 g:MarkModuleLoaded()。

# 兼容旧入口：local/module_overrides.vim 若存在则在此转发加载。
const local_overrides = g:LOCAL_DIR .. '/module_overrides.vim'
if filereadable(local_overrides)
  execute 'source ' .. fnameescape(local_overrides)
endif

# vim: set ft=vim sw=2 ts=2 sts=2 et:
