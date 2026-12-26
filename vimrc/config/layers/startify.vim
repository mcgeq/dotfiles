vim9script
# ============================================================================
# 配置数据: ui / Startify
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 Startify 启动页、会话和快捷入口。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  files_number: 10,
  fortune_use_unicode: 1,
  session_dir: g:mcge_customvimrcdir .. '/data/sessions',
  session_autoload: 1,
  session_delete_buffers: 1,
  session_persistence: 1,
  change_to_dir: 1,
  change_to_vcs_root: 1,
  enable_special: 0,
  relative_path: 1,
  update_oldfiles: 1,
}

def g:GetStartifyLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfig(g:ResolveModuleConfig('startify', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
