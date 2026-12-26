vim9script
# ============================================================================
# 配置数据: editor / TabSize
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置全局与文件类型缩进参数。（纯配置数据层，无副作用）
# ============================================================================

var defaults = {
  enabled: true,
  expandtab: true,
  tabstop: 4,
  softtabstop: 4,
  shiftwidth: 4,
  filetypes: {
    rust: { tabstop: 4, softtabstop: 4, shiftwidth: 4 },
    python: { tabstop: 4, softtabstop: 4, shiftwidth: 4 },
    javascript: { tabstop: 2, softtabstop: 2, shiftwidth: 2 },
    javascriptreact: { tabstop: 2, softtabstop: 2, shiftwidth: 2 },
    typescript: { tabstop: 2, softtabstop: 2, shiftwidth: 2 },
    typescriptreact: { tabstop: 2, softtabstop: 2, shiftwidth: 2 },
    csharp: { tabstop: 4, softtabstop: 4, shiftwidth: 4 },
    html: { tabstop: 2, softtabstop: 2, shiftwidth: 2 },
    css: { tabstop: 2, softtabstop: 2, shiftwidth: 2 },
    scss: { tabstop: 2, softtabstop: 2, shiftwidth: 2 },
  },
}

def g:GetTabSizeLayerConfig(user_config: dict<any> = {}): dict<any>
  return deepcopy(g:MergeModuleConfigDeep(g:ResolveModuleConfigDeep('tabsize', defaults), user_config))
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
