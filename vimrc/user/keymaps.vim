vim9script
# ============================================================================
# 组件: User / Keymaps
# 作者: mcge <mcgeq@outlook.com>
# 说明: 用户级快捷键契约；在 config/mapping/*.vim 之后、local/ 之前加载。
# ============================================================================

# 优先使用声明式注册表追加个人映射，避免污染共享的 config/mapping/*.vim：
#
#   g:MapMany([{mode: 'n', lhs: '<leader>x', rhs: ':echo "hi"<CR>', desc: 'Example'}])
#
# 本机临时映射仍可放在 local/user_mappings.vim（不提交）。

# vim: set ft=vim sw=2 ts=2 sts=2 et:
