vim9script
# 说明: quickfix 窗口内按键（vim-qf-preview）

if exists('b:did_mcge_qf_ftplugin')
  finish
endif
b:did_mcge_qf_ftplugin = true

# 使用 vim-qf-preview 提供的 buffer-local <Plug>（插件自带 after/ftplugin/qf.vim）
if !get(g:, 'no_plugin_maps', 0)
  nnoremap <buffer> <silent> p <Plug>(qf-preview-open)
endif
