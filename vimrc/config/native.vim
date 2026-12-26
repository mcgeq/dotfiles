vim9script
# ============================================================================
# 组件: Config / Native
# 作者: mcgeq <mcgeq@outlook.com>
# 说明: 声明并启用 Vim 9.2 内置选项、命令行补全与发行 opt 包。
# 约定: 所有能力均经 core/compat.vim 门禁；用户可在 local/user_env.vim
#       通过 g:mcge_native_config 覆盖开关。
# ============================================================================

if get(g:, 'mcge_native_initialized', false)
  finish
endif
g:mcge_native_initialized = true

const config_root = get(g:, 'mcge_customvimrcdir', fnamemodify(expand('<sfile>:p:h'), ':h'))

var config = {
  smartcase: true,
  undofile: true,
  completion_options: true,
  complete_sources: true,
  cmdline_autocompletion: true,
  # 默认关闭：与 CoC 的补全弹窗可能双触发，验证后再按 filetype 单独启用
  autocomplete: false,
  autocomplete_delay: 750,
  builtin_packages: ['editorconfig', 'hlyank', 'nohlsearch', 'cfilter', 'osc52', 'comment'],
}

const user_config = get(g:, 'mcge_native_config', {})
if type(user_config) == v:t_dict
  extend(config, user_config)
endif

# ----------------------------------------------------------------------------
# 基础选项
# ----------------------------------------------------------------------------

if config.smartcase && g:VimHasOption('smartcase')
  set smartcase
endif

if config.undofile && g:VimHasOption('undofile')
  const undo_dir = config_root .. '/undo'
  if !isdirectory(undo_dir)
    mkdir(undo_dir, 'p')
  endif
  execute 'set undodir=' .. fnameescape(undo_dir)
  set undofile
endif

if g:VimHasOption('scrolloff')
  set scrolloff=5
endif

if g:VimHasOption('smoothscroll')
  set smoothscroll
endif

if g:VimHasOption('virtualedit')
  set virtualedit=block
endif

# ----------------------------------------------------------------------------
# 插入模式补全（与 CoC 共存，不抢 popup 渲染）
# ----------------------------------------------------------------------------

if config.completion_options && g:VimHasOption('completeopt')
  try
    # 不加 popup：CoC 的 coc#pum# 自绘弹窗，会临时改写 completeopt 后恢复
    set completeopt=menuone,noselect,fuzzy,nearest
  catch
    set completeopt=menuone,noselect
  endtry
endif

if config.complete_sources && g:VimHasOption('complete')
  try
    # 9.2 的 ^5 源限额，抑制慢源阻塞
    set complete=.^5,w^5,b^5,u^5
  catch
    set complete=.,w,b,u
  endtry
endif

if config.autocomplete && g:VimHasOption('autocomplete')
  set autocomplete
  if g:VimHasOption('autocompletedelay')
    execute 'set autocompletedelay=' .. config.autocomplete_delay
  endif
endif

# ----------------------------------------------------------------------------
# 命令行自动补全（:h cmdline-autocompletion 官方配方）
# ----------------------------------------------------------------------------

if config.cmdline_autocompletion && g:VimHasFunc('wildtrigger')
  try
    # Vim 9.1+ 支持 fuzzy 匹配，行为更接近 Neovim
    set wildoptions=pum,fuzzy
  catch
    set wildoptions=pum
  endtry
  set wildmode=noselect:lastused,full

  augroup mcge_native_cmdline
    autocmd!
    autocmd CmdlineChanged [:\/\?] call wildtrigger()
  augroup END

  # 保留 <Up>/<Down> 的命令行历史导航
  execute 'cnoremap <expr> <Up> wildmenumode() ? "\<C-E>\<Up>" : "\<Up>"'
  execute 'cnoremap <expr> <Down> wildmenumode() ? "\<C-E>\<Down>" : "\<Down>"'
endif

# ----------------------------------------------------------------------------
# Vim 发行版内置 opt 包（存在即启用，无外部依赖）
# ----------------------------------------------------------------------------

const dist_opt = $VIMRUNTIME .. '/pack/dist/opt'
for name in config.builtin_packages
  if isdirectory(dist_opt .. '/' .. name)
    execute 'silent! packadd ' .. name
  endif
endfor

# ----------------------------------------------------------------------------
# 查询命令
# ----------------------------------------------------------------------------

command! VimNativeFeatures echo g:VimNativeFeatureSummary()

# vim: set ft=vim sw=2 ts=2 sts=2 et:
