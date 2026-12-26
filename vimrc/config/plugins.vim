vim9script
# ============================================================================
# 配置数据: Plugins
# 作者: mcge <mcgeq@outlook.com>
# 说明: 全仓库唯一的插件清单（纯声明式数据，无副作用）。
#   name    : pack/mcge/{start,opt}/ 下的目录名，也是 packadd 使用的名称
#   layer   : 功能层（ui / lsp / git / navigation / terminal / editor）
#   start   : true 随启动同步加载（start/）；false 为按需加载（opt/）
#   config  : 对应层入口 mcge#layer#<id>#Init，须在 packadd 之前完成配置
#   on_cmd  : 懒加载命令桩列表（start: false 时由 core/spec.vim 在启动时注册，
#             首次调用命令会先 EnsurePlugin 再分派到真实命令）
#   on_map  : 代表性入口键提示；权威键表仍由 config/mapping/*.vim 拥有
#   on_event: 事件触发（可选，供事件型按需层使用）
#   after   : packadd 后的补偿初始化函数（可选）
# 注意: 键位级懒触发器由映射条目的 lazy 字段表达，本表不复制完整键表；
#       CoC 扩展分级数据位于 config/layers/coc.vim。
# ============================================================================

var plugins = [
  # ---- L1 美化栈（全部 start，不参与 opt 化） ----
  {
    name: 'vim-airline',
    layer: 'ui',
    start: true,
    config: 'mcge#layer#airline#Init',
  },
  {name: 'vim-airline-themes', layer: 'ui', start: true},
  {name: 'molokai', layer: 'ui', start: true},
  {name: 'vim-gruvbox', layer: 'ui', start: true},
  {name: 'vim-devicons', layer: 'ui', start: true},
  {name: 'vim-css-color', layer: 'ui', start: true},
  {
    name: 'vim-startify',
    layer: 'ui',
    start: true,
    config: 'mcge#layer#startify#Init',
  },
  {
    name: 'vim-which-key',
    layer: 'ui',
    start: true,
    config: 'mcge#layer#whichkey#Init',
  },

  # ---- L2 语言服务 ----
  {
    name: 'coc.nvim',
    layer: 'lsp',
    start: true,
    config: 'mcge#layer#coc#Init',
  },

  # ---- L3 事件增强 / 编辑增强 ----
  {name: 'fugitive', layer: 'git', start: true},
  {
    name: 'vim-gitgutter',
    layer: 'git',
    start: true,
    config: 'mcge#layer#gutter#Init',
  },
  {
    name: 'vim-gutentags',
    layer: 'editor',
    start: true,
    config: 'mcge#layer#tags#Init',
  },
  {
    name: 'vim-better-whitespace',
    layer: 'editor',
    start: true,
    config: 'mcge#layer#whitespace#Init',
  },
  {name: 'vim-surround', layer: 'editor', start: true},
  {name: 'vim-easymotion', layer: 'editor', start: true},
  {
    name: 'nerdcommenter',
    layer: 'editor',
    start: true,
    config: 'mcge#layer#commenter#Init',
  },
  {
    name: 'ultisnips',
    layer: 'editor',
    start: true,
    config: 'mcge#layer#snippets#Init',
  },
  {name: 'vim-snippets', layer: 'editor', start: true},
  {
    name: 'vim-visual-multi',
    layer: 'editor',
    start: true,
    config: 'mcge#layer#multi_cursor#Init',
  },
  {
    name: 'vim-matchup',
    layer: 'editor',
    start: true,
    config: 'mcge#layer#match_pair#Init',
  },

  # ---- B 档增强（阶段 6 引入，全部 start） ----
  {name: 'vim-qf-preview', layer: 'navigation', start: true},
  {name: 'vim-qf-history', layer: 'navigation', start: true},
  {name: 'vim-repeat', layer: 'editor', start: true},
  {name: 'targets.vim', layer: 'editor', start: true},
  {
    name: 'vim-wordmotion',
    layer: 'editor',
    start: true,
    config: 'mcge#layer#wordmotion#Init',
  },
  {name: 'vim-unimpaired', layer: 'editor', start: true},
  {name: 'vim-easy-align', layer: 'editor', start: true},
  {name: 'undotree', layer: 'editor', start: true},

  # ---- L4 按需工具（pack/mcge/opt/，首次使用由 EnsurePlugin 加载） ----
  {
    name: 'vim-clap',
    layer: 'navigation',
    start: false,
    on_cmd: ['Clap'],
    on_map: ['<leader>p', '<leader>/', '<leader>of'],
    after: 'clap#provider#yanks#init',
    config: 'mcge#layer#clap#Init',
  },
  {
    name: 'vista.vim',
    layer: 'navigation',
    start: false,
    on_cmd: ['Vista'],
    on_map: ['<leader>vv', '<leader>vf'],
    config: 'mcge#layer#vista#Init',
    after: 'mcge#layer#vista#AfterLoad',
  },
  {
    name: 'vim-floaterm',
    layer: 'terminal',
    start: false,
    on_cmd: [
      'FloatermNew',
      'FloatermUpdate',
      'FloatermShow',
      'FloatermHide',
      'FloatermKill',
      'FloatermToggle',
      'FloatermSend',
      'FloatermPrev',
      'FloatermNext',
      'FloatermFirst',
      'FloatermLast',
    ],
    on_map: ['<F7>', '<F12>'],
    config: 'mcge#layer#floaterm#Init',
  },
]

def g:GetPluginSpecs(): list<dict<any>>
  return deepcopy(plugins)
enddef

def g:GetPluginSpec(name: string): dict<any>
  for spec in plugins
    if spec.name ==# name
      return deepcopy(spec)
    endif
  endfor
  return {}
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
