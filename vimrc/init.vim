vim9script
# ============================================================================
# Vim 配置主入口（优化版）
# 作者: mcge <mcgeq@outlook.com>
# 版本: 2.1.0
# 最后修改: 2026-04-12
# ============================================================================

# ----------------------------------------------------------------------------
# 性能监控开始
# ----------------------------------------------------------------------------
if !exists('g:mcge_startup_time_start')
  g:mcge_startup_time_start = reltime()
endif

# ----------------------------------------------------------------------------
# 基础路径配置
# ----------------------------------------------------------------------------
if !exists('g:mcge_customvimrcdir')
  g:mcge_customvimrcdir = expand('<sfile>:p:h')
endif

const config_root = g:mcge_customvimrcdir

def EnsureRuntimepath(path: string, prepend: bool = false)
  const normalized_path = substitute(fnamemodify(path, ':p'), '\\', '/', 'g')
  const runtime_paths = mapnew(split(&runtimepath, ','), (_, entry) => substitute(fnamemodify(entry, ':p'), '\\', '/', 'g'))
  if index(runtime_paths, normalized_path) >= 0
    return
  endif

  if prepend
    &runtimepath = path .. ',' .. &runtimepath
  else
    &runtimepath ..= ',' .. path
  endif
enddef

def SourceIfReadable(filepath: string): bool
  if !filereadable(filepath)
    return false
  endif

  execute 'source ' .. fnameescape(filepath)
  return true
enddef

EnsureRuntimepath(config_root, true)
EnsureRuntimepath(config_root .. '/after')

const bootstrap_dir = config_root .. '/bootstrap'
const core_dir = config_root .. '/core'

# 引导装载：loader 提供 g:LoadFile，必须先直接 source；其余文件统一走 g:LoadFile 纳入报告
SourceIfReadable(core_dir .. '/loader.vim')

def LoadReadable(filepath: string): bool
  if !filereadable(filepath)
    return false
  endif
  return g:LoadFile(filepath)
enddef

# ----------------------------------------------------------------------------
# Bootstrap - 基础环境初始化
# ----------------------------------------------------------------------------
g:LoadFile(core_dir .. '/error_handler.vim')

LoadReadable(bootstrap_dir .. '/constants.vim')

if LoadReadable(bootstrap_dir .. '/environment.vim')
  g:EnvironmentInitialize()
endif

LoadReadable(bootstrap_dir .. '/settings.vim')
LoadReadable(config_root .. '/local/user_env.vim')

# ----------------------------------------------------------------------------
# Core - 核心功能模块
# ----------------------------------------------------------------------------
for core_file in [
  'compat.vim',
  'utils.vim',
  'keymap.vim',
  'module.vim',
  'spec.vim',
  'workspace.vim',
  'runner.vim',
  'health.vim',
]
  g:LoadFile(core_dir .. '/' .. core_file)
endfor

g:LoadFile(config_root .. '/config/native.vim')

# 插件清单单一数据源（core/spec.vim 负责解析、深合并与 feature gate）
g:LoadFile(config_root .. '/config/plugins.vim')

# 用户覆盖契约：必须在各层配置加载前生效
LoadReadable(config_root .. '/user/config.vim')

# 为 opt/ 按需插件注册 :Clap / :Vista / :Floaterm* 等延迟命令桩
g:RegisterLazyPluginCommands()

def LoadPlannedFiles(plan: list<dict<any>>)
  for entry in plan
    const dir_path = entry.dir
    if !isdirectory(dir_path)
      continue
    endif

    var filepaths: list<string> = []
    if has_key(entry, 'files')
      filepaths = mapnew(copy(entry.files), (_, filename) => dir_path .. '/' .. filename)
    else
      filepaths = sort(g:GetAllVimFiles(dir_path))
    endif

    for filepath in filepaths
      g:LoadFile(filepath)
    endfor
  endfor
enddef

# ----------------------------------------------------------------------------
# Layers - 数据与实现分离（autoload/mcge/layer/<id>#Init 惰性入口，此处按序预热）
# ----------------------------------------------------------------------------
def LoadPlannedLayers(plan: list<dict<any>>)
  for entry in plan
    for layer_id in entry.ids
      const layer_file = config_root .. '/autoload/mcge/layer/' .. layer_id .. '.vim'
      call g:LoadFile(layer_file, layer_id, $'mcge#layer#{layer_id}#Init')
    endfor
  endfor
enddef

const layer_load_plan = [
  {ids: ['appearance', 'colorscheme', 'airline', 'startify', 'whichkey']},
  {ids: ['coc']},
  {ids: ['gutter']},
  {ids: ['tabsize', 'commenter', 'snippets', 'multi_cursor', 'match_pair', 'whitespace', 'tags', 'wordmotion']},
]
LoadPlannedLayers(layer_load_plan)

# ----------------------------------------------------------------------------
# Mappings - 按键映射
# ----------------------------------------------------------------------------
LoadPlannedFiles([
  {dir: config_root .. '/config/mapping'},
])

# 用户级快捷键契约
LoadReadable(config_root .. '/user/keymaps.vim')

# ----------------------------------------------------------------------------
# Local - 用户自定义配置（可选）
# ----------------------------------------------------------------------------
const local_dir = config_root .. '/local'

LoadReadable(local_dir .. '/user_settings.vim')
LoadReadable(local_dir .. '/user_mappings.vim')

# ----------------------------------------------------------------------------
# 保存文件时自动更新日期时间
# ----------------------------------------------------------------------------
augroup mcge_metadata
  autocmd!
  autocmd BufWritePre *.{rs,c,cpp,py,ts,cs} call g:AutoUpdateLastUpdateInfo()
augroup END

# ----------------------------------------------------------------------------
# 性能监控结束
# ----------------------------------------------------------------------------
var elapsed = reltimefloat(reltime(g:mcge_startup_time_start)) * 1000
g:mcge_startup_time = elapsed

if exists('g:mcge_debug_mode') && g:mcge_debug_mode
  echo $'Vim loaded in {printf("%.2f", elapsed)}ms'
  g:PrintReport()
endif

command! VimStartupTime echo $'Startup time: {printf("%.2f", g:mcge_startup_time)}ms'

timer_start(500, (_) => {
  var failed = g:GetFailedModules()
  if !empty(failed)
    g:ErrWarn($'{len(failed)} module(s) failed to load. Run :VimrcLoadReport for details.')
  endif
  
  if exists('*g:QuickHealthCheck')
    const issues = g:QuickHealthCheck()
    if !empty(issues)
      echohl WarningMsg
      echo 'Health check found issues. Run :CheckHealth for details.'
      echohl None
    endif
  endif
})

silent! doautocmd User McgeConfigLoaded

# vim: set ft=vim sw=2 ts=2 sts=2 et:
