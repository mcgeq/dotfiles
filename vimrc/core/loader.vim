vim9script
# ============================================================================
# 组件: Core / Loader
# 作者: mcge <mcgeq@outlook.com>
# 说明: 提供模块加载与加载统计能力。
# 可选 init_func 用于在同一个 try/catch 与计时窗口内执行 autoload 层入口。
# 插件按需加载已迁移至 config/plugins.vim + autoload/mcge/trigger.vim。
# 注意: 本文件通过 source 加载，导出全局函数 g:*。
# ============================================================================

# ----------------------------------------------------------------------------
# 运行时状态
# ----------------------------------------------------------------------------

var loaded_modules: dict<bool> = {}
var failed_modules: list<string> = []
var load_times: dict<float> = {}

# ----------------------------------------------------------------------------
# 内部辅助
# ----------------------------------------------------------------------------

# 生成稳定且唯一的模块 ID，避免不同目录下同名文件冲突
def NormalizeModuleId(filepath: string, module_name: string): string
  if !empty(module_name)
    return module_name
  endif

  const absolute_path = substitute(fnamemodify(filepath, ':p'), '\\', '/', 'g')
  const config_root = substitute(fnamemodify(g:mcge_customvimrcdir, ':p'), '\\', '/', 'g')
  var relative_path = absolute_path

  if stridx(absolute_path, config_root) == 0
    relative_path = absolute_path[len(config_root) : ]
  endif

  relative_path = substitute(relative_path, '^/', '', '')
  return substitute(relative_path, '\.vim$', '', '')
enddef

# ----------------------------------------------------------------------------
# 核心加载函数
# ----------------------------------------------------------------------------

# 加载单个文件；提供 init_func 时在同一计时与错误捕获窗口内调用初始化入口
def g:LoadFile(filepath: string, module_name: string = '', init_func: string = ''): bool
  if !filereadable(filepath)
    g:ErrWarn($'File not readable: {filepath}')
    return false
  endif

  const name = NormalizeModuleId(filepath, module_name)

  # 检查是否已加载
  if get(loaded_modules, name, false)
    g:ErrDebug($'Module {name} already loaded')
    return true
  endif

  # 开始计时（使用 var 而非 const，因为 float 类型）
  var start_time = reltime()->reltimefloat() * 1000

  # 加载文件
  try
    execute 'source ' .. fnameescape(filepath)
    if !empty(init_func)
      call function(init_func)()
    endif
    loaded_modules[name] = true

    # 计算加载时间（使用 var 而非 const）
    var elapsed = (reltime()->reltimefloat() * 1000) - start_time
    load_times[name] = elapsed

    # 性能统计仅在调试模式输出，不在启动命令行显示告警
    g:ErrDebug($'Module {name} loaded in {printf("%.2f", elapsed)}ms')

    return true
  catch
    g:ErrError($'Failed to load {filepath}: {v:exception}')
    if index(failed_modules, name) < 0
      add(failed_modules, name)
    endif
    return false
  endtry
enddef

# 加载目录下的所有文件
def g:LoadDirectory(dir_path: string, recursive: bool = false): number
  if !isdirectory(dir_path)
    g:ErrWarn($'Directory not found: {dir_path}')
    return 0
  endif

  const files = recursive ? g:GetAllVimFiles(dir_path) : glob(dir_path .. '/*.vim', 0, 1)

  var loaded_count = 0
  for file in sort(files)
    if g:LoadFile(file)
      ++loaded_count
    endif
  endfor

  g:ErrDebug($'Loaded {loaded_count}/{len(files)} files from {dir_path}')

  return loaded_count
enddef

# 条件加载
def g:LoadIf(condition: bool, filepath: string, module_name: string = ''): bool
  if !condition
    g:ErrDebug($'Condition not met for {filepath}')
    return false
  endif
  return g:LoadFile(filepath, module_name)
enddef

# ----------------------------------------------------------------------------
# 查询函数
# ----------------------------------------------------------------------------

# 获取失败的模块
def g:GetFailedModules(): list<string>
  return failed_modules
enddef

# 检查模块是否已加载
def g:IsModuleLoaded(name: string): bool
  return get(loaded_modules, name, false)
enddef

# 获取各模块加载耗时（毫秒），供启动页等消费
def g:GetLoadTimes(): dict<float>
  return deepcopy(load_times)
enddef

# 获取加载统计
def g:GetLoadStats(): dict<any>
  var total_time = 0.0
  for [_, time] in items(load_times)
    total_time += time
  endfor

  const loaded = len(loaded_modules)
  const failed = len(failed_modules)

  return {
    total: loaded + failed,
    loaded: loaded,
    failed: failed,
    total_time: total_time,
  }
enddef

# 打印加载报告
def g:PrintReport()
  const stats = g:GetLoadStats()

  echo '=========================================='
  echo 'Module Loading Report'
  echo '=========================================='
  echo $'Total modules: {stats.total}'
  echo $'Failed: {stats.failed}'
  echo $'Total load time: {printf("%.2f", stats.total_time)}ms'

  if !empty(failed_modules)
    echo ''
    echo 'Failed modules:'
    for name in failed_modules
      echo $'  ✗ {name}'
    endfor
  endif

  echo '=========================================='
enddef

# ----------------------------------------------------------------------------
# 命令定义
# ----------------------------------------------------------------------------

command! VimrcLoadReport call g:PrintReport()

# vim: set ft=vim sw=2 ts=2 sts=2 et:
