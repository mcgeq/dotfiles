vim9script
# ============================================================================
# 组件: Core / Runner
# 作者: mcge <mcgeq@outlook.com>
# 说明: Runner 命令入口桩；实现位于 autoload/mcge/runner.vim，首次调用时才 source。
# ============================================================================

def Invoke(fn: string, arg: string = '')
  if !g:FunctionExists(fn)
    mcge#runner#Activate()
  endif
  if empty(arg)
    call(fn, [])
  else
    call(fn, [arg])
  endif
enddef

command! -nargs=0 RunnerKeys call Invoke('g:RunnerShowInfo')
command! -nargs=0 RunnerInfo call Invoke('g:RunnerShowInfo')
command! -nargs=0 RunnerBuild call Invoke('g:RunnerRunAction', 'build')
command! -nargs=0 RunnerRun call Invoke('g:RunnerRunAction', 'run')
command! -nargs=0 RunnerTest call Invoke('g:RunnerRunAction', 'test')
command! -nargs=0 RunnerTestFile call Invoke('g:RunnerRunAction', 'test_file')
command! -nargs=0 RunnerRepeat call Invoke('g:RunnerRunAction', 'repeat_last')
command! -nargs=0 RunnerClean call Invoke('g:RunnerRunAction', 'clean')

# vim: set ft=vim sw=2 ts=2 sts=2 et:
