vim9script
# ============================================================================
# 组件: Core / Workspace
# 作者: mcge <mcgeq@outlook.com>
# 说明: Workspace 命令入口桩；实现位于 autoload/mcge/workspace.vim，首次调用时才 source。
# ============================================================================

def Invoke(fn: string, arg: string = '')
  if !g:FunctionExists(fn)
    mcge#workspace#Activate()
  endif
  if empty(arg)
    call(fn, [])
  else
    call(fn, [arg])
  endif
enddef

command! -nargs=0 ProjectInfo call Invoke('g:WorkspaceShowInfo')
command! -nargs=0 ProjectRoot call Invoke('g:WorkspaceCdToCurrentRoot')
command! -nargs=0 ProjectSelect call Invoke('g:WorkspaceSelectProject')
command! -nargs=0 ProjectSessionSelect call Invoke('g:WorkspaceSelectProjectSession')

command! -nargs=0 SessionInfo call Invoke('g:WorkspaceShowInfo')
command! -nargs=0 SessionSave call Invoke('g:WorkspaceSaveSession')
command! -nargs=0 SessionLoad call Invoke('g:WorkspaceLoadSession')
command! -nargs=0 SessionSelect call Invoke('g:WorkspaceSelectSession', 'load')
command! -nargs=0 SessionDelete call Invoke('g:WorkspaceDeleteSession')
command! -nargs=0 SessionSelectDelete call Invoke('g:WorkspaceSelectSession', 'delete')

command! -nargs=0 TerminalCwd call Invoke('g:WorkspaceOpenTerminal', 'cwd')
command! -nargs=0 TerminalProject call Invoke('g:WorkspaceOpenTerminal', 'project')
command! -nargs=0 TerminalBufferDir call Invoke('g:WorkspaceOpenTerminal', 'buffer')

# vim: set ft=vim sw=2 ts=2 sts=2 et:
