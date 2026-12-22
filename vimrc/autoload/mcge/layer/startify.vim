vim9script
# ============================================================================
# 层实现: ui / Startify
# 作者: mcge <mcgeq@outlook.com>
# 说明: 配置 Startify 启动页、会话和快捷入口。（入口 mcge#layer#startify#Init()，由 init.vim 预热）
# ============================================================================

execute 'source ' .. fnameescape(g:CONFIG_LAYERS_DIR .. '/startify.vim')
var config = g:GetStartifyLayerConfig()

# 页脚：在 "Vim config by mcgeq" 之后展示启动耗时与最慢模块（不弹告警）
def g:GetStartifyFooterLines(): list<string>
  const times = g:GetLoadTimes()
  var slowest_name = ''
  var slowest_ms = 0.0
  for [name, ms] in items(times)
    if ms > slowest_ms
      slowest_ms = ms
      slowest_name = name
    endif
  endfor

  const startup = get(g:, 'mcge_startup_time', 0.0)
  var text = $'⚡ Vim config by mcgeq · startup {printf("%.2f", startup)}ms'
  if !empty(slowest_name)
    const short_name = strpart(slowest_name, strridx(slowest_name, '/') + 1)
    text ..= $' · {short_name} {printf("%.2f", slowest_ms)}ms'
  endif
  return ['', repeat(' ', get(g:, 'startify_padding_left', 3)) .. text]
enddef

# 光标跟随居中后的实际条目列
def g:MoveStartifyCursor()
  if !exists('b:startify')
    return
  endif

  const current = line('.')
  const previous = get(b:startify, 'newline', get(b:startify, 'firstline', current))
  b:startify.oldline = previous
  b:startify.newline = current

  var target = current
  if current != previous
    const movement = current > previous ? 1 : -1
    while target >= 1 && target <= line('$')
      if index(get(b:startify, 'section_header_lines', []), target) < 0
            && has_key(b:startify.entries, target)
        break
      endif
      target += movement
    endwhile
  endif
  if target < 1 || target > line('$')
    return
  endif

  const text = getline(target)
  const bracket = stridx(text, '[')
  cursor(target, bracket >= 0 ? bracket + 2 : 1)
enddef

# 缩短过长的条目路径，使每个区块都能在常规宽度窗口中居中（保留 [n] 前缀与文件名尾部）
def g:ShortenStartifyLine(text: string, max_width: number): string
  if strwidth(text) <= max_width
    return text
  endif

  const m = matchlist(text, '^\(\s*\[[^]]*\]\s*\)\(.*\)$')
  if empty(m)
    return text
  endif
  const prefix = m[1]
  var body = substitute(m[2], '\\', '/', 'g')
  body = substitute(pathshorten(body), '/', '\\', 'g')
  if strwidth(prefix .. body) <= max_width
    return prefix .. body
  endif

  const sep = strridx(body, '\')
  if sep > 0
    const tail = strpart(body, sep + 1)
    const avail = max_width - strwidth(prefix) - strwidth(tail) - 2
    if avail > 4
      return prefix .. strpart(body, 0, avail) .. '…' .. tail
    endif
    return prefix .. '…' .. tail
  endif
  return prefix .. strpart(body, 0, max([1, max_width - strwidth(prefix) - 1])) .. '…'
enddef

# 整页水平居中：先按固定画布宽度缩短超长路径，再给所有行加同一左缩进，
# 使得左边缘齐平且整体真正居中（不再被某一条长路径拖向左侧）。
# 首次渲染（reset=true）缓存未居中原始行；窗口尺寸变化以此为基准重排，保证幂等。
def g:CenterStartifyBuffer(reset: bool = false)
  if !exists('b:startify')
    return
  endif

  if reset || !exists('b:mcge_startify_raw_lines')
    b:mcge_startify_raw_lines = getline(1, '$')
  endif
  const width = winwidth(0)
  const content_width = min([60, max([20, width - 4])])
  const lines = mapnew(copy(b:mcge_startify_raw_lines), (_, text) => g:ShortenStartifyLine(text, content_width))

  var max_width = 0
  for text in lines
    max_width = max([max_width, strwidth(text)])
  endfor
  var pad = (width - max_width) / 2
  if pad < 0
    pad = 0
  endif
  const leftpad = repeat(' ', pad)
  const centered = mapnew(lines, (_, text) => leftpad .. text)

  const curline = line('.')
  setlocal modifiable
  setline(1, centered)
  setlocal nomodifiable nomodified

  # 原生语法按 g:startify_padding_left 固定列匹配，居中后改为相对列
  silent! syntax clear StartifyBracket StartifyPath
  syntax match StartifyBracket /^\s*\[[^]]*\]/ contains=StartifyNumber,StartifySelect
  syntax match StartifyPath /^\s*\[[^]]*\]\s*\zs.*\// contains=StartifySlash,StartifyVar

  autocmd! startify CursorMoved <buffer>
  autocmd startify CursorMoved <buffer> call g:MoveStartifyCursor()

  if has_key(b:startify, 'firstline')
    b:startify.newline = b:startify.firstline
    const target = has_key(b:startify.entries, string(curline)) ? curline : b:startify.firstline
    const bracket = stridx(getline(target), '[')
    cursor(target, bracket >= 0 ? bracket + 2 : 1)
  endif
enddef

augroup mcge_startify
  autocmd!
  autocmd User StartifyReady call g:CenterStartifyBuffer(true)
  autocmd VimResized,WinResized,WinEnter * if exists('b:startify') | call g:CenterStartifyBuffer() | endif
augroup END

# 初始化 Startify
def g:InitStartify(user_config: dict<any> = {})
  config = g:GetStartifyLayerConfig(user_config)

  if g:ModuleIsDisabled(config, 'Startify')
    return
  endif

  g:ApplyGlobalVars({
    startify_files_number: config.files_number,
    startify_fortune_use_unicode: config.fortune_use_unicode,
    startify_lists: [
      {'type': 'commands',  'header': ['   Quick Actions']},
      {'type': 'files',     'header': ['   Recent Files']},
      {'type': 'bookmarks', 'header': ['   Bookmarks']},
      {'type': 'dir',       'header': ['   Project Directory']},
    ],
    startify_custom_header: mapnew([
      " _      ____  _____ _     _  _     ",
      " / \\__/|/   _\\/  __// \\ |\\/ \\/ \\__/|",
      " | |\\/|||  /  | |  _| | //| || |\\/||",
      " | |  |||  \\_ | |_//| \\\\// | || |  ||",
      " \\_/  \\|\\____/\\____\\\\__/  \\_/\\_/  \\|",
      "                                     ",
    ], (_, text) => repeat(' ', max([0, get(g:, 'startify_padding_left', 3) - 1])) .. text),
    startify_custom_footer: 'g:GetStartifyFooterLines()',
    startify_commands: [
      {'n': ['  New File', 'enew']},
      {'f': ['  Find File', 'Clap files']},
      {'o': ['  Recents', 'Clap history']},
      {'w': ['  Find Word', 'Clap grep']},
      {'b': ['  Buffers', 'Clap buffers']},
      {'s': ['  Last Session', 'SessionLoad']},
      {'p': ['  Projects', 'ProjectSessionSelect']},
      {'c': ['  Config', $"edit {g:mcge_customvimrcdir}/init.vim"]},
    ],
    startify_session_dir: config.session_dir,
    startify_session_autoload: config.session_autoload,
    startify_session_delete_buffers: config.session_delete_buffers,
    startify_session_persistence: config.session_persistence,
    startify_session_before_save: [
      'echo "Cleaning up before saving.."',
      'silent! NERDTreeTabsClose',
    ],
    startify_bookmarks: [
      {'v': g:mcge_customvimrcdir .. '/init.vim'},
      {'C': g:mcge_customvimrcdir .. '/local/user_settings.vim'},
    ],
    startify_change_to_dir: config.change_to_dir,
    startify_change_to_vcs_root: config.change_to_vcs_root,
    startify_enable_special: config.enable_special,
    startify_relative_path: config.relative_path,
    startify_update_oldfiles: config.update_oldfiles,
  })

  call g:ErrDebug('Startify initialized')
enddef

# 健康检查
def g:StartifyHealthCheck(): dict<any>
  var session_dir_exists = isdirectory(config.session_dir)

  return g:BuildManagedCommandModuleHealth('startify', 'Startify', config, 'Startify', {
    session_dir: config.session_dir,
    session_dir_exists: session_dir_exists,
    bookmarks_count: len(get(g:, 'startify_bookmarks', [])),
  })
enddef

# 获取配置
def g:GetStartifyConfig(): dict<any>
  return config
enddef

# autoload 惰性入口（首次调用 mcge#layer#<id>#Init 时 source 本文件）
export def Init()
  if g:MarkModuleLoaded('startify')
    return
  endif
  g:InitStartify()
enddef

# vim: set ft=vim sw=2 ts=2 sts=2 et:
