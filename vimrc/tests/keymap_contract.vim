vim9script
# ============================================================================
# 组件: Tests / Keymap Contract
# 作者: mcge <mcgeq@outlook.com>
# 说明: headless 键位契约测试（verify_all.ps1 断言 1、2）。
#       运行: vim -Nu vimrc/init.vim -i NONE -n -es -S vimrc/tests/keymap_contract.vim -c 'qall!'
# ============================================================================

const REPORT_PATH = 'vimrc/tmp/keymap_contract.txt'

def NormalizeLhs(lhs: string): string
  return substitute(lhs, '^<\C[sp][pa][ac][ce]>', '<leader>', '')
enddef

var failures: list<string> = []
var checks: list<string> = []
const entries = g:GetKeymapRegistry()

# ----------------------------------------------------------------------------
# 断言 1：前缀即分组（leader 命名空间内，直接动作不得同时是更长键位的前缀）
# ----------------------------------------------------------------------------
def CheckPrefixAsGroup(all: list<dict<any>>, out: list<string>, passed: list<string>)
  var normalized: list<dict<any>> = []
  for entry in all
    const lhs = NormalizeLhs(entry.lhs)
    if lhs !~# '^<leader>' || lhs ==# '<leader>'
      continue
    endif
    add(normalized, {mode: entry.mode, lhs: lhs, desc: get(entry, 'desc', ''), action: get(entry, 'action', '')})
  endfor

  var count = 0
  for current in normalized
    for other in normalized
      if current.mode !=# other.mode
        continue
      endif
      if len(other.lhs) <= len(current.lhs)
        continue
      endif
      if other.lhs[: len(current.lhs) - 1] ==# current.lhs
        count += 1
        add(out, $'PREFIX_AS_GROUP: {current.mode} {current.lhs} ({current.desc}) is prefix of {other.lhs} ({other.desc})')
      endif
    endfor
  endfor
  if count == 0
    add(passed, 'PASS prefix-as-group: no leader direct action is also a namespace prefix')
  endif
enddef

# ----------------------------------------------------------------------------
# 断言 2：同 mode 下 lhs 唯一
# ----------------------------------------------------------------------------
def CheckLhsUnique(all: list<dict<any>>, out: list<string>, passed: list<string>)
  var seen: dict<list<string>> = {}
  for entry in all
    const key = entry.mode .. "\t" .. NormalizeLhs(entry.lhs)
    if !has_key(seen, key)
      seen[key] = []
    endif
    add(seen[key], get(entry, 'action', ''))
  endfor

  var count = 0
  for [key, actions] in items(seen)
    if len(actions) > 1
      count += 1
      add(out, $'LHS_DUPLICATE: {key} => {string(actions)}')
    endif
  endfor
  if count == 0
    add(passed, $'PASS lhs-unique: {len(seen)} mode+lhs pairs are unique')
  endif
enddef

# ----------------------------------------------------------------------------
# 断言 3：f* / o* / <leader>p 不出现 CocList 通用搜索命令
# ----------------------------------------------------------------------------
def CheckNoCocListFinder(all: list<dict<any>>, out: list<string>, passed: list<string>)
  var count = 0
  for entry in all
    const lhs = NormalizeLhs(entry.lhs)
    if !(lhs =~# '^<leader>[fo]' || lhs ==# '<leader>p')
      continue
    endif
    const rhs = get(entry, 'rhs', '')
    const action = get(entry, 'action', '')
    if rhs =~# 'CocList' || action =~# 'CocList'
      count += 1
      add(out, $'COCLIST_IN_FINDER: {entry.mode} {lhs} => {rhs} / {action}')
    endif
  endfor
  if count == 0
    add(passed, 'PASS no-coclist-finder: f*/o*/<leader>p use Clap or non-CocList actions')
  endif
enddef

CheckPrefixAsGroup(entries, failures, checks)
CheckLhsUnique(entries, failures, checks)
CheckNoCocListFinder(entries, failures, checks)

var report: list<string> = []
extend(report, checks)
extend(report, failures)
if empty(failures)
  add(report, 'RESULT: PASS')
else
  add(report, $'RESULT: FAIL ({len(failures)} failures)')
endif
writefile(report, REPORT_PATH)

if !empty(failures)
  cquit 1
endif

# vim: set ft=vim sw=2 ts=2 sts=2 et:
