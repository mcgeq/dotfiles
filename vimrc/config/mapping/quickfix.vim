vim9script

const normal_group_defaults = {modes: 'n'}
const quickfix_cmd_defaults = {mode: 'n', silent: true, clear_cmdline: false, doc_section: 'Quickfix'}

const quickfix_whichkey_groups = [
  {path: 'q', name: '+quickfix'},
]
g:WhichKeyGroupMany(quickfix_whichkey_groups, normal_group_defaults)

const quickfix_history_maps = [
  {lhs: '<leader>qh', cmd: 'Chistory', desc: 'history', doc_desc: 'browse quickfix history'},
  {lhs: '<leader>ql', cmd: 'Lhistory', desc: 'location-history', doc_desc: 'browse location-list history'},
]
g:CmdMapMany(quickfix_history_maps, quickfix_cmd_defaults)

# vim: set ft=vim sw=2 ts=2 sts=2 et:
