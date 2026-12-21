let s:t0 = reltime()
call coc#rpc#notify('VimEnter', [join(coc#compat#list_runtime_paths(), ',')])
let s:ok = 0
let s:res = ''
while reltimefloat(reltime(s:t0)) < 20
  try
    let s:res = coc#rpc#request('loadedExtensions', [])
    let s:ok = 1
    break
  catch /Plugin not ready/
    sleep 100m
  endtry
endwhile
call writefile(['ok=' .. s:ok, 'svc=' .. get(g:, 'coc_service_initialized', -1), 'ws=' .. get(g:, 'coc_workspace_initialized', -1), 'res=' .. string(s:res)[:500], 't=' .. printf('%.3f', reltimefloat(reltime(s:t0)))], 'D:/config/dotfiles/.workbuddy/ab_sync2_out.txt')
qa!
