import subprocess, time, os, statistics
A = 'C:/Users/mcgeq/vimfiles/vimrc'
B = 'D:/config/dotfiles/.workbuddy/ab_vimrc_35.vim'
OUT = 'D:/config/dotfiles/.workbuddy/ab_sync2_out.txt'
env = os.environ.copy(); env['TERM'] = 'xterm-256color'; env['COLORTERM'] = 'truecolor'
def run(entry):
    if os.path.exists(OUT): os.remove(OUT)
    t = time.perf_counter()
    p = subprocess.run(['vim', '-Nu', entry, '-es', '-S', 'D:/config/dotfiles/.workbuddy/ab_sync2.vim'],
                       stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                       env=env, timeout=60)
    wall = (time.perf_counter() - t) * 1000
    d = dict(line.split('=', 1) for line in open(OUT, encoding='utf-8').read().splitlines() if '=' in line)
    return wall, float(d['t']) * 1000, d['ok'], d['ws']
res = {'A': [], 'B': []}
pairs = [(A, 'A'), (B, 'B')] * 3 + [(B, 'B'), (A, 'A')] * 3 + [(A, 'A'), (B, 'B')] * 2
for entry, tag in pairs:
    wall, inner, ok, ws = run(entry)
    res[tag].append((wall, inner, ok, ws))
for tag in ['A', 'B']:
    w = [x[0] for x in res[tag]]; i = [x[1] for x in res[tag]]
    print(f'{tag}({"13" if tag=="A" else "35"}) n={len(w)} wall_med={statistics.median(w):.0f}ms wall_mean={statistics.mean(w):.0f}ms inner_med={statistics.median(i):.0f}ms inner_mean={statistics.mean(i):.0f}ms ok={set(x[2] for x in res[tag])} ws={set(x[3] for x in res[tag])}')
    print('   wall=', [round(x) for x in w], 'inner=', [round(x) for x in i])
dw = [a[0]-b[0] for a,b in zip(res['A'], res['B'])]
di = [a[1]-b[1] for a,b in zip(res['A'], res['B'])]
print('paired wall A-B:', [round(x) for x in dw], 'mean=', round(statistics.mean(dw),1))
print('paired inner A-B:', [round(x) for x in di], 'mean=', round(statistics.mean(di),1))
