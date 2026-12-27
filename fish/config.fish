# PATH: keep out of the interactive guard so non-interactive fish started by
# tools still sees the same executables. fish_add_path deduplicates entries.
if not set -q PNPM_HOME
    set -gx PNPM_HOME $HOME/.local/share/pnpm
end
fish_add_path -g $HOME/.cargo/bin $PNPM_HOME $HOME/emacs/bin

# Editor used by tmux `bind e`, git, and other CLI tools.
if type -q emacsclient
    set -gx EDITOR "emacsclient -t -a emacs"
    set -gx VISUAL "emacsclient -t -a emacs"
end

# paru
function prs
    set package_name $argv[1]
    set limit_value $argv[2]
    if test -z "$limit_value"
        set limit_value 5
    end
    paru -Ss $package_name --limit $limit_value
end

function pri
    if not count $argv
        echo "Error: You must provide at least one package to install."
        return 1
    end
    paru -S $argv
end

function prr
    if not count $argv
        echo "Error: You must provide at least one package to remove."
        return 1
    end
    paru -Rns $argv
end

if status is-interactive
    # emacs
    abbr e "emacs -nw"

    # paru update
    abbr pry "paru -Syyu"

    # git
    abbr gad  "git add ."
    abbr gpl  "git pull"
    abbr gplr "git pull --rebase"
    abbr gph  "git push"
    abbr gsi  "git submodule update --init --recursive"
    abbr gsh  "git submodule foreach git reset --hard"
    # 用单引号，避免启动时立刻执行 $(...)（会报 fatal: not a git repository）
    abbr gsm  'git submodule foreach \'git checkout $(git symbolic-ref --short HEAD)\''
    abbr gst  "git status"

    # starship (optional: skip cleanly when it is not installed)
    if type -q starship
        starship init fish | source
    end

    # Auto-start tmux only for an interactive TTY.  Guarding here keeps
    # `fish -c ...`, WSL command invocation, IDE terminals and Emacs shell
    # buffers from trying to attach tmux; set NO_TMUX=1 to skip explicitly.
    if not set -q TMUX; and not set -q NO_TMUX; and test -t 0; and test -t 1; and type -q tmux
        tmux new-session -A -s main
    end
end