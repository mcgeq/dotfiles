[中文](README.zh.md)

# Git Configuration

Global `.gitconfig` tracked in this repository.

## File

- `gitconfig` — Global git configuration (linked to `~/.gitconfig` by `deploy.ps1`)

## Includes

- User name and email, default branch `main`
- Line endings: `core.autocrlf = false`, `core.eol = lf`
- Pull with rebase, fetch prune, push `autoSetupRemote`
- `rerere`, rebase `updateRefs`, `zdiff3` conflict style, histogram diff
- Git LFS filters
- A small set of aliases (`st`, `co`, `br`, `lg`, `last`, `unstage`, `amend`)

## Not tracked

Machine-local settings such as HTTP proxy and `safe.directory` paths should stay in `~/.gitconfig.local`
(included via `git config --global include.path ../.gitconfig.local`) or be set with `git config --global`.

## Notes

- The deprecated `hooks/`, `commit.txt` and `setenv.*` scripts were removed — use `commit/` (husky + commitlint) instead.
