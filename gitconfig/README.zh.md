[English](README.md)

# Git 配置

本仓库跟踪的全局 `.gitconfig`。

## 文件

- `gitconfig` — 全局 git 配置（由 `deploy.ps1` 链接到 `~/.gitconfig`）

## 内容

- 用户名、邮箱，默认分支 `main`
- 换行设置：`core.autocrlf = false`、`core.eol = lf`
- pull 默认 rebase、fetch prune、push `autoSetupRemote`
- `rerere`、rebase `updateRefs`、`zdiff3` 冲突风格、histogram diff
- Git LFS 过滤器
- 一组常用别名（`st`、`co`、`br`、`lg`、`last`、`unstage`、`amend`）

## 不纳入版本库

HTTP 代理、`safe.directory` 等与机器相关的配置应放在 `~/.gitconfig.local`
（通过 `git config --global include.path ../.gitconfig.local` 引入），或用 `git config --global` 单独设置。

## 备注

- 已删除废弃的 `hooks/`、`commit.txt` 和 `setenv.*` — 请使用 `commit/`（husky + commitlint）。
