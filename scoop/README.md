[中文](README.zh.md)

# Scoop Configuration

Windows package manager configuration for Scoop.

## Files

- `config.json` — machine-local Scoop config (gitignored)
- Linked to `$env:USERPROFILE\.config\scoop` by `deploy.ps1`

## Settings (current machine)

- **Root path**: `D:\scoop`
- **Global dir**: `D:\scoop\apps`
- **aria2**: Enabled (faster downloads)
- **Repo**: `https://github.com/ScoopInstaller/Scoop`
- **Branch**: `master`

Note: paths differ per machine; `config.json` itself is not tracked.
