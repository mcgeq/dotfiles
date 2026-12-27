@echo off
REM Legacy entry point: delegate to deploy.ps1 (dry-run by default).
REM Usage: install.bat -Apply [-Force]
setlocal
pwsh -NoProfile -ExecutionPolicy Bypass -File "%~dp0deploy.ps1" %*
endlocal
