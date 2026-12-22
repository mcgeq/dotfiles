$ErrorActionPreference = 'Stop'

$scriptDir = Split-Path -Parent $MyInvocation.MyCommand.Path
$repoRoot = (Resolve-Path (Join-Path $scriptDir '..\..')).Path
$reportPath = Join-Path $repoRoot 'vimrc/tmp/keymap_contract.txt'

function Invoke-VimCommand {
  param(
    [string[]]$Arguments,
    [int]$TimeoutMs = 30000,
    [switch]$AllowFailure
  )

  $process = Start-Process -FilePath 'vim' -ArgumentList $Arguments -PassThru -NoNewWindow
  if (-not $process.WaitForExit($TimeoutMs)) {
    $process | Stop-Process -Force
    throw "vim timed out after $TimeoutMs ms"
  }

  if (-not $AllowFailure -and $process.ExitCode -ne 0) {
    throw "vim exited with code $($process.ExitCode)"
  }
  return $process.ExitCode
}

Push-Location $repoRoot

try {
  Write-Host '==> Assertion 1+2: keymap contract (prefix-as-group, same-mode lhs unique, no CocList finder)'
  if (Test-Path $reportPath) {
    Remove-Item -Force $reportPath
  }
  $contractExit = Invoke-VimCommand -Arguments @(
    '-Nu', 'vimrc/init.vim',
    '-i', 'NONE',
    '-n',
    '-es',
    '-S', 'vimrc/tests/keymap_contract.vim',
    '-c', 'qall!'
  ) -AllowFailure
  if (Test-Path $reportPath) {
    Get-Content -Path $reportPath | ForEach-Object { Write-Host "  $_" }
  }
  if ($contractExit -ne 0) {
    throw "keymap contract failed with exit code $contractExit"
  }

  Write-Host '==> Assertion 3: single-source keymap docs zero diff'
  $null = Invoke-VimCommand -Arguments @(
    '-Nu', 'vimrc/init.vim',
    '-i', 'NONE',
    '-n',
    '-es',
    '-S', 'vimrc/scripts/generate_keymaps_doc.vim',
    '-c', 'qall!'
  )
  & git diff --quiet -- vimrc/docs/keymaps.md
  if ($LASTEXITCODE -ne 0) {
    & git --no-pager diff -- vimrc/docs/keymaps.md | Write-Host
    throw 'vimrc/docs/keymaps.md is out of date; regenerate and commit it'
  }
  Write-Host 'PASS single-source-docs: vimrc/docs/keymaps.md matches registry'

  Write-Host '==> verify_all passed (3/3 assertions)'
}
finally {
  Pop-Location
}
