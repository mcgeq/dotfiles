# zig-analyzer (vendored)

Zig LSP server that `lsp-bridge` starts through the `zls.json` written by
`mcg-zig-analyzer--ensure-langserver-config`. Selected by default when
`mcg-zig-lsp-server` is `'zig-analyzer`.

- version: 0.5.2 (from `CHANGELOG.md`, confirmed by `zig-analyzer.exe --version`)
- upstream: <https://github.com/jinzhongjia/zig-analyzer>
- release: <https://github.com/jinzhongjia/zig-analyzer/releases/tag/v0.5.2>
- platform: Windows x86_64 build, committed as-is (`zig-analyzer.exe`, 8.4 MB)
- zig requirement: 0.17.0 / 0.17.1 for `build.zig` projects; override with
  `mcg-zig-analyzer-zig-path` if your global `zig` is older
- lookup order in `mcg-zig--analyzer-executable`:
  `mcg-zig-analyzer-executable` → this directory → `executable-find`
- macOS / Linux: the vendored binary is Windows-only; put a native build on
  `PATH`, or set `mcg-zig-lsp-server` to `'zls`
- upgrading: replace `zig-analyzer.exe`, `README.md`, `CHANGELOG.md`,
  `LICENSE`, bump the version above, then run `make check`
