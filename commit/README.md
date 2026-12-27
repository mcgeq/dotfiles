[中文](README.zh.md)

# Commit Standardization

Commitizen + commitlint + husky for standardized Git commit messages across projects.

## Files

- `package.json` — Tooling dependencies and scripts (`commit`, `prepare`, `lint:lint-staged`, `format`, `lint:stylelint`)
- `.cz-config.cjs` — Commitizen adapter config (commit types, scopes)
- `commitlint.config.js` — Commitlint rules (type list kept in sync with `.cz-config.cjs`)
- `.lintstagedrc.cjs` — Lint-staged config
- `.husky/commit-msg` — runs `commitlint`
- `.husky/pre-commit` — runs `lint-staged`
- `eslint.config.js` — ESLint 9 flat config
- `.prettierrc` / `.prettierignore` — Prettier config
- `.stylelintrc.json` / `.stylelintignore` — Stylelint config

`node_modules/` and `pnpm-lock.yaml` are gitignored — run `pnpm install` after copying these files into a project.

## Usage

```sh
pnpm install
pnpm run commit        # Commitizen interactive commit
pnpm exec commitlint   # Validate commit message
pnpm exec lint-staged  # Run linters on staged files
```
