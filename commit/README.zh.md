[English](README.md)

# 提交规范

Commitizen + commitlint + husky，用于在项目中统一 Git 提交信息。

## 文件

- `package.json` — 工具依赖与脚本（`commit`、`prepare`、`lint:lint-staged`、`format`、`lint:stylelint`）
- `.cz-config.cjs` — Commitizen 适配器配置（提交类型、scope）
- `commitlint.config.js` — Commitlint 规则（类型列表与 `.cz-config.cjs` 保持一致）
- `.lintstagedrc.cjs` — lint-staged 配置
- `.husky/commit-msg` — 执行 `commitlint`
- `.husky/pre-commit` — 执行 `lint-staged`
- `eslint.config.js` — ESLint 9 flat config
- `.prettierrc` / `.prettierignore` — Prettier 配置
- `.stylelintrc.json` / `.stylelintignore` — Stylelint 配置

`node_modules/` 与 `pnpm-lock.yaml` 已 gitignore — 复制到项目后请先执行 `pnpm install`。

## 用法

```sh
pnpm install
pnpm run commit        # Commitizen 交互式提交
pnpm exec commitlint   # 校验提交信息
pnpm exec lint-staged  # 对暂存文件运行检查
```
