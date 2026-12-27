# =============================================================================
# MCG Emacs Configuration Makefile
# =============================================================================

# OS Detection - Best Practice: 先识别原生 Windows，避免 cmd 解析 /dev/null 产生噪声
ifeq ($(OS),Windows_NT)
    IS_UNIX := 0
else ifneq ($(shell command -v uname 2>/dev/null),)
    IS_UNIX := 1
else ifneq ($(shell command -v rm 2>/dev/null),)
    IS_UNIX := 1
else
    IS_UNIX := 0
endif

# Define Emacs variable
EM ?= emacs
TANGLE_SETUP = (progn (prefer-coding-system 'utf-8-unix) (setq default-buffer-file-coding-system 'utf-8-unix coding-system-for-read 'utf-8-unix coding-system-for-write 'utf-8-unix org-confirm-babel-evaluate nil) (require 'ob-tangle) (defun mcg-batch-tangle-to-file (source target) (make-directory (file-name-directory target) t) (let* ((temp-dir (make-temp-file (string ?m ?c ?g ?- ?t ?a ?n ?g ?l ?e ?-) t)) (temp-source (expand-file-name (file-name-nondirectory source) temp-dir)) (generated (expand-file-name (file-name-nondirectory target) temp-dir)) files) (unwind-protect (progn (copy-file source temp-source t) (setq files (org-babel-tangle-file temp-source)) (copy-file generated target t) files) (delete-directory temp-dir t)))))
EE ?= $(EM) -Q --batch --eval "$(TANGLE_SETUP)"

# Source and target directories
SRC_DIR = config-org
DST_DIR = site-lisp/config
EXT_DIR = site-lisp/extensions

# Git repository root (relative to emacs/)
ROOT_DIR = ..

# Directories to process
DIRS = core modules/ui modules/editor modules/completion modules/tools modules/enhance modules/org modules/writing modules/lang

# =============================================================================
# Build System
# =============================================================================

.PHONY: ensure-private-config-file

# Create ignored machine-local private config when it does not exist.
ensure-private-config-file:
ifeq ($(IS_UNIX),1)
	@mkdir -p $(DST_DIR)/private
	@if test -f $(DST_DIR)/private/config.el; then echo "Preserving existing private config.el"; else printf '%s\n' ';; -*- lexical-binding: t; -*-' '' ';; Put machine-local settings and secrets here.' > $(DST_DIR)/private/config.el; fi
else
	@powershell -Command "if (-not (Test-Path '$(DST_DIR)/private')) { New-Item -ItemType Directory -Path '$(DST_DIR)/private' -Force | Out-Null }; if (Test-Path '$(DST_DIR)/private/config.el') { Write-Host 'Preserving existing private config.el' } else { Set-Content -Path '$(DST_DIR)/private/config.el' -Encoding UTF8 -Value @(';; -*- lexical-binding: t; -*-', '', ';; Put machine-local settings and secrets here.') }"
endif

# Template function - cross-platform
define tangle_template
build-$(subst /,-,$(1)): $(patsubst $(SRC_DIR)/$(1)/%.org, $(DST_DIR)/$(1)/%.el, $(wildcard $(SRC_DIR)/$(1)/*.org))

$(DST_DIR)/$(1)/%.el: $(SRC_DIR)/$(1)/%.org
ifeq ($(IS_UNIX),1)
	@mkdir -p $(DST_DIR)/$(1)
else
	@powershell -Command "if (-not (Test-Path '$(DST_DIR)/$(1)')) { New-Item -ItemType Directory -Path '$(DST_DIR)/$(1)' -Force | Out-Null }"
endif
	@echo Tangling: $$< to $$@
	$(EE) --eval "(mcg-batch-tangle-to-file \"$$<\" \"$$@\")"
endef

# init.el special handling
$(DST_DIR)/init.el: $(SRC_DIR)/init.org
ifeq ($(IS_UNIX),1)
	@mkdir -p $(DST_DIR)
else
	@powershell -Command "if (-not (Test-Path '$(DST_DIR)')) { New-Item -ItemType Directory -Path '$(DST_DIR)' -Force | Out-Null }"
endif
	@echo Tangling: $< to $@
	$(EE) --eval "(mcg-batch-tangle-to-file \"$<\" \"$@\")"

# top-level init.el entrypoint for using emacs/ as ~/.emacs.d
init.el: config-org/root-init.org
	@echo Tangling: $< to $@
	$(EE) --eval "(mcg-batch-tangle-to-file \"$<\" \"$(abspath init.el)\")"

# top-level early-init.el for using emacs/ as ~/.emacs.d
early-init.el: config-org/early-init.org
	@echo Tangling: $< to $@
	$(EE) --eval "(mcg-batch-tangle-to-file \"$<\" \"$(abspath early-init.el)\")"

# Generated early-init.el stays in the repository; installation is explicit.
$(DST_DIR)/early-init.el: $(SRC_DIR)/early-init.org
ifeq ($(IS_UNIX),1)
	@mkdir -p $(DST_DIR)
else
	@powershell -Command "if (-not (Test-Path '$(DST_DIR)')) { New-Item -ItemType Directory -Path '$(DST_DIR)' -Force | Out-Null }"
endif
	@echo Tangling: $< to $@
	$(EE) --eval "(mcg-batch-tangle-to-file \"$<\" \"$@\")"

install-early-init: $(DST_DIR)/early-init.el
ifeq ($(IS_UNIX),1)
	@echo Copying early-init.el to ~/.emacs.d/
	@mkdir -p ~/.emacs.d && cp -f $(DST_DIR)/early-init.el ~/.emacs.d/early-init.el
else
	@echo Copying early-init.el to $(APPDATA)/.emacs.d/
	@powershell -NoProfile -Command "if (-not (Test-Path '$(APPDATA)/.emacs.d')) { New-Item -ItemType Directory -Path '$(APPDATA)/.emacs.d' -Force | Out-Null }; Copy-Item '$(DST_DIR)/early-init.el' '$(APPDATA)/.emacs.d/early-init.el' -Force"
endif

$(DST_DIR)/private/config-example.el: $(SRC_DIR)/private/config-example.org
ifeq ($(IS_UNIX),1)
	@mkdir -p $(DST_DIR)/private
else
	@powershell -Command "if (-not (Test-Path '$(DST_DIR)/private')) { New-Item -ItemType Directory -Path '$(DST_DIR)/private' -Force | Out-Null }"
endif
	@echo Tangling: $< to $@
	$(EE) --eval "(mcg-batch-tangle-to-file \"$<\" \"$@\")"

# Generate all directory rules
$(foreach dir,$(DIRS),$(eval $(call tangle_template,$(dir))))

# Generate repository-local files without installing or creating private config.
generate: init.el early-init.el $(DST_DIR)/early-init.el $(DST_DIR)/init.el $(DST_DIR)/private/config-example.el $(foreach dir,$(DIRS),build-$(subst /,-,$(dir)))

.PHONY: generate install-early-init $(foreach dir,$(DIRS),build-$(subst /,-,$(dir)))

# 主构建目标
all: ensure-private-config-file init.el early-init.el $(DST_DIR)/early-init.el $(DST_DIR)/init.el $(DST_DIR)/private/config-example.el $(foreach dir,$(DIRS),build-$(subst /,-,$(dir))) install-early-init
	@echo [OK] Configuration generated from Org files!

# Tangle single directory
# Usage: make tangle-dir DIR=core or make tangle-dir DIR=modules/ui
tangle-dir:
ifndef DIR
	$(error DIR is required. Usage: make tangle-dir DIR=core)
endif
ifeq ($(filter $(DIR),$(DIRS)),)
	$(error Unsupported DIR: $(DIR). Choose one of: $(DIRS))
endif
	$(MAKE) build-$(subst /,-,$(DIR))
	@echo [OK] Tangled $(DIR)

# Tangle 单个文件 (手动指定)
# 用法: make tangle-file FILE=config-org/modules/editor/init-defaults.org
tangle-file:
ifndef FILE
	$(error FILE is required. Usage: make tangle-file FILE=config-org/modules/editor/init-defaults.org)
endif
	@echo Tangling: $(FILE)
	$(EE) --eval "(let* ((source \"$(FILE)\") (relative (file-relative-name source \"$(SRC_DIR)/\"))) (cond ((string= relative \"root-init.org\") (mcg-batch-tangle-to-file source (expand-file-name \"init.el\" default-directory))) ((string= relative \"early-init.org\") (mcg-batch-tangle-to-file source (expand-file-name \"$(DST_DIR)/early-init.el\" default-directory)) (mcg-batch-tangle-to-file source (expand-file-name \"early-init.el\" default-directory))) (t (let* ((target-dir (expand-file-name (or (file-name-directory relative) \"\") \"$(DST_DIR)/\")) (target (expand-file-name (concat (file-name-base source) \".el\") target-dir))) (mcg-batch-tangle-to-file source target)))))"
	@echo [OK] Tangled $(FILE)

# Clean generated files
# `private/' holds machine-local configuration and is never generated, so
# cleaning generated files must leave it alone instead of deleting secrets.
clean:
	@echo Cleaning generated files in $(DST_DIR)/...
ifeq ($(IS_UNIX),1)
	@find $(DST_DIR) -path '$(DST_DIR)/private' -prune -o -name '*.el' -type f -delete 2>/dev/null || true
else
	@powershell -Command "if (Test-Path '$(DST_DIR)') { Get-ChildItem -Path '$(DST_DIR)' -Filter '*.el' -Recurse | Where-Object FullName -notlike '*\\private\\*' | Remove-Item -Force }"
endif
	@echo "[OK] Generated .el files cleaned (private/ preserved)!"

# Clean all generated files, preserving the user's private/ directory.
clean-all:
	@echo Cleaning all generated files...
ifeq ($(IS_UNIX),1)
	@if [ -d "$(DST_DIR)" ]; then find "$(DST_DIR)" -mindepth 1 -maxdepth 1 ! -name private -exec rm -rf {} +; fi
else
	@powershell -Command "if (Test-Path '$(DST_DIR)') { Get-ChildItem -Path '$(DST_DIR)' -Force | Where-Object Name -ne 'private' | Remove-Item -Recurse -Force }"
endif
	@echo "[OK] All generated files cleaned (private/ preserved)!"

# Show file list
list:
	@echo Source .org files:
ifeq ($(IS_UNIX),1)
	@find $(SRC_DIR) -name '*.org' ! -name 'README.org' ! -name 'README.md' 2>/dev/null | sed 's|^$(SRC_DIR)/||' | sed 's|^|  |'
else
	@powershell -Command "Get-ChildItem -Path '$(SRC_DIR)' -Filter '*.org' -Recurse | Where-Object { $$_.Name -ne 'README.org' -and $$_.Name -ne 'README.md' } | ForEach-Object { Write-Host ('  ' + $$_.FullName.Substring((Get-Location).Path.Length + 1)) }"
endif
	@echo ""
	@echo Target .el files:
ifeq ($(IS_UNIX),1)
	@if [ -d "$(DST_DIR)" ]; then find $(DST_DIR) -name '*.el' -type f 2>/dev/null | sed 's|^$(DST_DIR)/||' | sed 's|^|  |'; fi
else
	@powershell -Command "if (Test-Path '$(DST_DIR)') { Get-ChildItem -Path '$(DST_DIR)' -Filter '*.el' -Recurse | ForEach-Object { Write-Host ('  ' + $$_.FullName.Substring((Get-Location).Path.Length + 1)) } }"
endif

.PHONY: all tangle-dir tangle-file clean clean-all list

# =============================================================================
# Byte Compile
# =============================================================================

elc: generate
	@echo Byte-compiling configuration files...
	$(EM) -Q --batch -l scripts/compile-config.el \
		--eval "(mcg-compile-config)"
	@echo [OK] Byte compilation complete!

# .elc shadows .eln in `load', so clear them or the eln never gets used.
native: generate clean-elc
	@echo Native-compiling configuration files into .cache/eln-cache...
	$(EM) -Q --batch -l scripts/compile-config.el \
		--eval "(mcg-compile-config :native t)"
	@echo [OK] Native compilation complete!

# Compile first so the tests below exercise the compiled code, not the sources.
check: elc test
	@echo [OK] Tests and compilation gate passed!

clean-elc:
	@echo Cleaning .elc files...
ifeq ($(IS_UNIX),1)
	@find $(DST_DIR) -name '*.elc' -type f -delete 2>/dev/null || true
else
	@powershell -Command "Get-ChildItem -Path '$(DST_DIR)' -Filter '*.elc' -Recurse | Remove-Item -Force"
endif
	@echo [OK] .elc files cleaned!

compile: all elc

compile-native: all native

.PHONY: elc native check clean-elc compile compile-native

# =============================================================================
# Testing
# =============================================================================

test: generate
	@echo Running tests...
	$(EM) -Q --batch \
		-L "$(DST_DIR)" \
		-L "$(DST_DIR)/core" \
		-l test/run-tests.el \
		-f ert-run-tests-batch-and-exit

test-verbose: generate
	@echo Running tests (verbose)...
	$(EM) -Q --batch \
		-L "$(DST_DIR)" \
		-L "$(DST_DIR)/core" \
		-l test/run-tests.el \
		--eval "(ert-run-tests-batch-and-exit t)"

profile-startup:
	@echo Profiling startup module load times...
ifeq ($(IS_UNIX),1)
	@mkdir -p .cache
	@$(EM) -Q --batch -l scripts/profile-startup.el 2>.cache/profile-startup-stderr.log || (cat .cache/profile-startup-stderr.log; exit 1)
else
	@cmd /C "if not exist .cache mkdir .cache"
	@cmd /C "$(EM) -Q --batch -l scripts/profile-startup.el 2>.cache\profile-startup-stderr.log || (type .cache\profile-startup-stderr.log & exit /b 1)"
endif

.PHONY: test test-verbose profile-startup

# =============================================================================
# Git Submodule 管理
# =============================================================================

# 初始化所有 Git Submodules (gsb = git submodule bootstrap)
gsb:
	@echo Step 1: Initializing all submodules...
	git -C $(ROOT_DIR) submodule update --init --recursive --force
	@echo [OK] Submodules initialized!

# 切换所有子模块到主分支 (gsbr = git submodule branch)
gsbr:
	@echo Step 2: Switching all submodules to main branch...
	git -C $(ROOT_DIR) submodule foreach ' \
		git show-ref --verify --quiet refs/remotes/origin/main && git checkout main || \
		git show-ref --verify --quiet refs/remotes/origin/master && git checkout master || \
		echo "No main/master branch found for $$name" \
	'
	@echo [OK] Submodules branch switched!

# 更新所有子模块到最新 (gsu = git submodule update)
gsu:
	@echo Step 3: Pulling latest updates for all submodules...
	git -C $(ROOT_DIR) submodule foreach 'git pull --rebase 2>/dev/null || echo "Failed to pull $$name"'
	@echo [OK] All submodules updated!

# 一键同步所有子模块：初始化 + 切换分支 + 更新 (gss = git submodule sync all)
gss: gsb gsbr gsu
	@echo [OK] All submodules synced!

# 重置所有子模块到远程 HEAD (gsr = git submodule reset)
gsr:
	@echo Resetting all submodules to remote HEAD...
	git -C $(ROOT_DIR) submodule foreach 'git reset --hard origin/$$(git rev-parse --abbrev-ref HEAD)'
	@echo [OK] Submodules reset completed!

# 添加新子模块 (gsa = git submodule add)
# 用法: make gsa URL=https://github.com/user/repo CAT=git NAME=magit
gsa:
ifndef URL
	$(error URL is required. Usage: make gsa URL=https://github.com/user/repo CAT=category NAME=package)
endif
ifndef CAT
	$(error CAT is required. Usage: make gsa URL=https://github.com/user/repo CAT=category NAME=package)
endif
ifndef NAME
	$(error NAME is required. Usage: make gsa URL=https://github.com/user/repo CAT=category NAME=package)
endif
	@echo Adding submodule: $(NAME) to $(CAT)...
	git -C $(ROOT_DIR) submodule add $(URL) emacs/$(EXT_DIR)/$(CAT)/$(NAME)
	@echo [OK] Submodule $(NAME) added!

# 移除子模块 (gsrm = git submodule remove)
# 用法: make gsrm CAT=git NAME=magit
gsrm:
ifndef CAT
	$(error CAT is required. Usage: make gsrm CAT=category NAME=package)
endif
ifndef NAME
	$(error NAME is required. Usage: make gsrm CAT=category NAME=package)
endif
	@echo Removing submodule: $(CAT)/$(NAME)...
	git -C $(ROOT_DIR) submodule deinit -f emacs/$(EXT_DIR)/$(CAT)/$(NAME)
	git -C $(ROOT_DIR) rm -f emacs/$(EXT_DIR)/$(CAT)/$(NAME)
	-powershell -Command "Remove-Item -Recurse -Force '$(ROOT_DIR)/.git/modules/emacs/$(EXT_DIR)/$(CAT)/$(NAME)' -ErrorAction SilentlyContinue"
	@echo [OK] Submodule $(NAME) removed!

# 同步 .gitmodules URL
gsync:
	@echo Syncing submodule URLs...
	git -C $(ROOT_DIR) submodule sync --recursive
	@echo [OK] Submodule URLs synced!

# 检查子模块状态
gsst:
	@echo Checking Git Submodules status...
	git -C $(ROOT_DIR) submodule status

# 编译扩展到 .cache/ext-elc，避免写入子模块目录
compile-ext: generate
	@echo Compiling extension .el files into .cache/ext-elc...
	$(EM) -Q --batch -l scripts/compile-ext.el --eval "(mcg-compile-extensions)"
	@echo [OK] Extensions compiled!

clean-ext:
	@echo Cleaning extension .elc caches...
ifeq ($(IS_UNIX),1)
	@rm -rf .cache/ext-elc
	@find $(EXT_DIR) -name '*.elc' -type f -delete 2>/dev/null || true
else
	@powershell -Command "if (Test-Path '.cache/ext-elc') { Remove-Item -Recurse -Force '.cache/ext-elc' }; Get-ChildItem -Path '$(EXT_DIR)' -Filter '*.elc' -Recurse -ErrorAction SilentlyContinue | Remove-Item -Force"
endif
	@echo [OK] Extension .elc caches cleaned!

# 生成扩展 autoload 缓存（.cache/autoloads/mcg-autoloads.el）
autoloads: generate
	@echo Generating extension autoloads into .cache/autoloads...
	$(EM) -Q --batch --eval "(setq load-prefer-newer t)" -L "$(DST_DIR)/core" -l core-autoload --eval "(mcg-generate-autoloads t)"
	@echo [OK] Extension autoloads generated!

clean-autoloads:
	@echo Cleaning extension autoload cache...
ifeq ($(IS_UNIX),1)
	@rm -rf .cache/autoloads
else
	@powershell -Command "if (Test-Path '.cache/autoloads') { Remove-Item -Recurse -Force '.cache/autoloads' }"
endif
	@echo [OK] Extension autoload cache cleaned!

# 根据快捷键注册表生成 KEYBINDINGS.org / KEYBINDINGS.zh-CN.org
keybindings: generate
	@echo Generating KEYBINDINGS reference...
	$(EM) -Q --batch -l scripts/generate-keybindings-doc.el \
		--eval "(mcg-generate-keybindings-doc-batch)"
	@echo [OK] KEYBINDINGS reference generated!

# 快捷别名
init: gsb
update: gsu
status: gsst
up: gsu
st: gsst

.PHONY: gsb gsbr gsu gss gsr gsa gsrm gsync gsst compile-ext clean-ext autoloads clean-autoloads keybindings init update status up st

# =============================================================================
# 完整构建
# =============================================================================

build: gsb all compile-ext elc native
	@echo [OK] Full build complete!

.PHONY: build

# =============================================================================
# Help
# =============================================================================

help:
	@echo MCG Emacs Configuration Makefile
	@echo ================================
	@echo.
	@echo Build:
	@echo   make all        - Generate config from Org files (default)
	@echo   make generate   - Generate repository-local config without installation
	@echo   make compile    - Generate and byte-compile config
	@echo   make build      - Full build: init submodules + generate + compile + native
	@echo   make check      - Tests plus byte-compile gate (fails on compile errors)
	@echo   make clean      - Clean generated .el files
	@echo   make clean-all  - Clean all generated files
	@echo   make list       - List source and target files
	@echo.
	@echo Byte Compile:
	@echo   make elc        - Byte-compile config files (gate: non-zero on errors)
	@echo   make native     - Native-compile config into .cache/eln-cache
	@echo   make compile-ext - Byte-compile extensions into .cache/ext-elc
	@echo   make autoloads   - Generate extension autoloads into .cache/autoloads
	@echo   make keybindings - Regenerate KEYBINDINGS.org from the registry
	@echo   make clean-elc   - Clean config .elc files
	@echo   make clean-ext   - Clean extension .elc caches
	@echo   make clean-autoloads - Clean extension autoload cache
	@echo.
	@echo Git Submodule Management:
	@echo   make gsb        - Initialize all submodules (init)
	@echo   make gsbr       - Switch submodules to main/master branch
	@echo   make gsu        - Update all submodules to latest (up)
	@echo   make gss        - Sync all: init + branch + update
	@echo   make gsr        - Reset submodules to remote HEAD
	@echo   make gsst       - Check submodule status (st)
	@echo   make gsync      - Sync .gitmodules URLs
	@echo   make gsa        - Add submodule (URL=... CAT=... NAME=...)
	@echo   make gsrm       - Remove submodule (CAT=... NAME=...)
	@echo.
	@echo Testing:
	@echo   make test       - Generate repository-local config and run all tests
	@echo   make profile-startup - Show startup module load times
	@echo.
	@echo Quick shortcuts: init=gsb, up=gsu, st=gsst, h=help

h: help

.PHONY: help h

# 默认目标
.DEFAULT_GOAL := all
