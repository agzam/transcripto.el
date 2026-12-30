EMACS ?= emacs
ELPA_DIR = $(CURDIR)/.elpa
SANDBOX_DIR = $(CURDIR)/.sandbox
AUTOLOADS = $(CURDIR)/transcripto-autoloads.el
PACKAGE_FILES = transcripto.el transcripto-whisper-cpp.el transcripto-ytdlp.el transcripto-menu.el transcripto-embark.el
UNIT_TESTS = test/transcripto-tests.el test/transcripto-whisper-cpp-tests.el test/transcripto-ytdlp-tests.el \
	test/transcripto-queue-tests.el test/transcripto-sources-tests.el test/transcripto-menu-tests.el
EMBARK_TESTS = test/transcripto-embark-tests.el
JOBS ?= 4

# Every Emacs invocation runs against a repo-local user-emacs-directory, so
# nothing touches the developer's real ~/.emacs.d (eln cache, auto-save list,
# package dir).
EMACS_BATCH = $(EMACS) -Q --batch --init-directory "$(SANDBOX_DIR)" \
	--eval "(setq package-user-dir \"$(ELPA_DIR)\")" \
	--eval "(require 'package)" \
	--eval "(add-to-list 'package-archives '(\"melpa\" . \"https://melpa.org/packages/\"))" \
	--eval "(package-initialize)"

EMACS_SANDBOX = $(EMACS) -Q --init-directory "$(SANDBOX_DIR)" \
	--eval "(setq package-user-dir \"$(ELPA_DIR)\")" \
	--eval "(require 'package)" \
	--eval "(package-initialize)"

# Runs the command after it with a HOME and a TMPDIR of its own, outside the
# repo and deleted at the end: a mutated path or deletion guard would reach
# the developer's files otherwise.
ISOLATED = sh -c 'dir=$$(mktemp -d) && mkdir "$$dir/home" "$$dir/tmp" && \
	HOME="$$dir/home" TMPDIR="$$dir/tmp" XDG_DATA_HOME= "$$@"; \
	status=$$?; rm -rf "$$dir"; exit $$status' isolated

.PHONY: help deps test embark test-embark test-integration test-keys mutate check-compile check-autoloads lint sandbox clean

help:
	@echo "Available commands:"
	@echo "  make deps             Install dependencies into .elpa"
	@echo "  make test             Run unit tests"
	@echo "  make test-embark      Run the Embark tests against a real Embark"
	@echo "  make test-integration Run whisper-cli on the jfk.wav sample (skipped without whisper-cli)"
	@echo "  make test-keys        Type into emacs -nw, plain and evil, with the real programs"
	@echo "  make mutate           Grade the tests with mutante (FILE, DEFUNS)"
	@echo "  make check-compile    Byte-compile with warnings as errors"
	@echo "  make check-autoloads  Generate and load autoloads"
	@echo "  make lint             Run package-lint and checkdoc"
	@echo "  make sandbox          Launch emacs -Q with transcripto loaded"
	@echo "  make clean            Remove build artifacts"

$(SANDBOX_DIR):
	@mkdir -p "$(SANDBOX_DIR)"

# transient is built into Emacs 29+, and package-install on the bare symbol
# keeps the built-in; the archive descriptor installs the MELPA version.
# test-check, spec and mutante are not on MELPA; package-vc-install records
# each clone in the sandbox and fails when that directory is missing.
$(ELPA_DIR): | $(SANDBOX_DIR)
	@echo "Installing dependencies..."
	$(EMACS_BATCH) \
	--eval "(package-refresh-contents)" \
	--eval "(package-install (cadr (assq 'transient package-archive-contents)))" \
	--eval "(package-install 'buttercup)" \
	--eval "(package-install 'package-lint)" \
	--eval "(package-vc-install \"https://github.com/agzam/test-check.el\")" \
	--eval "(package-vc-install \"https://github.com/agzam/spec.el\")" \
	--eval "(package-vc-install \"https://github.com/agzam/mutante.el\")"

deps: $(ELPA_DIR)

test: $(ELPA_DIR)
	$(ISOLATED) $(EMACS_BATCH) --directory . --directory test \
	--eval "(setq buttercup-stack-frame-style 'omit)" \
	$(foreach file,$(UNIT_TESTS),-l $(file)) \
	--funcall buttercup-run

# Embark is a test-only dependency: deps leaves it out so the unit tests prove
# the package works without it, and this target installs it on demand.
embark: $(ELPA_DIR)
	$(EMACS_BATCH) \
	--eval "(unless (package-installed-p 'embark) (package-refresh-contents) (package-install 'embark))"

test-embark: embark
	$(ISOLATED) $(EMACS_BATCH) --directory . --directory test \
	--eval "(setq buttercup-stack-frame-style 'omit)" \
	$(foreach file,$(EMBARK_TESTS),-l $(file)) \
	--funcall buttercup-run

# make mutate FILE=transcripto.el DEFUNS='^transcripto--wrap-text$'
# $(value DEFUNS) keeps the $ that anchors the regexp from make's expansion.
# Only the Embark tests call the defuns of transcripto-embark.el.
mutate: $(if $(filter transcripto-embark.el,$(FILE)),embark,$(ELPA_DIR))
	$(ISOLATED) $(EMACS_BATCH) --directory . --directory test \
	-l mutante -f mutante-batch-and-exit \
	--jobs $(JOBS) --defuns '$(value DEFUNS)' $(FILE) \
	-- $(if $(filter transcripto-embark.el,$(FILE)),$(EMBARK_TESTS),$(UNIT_TESTS))

# Fetches the tiny.en model, and jfk.wav where whisper-cli came without it,
# into .models on the first run.  Without whisper-cli, as in CI, the specs
# skip themselves.
test-integration: $(ELPA_DIR)
	$(EMACS_BATCH) --directory . --directory test \
	--eval "(setq buttercup-stack-frame-style 'omit)" \
	-l test/transcripto-whisper-cpp-integration-tests.el \
	--funcall buttercup-run

# TRANSCRIPTO_KEYS_REV=origin/main types the same into that revision.  Evil is
# a test-only dependency like Embark, installed on demand.
test-keys: $(ELPA_DIR)
	$(EMACS_BATCH) \
	--eval "(unless (package-installed-p 'evil) (package-refresh-contents) (package-install 'evil))"
	$(EMACS_BATCH) --directory . --directory test -l test/transcripto-keys.el -f transcripto-keys-main

# batch-byte-compile exits 1 when any file fails; byte-compile-file only
# returns nil, which a plain --eval would drop.
check-compile: $(ELPA_DIR)
	@echo "Checking byte-compilation..."
	$(EMACS_BATCH) --directory . \
	--eval "(setq byte-compile-error-on-warn t)" \
	-f batch-byte-compile $(PACKAGE_FILES); status=$$?; rm -f *.elc; exit $$status

check-autoloads:
	@echo "Generating and loading autoloads..."
	rm -f "$(AUTOLOADS)"
	$(EMACS) -Q --batch --init-directory "$(SANDBOX_DIR)" \
	--eval "(require 'loaddefs-gen)" \
	--eval "(loaddefs-generate \"$(CURDIR)\" \"$(AUTOLOADS)\")" \
	--eval "(load \"$(AUTOLOADS)\" nil 'nomessage)"

# checkdoc's verb check is on in Emacs 29 and 30 and off from 31; pinning it on
# makes every Emacs report the same docstring findings.
# package-lint takes the prefix of a secondary file from its own name unless
# the main file is named; every file here shares the transcripto prefix.
lint: $(ELPA_DIR)
	@echo "Running package-lint..."
	$(EMACS_BATCH) --directory . \
	--eval "(require 'package-lint)" \
	--eval "(setq package-lint-main-file \"$(CURDIR)/transcripto.el\")" \
	-f package-lint-batch-and-exit $(PACKAGE_FILES)
	@echo "Running checkdoc..."
	$(EMACS_BATCH) --directory . \
	--eval "(require 'checkdoc)" \
	--eval "(require 'subr-x)" \
	--eval "(setq checkdoc-verb-check-experimental-flag t)" \
	--eval "(mapc #'checkdoc-file '($(patsubst %,\"%\",$(PACKAGE_FILES))))" \
	--eval "(when-let* ((buf (get-buffer \"*Warnings*\"))) \
	           (when (< 0 (buffer-size buf)) (kill-emacs 1)))"

sandbox: $(ELPA_DIR)
	$(EMACS_SANDBOX) --directory . \
	--eval "(require 'transcripto)" \
	--eval "(message \"transcripto sandbox: package loaded\")"

clean:
	@echo "Cleaning build artifacts..."
	rm -f *.elc test/*.elc "$(AUTOLOADS)"
	rm -rf $(ELPA_DIR) $(SANDBOX_DIR)
