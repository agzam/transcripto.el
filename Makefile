EMACS ?= emacs
ELPA_DIR = $(CURDIR)/.elpa
SANDBOX_DIR = $(CURDIR)/.sandbox
AUTOLOADS = $(CURDIR)/transcripto-autoloads.el
PACKAGE_FILES = transcripto.el transcripto-whisper-cpp.el transcripto-ytdlp.el transcripto-menu.el transcripto-embark.el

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

.PHONY: help deps test test-integration check-compile check-autoloads lint sandbox clean

help:
	@echo "Available commands:"
	@echo "  make deps             Install dependencies into .elpa"
	@echo "  make test             Run unit tests"
	@echo "  make test-integration Run whisper-cli on the jfk.wav sample (skipped without whisper-cli)"
	@echo "  make check-compile    Byte-compile with warnings as errors"
	@echo "  make check-autoloads  Generate and load autoloads"
	@echo "  make lint             Run package-lint and checkdoc"
	@echo "  make sandbox          Launch emacs -Q with transcripto loaded"
	@echo "  make clean            Remove build artifacts"

# transient is built into Emacs 29+, and package-install on the bare symbol
# keeps the built-in; the archive descriptor installs the MELPA version.
$(ELPA_DIR):
	@echo "Installing dependencies..."
	$(EMACS_BATCH) \
	--eval "(package-refresh-contents)" \
	--eval "(package-install (cadr (assq 'transient package-archive-contents)))" \
	--eval "(package-install 'buttercup)" \
	--eval "(package-install 'package-lint)"

deps: $(ELPA_DIR)

test: $(ELPA_DIR)
	$(EMACS_BATCH) --directory . \
	--eval "(setq buttercup-stack-frame-style 'omit)" \
	-l test/transcripto-tests.el \
	-l test/transcripto-whisper-cpp-tests.el \
	-l test/transcripto-ytdlp-tests.el \
	-l test/transcripto-queue-tests.el \
	-l test/transcripto-sources-tests.el \
	-l test/transcripto-menu-tests.el \
	--funcall buttercup-run

# Embark is a test-only dependency: deps leaves it out so the unit tests prove
# the package works without it, and this target installs it on demand.
test-embark: $(ELPA_DIR)
	$(EMACS_BATCH) \
	--eval "(unless (package-installed-p 'embark) (package-refresh-contents) (package-install 'embark))"
	$(EMACS_BATCH) --directory . \
	--eval "(setq buttercup-stack-frame-style 'omit)" \
	-l test/transcripto-embark-tests.el \
	--funcall buttercup-run

# Fetches the tiny.en model into .models on the first run; the specs skip
# themselves when whisper-cli or its jfk.wav sample is absent, as in CI.
test-integration: $(ELPA_DIR)
	$(EMACS_BATCH) --directory . \
	--eval "(setq buttercup-stack-frame-style 'omit)" \
	-l test/transcripto-whisper-cpp-integration-tests.el \
	--funcall buttercup-run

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
