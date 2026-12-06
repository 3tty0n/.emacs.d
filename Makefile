EMACS ?= emacs

ELC := init.elc config.elc site-lisp/my-lazy-package.elc

.PHONY: all quickstart recompile-packages clean profile

all: $(ELC) quickstart

# Compile against the same use-package settings as config.el.
%.elc: %.el build.el
	$(EMACS) -Q --batch -l build.el -f batch-byte-compile $<

config.elc: site-lisp/my-lazy-package.elc

quickstart:
	$(EMACS) -Q --batch --eval '(progn (setq package-quickstart t) (package-initialize) (package-quickstart-refresh))'

# Rebuild installed packages after upgrading Emacs, then refresh autoloads.
recompile-packages:
	$(EMACS) -Q --batch --eval '(progn (require (quote package)) (package-initialize) (package-recompile-all))'
	$(MAKE) quickstart

# Startup time (in a real frame; batch mode skips GUI-only setup).  GUI Emacs
# sends `message' to the frame, not stdout, so the result goes through a file.
profile:
	@rm -f /tmp/emacs-init-time.txt
	$(EMACS) --eval '(run-with-timer 5 nil (lambda () (with-temp-file "/tmp/emacs-init-time.txt" (insert (format "Emacs loaded in %s with %d GCs" (emacs-init-time) gcs-done))) (run-at-time 0.3 nil (lambda () (kill-emacs)))))' >/dev/null 2>&1
	@cat /tmp/emacs-init-time.txt 2>/dev/null || echo "profile failed: no timing file"
	@rm -f /tmp/emacs-init-time.txt

clean:
	$(RM) $(ELC) package-quickstart.elc early-init.elc
