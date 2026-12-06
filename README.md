# .emacs.d

Personal Emacs configuration (Emacs 30+; developed on 31).

Installation:

```shell
$ git clone --recursive git@github.com:3tty0n/.emacs.d.git ~/.emacs.d
$ cd ~/.emacs.d && make
```

| Path | Role |
| --- | --- |
| `early-init.el` | GC/UI tweaks, package quickstart |
| `init.el` | load-path and module list |
| `lisp/init-package.el` | use-package bootstrap, lazy installs (`site-lisp/my-lazy-package.el`) |
| `lisp/init-env.el` | cached shell `PATH`, server, terminal mouse |
| `lisp/init-core.el` | editing, history, large-file safeguards |
| `lisp/init-ui.el` | theme, modeline, line numbers, tabs, dashboard |
| `lisp/init-input.el` | Japanese input (ddskk) |
| `lisp/init-completion.el` | vertico / consult / company / projectile |
| `lisp/init-prog.el` | eglot, lsp-mode, flymake, magit, shells |
| `lisp/init-lang.el` | language modes, LaTeX, PDF tools |
| `lisp/init-org.el` | org, markdown, notes, AI tools |
| `lisp/init-mail.el` | mu4e / calendar, loaded when idle |
| `custom.el` | Customize output |

## Build

`make` byte-compiles `lisp/*.el` and regenerates `package-quickstart.el`.
Run it after editing the config or installing/removing packages; stale `.elc`
files are ignored automatically (`load-prefer-newer`).
`make profile` prints the startup time.

## Package installation

`use-package` records missing packages without contacting archives at startup,
including declarations without an explicit `:ensure t`. After startup, missing
packages are installed when their feature, file, or command is first requested.
Built-in packages are already available; local packages use `:ensure nil` to opt
out. Byte-compilation does not install packages; the compiled configuration
retains the same on-demand installation behavior.

### Why an extension is needed

Standard `use-package` `:defer` / `:commands` delay loading, not installation:
`:ensure` still installs during declaration evaluation (or byte-compilation).
Setting `use-package-always-ensure` to nil and using `:ensure nil` avoids automatic
installation entirely, but does not preserve installation on first use.

`site-lisp/my-lazy-package.el` therefore extends the documented
`use-package-ensure-function` option. It delegates installation, dependency
resolution, pinning, and archive refresh to `use-package-ensure-elpa` / package.el.
The only change to the standard `:ensure` handler is to retain the selected ensure
function at runtime when byte-compiling, rather than installing during the build.
Missing features/files use `require` / `load` advice; commands retain standard
autoloads with a first-use wrapper. Advising `autoload-do-load` alone cannot
intercept the evaluator's C autoload path.

References: [installing packages](https://www.gnu.org/software/emacs/manual/html_node/use-package/Installing-packages.html),
[deferring loading](https://www.gnu.org/software/emacs/manual/html_node/use-package/Deferring-loading.html).

Run the offline installation tests with:

```shell
emacs -Q --batch -l tests/package-install-tests.el -f ert-run-tests-batch-and-exit
```
