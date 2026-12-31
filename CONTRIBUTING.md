# Contributing to rounded-ui

## Source files

Load `rounded-ui` to use either mode. If you install the package manually,
keep all four files together in a directory on your `load-path`.

| File | Responsibility |
| --- | --- |
| [rounded-ui.el](rounded-ui.el) | Global modes, minibuffers and popups |
| [rounded-ui-render.el](rounded-ui-render.el) | SVG borders and margins |
| [rounded-ui-tab.el](rounded-ui-tab.el) | Tab sizing and decoration |
| [rounded-ui-window.el](rounded-ui-window.el) | SVG edges and margin rules |

## Running the tests

From the repository root, start graphical Emacs with the test suite loaded.

```sh
emacs -Q -L . -L test -l rounded-ui-test -l rounded-ui-window-test
```

Run `M-x ert RET ^rounded-ui- RET`. The tests send keystrokes to the
minibuffer and create temporary child frames. Some tests skip when the
frame is too small for the required window layout.

## Package checks

The four libraries form one package.  The directory settings tell
[package-lint](https://github.com/purcell/package-lint) to read the
dependencies and package prefix from `rounded-ui.el`.  With package-lint
installed, run these checks from the repository root.

```sh
emacs -Q --batch -l package -f package-initialize -l package-lint \
  --eval '(setq package-lint-main-file "rounded-ui.el")' \
  -f package-lint-batch-and-exit rounded-ui*.el
emacs -Q --batch -L . -l checkdoc \
  --eval "(mapc #'checkdoc-file (file-expand-wildcards \"rounded-ui*.el\"))"
```
