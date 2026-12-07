# Copilot Instructions for jmdeldin/.emacs.d

## Testing requirement

**Always test Emacs config changes before presenting them.** Use batch mode:

```bash
/Applications/Emacs.app/Contents/MacOS/Emacs --batch -l ~/.emacs.d/README.el 2>&1
```

For mode-specific behavior (e.g. does `ruby-ts-mode` activate?), write a small test script:

```bash
cat > /tmp/test.el << 'EOF'
(load "~/.emacs.d/README.el")
(find-file "/tmp/f.rb")
(message "mode: %s" major-mode)
(kill-emacs)
EOF
/Applications/Emacs.app/Contents/MacOS/Emacs --batch -l /tmp/test.el 2>&1
```

Do not propose a change unless you have run it and confirmed the output is correct.

## Repo structure

- `README.org` is the canonical source — it's an Org-babel literate config.
- `README.el` is tangled from `README.org` and loaded by `init.el`.
- **Always edit both files** when making changes, keeping them in sync.
- `local/local.el` is machine-local and not version-controlled.

## Style

- This config is personal (`jmdeldin` only). No need for defensive fallbacks or
  cross-platform guards unless explicitly requested.
- Keep changes minimal and direct. Do not add packages or abstractions to solve
  a problem that can be solved inline.

## Tree-sitter grammars

**Always use `treesit-install-language-grammar` — never manually clone and
compile grammars.** Emacs 29+ ships this API for a reason: it handles
compilation flags, ABI compatibility, and output paths correctly.

To add a new language:
1. Add an entry to `treesit-language-source-alist` in the Tree-sitter section.
2. Call `(jm/ensure-ts-grammar 'lang)` before the mode is used.

That's it. Do not write `call-process "git"` or `call-process "cc"` by hand.
