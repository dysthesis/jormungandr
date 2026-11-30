# Repository context

Read `README.org` before changing the configuration. Modules are literate Org
sources under `src/modules/`; edit those sources, not generated Lisp.

## Local rules

- Use `use-package` declarations for package dependencies; `:ensure nil`
  marks built-ins. Nothing downloads from Emacs at runtime.
- Use `+set` for option ownership and `+bind` for key ownership.
  See `src/lib/plus.el` before adding deferred work.
- Keep scope-based modules and explicit module dependencies. Forward and
  reverse load order must give the same observable result.
- Reuse existing completion, Evil pickers, Flymake and xref.
- Run `nix flake check` and checks specific to the change. Do not relax
  ownership, binding or latency checks to make an integration pass.
- Preserve unrelated working-tree changes. Check status before editing.
  Commit or push only when asked. Commit subjects: one short `scope: intent` clause.
