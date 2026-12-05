# AGENTS.md

## Gotchas

- `#f` and `'()` are both CL `nil`, so `'()` is wrongly false (R7RS:
  only `#f` is). Fix is deferred and must be all-or-nothing: reader,
  truthiness checks, boolean primitives, `core.scm` and tests change
  together. A partial fix silently inverts truthiness.
