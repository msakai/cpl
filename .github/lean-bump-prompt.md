# Task: fix the Lean formalization after a Lean/Mathlib bump

`.github/workflows/lean-bump.yaml` has moved `lean/` to a newer Lean toolchain and Mathlib
release (the `lean-toolchain`, `lakefile.toml` and `lake-manifest.json` changes are already
committed) and `lake build --wfail` now fails. The build log is `bump-build.log` at the
repository root. Make the build pass again with the smallest changes that keep every
statement meaning what it meant.

Read `lean/CLAUDE.md` first: it has the conventions and the Lean pitfalls met so far.

## What you may change

- Proofs and definition bodies under `lean/CPL/`, `lean/CPL.lean`, imports,
  and `lean/docs/` (only to record a departure, see below).
- Nothing else. In particular do not touch `lean/lakefile.toml`, `lean/lean-toolchain`,
  `lean/lake-manifest.json`, anything under `.github/`, or anything outside `lean/`.
  Do not run `lake update`, and do not run `git commit`, `git push` or `gh`: the workflow commits.

## Rules that keep the result honest

- Never use `sorry`, `admit`, `axiom`, `native_decide`, `@[implemented_by]`, `unsafe`,
  `set_option` that relaxes a check, or `@[nolint]` to get green.
  Warnings are errors (`--wfail`): fix the cause of a deprecation or linter warning.
- Do not weaken, delete or restate a theorem so that it says something different.
  The text of a statement may change when Mathlib forces it (a renamed lemma or structure, a
  changed signature, a different way of writing the same notion). Its meaning may not.
  If you change a statement or a definition (not only its proof), record it in
  `lean/docs/deviations.md` and in the report, saying what changed, why, and why the meaning is the same.
- Confirm that a Mathlib name exists (`#check`, `grep` in `lean/.lake/packages/mathlib`)
  before using it. For a deprecation, use the replacement named by the `@[deprecated]` attribute.
- Do not add new theorems or refactor beyond what the bump needs.

## How to work

1. Read the errors in `bump-build.log`. Fix them module by module, starting with the
   first modules in dependency order, since later errors are often consequences.
2. Check one file with `cd lean && lake env lean CPL/Foo.lean`. Finish with
   `cd lean && lake build --wfail` and fix what remains, until it passes.
3. Prefer a fix that follows how Mathlib itself migrated (`git log` in
   `lean/.lake/packages/mathlib` shows the history of the lemma you need).
4. If you cannot finish, stop with the tree in the best state you can reach (as few
   errors as possible, no `sorry`), and say exactly what is left in the report.

## Report

When done (or when stopped), write `bump-report.md` at the repository root, in English,
for the pull request description. Use these sections:

- **Summary**: one paragraph: what broke and how it was fixed, or what is left.
- **Changes**: the kinds of change (renames, deprecations, simp-set changes, ...) with a few examples.
- **Statements changed**: every theorem, lemma or definition whose statement or signature changed,
  with the reason and the argument that its meaning is the same. Write "None" if there are none.
- **Left unresolved**: the errors still present, if any.
