# Automatic Lean/Mathlib bump

`.github/workflows/lean-bump.yaml` checks once a week (Thursdays 04:43 UTC, or on demand) whether a newer
stable Mathlib release exists. Lean and Mathlib release together: Mathlib's tag `v4.N.M` needs the
toolchain `leanprover/lean4:v4.N.M`, so one version number moves both. Release candidates and Mathlib
`master` are ignored.

## What it does

The workflow has three jobs. The one that builds holds no write token, because Lean elaboration (`#eval`,
`initialize`) and the agent run arbitrary code; the one that publishes runs no Lean and no agent.

1. `detect`: `scripts/bump.sh detect` compares the `rev` of `mathlib` in `lakefile.toml` with the newest
   stable tag of `leanprover-community/mathlib4`. Nothing happens if there is no newer one, or if a PR for
   `bump/mathlib-<tag>` is open. The job runs on the default branch even when started by hand from another ref.
2. `bump` (read-only token): `scripts/bump.sh apply <tag>` sets the `rev`, runs `lake update mathlib`, copies
   Mathlib's `lean-toolchain` and fetches the cache (the bump commit: `lakefile.toml`, `lake-manifest.json`,
   `lean-toolchain` only). Then `scripts/bump.sh check` runs what `lean.yaml` runs to decide: no `sorry`/`admit`,
   then `lake build --wfail`.
3. If that fails, [`claude-code-action`](https://github.com/anthropics/claude-code-action) is asked to fix the
   proofs, following `.github/lean-bump-prompt.md`; it cannot commit. Only changes to `lean/CPL/`,
   `lean/CPL.lean` and `lean/docs/` are kept (as a patch); everything else the agent or the build wrote is
   discarded, and the patched tree is built again. The bump commit and the fix leave the job as patches in
   the artifact `bump-result`, with the build log and the agent's report. Each patch is hashed in a step
   that runs no Lean, before any later step that does.
4. `publish` (fresh checkout, fresh token): checks each patch against its hash, checks that it touches only the
   files it may and makes no symlink, applies them as two commits, pushes `bump/mathlib-<tag>` and opens the pull request.
   `lean.yaml` then runs on it like on any PR (including the axiom audit and `leanchecker`).

| Result | Pull request |
|---|---|
| builds as it is | ready, label `lean-bump` |
| fixed by Claude | ready, labels `lean-bump`, `lean-bump-fixed`; the body has Claude's report and the declaration lines that changed |
| not fixed | **draft**, title `[WIP] ... (build fails)`, labels `lean-bump`, `lean-bump-failed`; the branch has the bump and whatever Claude reached, the body has the last errors |

Nothing is merged automatically. **A reviewer must check that every changed statement means what it meant**:
CI rejects `sorry` and new axioms but cannot see a theorem that was weakened or restated. Claude is told to record
such changes in `docs/deviations.md` and in its report; the PR body lists changed `theorem`/`def`/... lines.

## Setup (once)

1. Settings → Actions → General → Workflow permissions: allow GitHub Actions to create and approve pull requests
   (only needed for the fallback token below).
2. Secret `CLAUDE_CODE_OAUTH_TOKEN` (already used by `claude.yml`).
3. A token that lets the PR start `lean.yaml`. Pushes and PRs made with the default `GITHUB_TOKEN` do not start
   other workflows. Either:
   - **GitHub App (recommended).** Create an App owned by you with repository permissions Contents: write,
     Pull requests: write, Issues: write (labels); install it on this repository only; set the variable
     `BUMP_APP_ID` and the secret `BUMP_APP_PRIVATE_KEY`. The PR author is then the App, so you can approve it
     yourself, and nothing expires.
   - **Fine-grained PAT.** Same permissions on this repository only; secret `BUMP_PAT`. It expires (at most a year),
     and the PRs are yours, so with required reviews you cannot approve them.
   - Neither: the workflow falls back to `GITHUB_TOKEN` and starts `lean.yaml` on the branch by hand
     (`workflow_dispatch`) before it opens the PR. It works, but the checks are not tied to the PR event;
     if the dispatch fails, the PR body says so and `lean.yaml` has to be run by hand.

The App token is created in the `publish` job, right before it is used (installation tokens expire after an hour).

## Running and retrying

- Actions → lean-bump → Run workflow. Inputs: `tag` (bump to this tag instead of the newest), `fix` (untick to skip Claude).
- To retry a version: close the PR (if open) and delete the branch `bump/mathlib-<tag>`. A PR that was closed
  without merging does not block a new run. A branch left by an interrupted run (pushed, no PR) is replaced by
  the next run; a `bump/*` branch whose last commit is not the bot's is not touched (delete it).
  The commits are authored by the bot user of the App (`msakai-bump-bot[bot]`; its numeric user ID, which is not the
  App ID, is `APP_BOT_USER_ID` at the top of the workflow and changes if the App is recreated), or by `github-actions[bot]`
  when the fallback `GITHUB_TOKEN` is used.
- Locally: `cd lean && scripts/bump.sh detect`; `scripts/bump.sh apply v4.N.M`; `scripts/bump.sh check`.

## Notes

- Cost control: Claude runs only when the plain bump does not build (`--max-turns 120`, step timeout 180 minutes).
- If a version skips a hard migration, you can bump in steps with the `tag` input, oldest first.
- The design follows [`leanprover-community/mathlib-update-action`](https://github.com/leanprover-community/mathlib-update-action),
  which was not used as it is: it decides the current version from this repository's git tags (there are none),
  does not carry `lakefile.toml` to its second job (this project pins a tag there), and has no step to fix a failing build.

## Known limits (what the workflow does not protect against)

- The `bump` job runs release-controlled code (`lake update`, Mathlib's build, Lean elaboration) and then,
  when the build fails, the agent, which has `CLAUDE_CODE_OAUTH_TOKEN`. A compromised Lean/Mathlib release
  could therefore reach the Claude credential. The repository write token is never in that job. Revoke and
  recreate the OAuth token if a release is ever suspected.
- The build verdicts (`ready`, `fixed`, `draft`) come from that same job, so they are advisory. What decides
  is `lean.yaml` on the PR (build with `--wfail`, axiom audit, `leanchecker`), and the human review.
  `publish` does check that the patches are the fingerprinted ones, touch only allowed files, and that the
  bump pins exactly the release it names.
- CI cannot tell whether a theorem statement still means what it meant; that is the reviewer's job.
