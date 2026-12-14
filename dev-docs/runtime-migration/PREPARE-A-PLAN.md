# Preparing a plan for execution

A plan is written months before it runs, against a `main` that has moved since: line numbers drift, files are renamed, tools appear or never existed, decisions settle, and other PRs leave corrections in `OPEN-DECISIONS.md`.
Reconciling all that at step 0 of the first executor session costs the whole session and has caused every blocking stop so far (a code block that did not compile, a command that did not exist).

The preparatory session does that reconciliation once, cheaply, and leaves the plan executable as written. It runs in the plan's worktree and its result is the first commit of the `rt/` branch (no docs PR to wait for); a plan prepared well ahead of its launch may instead go through a docs PR, and is then re-checked at launch.
It runs locally, with the dev build and the test harness available, as close as possible to the launch (same day or the day before); a plan prepared weeks earlier is re-run through step 1 at launch.
It never executes a plan task and never touches `src/`, `tests/` or `tools/` except to try a code block on a scratch branch that is discarded.

Inputs: the plan `NN-*.md`, `OPEN-DECISIONS.md`, `main`.
Output: one commit that changes the plan and `OPEN-DECISIONS.md`, with a "Ready to launch" section at the top of the plan.

## Steps

1. **Preflight.** `git fetch upstream main` and work on a branch from it. Run `quarto run tools/plan-preflight.ts dev-docs/runtime-migration/NN-*.md` (or `node tools/plan-preflight.ts …`). Keep the output: it goes into the "Ready to launch" section at the end.
2. **Fold the rows.** Print the plan's rows with the four `rg` commands at the top of `OPEN-DECISIONS.md`. For each row that applies, edit the plan where the row says (the task's step, the Files list, the table): the plan now says what the corrected step does, and the row is removed from `OPEN-DECISIONS.md` (an "Open choice" that still waits for a decider stays, and the plan names it as a prerequisite in "Ready to launch"). Rows for a range or a phase ("PRs 33–37", "Phase 1") are read for applicability and left in place; say in "Ready to launch" which ones were judged not applicable and why.
3. **Fix what preflight found, in the text.** Citations: re-check every `path:N` (replace the number, or cite the symbol instead of a line, as README "Decisions and conventions" allows for rewritten plans). Commands: a tool that does not exist (`update-lock.sh` → `QUARTO_UPDATE_DENO_LOCK=1 ./configure.sh`), a `deno check` without `--allow-import`, a `git push` or `gh pr create` outside a `Step N (maintainer):` step, `git add -A`, `/tmp` paths, `changelog-<old>.md`. Cancelled steps (a status edit of `README.md`, decided 2026-12-10) are deleted, not annotated. Headers: `Depends on` without phantom prerequisites; the "For agentic workers" line in `_TEMPLATE.md`'s current wording.
4. **Check the caller and site lists.** For every symbol, file or workflow the plan deletes, moves or renames, `rg` across `src package tests tools dev-docs .github news` including Lua and shell files, and compare with the plan's list (PR 00c missed a Lua caller; PR 39's inventory missed a `dev-docs` checklist line). For every mechanical rewrite (`sed`/`awk`, a shell helper), check the tools that landed since (`ls tools/`, `git log --oneline <plan baseline>..main -- tools/`); if a tool covers it, compare its dry run with the plan's file list.
5. **Try the code blocks.** For each new `ts` block: on a scratch branch, write it where the plan puts it, run `deno check` (through the dev launcher's import map) and its test through the harness; for a block that changes an existing function, apply it and run the tests the plan names for that task. Every function the plan defines is searched for in `tests/utils.ts`, `tests/verify.ts`, `tests/unit/**/utils.ts` and `src/` (reuse an existing helper). No block outside `src/deno_ral/` reaches `Deno` indirectly (`globalThis`, `self`, `window`, destructuring, alias); no block for `src` or `package/src` writes a `Deno.*` call the layer already covers (preflight check 2); no comment in a block names a plan or PR number (preflight check 3). Discard the scratch branch; what was proven goes into "Ready to launch", what was fixed goes into the plan.
6. **Refresh the facts.** The `main` SHA and the Deno version the Context cites; the expected ratchet deltas against the committed `tools/runtime-boundary-baseline.json`; workflow step names; "Quarto 1.11/1.12" wording against the release correction row; test file names.
7. **Write "Ready to launch"** (template below) at the top of the plan, right after the header block, show the maintainer the diff and the retired rows, and commit the plan and `OPEN-DECISIONS.md` together (explicit paths) with the message `runtime-migration: prepare PR NN for execution`. No README or HANDOFF edit.

Budget: one session, small context; a plan that needs more than that (a design gap, a dependency that is not really merged, a measurement nobody can make locally) is reported in the "Ready to launch" section under "Not verified" and the plan is not declared ready.

## "Ready to launch" section

```markdown
## Ready to launch

Prepared YYYY-MM-DD on `main` <sha> (Deno <version> from `configuration`).

- Dependencies merged: PR xx (#n), PR yy (#n). Open choices still needed before <task>: <row name> (decider).
- `OPEN-DECISIONS.md`: no rows left to read; <k> rows folded into Tasks <n>; rows <names> judged not applicable because <reason>.
- Preflight: <blocking/warning/info counts>; remaining warnings and why they are acceptable: <list>.
- Verified against `main`: <symbols, signatures, file names, workflow steps, counts> (one line each).
- Code blocks tried: <block> type-checks and <test> passes | not tried because <reason>.
- Maintainer steps: Task n Step m (push), Task n Step m (draft PR), …
- Tests to run, in order: <files>.
- Not verified: <what, and who can>.
```

The section is the coordinator's step 0: if its SHA is not `main`'s, run step 1 again before Task 1 and record the difference in the execution log.
