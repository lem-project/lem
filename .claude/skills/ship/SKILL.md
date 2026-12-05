---
name: ship
description: Ship a branch of Lem - verify it, open its PR to lem-project/lem main, run the code review, fix what must be fixed, wait for CI, and merge when every gate passed. Use when the user asks to ship a change, or to open a PR and merge it once it passes the checks.
---

# Ship a change

Take the current branch from "committed" to "merged into lem-project/lem `main`",
merging only when every gate below passed for the same commit. Invoking this
skill is the user's go-ahead to push, open the PR, comment on it and merge it;
stop and ask instead when a gate cannot be passed.

The fixed steps go through `.claude/skills/ship/ship` (run it without
arguments for the list). Checks come from the `verify` skill, and the review
from `/code-review`.

Each Bash call starts a new shell: no variable survives from one command to
the next. Write the script path, the PR number, the SHA and the scratchpad
path out in every command. Below, `$S` stands for `.claude/skills/ship/ship`,
`<PR>` for the PR number, `<SHA>` for the commit, and `<scratch>` for a
directory outside the repository (the session scratchpad).

## 1. Preflight

```sh
$S preflight
```

It refuses `main`, uncommitted changes to tracked files, a branch with no
commits over `origin/main`, and one that conflicts with it (it lists the
files). If the change is not committed yet, commit it first (one commit per
logical change, messages like the existing history).

A conflict is for the user (see the end). Once the branch is rebased on
`origin/main`, verify it again: the code under the change is not the one
verified. `$S pr` pushes a rebased branch over the one already pushed, but
only when the commit on the remote branch is one this branch had (it looks in
the branch's reflog), so a push by someone else is not overwritten: it stops
instead, and that is for the user. The commits reviewed before the rebase are
gone, so review the new ones too.

## 2. Verify

Follow the `verify` skill for the whole change (`verify diff` from
`origin/main`): compile, the test packages that cover it, all of `lem-tests`,
the checklist items that match, and the change used in a real Lem. Every
check must pass. The one allowed failure is
`lem-language-server/micros-tests` when local connections are blocked; say so.

Keep notes of what ran and what you saw: they become the PR's Verification
section.

## 3. Open the PR

Write the PR body to a file outside the repository (the scratchpad): a
Summary of the change, a Verification section (each check with its result, the
checklist items that applied, what was not verified), and the attribution line.
Then:

```sh
$S pr <scratch>/body.md     # prints <PR>; title: the first commit's subject, or give one
```

When the PR exists already (a later round), `$S pr` pushes and replaces the
PR's body with the file: update the Verification section in it first.

## 4. Review

Run `/code-review high https://github.com/lem-project/lem/pull/<PR>`. It runs
in the background; wait for its findings. Then, by severity:

- **Important**: fix it, verify the fix (the checks it touches, plus a
  regression test that fails before the fix, see `verify worktree`), commit,
  update the Verification section of `<scratch>/body.md`, push
  (`$S pr <scratch>/body.md` again pushes, finds the same PR and sets its
  body), and review again. A later round starts from the earlier findings:
  check they were fixed, then look at what the fixes changed.
- **Pre-existing** and **Nit**: do not fix them in this PR. Open an issue on
  lem-project/lem for each without asking, with the details and the PR in the
  body, and one of two sentences at its end:
  "An agent can fix this and check it with verify." when the cause and the fix
  are clear;
  "Needs a decision by a maintainer." when it needs a choice of design, of
  feature or of process, or work that cannot be done here (a real macOS, the
  user's own setup).
  `gh issue create -R lem-project/lem --title "..." --body-file <scratch>/issue.md`.
  No bare `@name` in the title or body: GitHub notifies that user; put code
  such as `@foo` in backticks.
  Do not open an issue for a finding that has one already. The titles alone
  miss the same finding worded another way: read the bodies too, e.g.
  `gh issue list -R lem-project/lem --search "<file, command or function>" --json number,title,body --jq '.[] | "\(.number)\t\(.title)\t\(.body)"'`,
  and look for the same file, command or function. When one matches, comment
  on it instead with the details and the PR
  (`gh issue comment <number> -R lem-project/lem --body-file <scratch>/comment.md`),
  and note its number.

When a finding is wrong, say why in the PR (`$S comment`) instead of changing
the code. After three review rounds that still have Important findings, stop
and bring them to the user.

## 5. CI

```sh
git rev-parse HEAD          # <SHA>: the commit you verified and pushed, not $S head
$S wait <PR> <SHA>
```

It waits until `<SHA>` is the PR's head (a short SHA is fine) and reads the
checks, the commit statuses and the workflow runs of that commit (right after
a push, the PR may still show the previous commit and its checks). Every
workflow run must have completed, so jobs created late (`needs:`) are waited
for too. Only the newest run of each workflow and event counts, with the
checks of its latest attempt: a re-run of the failed jobs, or a new run of the
same event (closing and reopening the PR), replaces an earlier failure. A
`workflow_dispatch` run is another event and does not: the failed
`pull_request` run still counts.

Pull requests build on Linux only; macOS and what was merged are tested by
the push to `main` after the merge (step 8). A workflow with its own
macOS job (`build-terminal-shared-object.yml`, for changes to
`extensions/terminal/terminal.c`, `extensions/terminal/ffi.lisp`,
`scripts/build-terminal.lisp` or the workflow itself) still runs on the PR: those are the slow checks
(`SHIP_CI_SLOW`).

| Exit | Meaning | Then |
|------|---------|------|
| 0 | passed; or only slow (macOS) checks still pending at the timeout, and every run not completed waits for one of them (it names them); or no CI applies: every `pull_request` workflow in `.github/workflows` (of the PR's merge with its base, as GitHub runs them) skips all the changed files by its `paths` or `paths-ignore` (e.g. only `.claude/`, `docs/`, `*.md`) | step 6; note the pending checks for step 8 |
| 1 | a check, status or workflow run failed or was cancelled; each is printed with its URL, whose number after `/runs/` is the run ID (a commit status of another app links to that app instead) | read the log of the failed job (`gh run view --job <job-id> --repo lem-project/lem --log`, the number after `/job/`; `gh run view <run-id> --repo lem-project/lem --log-failed` once the whole run completed). Caused by the change: fix it as an Important finding (step 4) and wait again on the new SHA. A failure of the infrastructure (a runner lost, the network, a download): re-run it once (below); a second failure is for the user. A test that fails though the change does not touch it is a flaky test, not something to re-run: open an issue for it (step 4) and tell the user |
| 2 | `<SHA>` is neither in this clone nor at the PR's head; or `jq` is not installed (it says `ship wait needs jq`) | give the SHA of `git rev-parse HEAD` after the push; for jq, tell the user |
| 3 | timed out on other checks, or with no workflow run at all (`no workflow run appeared`), or `<SHA>` never became the PR's head, or the PR conflicts with its base (no workflow runs for it) | stop and tell the user |
| 4 | GitHub could not be read three polls in a row (network, `gh auth`, a wrong PR number), the PR's merge with its base could not be read or fetched in three polls without a successful read (only without `SHIP_CI_IGNORED`), or the fetch of the PR's head failed when `<SHA>` is not in this clone; it prints the error | not a CI failure: fix the cause if it is yours (the PR number), else stop and tell the user |
| 5 | the PR's head moved past `<SHA>`, or a later commit replaced it (a rebase pushed over it) | first check that `<SHA>` is `git rev-parse HEAD` (an older SHA of your own, from before an amend, also gives 5); else someone pushed to the branch: stop and tell the user |

To re-run a failure of the infrastructure, once:

```sh
$S rerun <run-id>           # or the URL that wait printed
$S wait <PR> <SHA>
```

`$S rerun` waits for the run to complete (GitHub re-runs only a completed
run), re-runs its failed jobs (a new attempt of the same run) and returns once
that attempt started; a `$S wait` before that would read the old failure and
exit 1 at once. Its exit status: 0 started; 1 gh refused the re-run (it prints
why) or no new attempt showed in 2 minutes: look at the run on GitHub, and if
it did start, go on with `$S wait`, else tell the user; 2 not a workflow run
(a commit status of another app); 3 the run did not complete within
`SHIP_CI_TIMEOUT`: as `$S wait` exit 3; 4 the run could not be read (at the
first read: a job ID given instead of the run ID, or GitHub; later, three
polls in a row): as `$S wait` exit 4.

## 6. Record the evidence

After CI passed and just before the merge, so that it describes the SHA that
is merged, post what the PR was judged on, for the reader of the PR:

```sh
$S comment <PR> <scratch>/evidence.md
```

The comment lists the commit SHA (the `<SHA>` of step 5), the checks run on it
and their results (with CI, and the slow checks still pending), the review
rounds and what was fixed, each issue opened (for an agent or for a
maintainer), and each finding added as a comment to an issue that had it
already, with that issue's number.

## 7. Merge

Merge only the commit that was verified, reviewed and passed CI:

```sh
$S merge <PR> <SHA>         # the SHA that was verified, reviewed and waited for
```

It refuses if the PR's head moved since. Then report to the user: the PR
link, the merge commit, what was verified, what the review found and what was
fixed, the issues opened (for an agent or for a maintainer) and the findings
that were issues already (their numbers), the slow checks left pending (step
8), the merge commit's runs on `main` (step 8), and anything not verified.

## 8. After the merge: slow checks and the push to main

When step 5 passed with slow checks still pending, their result comes after
the merge; nobody would read it. Wait for them in the background (the PR's
head stays `<SHA>` after the merge):

```sh
SHIP_CI_SLOW= $S wait <PR> <SHA>     # run_in_background: none counts as slow now
```

- 0: say in the report that they passed.
- 1: the failure is on `main` now. Open an issue (as in step 4) with the
  check, the SHA, the PR and the log
  (`gh run view <run-id> --repo lem-project/lem --log-failed`), and tell the
  user.
- 3 (still pending), or the session ends first: open an issue (as in step 4)
  to look at them later, with the PR, the SHA and the command above.

The merge itself is tested by the push to `main`: `CI` and `Nix CI` run on
the merge commit on every OS, macOS included, and their failures only reach
a mailbox. `$S merge` prints the merge commit (`MERGED <merge-SHA>`). Read
its runs:

```sh
gh run list -R lem-project/lem --branch main --commit <merge-SHA> --event push --json databaseId,workflowName,status,conclusion,url
```

The runs show up a little after the merge; none at all is right when the PR
changes only files the workflows skip (step 5). Wait in the background for
each run not completed yet:

```sh
gh run watch <run-id> -R lem-project/lem --exit-status   # run_in_background; 0 passed
```

If GitHub cannot be read, or the runs are still going when the session ends,
say so in the report with the commands above.

For each failed one, look for an open issue about that workflow failing on
`main` (as in step 4). If there is one, add the new run to it with its URL,
the merge commit and the PR
(`gh issue comment <number> -R lem-project/lem --body-file <scratch>/comment.md`);
else open one,
titled `<workflow> fails on main`, with the run URL, the merge commit, the PR,
the failed jobs and the log
(`gh run view <run-id> --repo lem-project/lem --log-failed`). Say it in the
report; it is not a reason to hold this PR's merge, which is done by now.

## Stop and ask the user instead of merging when

- a check or review finding still fails after three rounds of fixes;
- a fix would change what the user asked for, or a finding needs their choice;
- preflight finds a conflict with `main`;
- CI times out on checks other than the slow ones (`$S wait` exit 3), fails
  again for a reason outside the change after one `$S rerun` (step 5), cannot
  be read (exit 4), or the PR's head moved past the commit (exit 5);
- `$S pr` refuses to push because someone else pushed to the branch.
