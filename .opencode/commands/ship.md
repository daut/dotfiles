---
description: Implement, review, commit, and open a PR/MR
agent: build
---

Implement this task. Use all context from this conversation.

**Task:** $ARGUMENTS

Done means:

- **Scoped.** Only what the task asks. If it seems to need more (a new endpoint, config, infra,
  a refactor, an adjacent fix), ask first. Adjacent issues go in the MR, not the code.
- **Tested.** Each behavior the change adds has a test. The suite passes.
- **Reviewed.** Before committing, `code-reviewer` reviews the diff in a fresh context, with the
  requirements. Check each finding against the code; fix the real ones. For large or risky
  changes (auth, payments, migrations), run several reviewers, each with a different `Focus:`.
- **Readable history.** Each commit is one change that makes sense on its own: the subject names
  it, the body says why. A small change is one commit. Fold review fixes in with
  `git commit --fixup` + `git rebase -i --autosquash`, never as an "after review" commit.
- **Shipped.**
  - Feature branch: push, then open the PR/MR with `--assignee @me` (`gh` for github.com,
    `glab` for GitLab; GitLab also `--reviewer @me --squash-before-merge --remove-source-branch`).
  - main/master: show a summary and ask before committing. Do not push or open a PR/MR unless
    asked.
- **An MR body a reviewer can use in a minute.**
  - What and why.
  - With several commits: where to start reading.
  - Findings you disputed or left unfixed, plus at most 3 out-of-scope items.
  - No file-by-file list, no test counts.

Print the PR/MR URL.
