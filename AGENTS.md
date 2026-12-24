# Agent instructions for lgrExtra

## Change workflow: one change, one PR, squash merge

`master` is PR-only. Never commit on it or push to it, not even for
small changes. The only exception is when the owner explicitly asks for
it.

1.  **Branch** from an up-to-date `origin/master` before the first edit.
    Name it `feat|fix|docs|chore/<slug>`, or `<type>/<issue>-<slug>` if
    there is an issue. WIP commits are fine because the merge squashes
    them.
2.  **Finish on the branch.** Code, tests, `NEWS.md` and `man/` belong
    in the same PR. Never open a separate PR for bookkeeping. Unrelated
    changes get their own branch and PR.
3.  **Check locally** before pushing: `devtools::test()` when R code
    changed, and `devtools::check()` when the exported API,
    documentation or `DESCRIPTION` changed. Nothing lands with failures.
    CI only builds the pkgdown site and does not run the tests.
4.  **Open one PR** against `master`. Its title becomes the commit
    subject on `master`, so describe the change and leave out the
    `(#<n>)` suffix, which GitHub adds. The body says what changed and
    why in a few lines, plus `Fixes #<n>` if there is an issue.
5.  **Merge only after the owner approves**, and always as a squash
    merge: `gh pr merge <n> --squash`. If the merge is refused, report
    it. Don’t bypass it with `--admin` or a direct push.
6.  **Clean up** once the PR is confirmed as merged:
    `git switch master && git pull --prune --ff-only && git branch -D <branch>`.
    `-D` is needed because a squash-merged branch is never an ancestor
    of `master`. Delete only the branch that was just merged.

## Package conventions

- User-visible changes get an entry under the dev version heading in
  `NEWS.md`.
- When roxygen comments or function signatures change, regenerate `man/`
  with the roxygen2 version given by `RoxygenNote` in `DESCRIPTION`.
  Upgrading roxygen2 is a separate change.
