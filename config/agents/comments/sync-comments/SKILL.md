---
name: sync-comments
description: Rewrite human-facing comments and docstrings so they match the code next to them. Only when the user runs /sync-comments.
disable-model-invocation: true
argument-hint: "[files or dirs; default: files changed since HEAD]"
---

Comments are hidden from you during normal work, and comments you write are
dropped. This mode is the one place where you see and change them.

1. Run `strip-comments mode human .` so reads show comments and edits keep
   the ones you write (it lasts two hours).
2. Scope: the files in $ARGUMENTS, or else `git diff --name-only HEAD`.
3. For each file, read it, then check each comment and docstring against the
   code beside it. Fix any that are wrong or stale. Delete any that restate
   the code. Where the reason for a piece of code is not obvious from the
   code, add one short comment giving it.
4. Run `strip-comments mode on .` when done, even if you stop early.

Never change code in this mode, not even formatting. If a comment shows the
code is wrong, report it instead of fixing it. Finish with a list of files and
the comments you changed.
