---
name: recs-using-git-worktrees
description: Use before the first task of a change is carried out, and before a task that fixes a fault found after the merge — for systems that keep records as their source of truth.
---

# Using Git Worktrees

## Overview

Carry out the change's tasks, a task that fixes a fault found after the merge among them, in a git worktree only where the system's AGENTS.md says to, and as it says. Where AGENTS.md says nothing of worktrees, the work goes on in place, with no worktree and no question.

**Announce at start:** "I'm using the recs-using-git-worktrees skill to choose where the work goes on."

## Where AGENTS.md has worktrees used

1. **Where the folder AGENTS.md names is inside the repository, check that it is ignored by git,** with `git check-ignore`, before creating a worktree in it; where it is not, the work goes on in place.
2. **Create the worktree** in that folder with `git worktree add`, on a branch of its own, and carry out the work there.
3. **Run the setup and the baseline checks AGENTS.md gives,** and tell the record keeper which baseline checks fail before any work. A package linked by path may resolve to the original checkout rather than the worktree: confirm the checks run on the worktree's own files.
