# Agent Instructions for org-gtd.el

This document provides guidance for AI agents (and humans) working on the org-gtd.el project.

## Development Commands

### Setup Requirements

**Install Eldev** (if not already installed):
```bash
curl -fsSL https://raw.github.com/doublep/eldev/master/webinstall/github-eldev | sh
```

### Testing
```bash
# Run tests, printing only a pass/fail summary and failure details
dev/run-tests.sh                        # all tests
dev/run-tests.sh unit                   # unit | integration | acceptance
dev/run-tests.sh test/unit/foo-test.el  # one file

# Run all tests (standard)
~/bin/eldev etest -r dot

# Run all tests for a specific version of emacs (uses silex/emacs images)
~/bin/eldev docker silex/emacs:30.1-ci etest -r dot

# Run tests with full debugging (CI command)
~/bin/eldev -p -dtT etest -r dot
```

### Build and Compilation
```bash
# Compile all elisp files
~/bin/eldev compile

# Clean and recompile (recommended for testing)
~/bin/eldev clean && ~/bin/eldev compile

# Compile with warnings as errors
~/bin/eldev compile --warnings-as-errors

# Build autoloads (automatic during compile)
~/bin/eldev compile --set all
```

### Linting and Validation
```bash
# Run all linters (package-lint, checkdoc, etc.)
~/bin/eldev lint

# Lint specific files
~/bin/eldev lint --file="org-gtd-core.el"

# List available linters
~/bin/eldev lint --list

# Check dependencies status
~/bin/eldev dependencies

# Comprehensive project health check
~/bin/eldev doctor

# Update copyright notices
~/bin/eldev update-copyright
```

### Container Testing (Multiple Emacs Versions)
```bash
# Build container for specific emacs version
podman build -t stag-28-2 -f dev/Containerfile --build-arg emacs_version=28-2 .

# Run tests in container
~/bin/eldev -dt docker "localhost/stag-28-2" -C -dtp etest
```

### Creating a new release
  Todos
  ☐ Update CHANGELOG.org with x.x.x entry
  ☐ Update version in org-gtd.el header
  ☐ Update version in defconst org-gtd-version
  ☐ Update version in org-gtd-pkg.el
  ☐ Run tests to confirm all pass
  ☐ Commit release changes
  ☐ Create git tag x.x.x
  ☐ Push commit and tag

## Architecture Overview

org-gtd.el implements David Allen's Getting Things Done (GTD) methodology as an Emacs package using org-mode. The architecture follows GTD's six-step workflow:

### Core Module Structure

**Entry Point**: `org-gtd.el` loads all modules and manages versioning

**Core Infrastructure**:
- `org-gtd-core.el`: Customization variables, macros, context management
- `org-gtd-files.el`: File path management and GTD directory structure
- `org-gtd-mode.el`: Minor mode integration with org-agenda

**GTD Workflow Modules** (organized by GTD steps):
1. **Capture**: `org-gtd-capture.el` - Inbox collection
2. **Process**: `org-gtd-process.el` - Inbox processing loop
3. **Clarify**: `org-gtd-clarify.el` + `org-gtd-wip.el` - Item clarification with WIP buffers
4. **Organize**: `org-gtd-organize.el` + category modules - Transient-based organization dispatcher
5. **Engage**: `org-gtd-agenda.el` - Daily engagement views
6. **Review**: `org-gtd-review.el` + `org-gtd-oops.el` - Review workflows

**Organization Categories** (each has dedicated module):
- Projects: `org-gtd-projects.el` (multi-step)
- Single Actions: `org-gtd-single-action.el`
- Calendar: `org-gtd-calendar.el` (time-specific)
- Delegate: `org-gtd-delegate.el` (waiting for others)
- Incubate: `org-gtd-incubate.el` (someday/maybe)
- Knowledge: `org-gtd-knowledge.el` (reference)
- Habits: `org-gtd-habit.el` (recurring)
- Quick Actions: `org-gtd-quick-action.el` (<2min tasks)

### Key Design Patterns

**Direct Configuration (v4)**: Users configure `org-agenda-files` and other org-mode settings directly. The old `with-org-gtd-context` macro is deprecated - org-gtd no longer needs to temporarily reconfigure org-mode for each operation.

**Transient UI**: Modern menu interface for organization choices using transient.el

**WIP Buffers**: Generic temp-file-backed buffer infrastructure; `org-gtd-clarify-mode` major mode for clarification workflow

**Modular Organization**: Each GTD category is completely self-contained with its own module

**Version Management**: Sophisticated upgrade system (`org-gtd-upgrades.el`) with user acknowledgment

**Backward Compatibility**: Dedicated module for handling API changes across versions

### File Organization Patterns

GTD files are organized in `org-gtd-directory` (default: `~/gtd/`):
- `inbox.org` - Capture target
- `org-gtd-tasks.org` - Main GTD file
- `org-gtd-incubate.org` - Someday/maybe items
- `org-gtd-calendar.org` - Calendar items

### Testing Architecture

Uses e-unit framework with comprehensive test coverage:
- **Unit tests**: pure function tests (as much as possible) in `test/*-test.el`
- **Autoload tests**: Separate directory testing lazy loading
- **Integration helpers**: Realistic GTD workflow simulation
- **Fixtures**: Example GTD data for testing

Key testing dependencies: `with-simulated-input`, `dash`

### Key Entry Points

**Interactive Commands** (autoloaded):
- `org-gtd-capture` - Capture to inbox
- `org-gtd-process-inbox` - Process inbox items
- `org-gtd-organize` - Organize item at point
- `org-gtd-engage` - Daily engagement view
- `org-gtd-clarify-item` - Clarify any org heading

**Customization Variables**:
- `org-gtd-directory` - Main GTD directory
- `org-gtd-areas-of-focus` - Life areas (GTD Horizons)
- `org-gtd-organize-hooks` - Functions run during organization

### Dependencies

- **Emacs 28.1+**: Minimum version
- **org 9.6**: Core org-mode functionality
- **org-edna 1.1.2**: Task dependencies
- **org-agenda-property 1.3.1**: Agenda enhancements
- **transient 0.3.7**: Menu interface
- **f 0.20.0**: File utilities

## Documentation

- Info manual: `C-h i m org gtd RET` or `M-x info-display-manual RET org-gtd`
- Source: `doc/org-gtd.org` (exports to Texinfo)
- Comprehensive README.org with quick tour

## Memory Annotations

- When using the emacs mcp server, always redefine or eval-buffer, don't use file loads, because of emacs' caching mechanism

## Issue Tracking with yaks

**IMPORTANT**: This project uses **yaks** (`yx`) for ALL issue tracking. Do NOT use markdown TODOs, task lists, or other tracking methods.

### Why yaks?

- Git-native: Stored as git objects, shares via `yx sync` / `git push`
- Simple states: todo → wip → blocked → done
- Hierarchical: Nest tasks under parents with `--under`
- Agent-friendly: JSON output with `--format json`

### Quick Start

Install with:
```bash
curl -fsSL https://raw.githubusercontent.com/mattwynne/yaks/main/install.sh | bash
```

**List work to do:**
```bash
yx list --only not-done --format json
```

**Create new task:**
```bash
yx add "Task title" --format json
yx add "Sub-task" --under "Parent task" --format json
```

**Start working:**
```bash
yx start "task name" --format json
```

**Complete work:**
```bash
yx done "task name" --format json
```

**Block a task:**
```bash
yx state "task name" blocked --format json
```

### States

- `todo` - Not started (default)
- `wip` - In progress
- `blocked` - Waiting on something
- `done` - Complete

### Workflow for AI Agents

1. **Check ready work**: `yx list --only not-done` shows what needs doing
2. **Start your task**: `yx start "task name"`
3. **Work on it**: Implement, test, document
4. **Discover new work?** Create a linked task:
   - `yx add "Found issue" --under "current task name"`
5. **Complete**: `yx done "task name"`
6. **Sync**: `yx sync` to share via git

### Important Rules

- ✅ Use yaks for ALL task tracking
- ✅ Use `--format json` for programmatic use
- ✅ Nest discovered work under the current task with `--under`
- ✅ Check `yx list --only not-done` before asking "what should I work on?"
- ❌ Do NOT create markdown TODO lists
- ❌ Do NOT use external issue trackers
- ❌ Do NOT duplicate tracking systems

## Branching

- `master` - Release branch. Pushing it deploys to MELPA. External PRs usually land here.
- `develop` - Day-to-day branch for v4 work. Branch features/fixes from here, merge back into `develop`, then into `master` to release.
- `org-gtd-5` - Next major version. Periodically merge `master` into it so v4 fixes carry forward.

Keep `develop` in sync with `master` (fast-forward after PRs merge on `master`) before starting new work.

## Landing the Plane (Session Completion)

**When ending a work session**, you MUST complete ALL steps below. Work is NOT complete until `git push` succeeds.

**MANDATORY WORKFLOW:**

1. **File issues for remaining work** - Create issues for anything that needs follow-up
2. **Run quality gates** (if code changed) - Tests, linters, builds
3. **Update issue status** - Close finished work, update in-progress items
4. **PUSH TO REMOTE** - Push your branch, but **never auto-push `master`** (it deploys to MELPA):
   ```bash
   git pull --rebase
   yx sync
   # Only push if NOT on master:
   [[ "$(git branch --show-current)" != "master" ]] && git push
   git status
   ```
   If on `master`, stop here and ask the user to review before pushing.
5. **Clean up** - Clear stashes, prune remote branches
6. **Verify** - All changes committed AND pushed
7. **Hand off** - Provide context for next session

**CRITICAL RULES:**
- On any branch other than `master`: push automatically, work is NOT complete until `git push` succeeds
- On `master`: do NOT push — ask the user to review first, as `master` auto-deploys to MELPA
- NEVER say "ready to push when you are" on a feature branch — YOU must push
- If push fails, resolve and retry until it succeeds
