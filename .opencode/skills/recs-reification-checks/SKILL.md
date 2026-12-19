---
name: recs-reification-checks
description: Use when an epic's or a user story's reification checks are to be written from its records, or a change's reification checks are to be run on its merged reification — for systems that keep records as their source of truth.
---

# Reification Checks

## Overview

Write the reification checks of an epic or a user story from the records it reifies alone, or run a change's reification checks on its merged reification. Change nothing else: no plan, no record, nothing in the reification, nothing in version control. The work ends once the checks file is written and anything apart is reported, or once what each check found is reported to the agent that asked.

**Announce at start:** "I'm using the recs-reification-checks skill to write or run the reification checks."

## Writing the checks

1. **Read what you are given:** the records each epic or user story reifies, by record name, and the path of each one's checks file under docs/trf/[version]/: epic-n-checks.md for the nth epic, epic-n-story-m-checks.md for its mth user story.
2. **Open each record with `recs-db show ID`, and read nothing else but the system's AGENTS.md:** none of the plans under docs/trf/, and not the reification. Only standing records count: a proposed record decides nothing.
3. **Write the steps gone through to make sure the epic's or the user story's reification works as its records say,** one numbered check to a line, each saying what to do and what the records say comes of it, each citation written as AGENTS.md says to cite a record. The file has no front matter. references/a-checks-file.md shows one.
4. **Where the records do not settle what comes of a step, write no check of it;** report it apart, to the agent that asked, as a decision no record settles. You neither settle it nor ask.

## Running the checks

1. **Read what you are given:** the revision of the merged reification, and the paths of the checks files, each epic-n-checks.md and epic-n-story-m-checks.md in every folder under docs/trf/ the change passed through.
2. **Run every check of every file on the reification at that revision,** in a checkout of that revision of its own, as the system's AGENTS.md says of worktrees, leaving the working tree as it is; each as it is written, skipping none.
3. **Report what each check found** to the agent that asked, one to a line: the check, then "Found so." where the reification did what it says, or else what the reification did; a check that cannot be run is reported as failing, with what it needed. Change nothing, even where a check fails.

## Speak in the ubiquitous language

Speak in the system's terms, in the checks you write and what you report: one concept, one term, never a synonym. Where the records have no word for something, or its word is spelled like another term of its bounded context, build candidate words from terms the ubiquitous language already defines, none spelled like a term of its bounded context, whatever its case, and report them apart, for the record keeper to choose from; no candidate enters any file before they agree to it.
