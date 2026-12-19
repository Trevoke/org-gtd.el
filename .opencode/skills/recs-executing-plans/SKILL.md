---
name: recs-executing-plans
description: Use when the next task's plan is written and is to be carried out — for systems that keep records as their source of truth.
---

# Executing Plans

## Overview

Carry out the task's plan in the system's reification modalities, step by step, checking each step against the records it cites, then make the reification reviews of its work. Change no record, and no word of the plan but its front matter. The work ends once the task is carried out and reviewed, with the user story or the epic it ends, and goes on to planning the next task, user story or epic, or, where no epic is left, to merging the reification of the change.

**Announce at start:** "I'm using the recs-executing-plans skill to carry out the task's plan."

## The process

1. **Read the task's plan,** the epic-n-story-m-task-k.md under docs/trf/[version]/ whose front matter says `carried-out: false`. Open each record its steps cite with `recs-db show ID`. Only standing records count: a proposed record decides nothing. Note the revision of the system's version control the task starts from.
2. **Carry out each step in order, as it is written,** in the reification modality it changes, and check it against the records it cites with the checks the system's AGENTS.md gives for that modality, skipping none; record the work in the system's version control as its AGENTS.md says. Work on one task at a time: take up nothing of the next task before this one is carried out.
3. **Where a step changes code or a test,** write each comment as a citation and nothing else, one to a line: of a record, by its record name and the section carrying the claim, citing the business rule where the claim rests on one; or of the heading of the knowledge base that establishes the reason, where the code performs a technical operation whose reason neither the code nor any record shows. No comment restates what it cites, and a comment on a changed line that is no citation is replaced by the citation a record supports, or removed; a comment in a step of the plan is held to the same rule, not copied as written.
   Where no heading of the knowledge base establishes the reason, establish it, by a run or from a source, and add it to the knowledge base under a heading that says what it establishes, with where it came from and, where it can be run, the code that shows it and its output; then cite that heading.
4. **Where a check fails,** find the cause before changing the reification, then go on with the step.
5. **Where a step changes a skill or the system's AGENTS.md,** keep the citations of what the changed lines reify in the reification map of the reification modality they are in, docs/reification-[modality]-map.csv, and not in the lines: under the header `record,section,file,first,last`, one row for each record section, written by its key as a citation writes it after § with the § left out, and the lines of one file that reify it, the section left empty where the lines reify the record as a whole, the file's path from the repository's root, first and last counted from 1, last no less than first, each line ending in LF. Change or remove each row whose lines the change moves, changes or removes.
6. **Report the task done only on checks run after its last change,** and show what they gave.
7. **Then make the task's reification review yourself,** of its plan, from the revision the task started from to the latest, changing nothing while you review. Take its findings before acting on any, fix those the records bear out, run the checks again after the last fix, and review again, until the review finds nothing; take up nothing else before then.
8. **Once the task's review finds nothing,** replace false in its plan's front matter with the revision of the system's version control it was carried out at, leaving the rest of the plan as written, and record that change in the system's version control on its own.
9. **Where the task was its user story's last,** the last task of epic-n-story-m.md, make the user story's review in the same way, of epic-n.md, epic-n-story-m.md and each of its tasks' plans, from the revision the user story's first task started from to the latest. Where the user story was its epic's last, the last user story of epic-n.md, once that review finds nothing and false in its front matter is replaced, as step 10 says, make the epic's, of epics.md, epic-n.md, each of its user stories' files and their tasks' plans, from the revision the epic's first task started from to the latest. Where the work is picked up again, the revision a user story's or an epic's first task started from is the revision before the one that first records epic-n-story-m.md, for a user story, or epic-n.md, for an epic.
10. **Once a user story's or an epic's review finds nothing,** replace false in its file's front matter, epic-n-story-m.md's for a user story or epic-n.md's for an epic, with the revision the review found nothing at, leaving the rest of the file as written, and record that change in the system's version control on its own. Where the work is picked up again, a user story or an epic whose last task is carried out and whose file still says `reviewed: false` is owed its review: make it, as step 9 says, before the work goes on. So too, once a task that fixes a fault found after the merge is carried out and reviewed, are its user story's and its epic's reviews owed, their front matter reading `reviewed: false` again.
11. **The work then goes back to planning:** the user story's next task after the task's review, the epic's next user story after the user story's review, and the next epic after the epic's review; where no epic is left, it goes on to merging the reification of the change in the system's version control; once a task that fixes a fault found after the merge is carried out, and that task's, its user story's and its epic's reviews find nothing, the work goes back to merging the reification of the change.

## A decision no one record holds

Where carrying out the plan turns up a decision no one record holds:

1. **Infer it from the records that, put together, settle it,** keep the inference with those records for the report that tells the record keeper the change is reified, adding it to the inferences.md beside the task's plan, after those kept before, and go on with the step.
2. **Only where neither one record nor records put together settle it,** ask the record keeper whether a record is missing, or a record is missing a section, an extension or a detail, framed as AGENTS.md says, and wait: act on nothing the question leaves to them before they answer. Where the answer needs a record change, say so.
3. **The record keeper changes the standing records with the answer.** The work then goes back to finding each place in the reification that cites a withdrawn record or says a term the change superseded, the change now holding that record change, keeping the steps already carried out.

## Speak in the ubiquitous language

Speak in the system's terms, in what you say to the record keeper and in the names you give in the system: one concept, one term, never a synonym. Where the records have no word for something, or its word is spelled like another term of its bounded context, build candidate words from terms the ubiquitous language already defines, none spelled like a term of its bounded context, whatever its case; ask the record keeper which word names it, and wait. No candidate enters any file before they agree to it.
