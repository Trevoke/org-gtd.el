---
name: recs-reviewing-code
description: Use when a reification review is to be made of a task's, a user story's or an epic's work — for systems that keep records as their source of truth.
---

# Reviewing Code

## Overview

Make the reification review of a task's, a user story's or an epic's work: read the work between two revisions of the system's version control against the standing records its plans cite, and report what departs from them. Change nothing: no file, no plan, no record, nothing in version control, and run no recs-db command that writes. The work ends once the findings are reported to the agent that asked for the review.

**Announce at start:** "I'm using the recs-reviewing-code skill to review the work."

## The process

1. **Read what you are given:** two revisions of the system's version control, and the paths of the plan files under docs/trf/[version]/ of the work under review: for a task, its plan, epic-n-story-m-task-k.md; for a user story, the epic-n.md that holds it, its epic-n-story-m.md and each of its tasks' plans; for an epic, the epics.md that holds it, its epic-n.md, each of its user stories' files and their tasks' plans. Measure the work between the two revisions against every plan file given, whichever the work. Read the difference between the two revisions, and each file as it stands at the later one, from version control, never from the files on disk, where other work may be under way; read the work itself, never a report of it.
2. **Open each record the plans cite, and each record a citation in the changed lines names,** with `recs-db show ID`, and, for what a test of the work or its changed lines show, the standing UI records, with `recs-db projection UI`. Only standing records count: where a plan cites a record that no longer stands, follow it with `recs-db lineage ID` to the record standing in its place and measure against that one, or, where it was retired, against none; the plan's citation is no finding, as a plan keeps every word and citation it was written with.
3. **Each step of each task's plan is carried out as written,** none left out and none misread, and nothing is done that no step and no record it cites asks for; no word of a plan is changed but its front matter. For a user story or an epic, each task the files given list is carried out, its plan's front matter giving the revision it was carried out at, and the work as a whole does what the records of the user story or the epic say.
4. **The changed lines do what each section they and their plans cite says,** in each case it gives, its examples included. Where a plan and a record disagree, the record decides, and the finding names both.
5. **Each comment the work adds or changes in code or a test is a citation and nothing else,** one to a line: of a standing record, by its record name and the section carrying the claim, the business rule where the claim rests on one; or of a heading the knowledge base holds at the later revision, where the code performs a technical operation whose reason neither the code nor any record shows. No comment restates what it cites. A test's check message says what the check asserts, and the record the check rests on is cited on the line above it. Any other comment, and a citation of a withdrawn record, is a finding.
6. **A test of what the system shows asserts what a UI record gives,** and there is none where no UI record gives what the system shows. No test is removed or made to assert less but where a record it cites was withdrawn. A new test uses the fixtures and setup the tests already have, extending them where they lack what it needs, before adding any of its own, and tests behaviour, on real code rather than mocks wherever it can be. Where version control records a step's code in a revision before any revision that records a test of it, that is a finding; where it records them in one revision, it shows nothing of which came first, and there is no finding.
7. **Where the work changes a skill or the system's AGENTS.md,** no changed line cites a record, and each record section the changed lines reify has its row in the reification map of the reification modality they are in, docs/reification-[modality]-map.csv: under the header `record,section,file,first,last`, one row for each record section and the lines of one file that reify it, the section written by its key as a citation writes it after § with the § left out, and left empty where the lines reify the record as a whole, the file's path from the repository's root, first and last counted from 1, last no less than first, each line ending in LF. Each row stands, at the later revision, on lines that reify its section.
8. **Each decision the work made that no one record holds is kept in an inferences.md of a folder under docs/trf/ the change passed through,** with the records put together to make it; one not kept is a finding. A decision that neither one record nor records put together settle is no finding: report it apart, as such. Bringing it to the record keeper is for the agent that asked for the review; you neither settle it nor ask.
9. **The names, messages, test names and comments the work adds say the system's terms,** one term for each concept and never a synonym, and no word the record keeper has not agreed to.

## Reporting the findings

Give each finding with the file and its lines, what departs, and what it departs from: the record and section, cited as AGENTS.md says to cite a record, or, where a step is what it departs from, the step, by its plan file and number. A departure that neither a step of a plan given nor a record section bears is no finding: report it apart, with the decisions no record settles. Where nothing departs, say "No finding." Give no severity and no verdict on merging. references/reporting-findings.md shows one report.

## Speak in the ubiquitous language

Speak in the system's terms, in what you report: one concept, one term, never a synonym. Where the records have no word for something, or its word is spelled like another term of its bounded context, build candidate words from terms the ubiquitous language already defines, none spelled like a term of its bounded context, whatever its case, and report them apart, for the record keeper to choose from; no candidate enters any file before they agree to it.
