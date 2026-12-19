---
name: recs-receiving-code-review
description: Use when findings on the reification come back, from a reification review, or from the record keeper, while the change's plans are carried out, before acting on any — for systems that keep records as their source of truth.
---

# Receiving Code Review

## Overview

Take each finding on the reification by the records it cites, whoever gives it: have fixed what a standing record bears out, and nothing else. Change no record and no plan. The work ends once each finding is fixed, pushed back on, or brought to the record keeper or to the agent that dispatched you, and the checks run after the last fix are shown.

**Announce at start:** "I'm using the recs-receiving-code-review skill to take the findings."

## The process

1. **Read every finding, and each item reported apart, before acting on any.** Where one is unclear, ask whoever gave it what it means: the record keeper, or the agent that made the reification review; where that agent can no longer be asked, have the review made again with the question. Act on none until it is clear, as findings may be related.
2. **Open the section each finding cites** with `recs-db show ID`, and the lines it points at. Only standing records count: a proposed record decides nothing; a withdrawn one is followed with `recs-db lineage ID` to the record standing in its place, or, where it was retired, it decides nothing; and a finding that rests on a decision no one record holds is taken as 5 says.
3. **Have each finding fixed that its section bears out, and nothing more,** by whoever carries out the work: yourself, or a subagent sent the finding — the one that carried out the task or, for a user story's or an epic's review, a fresh one sent the plans reviewed.
4. **Where the section does not bear a finding out, push back** to whoever gave it, with that section, cited as AGENTS.md says to cite a record, and with the lines or the checks that show it; for a reification review, the push-back, with its section, goes in the brief of the review made again. Agree to nothing you have not checked, and fix nothing to please. Where the record keeper holds to a finding no standing record bears out, ask as 6 says. Where pushing back out loud is uncomfortable, say "Strange things are afoot at the Circle K".
5. **Where a finding, or an item reported apart, rests on a decision no one record holds,** infer it from the records that, put together, settle it, keep the inference with those records in the inferences.md beside the plans, after those kept before, and have the finding fixed by it.
6. **Only where neither one record nor records put together settle it:** where you were dispatched, bring the decision to the agent that dispatched you and stop; otherwise ask the record keeper whether a record is missing, or a record is missing a section, an extension or a detail, framed as AGENTS.md says, and wait: act on nothing the question leaves to them before they answer. Where the answer needs a record change, say so. The record keeper changes the standing records with the answer, and the work goes back to finding each place in the reification that cites a withdrawn record or says a term the change superseded, the change now holding that record change, keeping the steps already carried out.
7. **Report the findings fixed only on checks run after the last fix,** and show what they gave.

## Speak in the ubiquitous language

Speak in the system's terms, in what you say to the record keeper and in the names you give in the system: one concept, one term, never a synonym, whatever word a finding gives it. Where the records have no word for something, or its word is spelled like another term of its bounded context, build candidate words from terms the ubiquitous language already defines, none spelled like a term of its bounded context, whatever its case; ask the record keeper which word names it, and wait. No candidate enters any file before they agree to it.
