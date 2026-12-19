---
name: recs-systematic-debugging
description: Use when a check fails while a task's plan is carried out, or on the merged reification of a change, or the merge fails, or a reification check the record keeper runs shows the reification does not do what the records say, before changing the reification — for systems that keep records as their source of truth.
---

# Systematic Debugging

## Overview

Find the cause of the failing check before changing the reification: a fix made before the cause is found hides it.

**Announce at start:** "I'm using the recs-systematic-debugging skill to find the cause."

## The iron law

No fix before the cause is found. A failing test is neither removed nor made to assert less: only a withdrawn record it cites allows that.

## The four phases

1. **Find the cause.** Read the failure whole: its messages, warnings and traces. Make it fail again, the same way each time; where it does not, gather more evidence rather than guess. Look at what changed in the system's version control since the check last passed. Read the records the step cites: where the code does not do what a standing record says, the code is brought to the record. Where the system has several components, see what enters and leaves each before deciding where it breaks. Where the failure lies deep in a call stack, trace the bad value back to where it starts, as root-cause-tracing.md shows.
   Where finding the cause takes a run to establish a fact about the system's subject or its tools, add the fact to the knowledge base under a heading that says what it establishes, with where it came from and, where it can be run, the code that shows it and its output; then go on finding the cause.
2. **Find the pattern.** Find code like it that works, read whole what it follows, and list each difference between them, however small.
3. **Test one hypothesis.** Say what you take the cause to be and why, and make the smallest change that tests it, one at a time; where it proves wrong, form a new one rather than add a fix on top. Where you do not understand something, say so in what you report.
4. **Fix the cause.** Where the failure is the merge's or on the merged reification, change nothing: say the cause and the user story whose work holds it, and the work goes on to planning a task that fixes it; or, where the cause is a decision no one record holds, say so, with the records that bear on it. Otherwise, fix the cause: one change, at the cause, and nothing else; then run the checks again, the failing one first. Where three fixes have failed, each showing a new problem somewhere else, question the design: where a standing record decides it, follow the record; where none does, stop fixing: it is a decision no one record holds, and is taken up as one.

## Red flags

Each of these means: stop, and go back to finding the cause.
- "Quick fix for now, investigate later", "just try changing X", "it's probably X".
- Several changes at once, or a fix proposed before the data flow is traced.
- "One more fix" after two have failed, or each fix showing a new problem somewhere else.

Where a test is flaky, waiting a guessed time rather than for a condition, read condition-based-waiting.md.
