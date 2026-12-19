---
name: recs-test-driven-development
description: Use when a step of a task's plan changes code, before the code is written — for systems that keep records as their source of truth.
---

# Test-Driven Development

## Overview

Write the test first, watch it fail, then write the least code that makes it pass. A test you did not watch fail may not test what it should.

**Announce at start:** "I'm using the recs-test-driven-development skill to write the test first."

## The iron law

Code a step of the task's plan writes is written only after a failing test of it; code written before its test is deleted, not kept to adapt, and written again from the test.

## The cycle

1. **Write one test,** of one behaviour, named for what the system does, on real code rather than mocks wherever it can be. Use the fixtures and setup the tests already have, extending them where they lack what the test needs, before adding any of its own. Its check message says what the check asserts, and the record the check rests on is cited on the line above it.
2. **Watch it fail:** it fails rather than errors, with the message you expect, because the behaviour is missing. A test that passes at once is no failing test of the step's code: write no code on it until a test of that code fails.
3. **Write the least code that passes it,** and nothing more.
4. **Watch it pass,** with every other test, the output free of errors and warnings.
5. **Refactor only once all the tests pass,** keeping them passing and adding no behaviour; then write the next test.

## What the system shows

Write a failing test of what the system shows only where a UI record gives what it shows, and assert what that record gives: the test that the renewal screen shows a renewed loan's due date asserts the due date as the screen's UI record gives it, and fails before the code shows it. Where no UI record gives what the system shows, as when a renewal is refused and no UI record gives what the system shows then, write no test of it: it is a decision neither one record nor records put together settle.

## Removing or loosening a test

Remove a test, or change it to assert less, only where a record it cites was withdrawn. A test that fails after the task's change is neither removed nor made to assert less: its cause is found.

## Why the order matters

A test written after the code passes at once, and a test that passes at once proves nothing: it may test the wrong thing, or the code rather than the behaviour, and you never saw it catch a fault. A test written first says what the code should do; one written after says what it does.

Each of these means: delete the code and start again from a failing test.
- Code before its test, or a test added later.
- A test you did not watch fail.
- "Too simple to test", "I tested it by hand", "I'll keep it as reference", "deleting hours of work is wasteful", "this case is different".

## Mocks and test utilities

Before adding a mock or a test utility, read testing-anti-patterns.md.
