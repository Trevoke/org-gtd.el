---
name: recs-writing-records
description: Use when the record keeper changes the standing records - a decision or a term to record, a record to supersede or retire, a proposal to review, agree to, revise or abandon — for systems that keep records as their source of truth.
---

# Writing Records

## Overview

The records change only through a proposal the record keeper agrees to. You draft the proposal and send it with recs-db; it stands only once the record keeper agrees and recs-db accepts it. Draft no record change the record keeper has not asked for.

An accepted record is never edited. Every change to what it says, its title and a typo included, is a successor that supersedes it.

**Announce at start:** "I'm using the recs-writing-records skill to change the records."

Read the records with recs-db: `recs-db show ID` for one record, `recs-db search WORDS` for the records whose text holds the words, `recs-db cited-by ID` for the records with an edge to one.

## The categories

Use case (UC), business rule (BR), architectural decision (ADR), data description (DD), I/O record (IO), UI record (UI), style guide record (SG), performance record (PERF), ubiquitous language record (UL), bounded context (BC). `recs-db projection KIND` lists a category's standing records, and with `--proposed` its proposed ones.

## Making a proposal

1. **Place it.** Ask the two placement tests of what is to be recorded: does describing it name a verb, an argument or a sequence of events; would its word survive a change of reification? In a lending library, "a borrower renews a loan" names a verb and an argument: behaviour, not an architectural decision. "Loan" survives any rewrite: a term. "Overdue notices travel over pub/sub" dies with the broker: the word lives in the architectural decision that chose it. Where the tests do not settle the category, ask the record keeper which category it goes in, with what each test found.
2. **Validate that no standing record decides it,** from the category's projection and `recs-db search`. Only standing records count: a proposed record decides nothing. Where a standing record already decides it, ask the record keeper whether to supersede that record (below); where they leave it as it is, stop.
3. **Draft it** in its category's form, from the template in `assets/` and the example in `references/`, each named for the category (`assets/use-case.org`, `references/use-case.md`); a performance record has neither yet. Replace each `<slot>`, and leave out each edge, section or line the record has none of. Name each record the proposal adds by a handle (`?renew`), never an identifier: the service draws the identifiers. Then:
   - One decision to a record, however many parts it has; a second decision goes in a record of its own.
   - Where the record rests on what another record says, cite that record; never restate it.
   - A short title that tells a reader of its category why and when to open it.
   - Behaviour that two or more use cases share is a use case of its own, of level Subfunction, that each calls.
4. **A word the records do not define.** Stop before drafting around it. Build candidate words from terms the ubiquitous language already defines, none spelled like a term of its bounded context, whatever its case, and one concept going by one term. Ask the record keeper which word names it, and wait. Once they agree, draft the term's record into the same proposal. A term you draft that is spelled like another term of its bounded context is asked about the same way.
5. **A fact no heading of the knowledge base establishes.** Where the record rests on a fact about the system's subject or its tools, establish it, by a run or from a source, and add it to the knowledge base with where it came from and, where it can be run, the code that shows it and its output.
6. **The use case that governs it.** Find the use case that governs the record and draft its successor, citing the record at the step that governs it. Where that use case already leads to the record this one supersedes, it needs no successor. Where no use case governs it, ask the record keeper which one does.
7. **Find what the proposal changes.**
   - `recs-db cited-by` each record the proposal supersedes or retires, then each record that finds, leaving out each edge from a record to what it supersedes. Add the standing records `recs-db search` finds related to the proposal, keeping only those that bear on it: a sentence of the record applies where a sentence of the proposal applies.
   - Read each record kept, following its edges on past a record that needs no change of its own.
   - Find each sentence the proposal invalidates: one a sentence of the proposal says otherwise of, where both apply. A sentence applies where its record says, in its first sentence or its title, or else where each record with an edge to it applies. A sentence that cites a record to vary it in a narrower place does not say otherwise of it. A withdrawn or abandoned record holds no invalidated sentence, and neither does a plan.
   - Draft the wording that replaces each invalidated sentence, and a successor for each record that holds one, other than a record the proposal retires, and for each record with an edge to a record the proposal retires, without that edge.
   - For each edge of a standing record to a record the proposal supersedes, give the successor and the sections of it the edge moves to: those that carry what the record rests on. Where two or more records of the proposal supersede the record the edge names, say which of them, and which of their sections, carry what the record rests on: none, one or several; then draft a successor for the record, with an edge to each that carries it. Where none of the successor's sections carries it, or the record's category cannot point to the successor's, draft a successor for the record. Where you cannot tell which successor or sections carry it, ask the record keeper, with the record's citation of the record superseded.
8. **Send it.** Write the proposal file from `assets/proposal.org`: its title, its source record, each record under its handle, each retirement with its reason, each edge it moves. Dry-run it with `recs-db check form FILE`, then send it with `recs-db propose FILE`, or `recs-db supersede FILE` where its records supersede others. recs-db writes into the file the identifiers the service drew. Where it is refused:
   - recs-db refuses the file: give the record keeper recs-db's reply, the line it points at and what is wrong there.
   - A record it supersedes or retires no longer stands: name that record and the change that took it out of standing, with each successor that change wrote, or that it retired the record; then validate again from step 2.
   - The service refuses it under a business rule: give each business rule that refused it and each thing it found, one to a line; then draft again from step 3.

## Superseding and retiring

First validate that the record still stands (`recs-db show ID`); where it does not, name it and the change that took it out of standing, and stop.

- **Supersede** when the record keeper says what has changed in what a standing record decides. Draft the successor; it names each record it supersedes. One successor may replace several records. Where only part of what the record decides has changed, the part that still holds goes in a successor of its own, carried over in its own words.
- **Retire** when a standing record no longer holds and nothing replaces it. A retirement carries its reason: where the record keeper gives none, ask why the record no longer holds. Where something does replace it, ask whether to supersede it instead.

Then find what the proposal changes and send it, as in steps 7 and 8. Where the service refuses a retirement under a business rule, find what it changes again.

## Reviewing and agreeing to a proposal

Where the record keeper names no proposal, give them `recs-db proposals`, the open proposals, and let them name it.

1. **Validate it against the standing records:** that each record it supersedes or retires still stands, and, finding what it changes again, that it holds each successor drafted and each move of an edge given. Where a record it supersedes or retires no longer stands, validate that no standing record already decides what it records. Where it lacks a successor, name the record it would succeed and each sentence it invalidates there; where it lacks a move, name the record that holds the edge, the edge, and the record superseded. Show it either way, with what you found.
2. **Show it.** `recs-db proposal TRF-N --file PATH` writes the proposal, with each record's text, to PATH. Your reply says what the proposal proposes and retires; gives each proposed record by its record name, then each retirement with its reason quoted, then the path; under "Invalidated sentences", each one with its record's citation, the wording that replaces it, and the successor that holds it; under "Moved edges", each edge the proposal moves; each successor whose only change is its edge; under "Set aside", each record you set aside from those found related, and why, so the record keeper can bring it back by revising. Mark a title or a word not yet agreed "(candidate)". End: "Agree, revise, defer or abandon?" Where the record keeper asks for a record's second-order effects, find what changes because of it, and what changes because of that, and show them.
3. **Act on the answer, and only on it.**
   - **Agree:** validate again. Where it no longer holds, ask whether to revise it or accept it as it stands, with what you found. Then `recs-db accept TRF-N`.
   - **Revise:** draft each record they change, write a revision file from `assets/revision.org` holding only what it replaces, adds or removes, find what the proposal now changes, and send it with `recs-db revise FILE` (`--dry-run` first); give recs-db's reply and show it again. Where a record it supersedes or retires no longer stands, validate the proposal again, as in 1, and ask the record keeper what to change; where the service refuses it under a business rule, draft again. A record the revision removes is abandoned.
   - **Abandon:** `recs-db abandon TRF-N`. The proposal and every record it proposes are abandoned.
   - **Defer:** the proposal stays open, for a sitting of its own.
4. **After acceptance,** show the record keeper what now needs attention: each standing record and each open proposal with an edge to a record the proposal superseded or retired (`recs-db check citations`, `recs-db cited-by ID`). Where the acceptance is refused:
   - A record it supersedes or retires no longer stands: validate it again, from 1.
   - The service refuses it under a business rule: give each business rule that refused it and what it found; the record keeper revises.
   - A record of it has an edge to a record that no longer stands and that it does not supersede: give each such edge and what the records now say of the record it names; the record keeper revises.

## Statuses

- **Proposed:** submitted for the record keeper's agreement, and awaiting it. Nothing is based on it.
- **Accepted:** agreed to by the record keeper.
- **Superseded:** withdrawn, and replaced by one or more successors.
- **Retired:** withdrawn, and replaced by nothing.
- **Abandoned:** submitted, and dropped without agreement.

A standing record is an accepted record that is not withdrawn. A withdrawn or abandoned record keeps its text as written, and its identifier is never drawn again.

## Red Flags — STOP

| Excuse | Reality |
|--------|---------|
| "This record change is too small to ask about" | Records change only through a proposal the record keeper agrees to. Draft, show, wait. |
| "I'll call it a 'checker' for now and rename later" | A new term enters a record only once the record keeper agrees to it. Propose candidates and wait. |
| "Cutoff and deadline are close enough" | A concept goes by one term, and no synonym. |
| "It's only a wording fix, so I'll edit it in place" | Every change to what an accepted record says supersedes it, a wording fix included. |
| "Nothing cites this record any more, so I'll delete it" | Retire it. A withdrawn record stays readable, and its identifier stays taken. |
