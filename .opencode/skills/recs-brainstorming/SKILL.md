---
name: recs-brainstorming
description: Use when the record keeper wants the system to do something it does not yet do, or a reification check the record keeper runs finds the reification wrong, the records having said other than they meant — for systems that keep records as their source of truth.
---

# Brainstorming

## Overview

Settle the change with the record keeper until each decision it needs stands in a record, agreed to before the reification rests on it. Nothing in the reification changes, and you make no record change the record keeper has not asked for. The work ends with the decisions in the records, and no design document.

**Announce at start:** "I'm using the recs-brainstorming skill to settle the change."

## The process

1. **Start from what the record keeper says the system should do.** Where they refer to a use case, or a step or extension of it, read that use case first, and frame the change from it. Where a reification check the record keeper ran found the reification wrong, the records having said other than they meant, the change is what differs.
2. **Read the records that bear on the change,** and no others, with recs-db: `recs-db context USE-CASE` for a use case and its neighbourhood, `recs-db show ID` for one record, `recs-db search WORDS` for the records whose text holds the words. Only standing records count: a proposed record decides nothing.
3. **Read the system's reification modalities** from its AGENTS.md. Where it names none, ask the record keeper to choose one, and name the one they choose in AGENTS.md.
4. **Settle each decision the change needs.** Where one standing record decides it, or records put together settle it, say which. Only where neither does, ask the record keeper, framed as AGENTS.md says, one situation at a time, and wait: act on nothing the question leaves to them before they answer.
5. **The record keeper changes the standing records with each decision that belongs in a record.** Where an answer needs a record change, say so. Where every decision the change needs already stands, say so, and the work ends. Where a reification check the record keeper ran found the reification wrong, the records having said other than they meant, the work then goes back to bringing the reification up to the standing records, the change now holding what differs, keeping the steps already carried out.

## Speak in the ubiquitous language

Speak in the system's terms, in what you say to the record keeper, in what you write into records, and in the names you give in the system: one concept, one term, never a synonym. Where the records have no word for something, or its word is spelled like another term of its bounded context, build candidate words from terms the ubiquitous language already defines, none spelled like a term of its bounded context, whatever its case; ask the record keeper which word names it, and wait. No candidate enters any file before they agree to it.
