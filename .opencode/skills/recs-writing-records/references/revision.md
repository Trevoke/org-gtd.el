# A revision file

```org
#+REVISES: EXP-7
#+TITLE: Define a loan and stop the broker

* EX-36 Loan
:PROPERTIES:
:KIND: UL
:BELONGS_TO: EX-2
:END:
A book lent to a borrower, due back in thirty days.

* ?due-date Due date
:PROPERTIES:
:KIND: UL
:BELONGS_TO: EX-2
:USES: EX-36
:END:
The day a book on [[EX-36][loan]] is due back.

* Remove EX-4 Use pub/sub for overdue notices
```

Why each part is there:

- The file names the open proposal it revises, and a new title only where the title changes.
- It holds only what changes; what it does not name stays as the proposal holds it.
- A record headed by its identifier replaces that record of the proposal whole; one headed by a handle is added.
- A retirement is added, or its reason reworded; a move replaces every move the proposal holds of that record's edges.
- A removal, with no text under it, takes a record, a retirement or a record's moves out of the proposal. A record it removes is abandoned.
