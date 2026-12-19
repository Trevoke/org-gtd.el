# A UI record

```org
* ?renewal-refused The reply that tells a borrower a renewal is refused
:PROPERTIES:
:KIND: UI
:CITES: EX-20
:USES: EX-36
:END:
The reply the library's desk gives a borrower whose renewal it refuses names the book and the day it is due back. Say '[title of the book] cannot be renewed; it is due back on [due date].'

1. Where another borrower has reserved the book, say 'Another borrower has reserved it.'
2. Where the [[EX-36][loan]] was renewed twice already, say 'It was renewed twice already.'

Each due date in it is written as [[EX-20]] gives.

Example:

    Dune cannot be renewed; it is due back on 4 June 2027.

Example, where another borrower has reserved the book:

    Dune cannot be renewed; it is due back on 4 June 2027. Another borrower has reserved it.

Example, where the loan was renewed twice already:

    Dune cannot be renewed; it is due back on 4 June 2027. It was renewed twice already.
```

Why each part is there:

- The title names the reply or the screen by the situation it is given in; the first sentence names who gives it and when.
- "Say" gives the reply's words as a template, in single quotes, each slot in square brackets named by what fills it.
- What comes before the first condition holds in every condition. Each condition in which the reply differs is one numbered line, a section cited by its key.
- A style guide record the reply follows, and an I/O record giving a command's exit status and stream, are each cited in one line, never restated. Another UI record whose words the reply gives is cited with the key of each of its sections the reply gives, restating none of them.
- A reply that lists what it finds says, in a condition, what it says where it finds nothing.
- One example of the reply, and one for each condition with words of its own, as the reply is read.
