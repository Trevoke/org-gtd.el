# A business rule

```org
* ?renews-twice A loan renews twice
:PROPERTIES:
:KIND: BR
:USES: EX-36; EX-19
:END:
Rule: A [[EX-36][loan]] renews twice.

1. The one where a [[EX-19][borrower]] renews a loan a second time
Given Ola renewed the loan of Dune once
When Ola renews it again
Then the library moves its due date

2. The one where a borrower renews a loan a third time
Given Ola renewed the loan of Dune twice
When Ola renews it again
Then the library refuses the renewal
```

Why each part is there:

- The title states the rule, so a reader knows from it alone whether to open the record.
- The text opens with "Rule:" and the rule in one sentence, in the words the domain already uses, saying what holds rather than what a system does.
- The examples carry what the rule leaves open: chosen so that one falls on each side of its line, each named by "The one where" and the case, played out in Given, When and Then.
- The examples are numbered from 1, a blank line between two, since a citation names an example by its number.
