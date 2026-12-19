# A data description

```org
* ?renewal Renewal
:PROPERTIES:
:KIND: DD
:USES: EX-36
:IMPORTS: EX-57
:END:
[[EX-36][loan]], [[EX-57]]
#+begin_src lean
/-- A renewal is a loan a borrower renews, with the reason the borrower gives. -/
structure Renewal where
  /-- The identifier of the loan to renew. -/
  loan : LoanId
  /-- Why the borrower renews the loan. -/
  reason : String
  /-- The reason is not empty. -/
  v1 : reason ≠ ""
#+end_src
```

Why each part is there:

- The title is the name of the type the block defines, split into words ("Loan id" for LoanId); what the type is, its docstring says.
- The one line before the block cites each edge the record holds, its uses edges with the words the docstrings say; no edge goes in a docstring.
- The Lean block defines one type, a structure or an inductive, so it compiles and the record says one thing. Where it does not compile, show the record keeper.
- Each docstring is one indicative sentence saying what the type, the field or the case is. No comment but a docstring.
- Each invariant is a field named v and its number, from 1 in order, its docstring the invariant in one sentence, since a citation names it as §v1.
- Each data description the type is built from is an imports edge, with no import line in the block.
