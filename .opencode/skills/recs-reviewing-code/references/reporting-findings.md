# Reporting the findings

The reification review of the task in which the renewal screen shows a renewed loan's due date:

1. test/renewal-screen.test.js, lines 41–44: the test asserts that the renewal screen shows "Loan renewed", and not the renewed loan's due date, departing from `EX-45 §2: The renewal screen`.
   - §2: the screen shows the due date of the renewed loan

Apart, as no record settles it:

- src/renewal-screen.js, lines 18–20: the screen shows "Renewal refused: the book is reserved" where `EX-13 §3a: Renew a loan` refuses a renewal, and no UI record gives what the system shows then.
  - §3a: the book is reserved, and the renewal is refused
