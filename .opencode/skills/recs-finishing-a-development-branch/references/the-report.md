# The report

    Reified: a borrower renews a loan, and the catalogue is served over gRPC.

    Epic 1, the catalogue served over gRPC, for `EX-34: Serve the catalogue over HTTP and gRPC`
    - User story 1: the catalogue answers over gRPC
    Epic 2, a borrower renews a loan, for `EX-13: Renew a loan`
    - User story 1: the borrower renews at the desk
    - User story 2: the borrower renews from `EX-45: The renewal screen`

    Checked: the tests, run after the last change: 212 passed, none failed.

    Inferred: a renewal reads the book's title from the catalogue over gRPC, from `EX-34: Serve the catalogue over HTTP and gRPC` and `EX-13: Renew a loan`.

    Reification checks, as run:
    - Renew Dune at the desk: the renewal is granted, and Dune is due fourteen days later. Found so.
    - Open the renewal screen for Dune: it shows the due date as `EX-45: The renewal screen` gives. Found so.

    Kept for you in: docs/trf/2026-12-11T22:30:10.735039770Z/

Where no inference was made, the report says "Inferred: nothing; one record settled each decision." in place of the inferences.
