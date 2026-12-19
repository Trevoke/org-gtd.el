# A proposal file

```org
#+TITLE: Renew loans for a fixed period
#+SOURCE_RECORD: ?renew

* ?renew Renew a loan
:PROPERTIES:
:KIND: UC
:SUPERSEDES: EX-3
:END:
<the use case's text>

* Retire EX-4 Use pub/sub for overdue notices
Overdue notices are sent by email, and no broker carries them.

* Move EX-5 Return a book
:PROPERTIES:
:CITES: EX-3 §4 from 2 to ?renew §5
:END:
```

Why each part is there:

- The title names the proposal; the source record is the record whose change is the decision the proposal is made for: by its handle, or by its identifier where the proposal only retires it.
- Each record is headed by a handle, since only the service knows the next number; recs-db writes the identifiers it drew into the file, and the proposal's under the source record.
- Each heading and each edge stays on one line, however long; each edge name once in a record, and KIND in every record.
- A retirement names the record by its identifier and its title, as the records store holds it, and gives the reason.
- A move names the standing record whose edge moves, then the edge as it stands and "to" the successor and its sections: here step 2 of EX-5 cited step 4 of EX-3, and now cites step 5 of ?renew.
- A file already sent carries its identifiers, and recs-db refuses to send it again; a change to the proposal goes in a revision file.
