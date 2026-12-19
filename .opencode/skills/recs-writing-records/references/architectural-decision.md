# An architectural decision

```org
* ?catalogue-http Serve the catalogue over HTTP
:PROPERTIES:
:KIND: ADR
:END:
** Context
The desk's terminals and the borrowers' phones both read the catalogue. The terminals run a browser; the phones run an app that speaks HTTP. The catalogue could be served over HTTP, over gRPC, or over both.
** Decision
We will serve the catalogue over HTTP.
** Consequences
The desk's terminals and the phones reach the catalogue through the library's network with no client of their own. A client that wants streaming updates polls.
```

Why each part is there:

- The title states the decision, short, so a reader can tell from it whether to open the record.
- Context gives the forces at play and the options weighed, so a later reader can tell whether they still hold.
- Decision is one active choice, "We will …".
- Consequences say only what happens as a result of the decision, good and bad. A second decision found there goes in an architectural decision of its own.
- The three sections come in this order, each once, since a citation names them as §Context, §Decision and §Consequences.
